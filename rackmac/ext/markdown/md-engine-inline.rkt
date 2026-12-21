#lang racket/base
;; Checkboxes, image previews and links for Markdown in the engine's view: F3's file (docs/TEXT-ENGINE-
;; DESIGN.md §8, Phase 4, F0 "Who owns which part of the view"; F3's as-built note under its brief).
;; Everything here is read from the structure field (structure.rkt, Markdown's provider), never from a
;; scan of the text of its own:
;;
;;  - a task list item's marker, `[ ]`, `[x]`, `[X]` or `[-]` (md-checkbox.rkt's states open, done and
;;    cancelled), is a `replace` decoration of kind 'checkbox with the spec (list 'checkbox state),
;;    drawn as md-checkbox.rkt draws it on text%: open an outline in text-2, done filled with the accent
;;    and ticked, cancelled an outline in text-disabled with a dash. A click toggles it as Mark Done
;;    does (open -> done; done or cancelled -> open): the one character between the brackets, as one
;;    transaction and one undo step (view.rkt's click-replace!). The text stays the marker: Copy
;;    copies it and Save writes it.
;;  - every image node (`![alt](path)`, a reference image, one inside a link or mid-paragraph) gets a
;;    widget of kind 'image with the spec (list 'image dest) at its last character, so the picture is
;;    drawn below the row that holds the image's end: scaled to fit the measure and at most 280 px
;;    tall (F0's rule, until docs/PRODUCT.md, "The interface" says otherwise). A path that does not load, or a picture on
;;    the web (never fetched), is a quiet box that says so.
;;  - a Command-click on a link (an inline, reference or autolink, or a wiki link) runs the
;;    'follow-link hook with the tab and the target, as buffer%'s link-click-at! does on text%, so
;;    md-links-open.rkt opens it: a note in Rackmac, a file in its default app, a URL in the browser.
;;
;; The field keeps its decorations incrementally: it maps them through each transaction and reads again
;; only the top-level blocks the structure's change report names (a provider switch, a first parse or
;; a change to the reference definitions reads the whole tree). A state whose structure is not
;; Markdown's (paragraphs, before structure-install.rkt switches a new tab) has none.
(require racket/class racket/draw racket/path racket/math racket/list net/uri-codec
         "../../text-lib.rkt" "../../../rally/gfx.rkt" "../../ui/tokens.rkt"
         "../../text-engine/view-kinds.rkt" "../../text-engine/engine-extensions.rkt" "../../text-engine/view-core.rkt"
         (only-in "../../text-engine/structure.rkt" state-has-structure? state-structure structure-provider structure-root
                  structure-last-report structure-report-ranges structure-report-detail
                  structure-provider-name)
         (prefix-in md: "../../../rackmac-markdown/main.rkt")
         (only-in "md-engine-styles.rkt" state-source-view?)
         (only-in "../../../rackmac-markdown/links.rkt" link-target-at)
         (only-in "../../hook.rkt" run-hook)
         (only-in "../../platform.rkt" mac?)
         (only-in "../../document-view.rkt" buffer-document))
(provide md-inline-extension md-inline-field image-size-cache-clear!
         state-checkboxes state-images engine-link-at engine-follow-link! engine-link-hover view-tab
         set-all-buffers!)

;; The tabs, which the app owns (editor.rkt's `all-buffers`): the engine may not require the editor
;; (layers: tools/layers.rkt), so the app hands the procedure over once with `set-all-buffers!`
;; (lang-plain-text.rkt, which loads before the first tab). With no app there are no tabs.
(define all-buffers (lambda () '()))
(define (set-all-buffers! f) (set! all-buffers f))

;; ---- what the structure holds ----------------------------------------------------------------------

;; The decorations of one block and everything inside it, in text order. src: the document's text.
(define (block-decorations b src)
  (cond
    [(md:list-item? b)
     (define task (md:list-item-task b))
     (define mark (and task (for/first ([t (in-list (md:block-tokens b))] #:when (eq? (md:token-role t) 'task-marker)) t)))
     (append (if mark
                 (list (decoration-replace (md:token-start mark) (md:token-end mark) (list 'checkbox task)))
                 '())
             (append-map (lambda (k) (block-decorations k src)) (md:list-item-children b)))]
    [(md:document? b) (append-map (lambda (k) (block-decorations k src)) (md:document-children b))]
    [(md:block-quote? b) (append-map (lambda (k) (block-decorations k src)) (md:block-quote-children b))]
    [(md:list-block? b) (append-map (lambda (k) (block-decorations k src)) (md:list-block-children b))]
    [(md:table? b) (append-map (lambda (k) (block-decorations k src))
                               (append (md:table-head b) (apply append (md:table-rows b))))]
    [(or (md:paragraph? b) (md:heading? b) (md:table-cell? b))
     ;; only a leaf whose source holds "![" has its inlines parsed here (they are lazy: a leaf's
     ;; first reading parses it), so opening a long note parses only the leaves with pictures
     (if (regexp-match? #rx"!\\[" src (md:block-start b) (md:block-end b))
         (inline-images (md:block-inlines b))
         '())]
    [else '()]))

(define (inline-images xs)
  (append-map
   (lambda (i)
     (cond
       [(md:image? i) (list (decoration-widget (max (md:inline-start i) (sub1 (md:inline-end i)))
                                               (list 'image (md:image-dest i))))]
       [(md:link? i) (inline-images (md:link-children i))]
       [(md:emph? i) (inline-images (md:emph-children i))]
       [(md:strong? i) (inline-images (md:strong-children i))]
       [(md:strike? i) (inline-images (md:strike-children i))]
       [else '()]))
   xs))

;; ---- the field -------------------------------------------------------------------------------------

;; set: the decorations; st: the structure value they were read from (compared by eq?).
(struct inl (set st))

(define (markdown-structure s)
  (and (state-has-structure? s)
       (let ([st (state-structure s)])
         (and (eq? (structure-provider-name (structure-provider st)) 'markdown) st))))

(define (build st)
  (inl (if st
           (let ([doc (structure-root st)])
             (for/fold ([set (decoration-set)]) ([d (in-list (block-decorations doc (md:document-text doc)))])
               (decoration-set-add set d)))
           (decoration-set))
       st))

;; The top-level blocks of doc that meet the ranges (sorted, disjoint), and the span to read again:
;; the ranges and those blocks, as (values blocks from to), or (values '() #f #f) for none.
(define (blocks-meeting doc ranges)
  (cond
    [(null? ranges) (values '() #f #f)]
    [else
     (define lo (caar ranges)) (define hi (cdr (last ranges)))
     (define bs (for/list ([b (in-list (md:document-children doc))]
                           #:when (for/or ([r (in-list ranges)])
                                    (and (<= (md:block-start b) (cdr r)) (>= (md:block-end b) (car r)))))
                  b))
     (values bs
             (if (null? bs) lo (min lo (md:block-start (car bs))))
             (if (null? bs) hi (max hi (md:block-end (last bs)))))]))

(define (update v tr s)
  (define st (markdown-structure s))
  (cond
    [(eq? st (inl-st v))
     (define c (transaction-changes tr))
     (if (changes-empty? c) v (inl (decoration-set-map (inl-set v) c) st))]
    [(not st) (inl (decoration-set) #f)]
    [else
     (define detail (structure-report-detail (structure-last-report st)))
     (cond
       ;; a first parse, a provider switched or the reference definitions changed: the whole tree
       [(or (not (inl-st v)) (not detail) (md:change-report-refmap-changed? detail)) (build st)]
       [else
        (define doc (structure-root st))
        (define mapped (decoration-set-map (inl-set v) (transaction-changes tr)))
        (define-values (bs from to) (blocks-meeting doc (structure-report-ranges (structure-last-report st))))
        (cond
          [(not from) (inl mapped st)]
          [else
           (define src (md:document-text doc))
           (define found (append-map (lambda (b) (block-decorations b src)) bs))
           (define (in-span? d) (and (<= (decoration-to d) to) (>= (decoration-from d) from)))
           (define (meets? d) (not (or (> (decoration-from d) to) (< (decoration-to d) from))))
           (define had (filter meets? (decorations-in mapped (max 0 (sub1 from)) (add1 to))))
           (cond
             ;; the blocks read again hold what the mapped set holds there (typing in prose, in a
             ;; task's text): the set as it is, no O(n) filter (F0's line fields skip the same way)
             [(and (andmap in-span? had) (equal? (sort-decorations found) (sort-decorations had))) (inl mapped st)]
             [else
              (define kept (decoration-set-filter mapped (lambda (d) (not (meets? d)))))
              (inl (for/fold ([set kept]) ([d (in-list found)]) (decoration-set-add set d)) st)])])])]))

(define (sort-decorations ds)
  (sort (map (lambda (d) (list (decoration-from d) (decoration-to d) (decoration-kind d) (decoration-spec d))) ds)
        (lambda (a b) (string<? (format "~s" a) (format "~s" b)))))

(define md-inline-field
  (state-field 'md-inline
               #:init (lambda (s) (build (markdown-structure s)))
               #:update update))
;; Markdown Source draws the text as it is: no checkboxes, no pictures (one empty set, so typing
;; there never relayouts for it). The field keeps them for Formatted.
(define no-decorations (decoration-set))
(define (shown-set s) (if (state-source-view? s) no-decorations (inl-set (state-field-ref s md-inline-field))))
(define md-inline-extension
  (list md-inline-field (decoration-provider 'md-inline shown-set)))
(register-engine-extension! 'markdown 'md-inline md-inline-extension #:priority 210)
;; F0b: the field holds no text-style marks, only checkboxes (replace) and pictures (widget), so the
;; view never sweeps it for styles and the layout skips it when gathering marks and line decorations.
(register-style-source! 'md-inline 'none #:kinds '(replace widget))

;; For tests and tools: (list from to state) per checkbox, (list pos dest) per image, in order.
(define (state-checkboxes s)
  (for/list ([d (in-list (decoration-set->list (shown-set s)))]
             #:when (eq? (decoration-kind d) 'replace))
    (list (decoration-from d) (decoration-to d) (cadr (decoration-spec d)))))
(define (state-images s)
  (for/list ([d (in-list (decoration-set->list (shown-set s)))]
             #:when (eq? (decoration-kind d) 'widget))
    (list (decoration-from d) (cadr (decoration-spec d)))))

;; ---- the checkbox ------------------------------------------------------------------------------------
;; md-checkbox.rkt's look (docs/PRODUCT.md, "Two views of a Markdown document"): a 14 px box, 5 px before the text that follows it.

(define box 14)
(define gap 5)

(register-replace-kind!
 'checkbox
 #:width (lambda (spec font) (+ box gap))
 #:draw (lambda (g spec x y w h ctx)
          (define bx (+ x 0.5)) (define by (+ y (round (/ (- h box) 2))))
          (gfx-set-smoothing! g 'smoothed)
          (case (cadr spec)
            [(done)
             (fill-rounded-rect! g (token 'accent) bx by box box 3)
             (define p (make-path))
             ;; the tick as a filled outline (gfx strokes no polylines): md-checkbox.rkt's three points,
             ;; 2 px wide
             (path-move-to! p 2.8 7.9) (path-line-to! p 6.0 11.1) (path-line-to! p 11.2 4.6)
             (path-line-to! p 9.8 3.4) (path-line-to! p 6.0 8.3) (path-line-to! p 4.2 6.5)
             (path-close! p)
             (fill-path! g (token 'surface) p bx by)]
            [else
             (define ink (token (if (eq? (cadr spec) 'cancelled) 'text-disabled 'text-2)))
             (stroke-rounded-rect! g ink 1 (+ bx 0.5) (+ by 0.5) (- box 1) (- box 1) 3)
             (when (eq? (cadr spec) 'cancelled)
               (stroke-line! g ink 2 (+ bx 4) (+ by (/ box 2)) (+ bx (- box 4)) (+ by (/ box 2))))
             ;; in progress (`[/]`): the box's left half filled
             (when (eq? (cadr spec) 'in-progress)
               (fill-rounded-rect! g (token 'accent) (+ bx 3) (+ by 3) (/ (- box 6) 2) (- box 6) 1))])
          (gfx-set-smoothing! g 'aligned))
 #:click (lambda (spec from to s)
           ;; the one character between the brackets: the decoration survives the edit (its ends do not
           ;; move) and its item is read again, so the box shows the new state
           (list (list (add1 from) (+ from 2) (if (eq? (cadr spec) 'open) "x" " ")))))

;; ---- the image preview ---------------------------------------------------------------------------------

(define max-h 280)
;; full path -> (cons modify-seconds bitmap-or-#f)
(define images (make-hash))
(define (image-size-cache-clear!) (hash-clear! images))

(define (remote? dest) (regexp-match? #px"^(?i:[a-z][a-z0-9+.-]*):" dest))
;; The file a destination names, or #f: a relative path against the note's folder, percent-escapes
;; decoded and a #fragment dropped (rackmac-markdown/links.rkt's resolve-link reads paths the same way).
(define (resolve spec ctx)
  (define dest (cadr spec))
  (define dir (hash-ref ctx 'resource-dir #f))
  (cond
    [(regexp-match? #px"^(?i:file):" dest) #f]
    [(remote? dest) #f]
    [else
     (define clean (with-handlers ([exn:fail? (lambda (e) dest)])
                     (uri-decode (car (regexp-match #rx"^[^#]*" dest)))))
     (cond
       [(string=? clean "") #f]
       [(absolute-path? clean) (simplify-path clean)]
       [dir (simplify-path (build-path dir clean))]
       [else #f])]))
(define (load spec ctx)
  (define p (resolve spec ctx))
  (and p (file-exists? p)
       (let ([m (file-or-directory-modify-seconds p)])
         (define hit (hash-ref images p #f))
         (if (and hit (= (car hit) m))
             (cdr hit)
             (let ([bm (with-handlers ([exn:fail? (lambda (e) #f)])
                         (let ([b (read-bitmap p #:try-@2x? #f)]) (and (send b ok?) b)))])
               (hash-set! images p (cons m bm))
               bm)))))

(define (quiet-label spec)
  (define dest (cadr spec))
  (if (and (remote? dest) (not (regexp-match? #px"^(?i:file):" dest)))
      (format "Online picture, not downloaded: ~a" dest)
      (format "Picture not found: ~a" dest)))

(register-widget-kind!
 'image
 #:size (lambda (spec ctx max-w)
          (define bm (load spec ctx))
          (cond
            [bm
             (define iw (send bm get-width)) (define ih (send bm get-height))
             (define k (min 1 (/ max-w iw) (/ max-h ih)))
             (values (max 1 (exact-round (* k iw))) (max 1 (exact-round (* k ih))))]
            [else (values (min max-w 320) 36)]))
 #:draw (lambda (g spec x y w h ctx)
          (define bm (load spec ctx))
          (cond
            [bm (draw-image-scaled! g bm x y w h)]
            [else
             (fill-rect! g (token 'line-highlight) x y w h)
             (call-with-clip g x y w h
                             (lambda ()
                               (draw-text! g (quiet-label spec) (+ x 10) (+ y 9) (hash-ref ctx 'font) (token 'text-2))))])))

;; ---- links -------------------------------------------------------------------------------------------

;; The target of the link at pos in state s, as written (rackmac-markdown/links.rkt's link-target-at: a URL or a
;; path, "[[Target]]" for a wiki link), or #f: no link there, or the structure is not Markdown's.
(define (engine-link-at s pos)
  (define st (markdown-structure s))
  (and st (link-target-at (structure-root st) pos)))

;; The tab (buffer%) whose engine document shows view, or #f (ui/context-menu.rkt's engine-view-tab;
;; by methods, since text-engine/document.rkt requires this file).
(define (view-tab view)
  (for/first ([b (in-list (all-buffers))]
              #:when (let ([d (buffer-document b)])
                       (and (object? d) (not (eq? d b))
                            (object-method-arity-includes? d 'current-view 0)
                            (eq? (send d current-view) view))))
    b))

;; A Command-click at pos in view: follows the link there, through the tab. #t when it did.
(define (engine-follow-link! view pos)
  (define target (engine-link-at (shared-doc-state (send view get-doc)) pos))
  (define b (and target (view-tab view)))
  (and b (begin (run-hook 'follow-link b target) #t)))

(add-view-command-click-handler! engine-follow-link!)

;; Hover (rackmac-markdown/links.rkt's link-hover-at! on text%): the status line names the link under the pointer,
;; once per link, and clears when the pointer leaves it; with Command held (Ctrl off the Mac) the
;; pointer over a link is a hand.
(define hovered (make-weak-hasheq))   ; view -> the target last named, or #f
(define (engine-link-hover view pos mods)
  (define target (and pos (engine-link-at (shared-doc-state (send view get-doc)) pos)))
  (unless (equal? target (hash-ref hovered view #f))
    (hash-set! hovered view target)
    (run-hook 'echo (if target (format "~a  (~a to open)" target (if (mac?) "⌘-click" "Ctrl+click")) "")))
  (and target (memq (if (mac?) 'command 'control) mods) 'hand))

(add-view-hover-handler! engine-link-hover)

;; The hooks this module runs, in the table extensions read (hardening item 2: a feature's hooks are its own).
(require (only-in "../../hook-names.rkt" declare-hook!))
(declare-hook! 'follow-link '(buffer target) "a link was followed (target: what it points to)")
