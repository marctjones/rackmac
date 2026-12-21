#lang racket/base
;; Folds and the front-matter summary for Markdown in the engine's view: F2's file (docs/TEXT-ENGINE-
;; DESIGN.md §8, Phase 4, F0 "Who owns which part of the view"; F2's "as built" note there). What
;; md-fold.rkt and md-front-matter.rkt do on text% with snips, done with `replace` decorations: the
;; text is never touched, so save, copy, search, export and undo see it whole, and folding is not an
;; edit (no undo step, the tab stays unmodified).
;;
;;  * A section fold hides a heading's section: from the end of the heading's own line(s) to the end
;;    of its subtree, less the newline before the next heading, as md-fold.rkt's section-fold-range.
;;    The headings are the structure field's outline (structure.rkt: Markdown's provider), never a
;;    line scan. Drawn as text%'s pill, "…"; a click on it unfolds it.
;;  * The front matter (the first block, "---" … "---") is closed to one dim line, "▸ title · tags";
;;    a click opens it, and its first "---" is then drawn "▾ ---", whose click closes it again with
;;    the summary made from the text as it is now. A block closes by itself only while the caret is
;;    not in it (one being typed stays open), as on text%.
;;  * The fold field's unfold-effect (layout.rkt) opens whatever hides a range, so Find opens a fold
;;    a match is in before it selects the match ('reveal-range, below).
;;
;; Both live in one field of this file, after the structure field (priority 220 > 100), so its
;; update sees the new outline: a section fold whose heading is gone (edited away) is dropped, as
;; md-fold.rkt's drop-stale-folds! puts its snip back; a front matter whose fences are gone is text.
;; The field's decorations are mapped through every change like any `replace`: a fold survives an
;; edit inside it, and Undo and Redo map it as any edit does.
(require racket/class racket/list racket/string
         "../../text-lib.rkt" "../../text-engine/layout.rkt" "../../text-engine/view-kinds.rkt" (only-in "../../text-engine/view-core.rkt" doc-dispatch! shared-doc-state add-view-hover-handler!)
         "../../text-engine/engine-extensions.rkt" "../../text-engine/structure.rkt"
         "../../../rally/gfx.rkt" "../../ui/tokens.rkt"
         (prefix-in md: "../../../rackmac-markdown/main.rkt")
         (only-in "md-engine-styles.rkt" state-source-view?)
         (only-in "../../hook.rkt" add-hook!))
(provide md-folds-field md-folds-extension
         section-fold-effect front-matter-effect
         state-section-folds state-front-matter state-section-disclosures state-section-hover
         section-hover-effect
         section-range fold-section-transaction unfold-section-transaction
         collapse-all-transaction expand-all-transaction
         reveal-range-transaction front-matter-transaction
         markdown-sections? front-matter-summary
         collapse-section! expand-section! collapse-all-sections! expand-all-sections! reveal-range!
         engine-markdown-document?)

;; ---- the sections, from the structure field ----------------------------------------------------

;; The state's structure when it is Markdown's (an engine state starts on paragraphs until
;; structure-install.rkt switches it), else #f.
(define (md-structure s)
  (and (state-has-structure? s)
       (let ([st (state-structure s)])
         (and (eq? (structure-provider-name (structure-provider st)) 'markdown) st))))
(define (markdown-sections? s) (and (md-structure s) #t))

;; The top-level headings (structure-heading level from to text), in order.
(define (outline-of s) (let ([st (md-structure s)]) (if st (structure-outline st) '())))

;; Every heading of the outline with the range a fold of it hides, in order: a list of
;; (cons h range), range (cons from to) or #f when the section is empty. One pass from the end:
;; h's subtree ends where the next heading at h's level or above starts (or at the text's end), and
;; the fold stops before that heading's newline, as md-fold.rkt's section-fold-range, so the next
;; heading keeps its own line.
(define (heading-ranges outline len)
  (define next (make-vector 7 len))        ; next[l]: where the nearest later heading of level l starts
  (reverse
   (for/list ([h (in-list (reverse outline))])
     (define lv (max 1 (min 6 (structure-heading-level h))))
     (define sub-end (for/fold ([e len]) ([l (in-range 1 (add1 lv))]) (min e (vector-ref next l))))
     (vector-set! next lv (structure-heading-from h))
     (define start (structure-heading-to h))
     (define end (if (< sub-end len) (sub1 sub-end) sub-end))
     (cons h (and (< start end) (cons start end))))))

;; The deepest heading whose section holds pos (md-fold.rkt's heading-for), with its range.
(define (heading-for outline pos len)
  (define hrs (heading-ranges outline len))
  (for/last ([hr (in-list hrs)]
             #:when (let ([h (car hr)])
                      (and (<= (structure-heading-from h) pos)
                           (<= pos (let ([r (cdr hr)]) (if r (add1 (cdr r)) (structure-heading-to h)))))))
    hr))

;; The range a fold of the section pos is in hides, or #f (no heading, an empty section, a state
;; without Markdown's structure).
(define (section-range s pos)
  (define hr (heading-for (outline-of s) pos (editor-state-length s)))
  (and hr (cdr hr)))

;; ---- the field ----------------------------------------------------------------------------------

;; section-fold-effect: value (cons from to), a section fold over it; folds inside it first go (the
;; new one holds them). front-matter-effect: value 'open or 'close.
(define section-fold-effect (effect-type 'section-fold))
(define front-matter-effect (effect-type 'front-matter))
;; section-hover-effect: value the start of the heading the pointer is over (its triangle shows), or #f.
(define section-hover-effect (effect-type 'section-hover))

;; sections: a decoration set of replaces with spec 'section-fold. fm-open?: the person opened the
;; front matter. fm-closed?: it is drawn closed now. fm: its decoration or #f. disclosures: the
;; gutter's triangles, a list of (cons heading-from 'open or 'closed). hover: the heading-from the
;; pointer is over, or #f: only its triangle is drawn (the owner's "show on hover", 2026-12-16).
;; set: the provider's set (sections, fm and a line decoration per disclosure), kept the same object
;; when nothing changed, so the view does not relayout.
(struct mdf (sections fm-open? fm-closed? fm disclosures hover set))
(define empty-mdf (mdf (decoration-set) #f #f #f '() #f (decoration-set)))

;; The disclosures: one per heading whose section is not empty and whose line shows (a heading in a
;; folded section shares the fold's row, so it has none); 'closed when its section is folded.
(define (disclosures-of s sections)
  (define folds (for/list ([d (in-list (decoration-set->list sections))]) (cons (decoration-from d) (decoration-to d))))
  (define starts (for/hasheqv ([f (in-list folds)]) (values (car f) #t)))
  ;; the folds are sorted and do not overlap (a fold takes the folds inside it): walk them along
  (let loop ([hrs (heading-ranges (outline-of s) (editor-state-length s))] [fs folds] [acc '()])
    (cond
      [(null? hrs) (reverse acc)]
      [else
       (define h (car (car hrs)))
       (define r (cdr (car hrs)))
       (define from (structure-heading-from h))
       (define fs* (let drop ([fs fs]) (if (and (pair? fs) (< (cdr (car fs)) from)) (drop (cdr fs)) fs)))
       (define hidden? (and (pair? fs*) (< (car (car fs*)) from)))
       (loop (cdr hrs) fs*
             (if (and r (not hidden?)) (cons (cons from (if (hash-ref starts (car r) #f) 'closed 'open)) acc) acc))])))

;; Every disclosure keeps its line decoration, so the gutter's column and its clicks stay put; only
;; the hovered one is drawn.
(define (disclosure-lines ds hover)
  (for/list ([d (in-list ds)]) (decoration-line (car d) (list 'section-disclosure (cdr d) (eqv? (car d) hover)))))

;; The front-matter block: (values end fields), or (values #f #f): the first block when it is one
;; and starts at 0, with "---" its first line.
(define (front-matter-block s)
  (define st (md-structure s))
  (define kids (if st (structure-node-children st (structure-root st)) '()))
  (define b (and (pair? kids) (car kids)))
  (cond
    [(and b (eq? (structure-node-kind st b) 'front-matter)
          (= 0 (car (structure-node-range st b)))
          (<= 3 (cdr (structure-node-range st b)) (editor-state-length s)))
     (values (cdr (structure-node-range st b)) (md:front-matter-fields b))]
    [else (values #f #f)]))

;; "title · tags", as md-front-matter.rkt's (the same words for the same fields). fields is #f when the
;; block's "---" is never closed (or its YAML does not parse): no fields, so just "Front matter".
(define (front-matter-summary fields)
  (define (field k) (let ([p (assoc k (or fields '()))]) (and p (cdr p))))
  (define (show v) (cond [(list? v) (string-join (map show v) ", ")] [else (format "~a" v)]))
  (define parts
    (for/list ([k (in-list '("title" "tags"))]
               #:when (let ([v (field k)]) (and v (not (equal? v '())) (not (equal? (show v) "")))))
      (show (field k))))
  (if (null? parts) "Front matter" (string-join parts " · ")))

(define (sections-remove-inside set from to)
  (decoration-set-filter set (lambda (d) (not (and (<= from (decoration-from d)) (<= (decoration-to d) to))))))

(define (update v tr s)
  (define cs (transaction-changes tr))
  (define changed? (not (changes-empty? cs)))
  (define effects (for/list ([e (in-list (transaction-effects tr))]
                             #:when (or (effect-of? e section-fold-effect) (effect-of? e unfold-effect)
                                        (effect-of? e front-matter-effect) (effect-of? e structure-provider-effect)
                                        (effect-of? e section-hover-effect)))
                    e))
  (define old-fm (mdf-fm v))
  (define old-fm-range (and old-fm (cons (decoration-from old-fm) (decoration-to old-fm))))
  ;; the sections: mapped, then the effects in order
  (define-values (sections0 open0 close?)
    (for/fold ([secs (if changed? (decoration-set-map (mdf-sections v) cs) (mdf-sections v))]
               [open? (mdf-fm-open? v)] [close? #f])
              ([e (in-list effects)])
      (define x (effect-value e))
      (cond
        [(effect-of? e section-fold-effect)
         (values (decoration-set-add (sections-remove-inside secs (car x) (cdr x))
                                     (decoration-replace (car x) (cdr x) 'section-fold))
                 open? close?)]
        [(effect-of? e unfold-effect)
         ;; a closed front matter the range reaches into opens too (its range mapped like the rest)
         (define fm (and (mdf-fm-closed? v) old-fm-range
                         (let ([f (if changed? (changes-map-pos cs (car old-fm-range) #:side 'after) (car old-fm-range))]
                               [t (if changed? (changes-map-pos cs (cdr old-fm-range) #:side 'before) (cdr old-fm-range))])
                           (unfold-hits? f t (car x) (cdr x)))))
         (values (decoration-set-unfold secs (car x) (cdr x)) (or open? fm) close?)]
        [(effect-of? e front-matter-effect)
         (if (eq? x 'open) (values secs #t #f) (values secs #f #t))]
        [else (values secs open? close?)])))
  (cond
    [(and (not changed?) (null? effects) (not (mdf-fm v)) (not (front-matter-maybe? s)))
     v]                                  ; a selection moved in a note with no front matter
    [else
     ;; a fold whose heading is gone goes back to text
     (define sections
       (if (and (or changed? (pair? effects)) (positive? (decoration-set-count sections0)) (md-structure s))
           (let ([ends (for/hasheqv ([h (in-list (outline-of s))]) (values (structure-heading-to h) #t))])
             (decoration-set-filter sections0 (lambda (d) (hash-ref ends (decoration-from d) #f))))
           sections0))
     (define-values (end fields) (front-matter-block s))
     (define sel (selection-main (editor-state-selection s)))
     (define (in-block? p) (and end (< 0 p) (<= p end)))
     (define-values (fm-open? fm-closed?)
       (cond
         [(not end) (values #f #f)]
         [open0 (values #t #f)]
         [(or close? (mdf-fm-closed? v)) (values #f #t)]
         [else (values #f (not (or (in-block? (sel-range-from sel)) (in-block? (sel-range-to sel)))))]))
     (define fm
       (cond
         [(not end) #f]
         [fm-closed? (decoration-replace 0 end (list 'front-matter (string-append "▸ " (front-matter-summary fields))))]
         [fm-open? (decoration-replace 0 3 '(front-matter-open))]
         [else #f]))                     ; being typed: plain text, as on text%
     ;; the triangles follow the outline and the folds: only an edit or an effect other than the
     ;; hover changes them
     (define ds (if (or changed? (for/or ([e (in-list effects)]) (not (effect-of? e section-hover-effect))))
                    (disclosures-of s sections)
                    (mdf-disclosures v)))
     ;; the hovered heading: mapped through an edit, set by the hover's effect; a heading with no
     ;; triangle (gone, or now inside a fold) shows none
     (define hover
       (let ([h (for/fold ([h (if (and changed? (mdf-hover v)) (changes-map-pos cs (mdf-hover v)) (mdf-hover v))])
                          ([e (in-list effects)] #:when (effect-of? e section-hover-effect))
                  (effect-value e))])
         (and h (assv h ds) h)))
     (if (and (eq? sections (mdf-sections v)) (equal? fm old-fm) (equal? ds (mdf-disclosures v)) (eqv? hover (mdf-hover v)))
         (struct-copy mdf v [fm-open? fm-open?] [fm-closed? fm-closed?])
         (mdf sections fm-open? fm-closed? fm ds hover
              (for/fold ([set (if fm (decoration-set-add sections fm) sections)]) ([l (in-list (disclosure-lines ds hover))])
                (decoration-set-add set l))))]))

;; Whether s's text could hold a front matter: it starts with "---" (cheap, read before the tree).
(define (front-matter-maybe? s)
  (and (>= (editor-state-length s) 3)
       (equal? (text-ref-string (editor-state-text s) 0 3) "---")))

(define md-folds-field (state-field 'md-folds #:init (lambda (s) empty-mdf) #:update update))
;; Markdown Source shows everything: no fold, no front-matter summary, no triangles (one empty set,
;; so typing there never relayouts for it). The field keeps its folds for Formatted.
(define no-decorations (decoration-set))
(define md-folds-extension
  (list md-folds-field (decoration-provider 'md-folds (lambda (s) (if (state-source-view? s) no-decorations (mdf-set (state-field-ref s md-folds-field)))))))
(register-engine-extension! 'markdown 'md-folds md-folds-extension #:priority 220)
;; Its set holds no text styles: the view need not sweep the marks when it changes (view-kinds.rkt).
(register-style-source! 'md-folds 'none #:kinds '(replace line))

(define (has-field? s) (with-handlers ([exn:fail? (lambda (e) #f)]) (state-field-ref s md-folds-field) #t))

;; The section folds as a list of (cons from to), in order.
(define (state-section-folds s)
  (if (has-field? s)
      (for/list ([d (in-list (decoration-set->list (mdf-sections (state-field-ref s md-folds-field))))])
        (cons (decoration-from d) (decoration-to d)))
      '()))
;; The gutter's triangles: a list of (cons heading-from 'open or 'closed), in order.
(define (state-section-disclosures s)
  (if (has-field? s) (mdf-disclosures (state-field-ref s md-folds-field)) '()))
;; The heading-from whose triangle shows (the pointer is over its line), or #f.
(define (state-section-hover s)
  (and (has-field? s) (mdf-hover (state-field-ref s md-folds-field))))
;; The front matter as drawn: (list 'closed end label), (list 'open), or #f.
(define (state-front-matter s)
  (define fm (and (has-field? s) (mdf-fm (state-field-ref s md-folds-field))))
  (cond [(not fm) #f]
        [(eq? (car (decoration-spec fm)) 'front-matter) (list 'closed (decoration-to fm) (cadr (decoration-spec fm)))]
        [else (list 'open)]))

;; ---- transactions: what the commands, the clicks and Find dispatch ------------------------------
;; None changes the text: no undo step, nothing modified. Each is #f when there is nothing to do.

;; Folds the section pos is in; a caret inside it goes to the heading's end, before the fold.
;; None in Markdown Source, which shows everything.
(define (fold-section-transaction s [pos (sel-range-head (selection-main (editor-state-selection s)))])
  (fold-range-transaction s (and (has-field? s) (not (state-source-view? s)) (section-range s pos))))
(define (fold-range-transaction s r)
  (and r
       (let* ([m (selection-main (editor-state-selection s))]
              [inside? (lambda (p) (< (car r) p (add1 (cdr r))))])
         (make-transaction s #:effects (list (effect section-fold-effect r))
                           #:selection (and (or (inside? (sel-range-from m)) (inside? (sel-range-to m)))
                                            (selection-cursor (car r)))))))

;; Unfolds the section fold that starts on pos's line (the heading's own), or the one pos is next to.
(define (unfold-section-transaction s [pos (sel-range-head (selection-main (editor-state-selection s)))])
  (define t (editor-state-text s))
  (define line (text-offset->line t pos))
  (define f (or (for/first ([f (in-list (state-section-folds s))] #:when (= line (text-offset->line t (car f)))) f)
                (for/first ([f (in-list (state-section-folds s))] #:when (<= (car f) pos (cdr f))) f)))
  (and f (make-transaction s #:effects (list (effect unfold-effect f)))))

;; Every heading's section folded (a parent's fold holds its children's), or every section open.
(define (collapse-all-transaction s)
  (define rs (filter values (map cdr (heading-ranges (outline-of s) (editor-state-length s)))))
  (and (has-field? s) (pair? rs) (not (state-source-view? s))
       (let* ([m (selection-main (editor-state-selection s))]
              ;; the caret goes before the outermost fold it would be inside
              [home (for/first ([r (in-list rs)] #:when (or (< (car r) (sel-range-from m) (add1 (cdr r)))
                                                             (< (car r) (sel-range-to m) (add1 (cdr r)))))
                      (car r))])
         (make-transaction s #:effects (for/list ([r (in-list (reverse rs))]) (effect section-fold-effect r))
                           #:selection (and home (selection-cursor home))))))
(define (expand-all-transaction s)
  (define fs (state-section-folds s))
  (and (pair? fs) (make-transaction s #:effects (for/list ([f (in-list fs)]) (effect unfold-effect f)))))

;; Opens every fold and a closed front matter that [from, to) touches (Find, before it selects).
(define (reveal-range-transaction s from to)
  (define hit? (or (for/or ([f (in-list (state-section-folds s))]) (unfold-hits? (car f) (cdr f) from to))
                   (let ([fm (state-front-matter s)])
                     (and fm (eq? (car fm) 'closed) (unfold-hits? 0 (cadr fm) from to)))))
  (and hit? (make-transaction s #:effects (list (effect unfold-effect (cons from to))))))

;; Opens ('open) or closes ('close) the front matter; the caret goes after the block, as on text%.
(define (front-matter-transaction s what)
  (define-values (end fields) (if (has-field? s) (front-matter-block s) (values #f #f)))
  (and end (make-transaction s #:effects (list (effect front-matter-effect what)) #:selection (selection-cursor end))))

;; ---- on an engine document (the commands' bodies) ------------------------------------------------
;; d: an engine document (text-engine/document.rkt), reached by the methods every one has, since
;; that module requires this one.

(define (engine-document? d)
  (and (object? d)
       (object-method-arity-includes? d 'get-state 0)
       (object-method-arity-includes? d 'get-shared-doc 0)))
;; An engine document whose state has this file's field: Markdown in the engine.
(define (engine-markdown-document? d) (and (engine-document? d) (has-field? (send d get-state))))

(define (run! d make)
  (cond
    [(not (engine-markdown-document? d)) #f]
    [(send d in-edit-group?) #f]          ; an edit group carries only its own effects (document.rkt)
    [else
     (define tr (make (send d get-state)))
     (and tr (begin (doc-dispatch! (send d get-shared-doc) tr)
                    (let ([v (send d current-view)]) (when v (send v show-caret!) (send v refresh)))
                    #t))]))

(define (collapse-section! d) (run! d fold-section-transaction))
(define (expand-section! d) (run! d unfold-section-transaction))
(define (collapse-all-sections! d) (run! d collapse-all-transaction))
(define (expand-all-sections! d) (run! d expand-all-transaction))
(define (reveal-range! d from to) (run! d (lambda (s) (reveal-range-transaction s from to))))

;; Find opens a fold a match is in before it selects the match (ui/find-bar.rkt runs this hook).
(add-hook! 'reveal-range (lambda (d from to) (when (engine-markdown-document? d) (reveal-range! d from to))))

;; ---- clicks ------------------------------------------------------------------------------------
;; A kind's click returns a transaction made on the state it was given (view-kinds.rkt's click
;; results): the view dispatches it as it is, so the caret goes where it says. None changes the
;; text: no undo step.

;; The gutter's triangle on the line starting at pos: folds or unfolds the heading's section there.
;; The heading is found by its line, not by heading-for (pos is the row's start, not the heading's).
(define (disclosure-click spec pos s)
  (define t (editor-state-text s))
  (define line (text-offset->line t pos))
  (define hr (for/first ([hr (in-list (heading-ranges (outline-of s) (editor-state-length s)))]
                         #:when (= line (text-offset->line t (structure-heading-from (car hr)))))
               hr))
  (define r (and hr (cdr hr)))
  (define fold (and r (for/first ([f (in-list (state-section-folds s))] #:when (= (car f) (car r))) f)))
  (cond [(not r) #f]
        [fold (make-transaction s #:effects (list (effect unfold-effect fold)))]
        [else (fold-range-transaction s r)]))

;; ---- drawing -------------------------------------------------------------------------------------

;; The section's chip: md-fold.rkt's pill, "…" in `text-2` on `surface` with a `stroke` outline.
(define pill-pad 6)
(register-replace-kind!
 'section-fold
 #:width (lambda (spec font) (+ (text-width (measure-gfx) "…" font) (* 2 pill-pad) 8))
 #:draw (lambda (g spec x y w h ctx)
          (define font (hash-ref ctx 'font))
          (define-values (tw th td ta) (text-extent g "…" font))
          (define bw (+ tw (* 2 pill-pad)))
          (define by (+ y (max 1 (/ (- h th) 2))))
          (gfx-set-smoothing! g 'smoothed)
          (fill-rounded-rect! g (token 'surface) (+ x 4) by bw th 4)
          (stroke-rounded-rect! g (token 'stroke) 1 (+ x 4.5) (+ by 0.5) (- bw 1) (- th 1) 4)
          (gfx-set-smoothing! g 'aligned)
          (draw-text! g "…" (+ x 4 pill-pad) by font (token 'text-2)))
 #:click (lambda (spec from to s) (make-transaction s #:effects (list (effect unfold-effect (cons from to)))
                                                     #:selection (selection-cursor from))))

;; The front matter, closed ("▸ title · tags") or its open head ("▾ ---"): a plain dim line.
(define (label-of spec) (if (eq? (car spec) 'front-matter) (cadr spec) "▾ ---"))
(define (draw-label g spec x y w h ctx)
  (define font (hash-ref ctx 'font))
  (define-values (tw th td ta) (text-extent g (label-of spec) font))
  (draw-text! g (label-of spec) (+ x 2) (+ y (max 0 (/ (- h th) 2))) font (token 'text-2)))
(define (label-width spec font) (+ (text-width (measure-gfx) (label-of spec) font) 4))
(register-replace-kind! 'front-matter #:width label-width #:draw draw-label
                        #:click (lambda (spec from to s) (front-matter-transaction s 'open)))
(register-replace-kind! 'front-matter-open #:width label-width #:draw draw-label
                        #:click (lambda (spec from to s) (front-matter-transaction s 'close)))

;; The gutter's triangle beside a heading whose section is not empty, while the pointer is over the
;; heading's line or the gutter beside it: "▸" in `text-2` when it is folded, "▾" in the quieter
;; `text-disabled` when it is open; nothing otherwise (a folded section still shows its "…"). Its
;; click folds or unfolds it.
(define (disclosure-glyph spec) (if (eq? (cadr spec) 'closed) "▸" "▾"))
(register-gutter-kind!
 'section-disclosure
 #:width (lambda (spec font) (+ 2 (max (text-width (measure-gfx) "▸" font) (text-width (measure-gfx) "▾" font))))
 #:draw (lambda (g spec x y w h ctx)
          (when (caddr spec)
            (define font (hash-ref ctx 'font))
            (define str (disclosure-glyph spec))
            (define-values (tw th td ta) (text-extent g str font))
            (draw-text! g str (+ x (max 0 (/ (- w tw) 2))) (+ y (max 0 (/ (- h th) 2))) font
                        (token (if (eq? (cadr spec) 'closed) 'text-2 'text-disabled)))))
 #:click disclosure-click)
;; ---- the hover ---------------------------------------------------------------------------------
;; The view has one hover handler (view.rkt, F0b), which F3's links set (md-engine-inline.rkt, required
;; above so it is set first). This one wraps it: F3's runs first and its cursor is the answer; then,
;; when the pointer moves onto or off a heading's line (or the gutter beside it), an effect, no undo
;; step, says which heading's triangle shows. Dispatched only when that heading changes.
(define (heading-hover-at s pos)
  (and pos
       (let* ([t (editor-state-text s)] [line (text-offset->line t pos)])
         (for/first ([d (in-list (state-section-disclosures s))] #:when (= line (text-offset->line t (car d))))
           (car d)))))
(define (section-hover! view pos)
  (define doc (send view get-doc))
  (define s (shared-doc-state doc))
  (when (has-field? s)
    (define h (heading-hover-at s pos))
    (unless (eqv? h (state-section-hover s))
      (doc-dispatch! doc (make-transaction s #:effects (list (effect section-hover-effect h)))))))
(add-view-hover-handler! (lambda (view pos mods) (section-hover! view pos) #f))   ; beside F3's, not wrapping it (#571)
