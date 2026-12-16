#lang racket/base
;; The new engine's view (docs/TEXT-ENGINE-DESIGN.md §5, §6, §8 Phase 3): one canvas% that draws a
;; rackmac-text editor-state through the drawing layer (rackmac/ui/gfx.rkt), plain text, wrapped at
;; the prose measure, at the view's width, or not at all (then scrolled sideways to follow the
;; caret), with folds the caret steps over; and a shared document several views show at once, each
;; with its own scroll position, so editing in one is followed by the others.
;;
;; Promoted from the Phase 2 spike (tools/text-view-spike/, which now re-exports this module) and
;; given the editing it lacked: selecting with the mouse and with Shift, by word and by line,
;; the clipboard, Undo and Redo through rackmac-text's history (typing within 500 ms joins one
;; step), a sideways scroll when unwrapped, and `appearance-changed!` for a light or dark change.
;; Not here: input-method composition shown inline (criterion 3 of §6), several selections.
;;
;; Marks: every provider's `mark` decorations are drawn, each by its spec (mark-style.rkt): Find's
;; 'match (a wash; the current match a stronger wash and an outline), 'spelling (a wavy underline in
;; `error`), or a mark-style an extension makes (a background wash, a straight or wavy underline,
;; each a ui/tokens.rkt role). Washes go under the text, underlines over it.
;;
;; A right-click (or a Control-click) selects the word under the pointer unless it lands in the
;; selection, then calls the handler given to `set-view-context-handler!` (by ui/context-menu.rkt,
;; which builds the app's context menu), so the view itself never names a command.
;;
;; Phase 4, F0 (TEXT-ENGINE-DESIGN §8): a view made with `decorated? #t` (Markdown in the engine,
;; behind Settings > Experimental) also draws every provider's `replace` decorations by their kind
;; (view-kinds.rkt: a fold's chip, a checkbox with a click), widgets as blocks below their row (an
;; image preview), and `mark` decorations whose spec is a text-style as the text's own font, so rows
;; of several sizes share a page and each row has its own height. A view without it (plain text)
;; lays out and draws as before. Any view keeps the selection out of replaced ranges: the caret is
;; before or after one, never inside (doc-dispatch!).
;;
;; Keys: the view takes the keys that move and edit (letters, Return, Backspace and Delete, the
;; arrows with Shift, Option and Command, Home, End, Page Up and Down). Any other key with Command,
;; Control or Option goes to `on-key`, which the app uses to run its commands (Save, Undo, Copy),
;; so the view never names a command.
(require racket/class racket/gui/base racket/list racket/file
         "layout.rkt" "mark-style.rkt" "view-kinds.rkt" "../ui/gfx.rkt" "../ui/tokens.rkt"
         (only-in "spell-marks.rkt" spell-marks-extension)
         (only-in "../ui/layout.rkt" centered-inset prose-measure editor-inset-x)
         "../text-lib.rkt")
(provide (struct-out shared-doc) make-shared-doc doc-dispatch! doc-watch! doc-unwatch!
         open-state string->state
         text-view% view-font view-context-handler set-view-context-handler!
         paint-state-pages!   ; Print and Export as PDF (G1)
         view-command-click-handler set-view-command-click-handler!
         view-clipboard-writer view-clipboard-reader word-boundary
         ;; for text-engine/document.rkt's extension list (the misspellings' field, spell-marks.rkt)
         spell-marks-extension)

;; ---- the shared document ----------------------------------------------------------------------

;; state: the editor-state now. views: the views showing it. watchers: procedures called with
;; (old new transaction) after each change, after the views (the app's document listens here).
;; guard: (transaction -> boolean): whether a transaction that changes the text may apply (a
;; read-only document says no); a transaction that only moves the selection always applies.
(struct shared-doc ([state #:mutable] [views #:mutable] [watchers #:mutable] [guard #:mutable]))
(define (make-shared-doc state #:guard [guard (lambda (tr) #t)]) (shared-doc state '() '() guard))

(define (doc-watch! d proc) (set-shared-doc-watchers! d (append (shared-doc-watchers d) (list proc))))
(define (doc-unwatch! d proc) (set-shared-doc-watchers! d (remq proc (shared-doc-watchers d))))

;; Applies tr (the guard, the state's filters, then the state, then its listeners) and tells every
;; view, then every watcher. The new state, or #f when refused. A selection that would end inside
;; a replaced range is moved to its edge first (outside-replaces), in a second, selection-only
;; transaction applied before anyone is told: the views and watchers see one change, old to new.
(define (doc-dispatch! d tr)
  (define old (shared-doc-state d))
  (define new
    (let ([n (and (or (not (transaction-doc-changed? tr)) ((shared-doc-guard d) tr))
                  (state-dispatch old tr))])
      (define sel (and n (outside-replaces old n)))
      (if sel (state-dispatch n (make-transaction n #:selection sel)) n)))
  (when new
    (set-shared-doc-state! d new)
    (for ([v (in-list (shared-doc-views d))]) (send v doc-changed! old new tr))
    (for ([w (in-list (shared-doc-watchers d))]) (w old new tr)))
  new)

;; The selection of new moved out of any replaced range it ends inside, or #f when it ends in none.
;; Each end goes to the edge it was moving toward: a caret moving right (from old's caret) to the
;; range's end, moving left to its start; a range's head outward from its anchor, its anchor
;; outward from its head, so a selection that reaches into a replaced range takes all of it.
(define (outside-replaces old new)
  (define m (selection-main (editor-state-selection new)))
  (define a (sel-range-anchor m)) (define h (sel-range-head m))
  (define (inside p)
    (for/first ([dd (in-list (state-decorations-in new p p))]
                #:when (and (eq? (decoration-kind dd) 'replace) (< (decoration-from dd) p (decoration-to dd))))
      dd))
  (define (out p toward-end?)
    (let loop ([p p] [n 0])
      (define r (and (< n 8) (inside p)))
      (if r (loop (if toward-end? (decoration-to r) (decoration-from r)) (add1 n)) p)))
  (cond
    [(not (or (inside a) (inside h))) #f]
    [(= a h)
     (define c0 (sel-range-head (selection-main (editor-state-selection old))))
     (selection-cursor (out h (>= h c0)))]
    [else (selection-single (out a (< h a)) (out h (> h a)))]))

;; A state for a file's bytes (invalid UTF-8 replaced), or for a string, with undo and folds (the
;; view needs the fold field).
(define (open-state path)
  (make-editor-state (bytes->text (file->bytes path)) #:extensions (list (history-extension) fold-extension)))
(define (string->state str)
  (make-editor-state str #:extensions (list (history-extension) fold-extension)))

;; What a right-click on a view does after it has placed the selection: (view x y) -> any, or #f
;; for nothing. ui/context-menu.rkt sets it to pop up the app's context menu for the view's tab.
;; A plain variable, not a parameter: it is set once, at load, for every thread.
(define context-handler #f)
(define (view-context-handler) context-handler)
(define (set-view-context-handler! f) (set! context-handler f))
;; What a Command-click does in a decorated view (F3's links: md-engine-inline.rkt sets it): (view
;; pos) -> boolean, #t when it took the click (the caret then stays); #f, or a handler that
;; returns #f, and the click places the caret as any click does. Set once, at load.
(define command-click-handler #f)
(define (view-command-click-handler) command-click-handler)
(define (set-view-command-click-handler! f) (set! command-click-handler f))
(define (context-click-event? e)
  (or (send e button-down? 'right)
      (and (eq? (system-type 'os) 'macosx) (send e button-down? 'left) (send e get-control-down))))

;; The clipboard, as parameters so tests never touch the system's.
(define view-clipboard-writer
  (make-parameter (lambda (s time) (send the-clipboard set-clipboard-string s time))))
(define view-clipboard-reader
  (make-parameter (lambda () (send the-clipboard get-clipboard-string 0))))

;; ---- words ------------------------------------------------------------------------------------

(define (word-char? c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_) (char=? c #\')))

;; From pos, the next word boundary toward dir (+1 or -1): past any spaces and punctuation, then
;; to the end (or start) of the word, as Option-arrow moves on a Mac.
(define (word-boundary t pos dir)
  (define len (text-length t))
  (define (ch p) (text-char-ref t p))
  (cond
    [(> dir 0)
     (let* ([p (let skip ([p pos]) (if (and (< p len) (not (word-char? (ch p)))) (skip (add1 p)) p))])
       (let word ([p p]) (if (and (< p len) (word-char? (ch p))) (word (add1 p)) p)))]
    [else
     (let* ([p (let skip ([p pos]) (if (and (> p 0) (not (word-char? (ch (sub1 p))))) (skip (sub1 p)) p))])
       (let word ([p p]) (if (and (> p 0) (word-char? (ch (sub1 p)))) (word (sub1 p)) p)))]))

;; The word around pos, for a double click: (values from to); a run of non-word characters when
;; pos is not in a word.
(define (word-around t pos)
  (define len (text-length t))
  (define (ch p) (text-char-ref t p))
  (cond
    [(zero? len) (values 0 0)]
    [else
     (define p (min pos (sub1 len)))
     (define kind (word-char? (ch p)))
     (define (same? q) (eq? (and (word-char? (ch q)) #t) (and kind #t)))
     (define from (let back ([q p]) (if (and (> q 0) (same? (sub1 q)) (not (char=? (ch (sub1 q)) #\newline))) (back (sub1 q)) q)))
     (define to (let fwd ([q p]) (if (and (< q len) (same? q) (not (char=? (ch q) #\newline))) (fwd (add1 q)) q)))
     (values from (max to (min len (add1 p))))]))

;; ---- painting a row (the view, and print: paint-state-pages!) ---------------------------------

;; A row as drawn: (cons x string) for text in the view's font and ink, (list 'fold x w) for a
;; replaced range with no kind of its own (a fold's placeholder); in a decorated view also
;; (vector 'text x string font color dy) for styled text (dy: from the row's top), (vector 'replace
;; x w spec) for a replaced range drawn by its kind, (vector 'widget y w h spec) for a widget,
;; y from the row's top.
(define (layout-row-parts L r font)
  (define plain-dy (lay-text-dy L))
  (append
   (for*/list ([sg (in-list (row-segs r))]
               [p (in-list (cond
                             [(eq? (seg-kind sg) 'fold)
                              (define sp (seg-font sg))
                              (if (and sp (replace-kind-of sp))
                                  (list (vector 'replace (seg-x sg) (seg-w sg) sp))
                                  (list (list 'fold (seg-x sg) (seg-w sg)
                                              (if (= (row-base r) (lay-base L)) plain-dy (- (row-base r) (- (lay-base L) plain-dy))))))]
                             [(and (eq? (seg-font sg) font) (not (seg-color sg)) (= (row-base r) (lay-base L)))
                              (row-text-pieces L sg)]
                             [else
                              (define dy (- (row-base r) (seg-ascent L sg)))
                              (for/list ([pc (in-list (row-text-pieces L sg))])
                                (vector 'text (car pc) (cdr pc) (seg-font sg) (seg-color sg) dy))]))])
     p)
   (let loop ([ws (row-widgets r)] [y (+ (row-text-h r) widget-gap)] [acc '()])
     (if (null? ws)
         (reverse acc)
         (let ([w (car ws)])
           (loop (cdr ws) (+ y (vector-ref w 2) widget-gap)
                 (cons (vector 'widget y (vector-ref w 1) (vector-ref w 2) (vector-ref w 0)) acc)))))))
(define (kind-ctx resource-dir font ink quiet) (hasheq 'resource-dir resource-dir 'font font 'ink ink 'quiet quiet))
;; Draws a row's parts (layout-row-parts) with its left edge at x and its top at y; lh: its text
;; band's height; dy: where text in the lay's font sits from the row's top (lay-text-dy).
(define (paint-row-parts! g parts x y lh ink quiet dy font resource-dir)
  (for ([p (in-list parts)])
    (cond
      [(vector? p)
       (case (vector-ref p 0)
         [(text) (draw-text! g (vector-ref p 2) (+ x (vector-ref p 1)) (+ y (vector-ref p 5)) (vector-ref p 3)
                             (let ([c (vector-ref p 4)]) (if c (token c) ink)))]
         [(replace)
          (define sp (vector-ref p 3))
          ((replace-kind-draw (replace-kind-of sp)) g sp (+ x (vector-ref p 1)) y (vector-ref p 2) lh (kind-ctx resource-dir font ink quiet))]
         [(widget)
          (define sp (vector-ref p 4))
          (define k (widget-kind-of sp))
          (when k ((widget-kind-draw k) g sp x (+ y (vector-ref p 1)) (vector-ref p 2) (vector-ref p 3) (kind-ctx resource-dir font ink quiet)))])]
      [(string? (cdr p)) (draw-text! g (cdr p) (+ x (car p)) (+ y dy) font ink)]
      [else
       (define px (cadr p)) (define pw (caddr p))
       (gfx-set-smoothing! g 'smoothed)
       (stroke-rounded-rect! g (token 'stroke) 1 (+ x px 1.5) (+ y 2.5) (- pw 3) (- lh 5) 3)
       (gfx-set-smoothing! g 'aligned)
       (draw-text! g " … " (+ x px) (+ y (cadddr p)) font quiet)])))

;; Paints state s on dc a page at a time, for Print and Export as PDF (G1): its rows wrapped at the
;; page's width less two margins, in font, as a view of the same kind draws them (decorated?: the
;; replace kinds, widgets and text styles; resource-dir: as the view's), in the current appearance's
;; ink on no ground (paper is the ground), with no caret, selection or marks (Find's matches and
;; misspellings are the screen's, not the document's). A row that does not fit below the last
;; starts a new page; a row taller than a page is put on a page of its own and cut by its edge.
;; Sends dc start-page and end-page for each page (the caller sends start-doc and end-doc), and
;; returns the number of pages: at least 1, an empty page for empty text.
(define (paint-state-pages! s dc #:font font #:width page-w #:height page-h #:margin [m 72]
                            #:decorated? [decorated? #f] #:resource-dir [resource-dir #f])
  (define g (->gfx dc))
  (define t (editor-state-text s))
  (define ww (max 40 (- page-w (* 2 m))))
  (define L
    (if decorated?
        (let-values ([(folds specs) (state-replaces s)])
          (make-lay t folds font #:wrap ww #:specs specs #:styles (state-text-styles s) #:widgets (state-widgets s)
                    #:ctx (hasheq 'resource-dir resource-dir 'font font)))
        (make-lay t (state-folds s) font #:wrap ww)))
  (define ink (token 'text))
  (define quiet (token 'text-2))
  (define bottom (- page-h m))
  (send dc start-page)
  (gfx-set-smoothing! g 'smoothed)
  (let loop ([p 0] [y m] [pages 1])
    (cond
      [(not p) (send dc end-page) pages]
      [else
       (define r (layout-row L p))
       (define new-page? (and (> (+ y (row-h r)) bottom) (> y m)))
       (when new-page?
         (send dc end-page)
         (send dc start-page)
         (gfx-set-smoothing! g 'smoothed))
       (define y* (if new-page? m y))
       (paint-row-parts! g (layout-row-parts L r font) m y* (row-text-h r) ink quiet (lay-text-dy L) font resource-dir)
       (loop (row-next r) (+ y* (row-h r)) (if new-page? (add1 pages) pages))])))

;; ---- the view ---------------------------------------------------------------------------------

;; What a row in a frame draws: its y, its parts, its selection span (x0 . x1) or #f, its caret's x
;; or #f, and its marks: a (list x0 x1 style) for each `mark` decoration on it, style 'match,
;; 'match-current or a mark-style (see mark-spans). Two equal specs draw the same pixels, which is
;; what lets a frame after an edit draw only the rows whose spec changed (a change to the marks
;; alone included). F0: h, the row's height; th, its text band's (the caret's, the selection's and
;; the marks' height); ul, where its underlines go, from its top.
(struct spec (y parts sel caret marks h th ul) #:transparent)

(define view-font (make-font #:size 15 #:family 'swiss))
(define pad-y 12)
(define h-margin 24)      ; when unwrapped, how far past the caret the view scrolls sideways

;; doc: a shared-doc. prose?: wrap at the prose measure, centered (layout.rkt's centered-inset);
;; otherwise wrap? says whether to wrap at the view's width less the normal insets.
(define text-view%
  (class canvas%
    ;; fixed-size: (cons w h) to lay out at that size whatever the canvas's (tests, never shown)
    ;; buffered?: draw into an image at the display's scale, then put it on the canvas in one call
    ;; blit?: on a pure scroll, move the last frame and draw only what came into view
    ;; partial-blit?: after an edit, put only the rows that changed on the canvas. Off by default:
    ;;   it relies on the canvas keeping what it showed (no-autoclear), and on macOS the canvas is
    ;;   sometimes cleared to white between paints, so a click left only the caret's row drawn on a
    ;;   white page (seen live in Dark Mode, 2026-12-14; in Light Mode the white hid it). The whole
    ;;   frame is still drawn only where rows changed (blit? above); only the copy onto the canvas
    ;;   is whole.
    ;; on-key: (key-event -> any): a key with Command, Control or Option the view does not take
    ;;   itself; a true result means it was used. focus-callback: (boolean -> any), focus came or went.
    ;; decorated?: draw every provider's replace decorations by their kind, widgets and text styles
    ;;   (Phase 4, F0); #f draws plain text and folds as before. resource-dir: where paths in the
    ;;   document are relative to (an image preview's), passed to the kinds as ctx's 'resource-dir.
    (init-field doc [font view-font] [prose? #t] [wrap? #t] [fixed-size #f] [buffered? #t] [blit? #t]
                [partial-blit? #f] [on-key #f] [focus-callback #f] [decorated? #f] [resource-dir #f])
    (super-new [style '(no-autoclear)])
    (inherit refresh)
    (define (get-client-size)
      (if fixed-size
          (values (car fixed-size) (cdr fixed-size))
          (let-values ([(w h) (send this get-client-size)]) (values w h))))
    (set-shared-doc-views! doc (append (shared-doc-views doc) (list this)))
    ;; The view stops following the document (its tab closed).
    (define/public (detach!) (set-shared-doc-views! doc (remq this (shared-doc-views doc))))
    (define/public (get-doc) doc)

    (define top 0)               ; the start of the top row
    (define top-px 0)            ; how much of the top row is scrolled off, 0 <= top-px < line-h
    (define left 0)              ; unwrapped only: how far the text is scrolled sideways, px
    (define goal-x #f)           ; up and down keep this x
    (define rows-cache (make-row-index))  ; where each display line's rows start
    (define widths (make-hasheqv))
    (define paint-ms '())        ; newest first

    (define (wrapping?) (or prose? wrap?))
    ;; Wrapping on or off, at the view's width or the prose measure (a Language's choice).
    (define/public (set-wrapping! prose?* wrap?*)
      (set! prose? prose?*) (set! wrap? wrap?*)
      (set! left 0) (set! L-key #f) (set! rows-cache (make-row-index)) (invalidate!) (refresh))
    (define/public (get-left) left)

    ;; ---- layout, rebuilt when the state or the width changes ----
    (define L #f) (define L-key #f)
    (define x-inset editor-inset-x)
    (define font-widths (make-hasheq))
    (define/public (set-resource-dir! d) (set! resource-dir d) (set! L-key #f) (invalidate!) (refresh))
    ;; Zoom (G1): the view's font changes (the app's text size). Every width measured in the old one
    ;; goes, the layout and the row index are made again, the top stays on the row holding its text,
    ;; and the next frame is drawn whole. A text-style's size is a multiple of this font's, so
    ;; Markdown's headings scale with it.
    (define/public (get-font) font)
    (define/public (set-font! f)
      (unless (eq? f font)
        (set! font f)
        (hash-clear! widths)
        (set! font-widths (make-hasheq))
        (set! L-key #f)
        (set! rows-cache (make-row-index))
        (set! goal-x #f)
        (set! top (row-start (row-containing (current-layout) top rows-cache)))
        (set! top-px 0)
        (invalidate!)
        (unless fixed-size (refresh))))
    (define/public (current-layout)
      (if decorated? (current-decorated-layout) (current-plain-layout)))
    (define (current-plain-layout)
      (define s (shared-doc-state doc))
      (define-values (w h) (get-client-size))
      (define t (editor-state-text s))
      ;; the folds by value: the fold field gives a new (equal) set after every transaction
      (define folds (if (and L-key (eq? (vector-ref L-key 3) (state-field-ref s fold-field)))
                        (vector-ref L-key 1)
                        (state-folds s)))
      (define visible (+ left w 200))
      (unless (and L-key (eq? (vector-ref L-key 0) t) (equal? (vector-ref L-key 1) folds) (= (vector-ref L-key 2) w)
                   (= (vector-ref L-key 4) visible))
        (define-values (xi ww)
          (cond [prose? (prose-wrap-width (max w 100) font prose-measure centered-inset)]
                [wrap? (values editor-inset-x (max 40 (- w (* 2 editor-inset-x))))]
                [else (values editor-inset-x #f)]))
        ;; rows move when the width or the folds do (a change to the text maps the index in
        ;; doc-changed!); unwrapped, how far a row is measured changes nothing that is indexed
        (unless (and L-key (equal? (vector-ref L-key 1) folds) (= (vector-ref L-key 2) w))
          (set! rows-cache (make-row-index)))
        (set! x-inset xi)
        (set! L (make-lay t folds font #:wrap ww #:visible visible #:widths widths))
        (set! L-key (vector t folds w (state-field-ref s fold-field) visible)))
      L)
    ;; Decorated (F0): the layout is rebuilt when the text, the width or any provider's decorations
    ;; change (each provider's set compared by identity, then what the layout reads by value). The
    ;; row index is dropped when the replaced ranges or the text styles move, since rows start
    ;; where those put them; widgets only make a row taller, which the index does not hold.
    (define (current-decorated-layout)
      (define s (shared-doc-state doc))
      (define-values (w h) (get-client-size))
      (define t (editor-state-text s))
      (define sets (map cdr (state-decorations s)))
      (define visible (+ left w 200))
      (unless (and L-key (eq? (vector-ref L-key 0) t) (= (vector-ref L-key 2) w) (= (vector-ref L-key 4) visible)
                   (= (length sets) (length (vector-ref L-key 3))) (andmap eq? sets (vector-ref L-key 3)))
        (define-values (folds specs) (state-replaces s))
        (define styles (state-text-styles s))
        (define wids (state-widgets s))
        (define-values (xi ww)
          (cond [prose? (prose-wrap-width (max w 100) font prose-measure centered-inset)]
                [wrap? (values editor-inset-x (max 40 (- w (* 2 editor-inset-x))))]
                [else (values editor-inset-x #f)]))
        (unless (and L-key (equal? (vector-ref L-key 1) (cons folds styles)) (= (vector-ref L-key 2) w))
          (set! rows-cache (make-row-index)))
        (set! x-inset xi)
        (set! L (make-lay t folds font #:wrap ww #:visible visible #:widths widths #:font-widths font-widths
                          #:specs specs #:styles styles #:widgets wids
                          #:ctx (hasheq 'resource-dir resource-dir 'font font)))
        (set! L-key (vector t (cons folds styles) w sets visible)))
      L)
    (define (line-h) (lay-line-h (current-layout)))
    ;; The rows from the top whose tops are above h (the view's height): each row as tall as it is.
    (define/public (visible-rows [h (let-values ([(w h) (get-client-size)]) h)])
      (define L (current-layout))
      (let loop ([p top] [y (- pad-y top-px)] [acc '()])
        (if (or (not p) (>= y h))
            (reverse acc)
            (let ([r (layout-row L p)]) (loop (row-next r) (+ y (row-h r)) (cons r acc))))))

    (define/public (get-top) top)
    (define/public (get-top-px) top-px)
    (define/public (paint-times) (reverse paint-ms))
    (define/public (clear-paint-times!) (set! paint-ms '()))
    (define (main-range) (selection-main (editor-state-selection (shared-doc-state doc))))
    (define (caret) (sel-range-head (main-range)))
    (define/public (get-caret) (caret))
    (define/public (get-selection) (let ([m (main-range)]) (values (sel-range-from m) (sel-range-to m))))
    (define (text-len) (editor-state-length (shared-doc-state doc)))

    ;; ---- painting ----
    (define (row-parts L r) (layout-row-parts L r font))
    (define (draw-row-parts! g parts x y lh ink quiet [dy (lay-text-dy (current-layout))])
      (paint-row-parts! g parts x y lh ink quiet dy font resource-dir))

    ;; Paints the view, or only the rows that reach into the band from y0 to y1, whole: never
    ;; under a clip, because racket/draw renders text that a clip cuts differently (even inside
    ;; the clip), so a frame made of bands would not match the frame drawn whole.
    (define/public (paint-to g w h #:band [band #f])
      (define specs (frame-specs h))
      (if band (paint-rows g w specs (car band) (cdr band)) (paint-rows g w specs 0 h)))

    ;; What each row in a frame h px tall draws (see spec), laid out once.
    (define (frame-specs h)
      (define L (current-layout))
      (define lh (lay-line-h L))
      (define main (main-range))
      (define-values (sf st) (values (sel-range-from main) (sel-range-to main)))
      (define c (caret))
      (define rows (visible-rows h))
      (define marks (visible-marks L rows))
      ;; the current match: the selection is exactly on one of Find's matches (as find-highlight.rkt
      ;; tells it on a text%); it is drawn as that match, not as a selection. Only Find's: a word
      ;; selected exactly on a misspelling (or an extension's mark) is still drawn selected.
      (define current? (and (< sf st) (for/or ([m (in-list marks)]) (and (eq? (caddr m) 'match) (= (car m) sf) (= (cadr m) st)))))
      (for/fold ([acc '()] [y (- pad-y top-px)] #:result (reverse acc)) ([r (in-list rows)])
        (define r-end (or (row-next r) (text-length (lay-text L))))
        (define sel (and (not current?) (span L r r-end sf st)))
        ;; the caret: on this row when it is between the row's start and the next row's
        (define cx (and (>= c (row-start r)) (or (not (row-next r)) (< c (row-next r)))
                        (row-x-of L r c)))
        (values (cons (spec y (row-parts L r) sel cx (mark-spans L r r-end marks sf st) (row-h r) (row-text-h r) (row-ul L r)) acc)
                (+ y (row-h r)))))
    ;; Where row r's underlines go, from its top: just under the text's bottom, inside the band.
    ;; A row in the view's font alone keeps the place it had before F0.
    (define (row-ul L r)
      (define m (lay-font-metrics L font))
      (define bottom
        (if (= (row-base r) (lay-base L))
            (+ (lay-text-dy L) (vector-ref m 0))
            (+ (row-base r) (for/fold ([d (vector-ref m 1)]) ([sg (in-list (row-segs r))] #:when (eq? (seg-kind sg) 'text))
                              (max d (vector-ref (lay-font-metrics L (seg-font sg)) 1))))))
      (min (- (row-text-h r) 1) (+ (exact-round* bottom) 1)))

    ;; From `from` to `to`, the part on row r (which ends at r-end) as (x0 . x1), or #f; past the
    ;; row's end (its line break) it reaches 6 px further, as a selection does.
    (define (span L r r-end from to)
      (and (< from to) (< from r-end) (> to (row-start r))
           (cons (row-x-of L r (max from (row-start r)))
                 (if (>= to r-end) (+ (row-x-of L r r-end) 6) (row-x-of L r to)))))
    ;; The `mark` decorations of every provider that meet the rows shown, as (list from to spec).
    (define (visible-marks L rows)
      (cond
        [(null? rows) '()]
        [else
         (define from (row-start (car rows)))
         (define to (or (row-next (last rows)) (text-length (lay-text L))))
         ;; a text-style mark is the text's own font (the layout's), not a wash or an underline
         (for/list ([d (in-list (state-decorations-in (shared-doc-state doc) from (max to (add1 from))))]
                    #:when (and (eq? (decoration-kind d) 'mark) (not (text-style? (decoration-spec d)))))
           (list (decoration-from d) (decoration-to d) (decoration-spec d)))]))
    ;; Row r's marks, each with its style (mark-style.rkt's spec->mark-style): a mark whose spec is
    ;; 'match (Find's) is 'match-current when the selection is exactly on it. An underline stops at
    ;; the row's last character: unlike a wash, it does not reach past a line break.
    (define (mark-spans L r r-end marks sf st)
      (for*/list ([m (in-list marks)]
                  [style (in-value (let ([s (spec->mark-style (caddr m))])
                                     (if (and (eq? s 'match) (= (car m) sf) (= (cadr m) st)) 'match-current s)))]
                  [sp (in-value (if (and (mark-style? style) (not (mark-style-background style)))
                                    (span L r r-end (car m) (min (cadr m) (row-text-end r r-end)))
                                    (span L r r-end (car m) (cadr m))))]
                  #:when sp)
        (list (car sp) (cdr sp) style)))
    ;; Where row r's text ends: before its line break, when it ends at one.
    (define (row-text-end r r-end) (if (and (row-hard? r) (row-next r)) (sub1 r-end) r-end))

    (define (paint-rows g w specs y0 y1)
      (define ink (token 'text))
      (define quiet (token 'text-2))
      (define x0 (- x-inset left))
      (define rows (filter (lambda (sp) (and (< (spec-y sp) y1) (> (+ (spec-y sp) (spec-h sp)) y0))) specs))
      (gfx-set-smoothing! g 'aligned)
      ;; the ground under the rows drawn: from the first one's top to the last one's bottom
      (define g0 (if (pair? rows) (min y0 (spec-y (car rows))) y0))
      (define g1 (if (pair? rows) (max y1 (+ (spec-y (last rows)) (spec-h (last rows)))) y1))
      (fill-rect! g (token 'surface) 0 g0 w (- g1 g0))
      (for ([sp (in-list rows)])
        (define y (spec-y sp))
        (define lh (spec-th sp))
        (define sel (spec-sel sp))
        (paint-marks! g (spec-marks sp) x0 y lh)
        (when sel (fill-rect! g (token 'selection) (+ x0 (car sel)) y (- (cdr sel) (car sel)) lh))
        (draw-row-parts! g (spec-parts sp) x0 y lh ink quiet)
        (paint-underlines! g (spec-marks sp) x0 y (spec-ul sp))
        (when (spec-caret sp) (fill-rect! g ink (+ x0 (spec-caret sp)) y 2 lh)))
      ;; the top inset stays the ground: rows scroll under it; so does the left one when scrolled
      (fill-rect! g (token 'surface) 0 0 w pad-y)
      (when (> left 0) (fill-rect! g (token 'surface) 0 0 (min x-inset w) (max y1 pad-y))))

;; Marks under the text: each a wash in its token's color; the current match a stronger wash and
    ;; a 2 px outline in `warning` (ochre ink), within its row's band, so it is told by its shape as
    ;; well as its color (docs/UI-DESIGN.md 1.2), and a row drawn alone draws all of it.
    (define (paint-marks! g marks x0 y lh)
      (for ([m (in-list marks)])
        (define x (+ x0 (car m))) (define w (- (cadr m) (car m)))
        (define style (caddr m))
        (when (> w 0)
          (cond [(symbol? style) (fill-rect! g (token style) x y w lh)]
                [(mark-style-background style) (fill-rect! g (token (mark-style-background style)) x y w lh)])
          (when (eq? style 'match-current)
            (define ink (token 'warning))
            ;; the sides just outside the match, so they cut no letter; top and bottom inside the band
            (fill-rect! g ink (- x 2) y (+ w 4) 2)
            (fill-rect! g ink (- x 2) (+ y lh -2) (+ w 4) 2)
            (fill-rect! g ink (- x 2) y 2 lh)
            (fill-rect! g ink (+ x w) y 2 lh)))))

    ;; Underlines over the text, inside the row's band: just under the text's bottom (through the
    ;; descenders, as other Mac apps draw a misspelling), a straight line 1 px or a wave 2 px high
    ;; (troughs on that line, crests 2 px above), in the token's exact color (unsmoothed).
    (define (paint-underlines! g marks x0 y ul)
      (for ([m (in-list marks)]
            #:when (and (mark-style? (caddr m)) (mark-style-underline (caddr m))))
        (define style (caddr m))
        (define x (+ x0 (car m))) (define x1 (+ x0 (cadr m)))
        (define uy (+ y ul))
        (define color (token (mark-style-underline-color style)))
        (when (> x1 x)
          (case (mark-style-underline style)
            [(straight) (fill-rect! g color x uy (- x1 x) 1)]
            [else
             (gfx-set-smoothing! g 'unsmoothed)
             (for ([xa (in-range x x1 2)] [i (in-naturals)])
               (define xb (min x1 (+ xa 2)))
               (define-values (ya yb) (if (even? i) (values uy (- uy 2)) (values (- uy 2) uy)))
               (stroke-line! g color 1 xa ya xb yb))
             (gfx-set-smoothing! g 'aligned)]))))

    ;; ---- the frame ----
    ;; The image is two rows taller than the view, so that no row the view shows is cut by the
    ;; image's edge: racket/draw renders a row of text that an edge (or a clip) cuts differently
    ;; from the same row whole, so a moved frame would not match one drawn whole.
    ;; The view is drawn into an image at the display's scale, then put on the canvas in one call.
    ;; `shift` says what changed since the last frame:
    ;;   a number: only the scroll position, by that many px. The last frame is moved by that much
    ;;     into the other image, and only the rows that came into view (and the top inset) drawn.
    ;;   'damage: the text, the selection or the scroll (an edit, a caret move). The last frame is
    ;;     copied, and only the rows whose spec differs from the last frame's at the same y drawn:
    ;;     a keystroke at the end of a line draws that row, not the view.
    ;;   #f: anything else (a size, the appearance, a sideways scroll, invalidate!): the whole
    ;;     frame is drawn.
    (define frames (vector #f #f)) (define frame-key #f)
    (define shift #f)
    (define last-specs #f)       ; y -> the spec drawn there in the last frame
    (define last-kind #f)        ; how the last frame was made: 'whole, 'moved or the rows drawn
    (define/public (last-frame-kind) last-kind)
    (define last-dirty '())      ; (y . h) of the rows the last frame drew, when it drew rows
    (define last-hs (hash))      ; y -> the height of the row drawn there in the last frame
    (define/public (render-frame w h scale)
      (define lh (line-h))
      ;; decorated: rows may be taller (a heading); the margin covers one three times a line's height
      (define H (+ h (* (if decorated? 6 2) lh)))
      (define key (list w H scale current-appearance left))
      (unless (equal? frame-key key)
        (unless (and frame-key (equal? (take frame-key 3) (take key 3)))
          (set! frames (vector (make-image (max 1 w) (max 1 H) #:scale scale #:opaque? #t)
                               (make-image (max 1 w) (max 1 H) #:scale scale #:opaque? #t))))
        (set! frame-key key)
        (set! shift #f))
      (define old (vector-ref frames 0))
      (define new (vector-ref frames 1))
      (define g (image-gfx new))
      (define specs (frame-specs H))
      (cond
        [(and blit? (number? shift) (< (abs shift) (- h pad-y lh)))
         ;; the last frame, moved; then the rows that came into view (and the top inset)
         (draw-image! g old 0 (- shift))
         (set! last-kind 'moved)
         (if (>= shift 0)
             (paint-rows g w specs (- H shift) H)
             (paint-rows g w specs 0 (+ pad-y (- shift))))
         ;; decorated: moved down, the row the image's bottom edge now cuts was cut elsewhere (or
         ;; not at all) in the last frame, and racket/draw draws a cut row differently: drawn again
         ;; where it is, as a whole frame draws it. Rows that tall (a picture, a heading) reach from
         ;; the margin into view on the next scroll
         (when (and decorated? (< shift 0)) (paint-rows g w specs (- H 1) H))]
        [(and blit? (eq? shift 'damage) last-specs (dirty-rows specs))
         => (lambda (dirty)
              ;; the last frame; then each row whose spec changed, and where a row was and is no more
              (draw-image! g old 0 0)
              (set! last-kind (length dirty))
              (define hs (for/hash ([sp (in-list specs)]) (values (spec-y sp) (spec-h sp))))
              (set! last-dirty (for/list ([y (in-list dirty)]) (cons y (hash-ref hs y (lambda () (hash-ref last-hs y lh))))))
              (for ([yh (in-list last-dirty)]) (paint-rows g w specs (car yh) (+ (car yh) (cdr yh)))))]
        [else (set! last-kind 'whole) (paint-rows g w specs 0 H)])
      (set! last-specs (for/hash ([sp (in-list specs)]) (values (spec-y sp) sp)))
      (set! last-hs (for/hash ([sp (in-list specs)]) (values (spec-y sp) (spec-h sp))))
      (vector-set! frames 0 new)
      (vector-set! frames 1 old)
      (set! shift 0)
      new)
    (define/public (invalidate!) (set! shift #f))
    ;; The light or dark appearance changed: the next frame is drawn whole, in the new colors.
    (define/public (appearance-changed!) (invalidate!) (refresh))
    ;; The ys of the rows whose spec differs from the last frame's at the same y, and where a row
    ;; was and is no more; or #f past max-dirty-rows, when the view scrolled under the edit (a
    ;; keystroke that wraps onto a new last row moves every row up): then one whole frame, drawn
    ;; and put on the canvas in one call, is cheaper than many rows each put there on its own.
    (define max-dirty-rows 6)
    (define (dirty-rows specs)
      (define now (for/hash ([sp (in-list specs)]) (values (spec-y sp) sp)))
      (define dirty
        (remove-duplicates
         (append (for/list ([sp (in-list specs)]
                            #:unless (equal? sp (hash-ref last-specs (spec-y sp) #f)))
                   (spec-y sp))
                 (for/list ([y (in-hash-keys last-specs)] #:unless (hash-ref now y #f)) y))))
      (and (<= (length dirty) max-dirty-rows) (sort dirty <)))
    ;; the text, the selection or the scroll changed: unless the frame is to be drawn whole already
    (define (damage!) (when shift (set! shift 'damage)))

    (define/override (on-paint)
      (define t0 (current-inexact-milliseconds))
      (define-values (w h) (get-client-size))
      (define cg (canvas-gfx this))
      (cond
        [(not buffered?) (paint-to cg w h)]
        [else
         (define img (render-frame w h (gfx-backing-scale cg)))
         ;; the canvas keeps what it showed (no-autoclear), so after an edit only the rows the
         ;; frame drew are put on it: the copy onto the canvas, not the drawing, is most of a
         ;; frame's time at 2x (§8, Phase 2)
         (if (and partial-blit? (exact-integer? last-kind))
             (let ()
               (for ([yh (in-list last-dirty)] #:when (< (car yh) h))
                 (define y0 (max 0 (car yh)))
                 (define y1 (min h (+ (car yh) (cdr yh))))
                 (draw-image! cg img 0 y0 #:part (list 0 y0 w (- y1 y0))))
               (draw-image! cg img 0 0 #:part (list 0 0 w pad-y)))
             (draw-image! cg img 0 0))])
      (set! paint-ms (cons (- (current-inexact-milliseconds) t0) paint-ms)))

    ;; ---- scrolling ----
    ;; dy px down (negative: up), a row at a time underneath.
    (define/public (scroll-by! dy)
      (define L (current-layout))
      (define px0 top-px)
      (set! top-px (+ top-px dy))
      ;; moved: how far the top row's start moved down the page, the heights of the rows passed
      (define moved
        (let loop ([moved 0])
          (cond
            [(>= top-px (row-h (layout-row L top)))
             (define r (layout-row L top))
             (define next (row-next r))
             (cond [next (set! top next) (set! top-px (- top-px (row-h r))) (loop (+ moved (row-h r)))]
                   [else (set! top-px 0) moved])]
            [(< top-px 0)
             (define prev (row-before L top rows-cache))
             (cond [prev (set! top (row-start prev)) (set! top-px (+ top-px (row-h prev))) (loop (- moved (row-h prev)))]
                   [else (set! top-px 0) moved])]
            [else moved])))
      ;; how far the content actually moved, for the next frame's blit
      (when (number? shift) (set! shift (+ shift moved (- top-px px0)))))

    ;; Unwrapped only: dx px right (negative: left), never before the start. A sideways move is
    ;; drawn as a whole frame (the blit only moves the frame up and down).
    (define/public (scroll-x-by! dx)
      (unless (wrapping?)
        (define new (max 0 (+ left dx)))
        (unless (= new left) (set! left new) (invalidate!))))

    ;; Brings the caret's row into view, scrolling by rows; unwrapped, sideways too.
    (define/public (show-caret!)
      (damage!)
      (define L (current-layout))
      (define cr (row-containing L (caret) rows-cache))
      (define-values (w h) (get-client-size))
      (define lh (lay-line-h L))
      ;; the rows that count as shown: from the top, each whose bottom is a line's height above the
      ;; view's (the first always), counted from the top inset as if the top were not scrolled
      (define (shown? target)
        (let loop ([p top] [y pad-y] [first? #t])
          (and p
               (let ([r (layout-row L p)])
                 (and (or first? (<= (+ y (row-h r) lh) h))
                      (or (= (row-start r) target) (loop (row-next r) (+ y (row-h r)) #f)))))))
      (cond
        [(< (row-start cr) top) (set! top (row-start cr)) (set! top-px 0)]
        [(not (shown? (row-start cr)))
         ;; below: put it on the last whole row, counting back from it while the rows above fit
         (set! top (row-start cr)) (set! top-px 0)
         (let loop ([room (- h pad-y lh (row-h cr))])
           (define prev (row-before L top rows-cache))
           (when (and prev (<= (row-h prev) room))
             (set! top (row-start prev))
             (loop (- room (row-h prev)))))]
        [else (void)])
      (unless (wrapping?)
        (define cx (row-x-of L cr (caret)))
        (define room (max 40 (- w (* 2 x-inset))))
        (define new
          (cond [(< cx left) (max 0 (- cx h-margin))]
                [(> cx (+ left room)) (+ (- cx room) h-margin)]
                [else left]))
        (unless (= new left) (set! left new) (invalidate!))))

    ;; ---- editing ----
    (define (dispatch! changes sel #:event [event 'typing])
      (doc-dispatch! doc (make-transaction (shared-doc-state doc) #:changes changes #:selection sel
                                           #:annotations (list (cons user-event-annotation event)
                                                               (cons time-annotation (current-inexact-milliseconds))))))

    ;; Types str over the selection; the caret ends after it. event: what history groups by.
    (define/public (insert-string! str #:event [event 'typing])
      (define m (main-range))
      (define from (sel-range-from m))
      (dispatch! (list (list from (sel-range-to m) str)) (selection-cursor (+ from (string-length str))) #:event event))

    (define/public (set-caret! pos)
      (set! goal-x #f)
      (doc-dispatch! doc (make-transaction (shared-doc-state doc) #:selection (selection-cursor pos))))
    ;; Selects from anchor to head (the caret's end).
    (define/public (set-selection! anchor head)
      (define len (text-len))
      (doc-dispatch! doc (make-transaction (shared-doc-state doc)
                                           #:selection (selection-single (max 0 (min len anchor)) (max 0 (min len head))))))
    ;; Moves the caret to pos, or with extend? the selection's head, its anchor staying.
    (define (move-to! pos extend?)
      (if extend? (set-selection! (sel-range-anchor (main-range)) pos) (set-caret! pos)))

    (define/public (select-all!) (set-selection! 0 (text-len)))

    ;; The selected text, or "".
    (define/public (selected-text)
      (define m (main-range))
      (if (sel-range-empty? m) "" (text-ref-string (editor-state-text (shared-doc-state doc)) (sel-range-from m) (sel-range-to m))))
    (define/public (copy! [time 0])
      (define s (selected-text))
      (unless (string=? s "") ((view-clipboard-writer) s time))
      s)
    (define/public (cut! [time 0])
      (define s (copy! time))
      (unless (string=? s "") (delete-selection!)))
    (define/public (paste!)
      (define t ((view-clipboard-reader)))
      (when (and (string? t) (not (string=? t "")))
        (insert-string! (regexp-replace* #rx"\r\n?" t "\n") #:event 'paste)
        (show-caret!)))
    (define/public (delete-selection!)
      (define m (main-range))
      (unless (sel-range-empty? m)
        (dispatch! (list (list (sel-range-from m) (sel-range-to m) "")) (selection-cursor (sel-range-from m)) #:event 'delete)))

    ;; Undo and Redo, through the state's history; #f when there is nothing to undo (or redo).
    (define/public (undo!)
      (define tr (undo-transaction (shared-doc-state doc)))
      (and tr (doc-dispatch! doc tr) (begin (show-caret!) #t)))
    (define/public (redo!)
      (define tr (redo-transaction (shared-doc-state doc)))
      (and tr (doc-dispatch! doc tr) (begin (show-caret!) #t)))

    (define/public (doc-changed! old new tr)
      (damage!)
      ;; keep the top on the same text: map it through the change, then back to its row's start
      (define c (transaction-changes tr))
      (unless (changes-empty? c)
        (row-index-map! rows-cache c)
        (define mapped (changes-map-pos c top #:side 'before))
        (set! top (row-start (row-containing (current-layout) mapped rows-cache))))
      (unless fixed-size (refresh)))

    (define (move-vertical! dir extend? [rows 1])
      (define L (current-layout))
      (define r0 (row-containing L (caret) rows-cache))
      (define x (or goal-x (row-x-of L r0 (caret))))
      (define target
        (for/fold ([r r0]) ([i (in-range rows)])
          (or (if (> dir 0)
                  (and (row-next r) (layout-row L (row-next r)))
                  (row-before L (row-start r) rows-cache))
              r)))
      (cond
        [(not (eq? target r0)) (move-to! (row-pos-at L target x) extend?)]
        ;; already on the first (or last) row: to the start (or end), as text fields do
        [else (move-to! (if (> dir 0) (text-len) 0) extend?)])
      (set! goal-x x))

    (define (page-rows)
      (define-values (w h) (get-client-size))
      (max 1 (sub1 (exact-floor* (/ (- h pad-y) (line-h))))))

    ;; A key, by its code (a char or a symbol, as key-event%'s get-key-code): extend? keeps the
    ;; selection's anchor (Shift); by: 'char, 'word (Option) or 'line (Command), what an arrow
    ;; moves over. #t when the view took the key.
    (define/public (handle-key! code #:extend? [extend? #f] #:by [by 'char])
      (define L (current-layout))
      (define c (caret))
      (define len (text-length (lay-text L)))
      (define t (lay-text L))
      (define m (main-range))
      (define (vertical? k) (memq k '(up down prior next)))
      (define (selected?) (not (sel-range-empty? m)))
      (define (line-start p) (row-start (row-containing L p rows-cache)))
      (define (line-end p) (let ([r (row-containing L p rows-cache)])
                             (if (row-next r) (sub1 (row-next r)) len)))
      (unless (vertical? code) (set! goal-x #f))
      (define taken
        (case code
          [(left)
           (cond [(and (selected?) (not extend?) (eq? by 'char)) (set-caret! (sel-range-from m))]
                 [else (move-to! (case by [(word) (word-boundary t c -1)] [(line) (line-start c)] [else (move-char L c -1)])
                                 extend?)])
           #t]
          [(right)
           (cond [(and (selected?) (not extend?) (eq? by 'char)) (set-caret! (sel-range-to m))]
                 [else (move-to! (case by [(word) (word-boundary t c 1)] [(line) (line-end c)] [else (move-char L c 1)])
                                 extend?)])
           #t]
          [(up) (if (eq? by 'line) (move-to! 0 extend?) (move-vertical! -1 extend?)) #t]
          [(down) (if (eq? by 'line) (move-to! len extend?) (move-vertical! 1 extend?)) #t]
          [(prior) (move-vertical! -1 extend? (page-rows)) #t]
          [(next) (move-vertical! 1 extend? (page-rows)) #t]
          [(home) (move-to! (if (eq? by 'line) 0 (line-start c)) extend?) #t]
          [(end) (move-to! (if (eq? by 'line) len (line-end c)) extend?) #t]
          [(#\backspace)
           (cond
             [(selected?) (delete-selection!)]
             [(> c 0)
              (define p (case by [(word) (word-boundary t c -1)] [(line) (line-start c)] [else (move-char L c -1)]))  ; a fold goes whole
              (dispatch! (list (list (min p c) c "")) (selection-cursor (min p c)) #:event 'delete)])
           #t]
          [(#\rubout #\nul delete)
           (cond
             [(selected?) (delete-selection!)]
             [(< c len)
              (define p (if (eq? by 'word) (word-boundary t c 1) (move-char L c 1)))
              (dispatch! (list (list c (max p c) "")) (selection-cursor c) #:event 'delete)])
           #t]
          [(#\return #\newline numpad-enter) (insert-string! "\n") #t]
          [(wheel-up) (scroll-by! (* -3 (line-h))) #t]
          [(wheel-down) (scroll-by! (* 3 (line-h))) #t]
          [(wheel-left) (scroll-x-by! (* -3 (line-h))) #t]
          [(wheel-right) (scroll-x-by! (* 3 (line-h))) #t]
          [else
           (cond
             [(and (char? code) (or (char-graphic? code) (char=? code #\space) (char=? code #\tab)))
              (insert-string! (string code))
              #t]
             [else #f])]))
      (when (and taken (not (memq code '(wheel-up wheel-down wheel-left wheel-right)))) (show-caret!))
      taken)

    ;; What a key event does: Command, Control and Option with an arrow (or Option with Delete)
    ;; move by word or line here; any other key with Command or Control, and Return and Tab, go to
    ;; on-key first.
    (define/public (handle-key-event! e)
      (define code (send e get-key-code))
      (define cmd? (send e get-meta-down))
      (define ctrl? (send e get-control-down))
      (define alt? (send e get-alt-down))
      (define shift? (send e get-shift-down))
      (define moving? (memq code '(left right up down home end prior next #\backspace #\rubout delete)))
      (cond
        [(eq? code 'release) #f]
        [(and moving? (not ctrl?))
         (handle-key! code #:extend? shift? #:by (cond [cmd? 'line] [alt? 'word] [else 'char]))]
        [(or cmd? ctrl? (and alt? (not (char? code))) (and (symbol? code) (not (memq code '(wheel-up wheel-down wheel-left wheel-right numpad-enter)))))
         (and on-key (on-key e))]
        ;; Return and Tab go to on-key first, as text%'s keymap takes them (Newline and Indent,
        ;; Insert Indent); typed here when on-key does not take them
        [(and on-key (memv code '(#\return #\tab)) (on-key e)) #t]
        [else (handle-key! code #:extend? shift?)]))

    (define/override (on-char e)
      (when (handle-key-event! e) (refresh)))

    (define/override (on-focus on?)
      (when focus-callback (focus-callback on?)))

    ;; ---- the mouse ----
    ;; A click places the caret (with Shift, extends the selection); a drag selects, scrolling
    ;; when it leaves the view; a double click selects a word, a triple click the line.
    (define drag-anchor #f)
    (define drag-unit 'char)
    (define last-click-time 0) (define last-click-xy '(-100 . -100)) (define clicks 0)
    (define/public (position-at x y)
      (define-values (pos sg) (hit-at x y))
      pos)
    ;; What is at (x, y): the position nearest it, and the replaced range's seg under it (in its
    ;; row's text band) or #f.
    (define/public (hit-at x y)
      (define L (current-layout))
      (define rows (visible-rows))
      (define yy (- (+ y top-px) pad-y))
      (define-values (r r-y)                   ; the row at yy (the first above it, the last below it)
        (let loop ([rs rows] [ry 0])
          (cond [(null? rs) (values #f 0)]
                [(or (null? (cdr rs)) (< yy (+ ry (row-h (car rs))))) (values (car rs) ry)]
                [else (loop (cdr rs) (+ ry (row-h (car rs))))])))
      (cond
        [(not r) (values 0 #f)]
        [else
         (define rx (- (+ x left) x-inset))
         (define sg (and (<= r-y yy (+ r-y (row-text-h r)))
                         (for/first ([s (in-list (row-segs r))]
                                     #:when (and (eq? (seg-kind s) 'fold) (<= (seg-x s) rx (+ (seg-x s) (seg-w s)))))
                           s)))
         (values (row-pos-at L r rx) sg)]))
    ;; A click on a replaced range whose kind takes clicks (a checkbox): its edit, as one
    ;; transaction (one undo step, user event 'toggle), the selection where it was. #t if it did.
    (define/public (click-replace! sg)
      (define sp (seg-font sg))
      (define k (and decorated? sp (replace-kind-of sp)))
      (define edits (and k (replace-kind-click k) ((replace-kind-click k) sp (seg-from sg) (seg-to sg) (shared-doc-state doc))))
      (cond
        [(pair? edits)
         (define s (shared-doc-state doc))
         (define cs (changes (editor-state-length s) edits))
         (define m (main-range))
         (doc-dispatch! doc (make-transaction s #:changes cs
                                              #:selection (selection-single (changes-map-pos cs (sel-range-anchor m))
                                                                            (changes-map-pos cs (sel-range-head m)))
                                              #:annotations (list (cons user-event-annotation 'toggle)
                                                                  (cons time-annotation (current-inexact-milliseconds)))))
         #t]
        [else #f]))
    (define (select-unit! p unit anchor)
      (define t (editor-state-text (shared-doc-state doc)))
      (define L (current-layout))
      (case unit
        [(word)
         (define-values (a1 a2) (word-around t anchor))
         (define-values (p1 p2) (word-around t p))
         (if (< p anchor) (set-selection! a2 p1) (set-selection! a1 p2))]
        [(line)
         (define (ls q) (row-start (row-containing L q rows-cache)))
         (define (le q) (let ([r (row-containing L q rows-cache)]) (or (row-next r) (text-len))))
         (if (< p anchor) (set-selection! (le anchor) (ls p)) (set-selection! (ls anchor) (le p)))]
        [else (set-selection! anchor p)]))
    ;; A right-click at pos: the word there is selected, unless pos is in the selection (so Cut and
    ;; Copy act on all of it), as buffer.rkt's context-click-at! does on text%. For tests.
    (define/public (context-click-at! pos)
      (define-values (sf st) (get-selection))
      (unless (and (< sf st) (<= sf pos st))
        (define t (editor-state-text (shared-doc-state doc)))
        (define len (text-length t))
        (define in-word? (or (and (< pos len) (word-char? (text-char-ref t pos)))
                             (and (> pos 0) (word-char? (text-char-ref t (sub1 pos))))))
        (cond
          [in-word?
           (define p (if (and (< pos len) (word-char? (text-char-ref t pos))) pos (sub1 pos)))
           (define-values (a b) (word-around t p))
           (set-selection! a b)]
          [else (set-caret! pos)])))
    (define/override (on-event e)
      (define-values (w h) (get-client-size))
      (case (and (context-click-event? e) 'context-click)
        [(context-click)
         (send this focus)
         (context-click-at! (position-at (send e get-x) (send e get-y)))
         (damage!)
         (refresh)
         ;; The menu pops up after this event is handled, not inside it: popped up from inside the
         ;; right-click's own on-event, macOS tracked the menu but never showed it (found live,
         ;; 2026-12-13; a queued popup showed).
         (define handler (view-context-handler))
         (define-values (x y) (values (send e get-x) (send e get-y)))
         (when handler (queue-callback (lambda () (handler this x y)) #f))]
        [else (on-mouse-event e w h)]))
    (define (on-mouse-event e w h)
      (case (send e get-event-type)
        [(left-down)
         (send this focus)
         (define now (current-inexact-milliseconds))
         (define xy (cons (send e get-x) (send e get-y)))
         ;; a second click soon after, at the same place (within a few pixels), counts on
         (define near? (and (<= (abs (- (car xy) (car last-click-xy))) 4) (<= (abs (- (cdr xy) (cdr last-click-xy))) 4)))
         (set! clicks (if (and near? (< (- now last-click-time) 400)) (add1 (modulo clicks 3)) 1))
         (set! last-click-time now)
         (set! last-click-xy xy)
         (define-values (p hit) (hit-at (send e get-x) (send e get-y)))
         (set! drag-unit (case clicks [(2) 'word] [(3) 'line] [else 'char]))
         (cond
           [(and hit (not (send e get-shift-down)) (click-replace! hit))
            (set! drag-anchor #f)]
           [(and decorated? command-click-handler (send e get-meta-down) (command-click-handler this p))
            (set! drag-anchor #f)]
           [(and (send e get-shift-down) (eq? drag-unit 'char))
            (set! drag-anchor (sel-range-anchor (main-range)))
            (set-selection! drag-anchor p)]
           [else
            (set! drag-anchor p)
            (if (eq? drag-unit 'char) (set-caret! p) (select-unit! p drag-unit p))])
         (show-caret!)
         (refresh)]
        [(motion)
         (when (and drag-anchor (send e get-left-down))
           (define y (send e get-y))
           (cond [(< y 0) (scroll-by! (- (line-h)))]
                 [(> y h) (scroll-by! (line-h))])
           (select-unit! (position-at (send e get-x) (max 0 (min (sub1 h) y))) drag-unit drag-anchor)
           (damage!)
           (refresh))]
        [(left-up) (set! drag-anchor #f)]
        [else (void)]))))

(define (exact-ceiling* x) (inexact->exact (ceiling x)))
(define (exact-round* x) (inexact->exact (round x)))
(define (exact-floor* x) (inexact->exact (floor x)))
