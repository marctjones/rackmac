#lang racket/base
;; The Phase 2 spike's view (docs/TEXT-ENGINE-DESIGN.md §5, §6, §8): one canvas% that draws a
;; rackmac-text editor-state through the drawing layer (rackmac/ui/gfx.rkt), plain text, wrapped
;; at the prose measure or not, with folds the caret steps over; and a shared document several
;; views show at once, each with its own scroll position, so editing in one is followed by the
;; others. A spike, not Phase 3's view: no selection by mouse drag, no clipboard, no undo keys, no
;; input-method composition (see §6, criterion 3).
(require racket/class racket/gui/base racket/list racket/file
         "layout.rkt" "../../rackmac/ui/gfx.rkt" "../../rackmac/ui/tokens.rkt"
         (only-in "../../rackmac/ui/layout.rkt" centered-inset prose-measure editor-inset-x)
         "../../rackmac-text/main.rkt")
(provide (struct-out shared-doc) make-shared-doc doc-dispatch! open-state string->state
         text-view% view-font)

;; ---- the shared document ----------------------------------------------------------------------

(struct shared-doc ([state #:mutable] [views #:mutable]))
(define (make-shared-doc state) (shared-doc state '()))

;; Applies tr (filters, then the state, then the listeners) and tells every view.
(define (doc-dispatch! d tr)
  (define old (shared-doc-state d))
  (define new (state-dispatch old tr))
  (when new
    (set-shared-doc-state! d new)
    (for ([v (in-list (shared-doc-views d))]) (send v doc-changed! old new tr)))
  new)

;; A state for a file's bytes (invalid UTF-8 replaced), or for a string, with undo and folds (the
;; view needs the fold field).
(define (open-state path)
  (make-editor-state (bytes->text (file->bytes path)) #:extensions (list (history-extension) fold-extension)))
(define (string->state str)
  (make-editor-state str #:extensions (list (history-extension) fold-extension)))

;; ---- the view ---------------------------------------------------------------------------------

;; What a row in a frame draws: its y, its parts, its selection span (x0 . x1) or #f, and its
;; caret's x or #f. Two equal specs draw the same pixels, which is what lets a frame after an edit
;; draw only the rows whose spec changed.
(struct spec (y parts sel caret) #:transparent)

(define view-font (make-font #:size 15 #:family 'swiss))
(define pad-y 12)

;; doc: a shared-doc. prose?: wrap at the prose measure, centered (layout.rkt's centered-inset);
;; otherwise wrap? says whether to wrap at the view's width less the normal insets.
(define text-view%
  (class canvas%
    ;; fixed-size: (cons w h) to lay out at that size whatever the canvas's (tests, never shown)
    ;; buffered?: draw into an image at the display's scale, then put it on the canvas in one call
    ;; blit?: on a pure scroll, move the last frame and draw only what came into view
    ;; partial-blit?: after an edit, put only the rows that changed on the canvas
    (init-field doc [font view-font] [prose? #t] [wrap? #t] [fixed-size #f] [buffered? #t] [blit? #t]
                [partial-blit? #t])
    (super-new [style '(no-autoclear)])
    (inherit refresh)
    (define (get-client-size)
      (if fixed-size
          (values (car fixed-size) (cdr fixed-size))
          (let-values ([(w h) (send this get-client-size)]) (values w h))))
    (set-shared-doc-views! doc (append (shared-doc-views doc) (list this)))

    (define top 0)               ; the start of the top row
    (define top-px 0)            ; how much of the top row is scrolled off, 0 <= top-px < line-h
    (define goal-x #f)           ; up and down keep this x
    (define rows-cache (make-row-index))  ; where each display line's rows start
    (define widths (make-hasheqv))
    (define paint-ms '())        ; newest first

    ;; ---- layout, rebuilt when the state or the width changes ----
    (define L #f) (define L-key #f)
    (define x-inset editor-inset-x)
    (define/public (current-layout)
      (define s (shared-doc-state doc))
      (define-values (w h) (get-client-size))
      (define t (editor-state-text s))
      ;; the folds by value: the fold field gives a new (equal) set after every transaction
      (define folds (if (and L-key (eq? (vector-ref L-key 3) (state-field-ref s fold-field)))
                        (vector-ref L-key 1)
                        (state-folds s)))
      (unless (and L-key (eq? (vector-ref L-key 0) t) (equal? (vector-ref L-key 1) folds) (= (vector-ref L-key 2) w))
        (define-values (xi ww)
          (cond [prose? (prose-wrap-width (max w 100) font prose-measure centered-inset)]
                [wrap? (values editor-inset-x (max 40 (- w (* 2 editor-inset-x))))]
                [else (values editor-inset-x #f)]))
        ;; rows move when the width or the folds do (a change to the text maps the index in doc-changed!)
        (unless (and L-key (equal? (vector-ref L-key 1) folds) (= (vector-ref L-key 2) w))
          (set! rows-cache (make-row-index)))
        (set! x-inset xi)
        (set! L (make-lay t folds font #:wrap ww #:visible (+ w 200) #:widths widths))
        (set! L-key (vector t folds w (state-field-ref s fold-field))))
      L)
    (define (line-h) (lay-line-h (current-layout)))
    (define/public (visible-rows [h (let-values ([(w h) (get-client-size)]) h)])
      (rows-from (current-layout) top (add1 (exact-ceiling* (/ (+ h top-px) (line-h))))))

    (define/public (get-top) top)
    (define/public (get-top-px) top-px)
    (define/public (paint-times) (reverse paint-ms))
    (define/public (clear-paint-times!) (set! paint-ms '()))
    (define (caret) (sel-range-head (selection-main (editor-state-selection (shared-doc-state doc)))))
    (define/public (get-caret) (caret))

    ;; ---- painting ----
    ;; A row as drawn: (cons x string) for text, (list 'fold x w) for a fold's placeholder.
    (define (row-parts L r)
      (for*/list ([sg (in-list (row-segs r))]
                  [p (in-list (if (eq? (seg-kind sg) 'fold)
                                  (list (list 'fold (seg-x sg) (seg-w sg)))
                                  (row-text-pieces L sg)))])
        p))
    (define (draw-row-parts! g parts x y lh ink quiet [dy (lay-text-dy (current-layout))])
      (for ([p (in-list parts)])
        (cond
          [(string? (cdr p)) (draw-text! g (cdr p) (+ x (car p)) (+ y dy) font ink)]
          [else
           (define px (cadr p)) (define pw (caddr p))
           (gfx-set-smoothing! g 'smoothed)
           (stroke-rounded-rect! g (token 'stroke) 1 (+ x px 1.5) (+ y 2.5) (- pw 3) (- lh 5) 3)
           (gfx-set-smoothing! g 'aligned)
           (draw-text! g " … " (+ x px) (+ y dy) font quiet)])))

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
      (define s (shared-doc-state doc))
      (define main (selection-main (editor-state-selection s)))
      (define-values (sf st) (values (sel-range-from main) (sel-range-to main)))
      (define c (caret))
      (for/list ([r (in-list (visible-rows h))] [i (in-naturals)]
                 #:when (< (+ pad-y (* i lh) (- top-px)) h))
        (define y (+ pad-y (* i lh) (- top-px)))
        (define r-end (or (row-next r) (text-length (lay-text L))))
        (define sel
          (and (< sf st) (< sf r-end) (> st (row-start r))
               (cons (row-x-of L r (max sf (row-start r)))
                     (if (>= st r-end) (+ (row-x-of L r r-end) 6) (row-x-of L r st)))))
        ;; the caret: on this row when it is between the row's start and the next row's
        (define cx (and (>= c (row-start r)) (or (not (row-next r)) (< c (row-next r)))
                        (row-x-of L r c)))
        (spec y (row-parts L r) sel cx)))

    (define (paint-rows g w specs y0 y1)
      (define lh (line-h))
      (define ink (token 'text))
      (define quiet (token 'text-2))
      (define rows (filter (lambda (sp) (and (< (spec-y sp) y1) (> (+ (spec-y sp) lh) y0))) specs))
      (gfx-set-smoothing! g 'aligned)
      ;; the ground under the rows drawn: from the first one's top to the last one's bottom
      (define g0 (if (pair? rows) (min y0 (spec-y (car rows))) y0))
      (define g1 (if (pair? rows) (max y1 (+ (spec-y (last rows)) lh)) y1))
      (fill-rect! g (token 'surface) 0 g0 w (- g1 g0))
      (for ([sp (in-list rows)])
        (define y (spec-y sp))
        (define sel (spec-sel sp))
        (when sel (fill-rect! g (token 'selection) (+ x-inset (car sel)) y (- (cdr sel) (car sel)) lh))
        (draw-row-parts! g (spec-parts sp) x-inset y lh ink quiet)
        (when (spec-caret sp) (fill-rect! g ink (+ x-inset (spec-caret sp)) y 2 lh)))
      ;; the top inset stays the ground: rows scroll under it
      (fill-rect! g (token 'surface) 0 0 w pad-y))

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
    ;;   #f: anything else (a size, the appearance, invalidate!): the whole frame is drawn.
    (define frames (vector #f #f)) (define frame-key #f)
    (define shift #f)
    (define last-specs #f)       ; y -> the spec drawn there in the last frame
    (define last-kind #f)        ; how the last frame was made: 'whole, 'moved or the rows drawn
    (define/public (last-frame-kind) last-kind)
    (define last-dirty '())      ; the ys of the rows the last frame drew, when it drew rows
    (define/public (render-frame w h scale)
      (define lh (line-h))
      (define H (+ h (* 2 lh)))
      (define key (list w H scale current-appearance))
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
             (paint-rows g w specs 0 (+ pad-y (- shift))))]
        [(and blit? (eq? shift 'damage) last-specs (dirty-rows specs))
         => (lambda (dirty)
              ;; the last frame; then each row whose spec changed, and where a row was and is no more
              (draw-image! g old 0 0)
              (set! last-kind (length dirty))
              (set! last-dirty dirty)
              (for ([y (in-list dirty)]) (paint-rows g w specs y (+ y lh))))]
        [else (set! last-kind 'whole) (paint-rows g w specs 0 H)])
      (set! last-specs (for/hash ([sp (in-list specs)]) (values (spec-y sp) sp)))
      (vector-set! frames 0 new)
      (vector-set! frames 1 old)
      (set! shift 0)
      new)
    (define/public (invalidate!) (set! shift #f))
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
             (let ([lh (line-h)])
               (for ([y (in-list last-dirty)] #:when (< y h))
                 (define y0 (max 0 y))
                 (define y1 (min h (+ y lh)))
                 (draw-image! cg img 0 y0 #:part (list 0 y0 w (- y1 y0))))
               (draw-image! cg img 0 0 #:part (list 0 0 w pad-y)))
             (draw-image! cg img 0 0))])
      (set! paint-ms (cons (- (current-inexact-milliseconds) t0) paint-ms)))

    ;; ---- scrolling ----
    ;; dy px down (negative: up), a row at a time underneath.
    (define/public (scroll-by! dy)
      (define L (current-layout))
      (define lh (lay-line-h L))
      (define px0 top-px)
      (set! top-px (+ top-px dy))
      (define rows
        (let loop ([rows 0])
          (cond
            [(>= top-px lh)
             (define next (row-next (layout-row L top)))
             (cond [next (set! top next) (set! top-px (- top-px lh)) (loop (add1 rows))]
                   [else (set! top-px 0) rows])]
            [(< top-px 0)
             (define prev (row-before L top rows-cache))
             (cond [prev (set! top (row-start prev)) (set! top-px (+ top-px lh)) (loop (sub1 rows))]
                   [else (set! top-px 0) rows])]
            [else rows])))
      ;; how far the content actually moved, for the next frame's blit
      (when (number? shift) (set! shift (+ shift (* rows lh) (- top-px px0)))))

    ;; Brings the caret's row into view, scrolling by rows.
    (define/public (show-caret!)
      (damage!)
      (define L (current-layout))
      (define cr (row-containing L (caret) rows-cache))
      (define-values (w h) (get-client-size))
      (define n (max 1 (- (exact-floor* (/ (- h pad-y) (lay-line-h L))) 1)))
      (cond
        [(< (row-start cr) top) (set! top (row-start cr)) (set! top-px 0)]
        [else
         (define rows (rows-from L top (add1 n)))
         (unless (memf (lambda (r) (= (row-start r) (row-start cr))) (take rows (min n (length rows))))
           ;; below: put it on the last whole row, counting back from it
           (set! top (row-start cr)) (set! top-px 0)
           (for ([i (in-range (sub1 n))])
             (define prev (row-before L top rows-cache))
             (when prev (set! top (row-start prev)))))]))

    ;; ---- editing ----
    (define (dispatch! changes sel #:event [event 'typing])
      (doc-dispatch! doc (make-transaction (shared-doc-state doc) #:changes changes #:selection sel
                                           #:annotations (list (cons user-event-annotation event)))))

    (define/public (insert-string! str)
      (define s (shared-doc-state doc))
      (define m (selection-main (editor-state-selection s)))
      (define from (sel-range-from m))
      (dispatch! (list (list from (sel-range-to m) str)) (selection-cursor (+ from (string-length str)))))

    (define/public (set-caret! pos)
      (set! goal-x #f)
      (doc-dispatch! doc (make-transaction (shared-doc-state doc) #:selection (selection-cursor pos))))

    (define/public (doc-changed! old new tr)
      (damage!)
      ;; keep the top on the same text: map it through the change, then back to its row's start
      (define c (transaction-changes tr))
      (unless (changes-empty? c)
        (row-index-map! rows-cache c)
        (define mapped (changes-map-pos c top #:side 'before))
        (set! top (row-start (row-containing (current-layout) mapped rows-cache)))))

    (define (move-vertical! dir)
      (define L (current-layout))
      (define r (row-containing L (caret) rows-cache))
      (define x (or goal-x (row-x-of L r (caret))))
      (define target (if (> dir 0)
                         (and (row-next r) (layout-row L (row-next r)))
                         (row-before L (row-start r) rows-cache)))
      (when target
        (doc-dispatch! doc (make-transaction (shared-doc-state doc)
                                             #:selection (selection-cursor (row-pos-at L target x)))))
      (set! goal-x x))

    (define/public (handle-key! code)
      (define L (current-layout))
      (define c (caret))
      (define len (text-length (lay-text L)))
      (define s (shared-doc-state doc))
      (define m (selection-main (editor-state-selection s)))
      (define (vertical? k) (memq k '(up down)))
      (unless (vertical? code) (set! goal-x #f))
      (case code
        [(left) (set-caret! (move-char L c -1))]
        [(right) (set-caret! (move-char L c 1))]
        [(up) (move-vertical! -1)]
        [(down) (move-vertical! 1)]
        [(home) (set-caret! (row-start (row-containing L c rows-cache)))]
        [(end) (let ([r (row-containing L c rows-cache)])
                 (set-caret! (if (row-next r) (sub1 (row-next r)) len)))]
        [(#\backspace)
         (if (< (sel-range-from m) (sel-range-to m))
             (dispatch! (list (list (sel-range-from m) (sel-range-to m) "")) (selection-cursor (sel-range-from m)) #:event 'delete)
             (when (> c 0)
               (define p (move-char L c -1))      ; a fold goes whole
               (dispatch! (list (list p c "")) (selection-cursor p) #:event 'delete)))]
        [(#\rubout #\nul)
         (when (< c len)
           (define p (move-char L c 1))
           (dispatch! (list (list c p "")) (selection-cursor c) #:event 'delete))]
        [(#\return #\newline numpad-enter) (insert-string! "\n")]
        [(wheel-up) (scroll-by! (* -3 (line-h)))]
        [(wheel-down) (scroll-by! (* 3 (line-h)))]
        [else
         (when (and (char? code) (or (char-graphic? code) (char=? code #\space) (char=? code #\tab)))
           (insert-string! (string code)))])
      (unless (memq code '(wheel-up wheel-down)) (show-caret!)))

    (define/override (on-char e)
      (handle-key! (send e get-key-code))
      (refresh))

    (define/override (on-event e)
      (when (send e button-down? 'left)
        (define L (current-layout))
        (define y (- (+ (send e get-y) top-px) pad-y))
        (define rows (visible-rows))
        (define i (max 0 (min (sub1 (length rows)) (exact-floor* (/ y (lay-line-h L))))))
        (when (pair? rows)
          (set-caret! (row-pos-at L (list-ref rows i) (- (send e get-x) x-inset)))
          (refresh))))))

(define (exact-ceiling* x) (inexact->exact (ceiling x)))
(define (exact-floor* x) (inexact->exact (floor x)))
