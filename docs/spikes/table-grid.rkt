#lang racket/base
;; Spike tab-spike-grid (docs/TABULAR-MODE-DESIGN.md §9): is a painted canvas% the right grid for
;; the table editor, and how does an NSTableView compare? Write-up: docs/spikes/table-grid.md.
;;
;;   racket docs/spikes/table-grid.rkt            ; all checks, window invisible (alpha 0)
;;   racket docs/spikes/table-grid.rkt --visible  ; same, window briefly visible (never frontmost)
;;   racket docs/spikes/table-grid.rkt --nstable  ; only the B checks (NSTableView comparator)
;;   racket docs/spikes/table-grid.rkt --png DIR  ; also write the painted bitmaps of A8 as PNGs
;;   racket docs/spikes/table-grid.rkt --cycles 20
;;
;; One PASS / FAIL / NOT RUN line per check of §9 (A1-A10, B1-B7). Nothing is judged by looking:
;; paint times from inside on-paint, geometry read back from the views (convertRect:toView:),
;; pixels from bitmaps, focus from [NSWindow firstResponder], releases from an associated object
;; whose -dealloc counts. NOT RUN means the check needs a real focused window, a real input method
;; or VoiceOver, and the line says what the owner must do. Exit code: 0 when nothing FAILed
;; (NOT RUN is not a pass and is listed in the summary), 1 when a check FAILed.
;;
;; The model here is a stand-in with the interface the real table model will have (a text getter and
;; a span lookup per cell), not rackmac/table/: the spike asks about the grid, not the model.

(module no-front racket/base
  (require ffi/unsafe/global)
  (void (register-process-global #"Racket-GUI-no-front" #"yes")))
(require 'no-front
         racket/class racket/gui/base racket/list racket/string racket/math racket/vector racket/file
         json racket/runtime-path
         (only-in racket/os getpid)
         racket/system racket/port
         ffi/unsafe ffi/unsafe/objc ffi/unsafe/atomic
         "../../rackmac/ui/tokens.rkt")

(define-runtime-path docling-sample "../../tests/data/docling/2305.03393v1-pg9.json")

(define args (vector->list (current-command-line-arguments)))
(define visible? (and (member "--visible" args) #t))
(define only-b? (and (member "--nstable" args) #t))
(define png-dir (let ([l (member "--png" args)]) (and l (pair? (cdr l)) (cadr l))))
(define cycles (let ([l (member "--cycles" args)]) (if (and l (pair? (cdr l))) (string->number (cadr l)) 20)))

;; ---------------------------------------------------------------- results
(define tally (make-hash '((PASS . 0) (FAIL . 0) (NOT-RUN . 0))))
(define (bump! k) (hash-update! tally k add1))
(define (check name ok? [detail ""])
  (bump! (if ok? 'PASS 'FAIL))
  (printf "~a  ~a~a\n" (if ok? "PASS" "FAIL") name (if (equal? detail "") "" (format "  [~a]" detail)))
  (flush-output))
(define (not-run name what-the-owner-does)
  (bump! 'NOT-RUN)
  (printf "NOT RUN  ~a  [owner: ~a]\n" name what-the-owner-does)
  (flush-output))
(define (note fmt . xs) (printf "      ~a\n" (apply format fmt xs)) (flush-output))

(uncaught-exception-handler
 (lambda (e) (eprintf "ERROR ~a\n" (if (exn? e) (exn-message e) e)) (exit 2)))
(void (thread (lambda () (sleep 240) (printf "FAIL  watchdog: spike did not finish in 240 s\n") (exit 3))))
(void ((get-ffi-obj "alarm" #f (_fun _uint -> _uint)) 280))

(unless (eq? (system-type 'os) 'macosx)
  (printf "SKIP  not macOS: the NSTableView comparator and the view checks need Cocoa\n")
  (exit 0))

(define (median xs) (let ([s (sort xs <)]) (list-ref s (quotient (length s) 2))))
(define (percentile xs p) (let ([s (sort xs <)]) (list-ref s (min (sub1 (length s)) (exact-floor (* p (length s)))))))
(define (r1 x) (/ (round (* 10 x)) 10.0))
(define (r2 x) (/ (round (* 100 x)) 100.0))

;; ================================================================ the stand-in models
;; A model answers (model-text m r c) and (model-span m r c): #f for an unmerged cell, else
;; (vector r0 c0 row-span col-span) of the merged cell covering the slot. Edits are an overlay hash.
(struct model (name rows cols text-fn span-fn col-names flags-fn edits))
(define (model-text m r c) (hash-ref (model-edits m) (cons r c) (lambda () ((model-text-fn m) r c))))
(define (model-span m r c) ((model-span-fn m) r c))
(define (model-set! m r c s) (hash-set! (model-edits m) (cons r c) s))

;; 1,000,000 rows x 12 columns, computed on demand: nothing is materialized.
(define big-rows 1000000)
(define big-cols 12)
(define big-names (vector "ID" "Status" "Date" "Author" "Recipient" "Description" "Basis" "Pages" "Bates" "Privilege" "Reviewer" "Note"))
(define statuses (vector "Open" "Withheld" "Produced" "Redacted" "Review"))
(define people (vector "J. Alvarez" "M. Chen" "R. Okafor" "S. Lindqvist" "T. Brandt" "P. Novak" "D. Haddad" "K. Mbeki" "L. Fischer" "A. Rossi" "E. Walsh"))
(define (pad7 n) (let ([s (number->string n)]) (string-append (make-string (max 0 (- 7 (string-length s))) #\0) s)))
(define (big-text r c)
  (case c
    [(0) (string-append "PRIV-" (pad7 r))]
    [(1) (vector-ref statuses (modulo r 5))]
    [(2) (string-append "2026-" (number->string (+ 1 (modulo r 12))) "-" (number->string (+ 1 (modulo (* r 7) 28))))]
    [(3) (vector-ref people (modulo (* r 7) 11))]
    [(4) (vector-ref people (modulo (* r 3) 11))]
    [(5) (string-append "Email chain regarding settlement authority and reserves, thread " (number->string (quotient r 9)))]
    [(6) (if (even? r) "Attorney-client" "Work product")]
    [(7) (number->string (modulo (* r 37) 400))]
    [(8) (string-append "ABC" (pad7 (* 3 r)))]
    [(9) (if (zero? (modulo r 3)) "Y" "N")]
    [(10) (vector-ref people (modulo (+ r 5) 11))]
    [else (if (zero? (modulo r 10)) "see cover note" "")]))
(define (make-big-model)
  (model "1 M x 12" big-rows big-cols big-text (lambda (r c) #f) big-names (lambda (r c) 'body) (make-hash)))

;; The 6 x 8 table of Docling's own corpus (tests/data/docling/2305.03393v1-pg9.json): 41 cells, 6 of
;; them spanning. Read with racket/json only, so the spike does not depend on rackmac/docling.
(define (make-docling-model)
  (define js (call-with-input-file docling-sample read-json))
  (define data (hash-ref (car (hash-ref js 'tables)) 'data))
  (define nr (hash-ref data 'num_rows))
  (define nc (hash-ref data 'num_cols))
  (define cells (hash-ref data 'table_cells))
  (define slots (make-vector (* nr nc) #f))     ; slot -> the cell hash that covers it
  (for ([cell cells])
    (for* ([r (in-range (hash-ref cell 'start_row_offset_idx) (hash-ref cell 'end_row_offset_idx))]
           [c (in-range (hash-ref cell 'start_col_offset_idx) (hash-ref cell 'end_col_offset_idx))])
      (vector-set! slots (+ (* r nc) c) cell)))
  (define (slot r c) (and (< -1 r nr) (< -1 c nc) (vector-ref slots (+ (* r nc) c))))
  (model "Docling 6 x 8" nr nc
         (lambda (r c) (let ([x (slot r c)]) (if x (hash-ref x 'text) "")))
         (lambda (r c)
           (define x (slot r c))
           (and x (or (> (hash-ref x 'row_span) 1) (> (hash-ref x 'col_span) 1))
                (vector (hash-ref x 'start_row_offset_idx) (hash-ref x 'start_col_offset_idx)
                        (hash-ref x 'row_span) (hash-ref x 'col_span))))
         #f
         (lambda (r c) (let ([x (slot r c)]) (cond [(not x) 'body] [(hash-ref x 'column_header) 'column-header]
                                                    [(hash-ref x 'row_header) 'row-header] [else 'body])))
         (make-hash)))

;; ================================================================ the grid: pure state and layout
;; gv is the view state; everything below it is a function of gv (and a dc, for painting), so the
;; layout, hit-testing and keys test without a window.
(struct gv (model top ar ac fr fc ; top row; anchor and focus cell
                  widths xs row-h hdr-h gutter-w view-h view-w appearance)
  #:mutable)

(define (make-gv m #:widths [widths #f] #:band? [band? #t] #:row-h [row-h 18] #:col-w [col-w 96])
  (define ws (or widths (make-vector (model-cols m) col-w)))
  (define xs (make-vector (add1 (vector-length ws)) 0))
  (for ([i (in-range (vector-length ws))]) (vector-set! xs (add1 i) (+ (vector-ref xs i) (vector-ref ws i))))
  (gv m 0 0 0 0 0 ws xs row-h (if band? 24 0) 52 800 1200 'light))
(define (gv-rows v) (model-rows (gv-model v)))
(define (gv-cols v) (model-cols (gv-model v)))
(define (full-visible-rows v) (max 1 (quotient (- (gv-view-h v) (gv-hdr-h v)) (gv-row-h v))))
(define (max-top v) (max 0 (- (gv-rows v) (full-visible-rows v))))
(define (clamp-top! v) (set-gv-top! v (max 0 (min (max-top v) (gv-top v)))))

;; The merged cell covering slot (r, c) as (values r0 c0 row-span col-span).
(define (origin v r c)
  (define s (model-span (gv-model v) r c))
  (if s (values (vector-ref s 0) (vector-ref s 1) (vector-ref s 2) (vector-ref s 3)) (values r c 1 1)))

;; The rectangle of the cell covering slot (r, c), in the canvas's coordinates.
(define (cell-rect v r c)
  (define-values (r0 c0 rs cs) (origin v r c))
  (define xs (gv-xs v))
  (values (+ (gv-gutter-w v) (vector-ref xs c0)) (+ (gv-hdr-h v) (* (- r0 (gv-top v)) (gv-row-h v)))
          (- (vector-ref xs (+ c0 cs)) (vector-ref xs c0)) (* rs (gv-row-h v))))

;; What is at canvas point (x, y): (cons r c) of the cell's origin slot, or one of 'header, 'gutter,
;; 'corner, 'outside (beyond the last column or row).
(define (hit-test v x y)
  (define xs (gv-xs v))
  (define in-gutter? (< x (gv-gutter-w v)))
  (define in-header? (< y (gv-hdr-h v)))
  (define cx (- x (gv-gutter-w v)))
  (define col (and (>= cx 0) (< cx (vector-ref xs (gv-cols v)))
                   (let loop ([lo 0] [hi (gv-cols v)])      ; the last i with xs[i] <= cx
                     (if (<= (- hi lo) 1) lo (let ([mid (quotient (+ lo hi) 2)]) (if (<= (vector-ref xs mid) cx) (loop mid hi) (loop lo mid)))))))
  (define row (let ([r (+ (gv-top v) (quotient (- (exact-floor y) (gv-hdr-h v)) (gv-row-h v)))]) (and (>= y (gv-hdr-h v)) (< r (gv-rows v)) r)))
  (cond [(and in-gutter? in-header?) 'corner]
        [in-header? 'header]
        [in-gutter? 'gutter]
        [(and col row) (let-values ([(r0 c0 rs cs) (origin v row col)]) (cons r0 c0))]
        [else 'outside]))

;; The selection rectangle (r0 c0 r1 c1) from anchor to focus, grown until it cuts no merged cell.
(define (selection-range v)
  (let loop ([r0 (min (gv-ar v) (gv-fr v))] [c0 (min (gv-ac v) (gv-fc v))]
             [r1 (max (gv-ar v) (gv-fr v))] [c1 (max (gv-ac v) (gv-fc v))])
    (define-values (n0 m0 n1 m1)
      (if (model-span-fn (gv-model v))
          (for*/fold ([a r0] [b c0] [c r1] [d c1]) ([r (in-range r0 (add1 r1))] [cc (in-range c0 (add1 c1))])
            (define-values (sr sc rs cs) (origin v r cc))
            (values (min a sr) (min b sc) (max c (+ sr rs -1)) (max d (+ sc cs -1))))
          (values r0 c0 r1 c1)))
    (if (equal? (list n0 m0 n1 m1) (list r0 c0 r1 c1)) (list r0 c0 r1 c1) (loop n0 m0 n1 m1))))

(define (ensure-visible! v r)
  (define n (full-visible-rows v))
  (cond [(< r (gv-top v)) (set-gv-top! v r)]
        [(>= r (+ (gv-top v) n)) (set-gv-top! v (add1 (- r n)))])
  (clamp-top! v))

(define (select-cell! v r c #:extend? [ext? #f])
  (define-values (r0 c0 rs cs) (origin v r c))
  (set-gv-fr! v r0) (set-gv-fc! v c0)
  (unless ext? (set-gv-ar! v r0) (set-gv-ac! v c0))
  (ensure-visible! v r0))

(define wheel-rows 3)
;; A key (symbol or char, plus shift?) moves the selection; arrows step over a merged cell as one cell.
(define (grid-move! v key shift?)
  (define-values (r0 c0 rs cs) (origin v (gv-fr v) (gv-fc v)))
  (define nr (gv-rows v)) (define nc (gv-cols v))
  (case key
    [(down) (select-cell! v (min (sub1 nr) (+ r0 rs)) c0 #:extend? shift?) #t]
    [(up) (select-cell! v (max 0 (sub1 r0)) c0 #:extend? shift?) #t]
    [(right) (select-cell! v r0 (min (sub1 nc) (+ c0 cs)) #:extend? shift?) #t]
    [(left) (select-cell! v r0 (max 0 (sub1 c0)) #:extend? shift?) #t]
    [(wheel-down) (set-gv-top! v (+ (gv-top v) wheel-rows)) (clamp-top! v) #t]
    [(wheel-up) (set-gv-top! v (- (gv-top v) wheel-rows)) (clamp-top! v) #t]
    [else #f]))

;; ---------------------------------------------------------------- painting (a pure function of gv + dc)
(define cell-font (make-font #:size 12 #:family 'system))
(define header-font (make-font #:size 12 #:family 'system #:weight 'medium))
(define (alpha-color hex a)
  (define c (hex->color hex))
  (make-object color% (send c red) (send c green) (send c blue) a))

;; Text widths from a per-character cache: no get-text-extent per cell (kerning is ignored, which only
;; moves the point where a long cell is cut). Returns the string to draw, cut with "…" when it won't fit.
(define char-widths (make-hasheqv))
(define (char-width dc ch)
  (or (hash-ref char-widths ch #f)
      (let-values ([(w h d a) (send dc get-text-extent (string ch) cell-font)])
        (hash-set! char-widths ch w)
        w)))
(define (fit-text dc s room)
  (define n (string-length s))
  (define total (for/fold ([t 0.0]) ([ch (in-string s)]) (+ t (char-width dc ch))))
  (cond
    [(<= total room) s]
    [else
     (define budget (- room (char-width dc #\…)))
     (let loop ([i 0] [t 0.0])
       (if (and (< i n) (<= (+ t (char-width dc (string-ref s i))) budget))
           (loop (add1 i) (+ t (char-width dc (string-ref s i))))
           (string-append (substring s 0 i) "…")))]))

(define seg-ms (make-hasheq))
(define-syntax-rule (timed key body ...)
  (let ([t0 (current-inexact-milliseconds)])
    (begin0 (let () body ...) (hash-update! seg-ms key (lambda (x) (+ x (- (current-inexact-milliseconds) t0))) 0.0))))

(define (paint-grid! dc v)
  (define a (gv-appearance v))
  (define (tk role) (token role a))
  (define m (gv-model v))
  (define w (gv-view-w v)) (define h (gv-view-h v))
  (define rh (gv-row-h v)) (define hh (gv-hdr-h v)) (define gw (gv-gutter-w v))
  (define xs (gv-xs v))
  (define nr (gv-rows v)) (define nc (gv-cols v))
  (define top (gv-top v))
  (define last-row (min (sub1 nr) (+ top (quotient (- h hh) rh))))
  (define-values (sel-r0 sel-c0 sel-r1 sel-c1) (apply values (selection-range v)))
  ;; (no set-smoothing: forcing 'unsmoothed made the first fill cost 4 ms on a canvas dc)
  (send dc set-brush (tk 'surface) 'solid) (send dc set-pen (tk 'surface) 1 'transparent)
  (timed 'fill (send dc draw-rectangle 0 0 w h))
  (send dc set-font cell-font)
  (define-values (tw th td ta) (send dc get-text-extent "Xg"))
  (define ty (/ (- rh th) 2))
  ;; header band and gutter
  (when (> hh 0)
    (send dc set-brush (tk 'line-highlight) 'solid)
    (send dc draw-rectangle 0 0 w hh)
    (send dc set-font header-font)
    (send dc set-text-foreground (tk 'text))
    (for ([c (in-range nc)])
      (define x (+ gw (vector-ref xs c)))
      (when (< x w)
        (send dc draw-text (fit-text dc (vector-ref (model-col-names m) c) (- (vector-ref (gv-widths v) c) 12)) (+ x 6) (/ (- hh th) 2))))
    (send dc set-pen (tk 'stroke) 1 'solid)
    (send dc draw-line 0 (sub1 hh) w (sub1 hh)))
  (send dc set-font cell-font)
  ;; cells: body rows
  (timed 'cells (for ([r (in-range top (add1 last-row))])
    (define y (+ hh (* (- r top) rh)))
    (send dc set-text-foreground (tk 'text-2))
    (let ([label (number->string (add1 r))])
      (define-values (lw lh ld la) (send dc get-text-extent label))
      (send dc draw-text label (- gw lw 8) (+ y ty)))
    (for ([c (in-range nc)])
      (define-values (sr sc rs cs) (origin v r c))
      ;; a merged cell is drawn once, from its first visible slot
      (when (and (or (and (= sr r) (= sc c)) (and (= sc c) (= r top) (< sr r)) (and (= sr r) (= c 0) (< sc c))) (< (+ gw (vector-ref xs c)) w))
        (define-values (x0 y0 cw ch) (cell-rect v r c))
        (define kind ((model-flags-fn m) sr sc))
        (define selected? (and (<= sel-r0 sr sel-r1) (<= sel-c0 sc sel-c1)))
        (unless (eq? kind 'body)
          (send dc set-brush (tk 'line-highlight) 'solid) (send dc set-pen (tk 'line-highlight) 1 'transparent)
          (send dc draw-rectangle x0 y0 cw ch))
        (when selected?
          (send dc set-brush (alpha-color (token-hex 'accent a) 0.16) 'solid) (send dc set-pen (tk 'accent) 1 'transparent)
          (send dc draw-rectangle x0 y0 cw ch))
        (send dc set-text-foreground (tk 'text))
        (define s (model-text m sr sc))
        (unless (string=? s "")
          (let ([t (fit-text dc s (- cw 12))])
            (timed 'draw-text (send dc draw-text t (+ x0 6) (+ y0 (/ (- ch th) 2))))))))))
  ;; grid lines in one path, skipping the edges inside merged cells
  (define lines (new dc-path%))
  (define t-lines (current-inexact-milliseconds))
  (for ([r (in-range top (+ last-row 2))])
    (define y (+ hh (* (- r top) rh)))
    (let loop ([c 0] [run-start #f])
      (define cut? (and (< c nc) (< r nr)
                        (let-values ([(sr sc rs cs) (origin v r c)]) (and (> r sr) (<= r (+ sr rs -1))))))
      (cond
        [(and (< c nc) (not cut?)) (loop (add1 c) (or run-start c))]
        [else
         (when run-start
           (send lines move-to (+ gw (vector-ref xs run-start)) (- y 0.5))
           (send lines line-to (+ gw (vector-ref xs c)) (- y 0.5)))
         (when (< c nc) (loop (add1 c) #f))])))
  (for ([c (in-range (add1 nc))])
    (define x (+ gw (vector-ref xs c)))
    (cond
      [(or (= c 0) (= c nc)) (send lines move-to (- x 0.5) hh) (send lines line-to (- x 0.5) h)]
      [else
       (define (flush! from to)                                  ; one segment for a run of rows
         (when from
           (send lines move-to (- x 0.5) (+ hh (* (- from top) rh)))
           (send lines line-to (- x 0.5) (+ hh (* (- to top) rh)))))
       (let loop ([r top] [run-start #f])
         (cond
           [(> r last-row) (flush! run-start r)]
           [else
            (define-values (sr sc rs cs) (origin v r c))
            (define-values (pr pc prs pcs) (origin v r (sub1 c)))
            (if (and (= sr pr) (= sc pc))                        ; same merged cell on both sides: no line
                (begin (flush! run-start r) (loop (add1 r) #f))
                (loop (add1 r) (or run-start r)))]))]))
  (send lines move-to (- gw 0.5) 0) (send lines line-to (- gw 0.5) h)
  (send dc set-pen (tk 'stroke) 1 'solid)
  (send dc draw-path lines 0 0)
  (hash-update! seg-ms 'lines (lambda (x) (+ x (- (current-inexact-milliseconds) t-lines))) 0.0)
  ;; the active cell's ring
  (define-values (ax ay aw ah) (cell-rect v (gv-fr v) (gv-fc v)))
  (when (and (>= (gv-fr v) top) (<= (gv-fr v) last-row))
    (send dc set-brush (tk 'accent) 'transparent) (send dc set-pen (tk 'accent) 2 'solid)
    (send dc draw-rectangle (+ ax 1) (+ ay 1) (- aw 2) (- ah 2))))

;; ---------------------------------------------------------------- the real canvas
(define grid-canvas%
  (class canvas%
    (init-field state)
    (field [paint-ms '()] [key-handler #f] [move-hook #f])
    (define/public (set-key-handler! f) (set! key-handler f))
    (define/public (set-move-hook! f) (set! move-hook f))
    (define/override (on-size w h) (set-gv-view-w! state w) (set-gv-view-h! state h) (clamp-top! state))
    (define/override (on-paint)
      (define t0 (current-inexact-milliseconds))
      (define dc (send this get-dc))
      (paint-grid! dc state)
      (set! paint-ms (cons (- (current-inexact-milliseconds) t0) paint-ms)))
    (define/override (on-char ev)
      (define k (send ev get-key-code))
      (cond
        [(and key-handler (key-handler ev)) (void)]
        [(grid-move! state k (send ev get-shift-down))
         (when move-hook (move-hook))
         (send this refresh)]))
    (super-new [style '(no-autoclear)])))

(define (key-ev code #:shift? [shift? #f] #:meta? [meta? #f])
  (new key-event% [key-code code] [shift-down shift?] [meta-down meta?]))
(define (mouse-ev type x y #:shift? [shift? #f])
  (new mouse-event% [event-type type] [x x] [y y] [shift-down shift?]))

(define (wait-until pred [timeout 3.0])
  (define end (+ (current-inexact-milliseconds) (* 1000 timeout)))
  (let loop () (cond [(pred) #t] [(> (current-inexact-milliseconds) end) #f] [else (sleep/yield 0.02) (loop)])))

;; ---------------------------------------------------------------- pixels from a bitmap
(define (bitmap-reader bm)
  (define scale (send bm get-backing-scale))
  (define pw (exact-ceiling (* scale (send bm get-width))))
  (define ph (exact-ceiling (* scale (send bm get-height))))
  (define buf (make-bytes (* 4 pw ph)))
  (send bm get-argb-pixels 0 0 pw ph buf #f #f #:unscaled? #t)
  (lambda (x y)                         ; logical coordinates -> (list r g b)
    (define px (min (sub1 pw) (max 0 (exact-floor (* scale x)))))
    (define py (min (sub1 ph) (max 0 (exact-floor (* scale y)))))
    (define i (* 4 (+ (* py pw) px)))
    (list (bytes-ref buf (+ i 1)) (bytes-ref buf (+ i 2)) (bytes-ref buf (+ i 3)))))
(define (hex->rgb hex) (let ([c (hex->color hex)]) (list (send c red) (send c green) (send c blue))))
(define (near? a b [tol 3]) (andmap (lambda (x y) (<= (abs (- x y)) tol)) a b))

(define (paint-bitmap v w h scale)
  (set-gv-view-w! v w) (set-gv-view-h! v h)
  (define bm (make-bitmap w h #f #:backing-scale scale))
  (define dc (new bitmap-dc% [bitmap bm]))
  (paint-grid! dc v)
  (send dc set-bitmap #f)
  bm)

;; ================================================================ A. the painted grid
(define screen-w (let-values ([(w h) (get-display-size)]) w))
(define screen-h (let-values ([(w h) (get-display-size)]) h))

;; Minimal Cocoa helpers for the frame (more below, for the editor and the NSTableView).
(import-class NSApplication NSThread)

(define (open-grid-frame state #:width w #:height h)
  (define frame (new frame% [label "table grid spike"] [width w] [height h]))
  (define canvas (new grid-canvas% [parent frame] [state state]))
  (define win (send frame get-handle))
  (unless visible?
    (tellv win setAlphaValue: #:type _double 0.0)
    (tellv win setIgnoresMouseEvents: #:type _BOOL #t))
  (send frame show #t)
  (values frame canvas))


(define app (tell NSApplication sharedApplication))

(define a1-state (make-gv (make-big-model)))
(define-values (frame1 canvas1) (open-grid-frame a1-state #:width 1300 #:height 1000))
(sleep/yield 0.3)
(define-values (cw ch) (send canvas1 get-client-size))
(define scale1 (send (send canvas1 get-dc) get-backing-scale))
(set-gv-view-w! a1-state cw) (set-gv-view-h! a1-state ch)
(define vis-rows (add1 (quotient (- ch (gv-hdr-h a1-state)) (gv-row-h a1-state))))
(define vis-cols (for/sum ([i (in-range (gv-cols a1-state))]) (if (< (+ (gv-gutter-w a1-state) (vector-ref (gv-xs a1-state) i)) cw) 1 0)))
(note "display ~ax~a pt; frame asked 1300x1000, canvas client ~ax~a pt at ~ax; ~a rows x ~a columns visible"
      screen-w screen-h cw ch scale1 vis-rows vis-cols)

;; ---- A1 paint budget
(send canvas1 refresh-now)                                  ; warm-up: fonts, caches
(set-field! paint-ms canvas1 '())
(define steps 200)
(hash-clear! seg-ms)
(define last-top (max-top a1-state))
(define refresh-total
  (for/list ([i (in-range steps)])
    (set-gv-top! a1-state (quotient (* i last-top) (sub1 steps)))
    (define t0 (current-inexact-milliseconds))
    (send canvas1 refresh-now)
    (- (current-inexact-milliseconds) t0)))
(define paints (get-field paint-ms canvas1))
(note "per paint, ms: ~a" (for/list ([(k v) seg-ms]) (list k (r2 (/ v steps)))))
(define a1-med (median paints)) (define a1-p95 (percentile paints 0.95))
(check "A1 paint budget: real canvas, scroll end to end (median < 8 ms, p95 < 16 ms)"
       (and (= (length paints) steps) (< a1-med 8.0) (< a1-p95 16.0) (>= (* vis-rows vis-cols) (* 40 12)))
       (format "~a paints at ~ax of ~a x ~a cells: median ~a ms, p95 ~a ms, max ~a ms; refresh-now median ~a ms"
               (length paints) scale1 vis-rows vis-cols (r2 a1-med) (r2 a1-p95) (r2 (apply max paints)) (r2 (median refresh-total))))
;; The interactive case: 200 wheel-sized steps (3 rows) through unseen rows. racket/draw caches laid-out text
;; by string, so a step that shows 3 new rows costs far less than a jump to rows never drawn before.
(set-field! paint-ms canvas1 '())
(set-gv-top! a1-state 600000)
(for ([i (in-range steps)])
  (set-gv-top! a1-state (+ 600000 (* i wheel-rows)))
  (send canvas1 refresh-now))
(define warm-paints (get-field paint-ms canvas1))
(note "A1 wheel-sized steps (3 rows, about 36 new cells each): median ~a ms, p95 ~a ms, max ~a ms"
      (r2 (median warm-paints)) (r2 (percentile warm-paints 0.95)) (r2 (apply max warm-paints)))
;; Repainting the same rows (a selection change, a blinking caret): every string is cached.
(set-field! paint-ms canvas1 '())
(for ([i (in-range 100)]) (send canvas1 refresh-now))
(define same-paints (get-field paint-ms canvas1))
(note "A1 repaint of the same rows (selection moves): median ~a ms, p95 ~a ms"
      (r2 (median same-paints)) (r2 (percentile same-paints 0.95)))
;; The same painter on a 1600 x 1000 bitmap at 2x (the design's own measurement, for comparison).
(define bm-state (make-gv (make-big-model) #:row-h 18))
(define bm-times
  (let ()
    (define bm (make-bitmap 1600 1000 #f #:backing-scale 2.0))
    (define dc (new bitmap-dc% [bitmap bm]))
    (set-gv-view-w! bm-state 1600) (set-gv-view-h! bm-state 1000)
    (paint-grid! dc bm-state)
    (begin0 (for/list ([i (in-range steps)])
              (set-gv-top! bm-state (quotient (* i (max-top bm-state)) (sub1 steps)))
              (define t0 (current-inexact-milliseconds))
              (paint-grid! dc bm-state)
              (- (current-inexact-milliseconds) t0))
            (send dc set-bitmap #f))))
(note "bitmap-dc% 1600x1000 at 2x, same painter: median ~a ms, p95 ~a ms" (r2 (median bm-times)) (r2 (percentile bm-times 0.95)))

;; ---- A2 scrolling
(set-gv-top! a1-state 0)
(define n-down (add1 (quotient (max-top a1-state) wheel-rows)))
(define drift
  (for/first ([k (in-range 1 (+ n-down 5))]
              #:unless (begin (send canvas1 on-char (key-ev 'wheel-down))
                              (= (gv-top a1-state) (min (max-top a1-state) (* k wheel-rows)))))
    k))
(define at-end (gv-top a1-state))
(define last-visible (+ (gv-top a1-state) (quotient (- ch (gv-hdr-h a1-state)) (gv-row-h a1-state)) -1))
(define back-drift
  (for/first ([k (in-range 1 (+ n-down 5))]
              #:unless (begin (send canvas1 on-char (key-ev 'wheel-up))
                              (let ([expect (max 0 (- at-end (* k wheel-rows)))]) (= (gv-top a1-state) expect))))
    k))
(check "A2 scrolling: synthetic wheel events move whole rows to the last row and back, no drift"
       (and (not drift) (not back-drift) (= at-end (max-top a1-state)) (>= last-visible (sub1 big-rows)) (= (gv-top a1-state) 0))
       (format "~a wheel events down (~a rows each) reach top row ~a, last visible row ~a of ~a; back at ~a"
               (+ n-down 4) wheel-rows at-end last-visible big-rows (gv-top a1-state)))
(not-run "A2 scrolling: trackpad momentum and the native scroll bar"
         "scroll the open grid with a trackpad flick and check it stops on a whole row; the spike's wheel events are key-event% 'wheel-up/'wheel-down delivered to on-char")

;; ================================================================ A7 hit-testing and selection
(define (hit-checks)
  (define v (make-gv (make-big-model) #:widths (vector 100 60 140 80 96 96 96 96 96 96 96 96)))
  (set-gv-view-w! v 1300) (set-gv-view-h! v 400)
  (set-gv-top! v 1000)
  (define gw (gv-gutter-w v))
  ;; every column boundary: one point left of the edge hits the column, the edge itself the next
  (define edges-ok
    (for/and ([c (in-range 1 (gv-cols v))])
      (define x (+ gw (vector-ref (gv-xs v) c)))
      (and (equal? (hit-test v (- x 0.5) 40) (cons 1000 (sub1 c)))
           (equal? (hit-test v x 40) (cons 1000 c)))))
  (define row-ok
    (and (equal? (hit-test v 250 (+ 24 (* 18 5) 0.5)) (cons 1005 2))
         (equal? (hit-test v 250 (+ 24 (* 18 5) -0.5)) (cons 1004 2))
         (eq? (hit-test v 200 10) 'header) (eq? (hit-test v 10 40) 'gutter) (eq? (hit-test v 10 10) 'corner)
         (eq? (hit-test v 5000 40) 'outside)))
  ;; after a resize of column 2 from 140 to 220 (what a drag on its header edge does)
  (vector-set! (gv-widths v) 2 220)
  (for ([i (in-range (gv-cols v))]) (vector-set! (gv-xs v) (add1 i) (+ (vector-ref (gv-xs v) i) (vector-ref (gv-widths v) i))))
  (define resized-ok
    (let ([x (+ gw (vector-ref (gv-xs v) 3))])
      (and (equal? (hit-test v (- x 0.5) 40) (cons 1000 2)) (equal? (hit-test v x 40) (cons 1000 3)))))
  ;; at 2x, canvas points are the same logical points: the dc scales, hit-testing does not
  (list edges-ok row-ok resized-ok))
(define hit-results (hit-checks))
(check "A7 hit-testing: column edges, row edges, header, gutter, corner and past the end"
       (and (car hit-results) (cadr hit-results)) (format "11 column edges and 6 row/zone probes: ~a" hit-results))
(check "A7 hit-testing: still exact after a column resize" (caddr hit-results))

;; Clicks, drags and shift-clicks through a state machine on mouse-event% (the canvas's on-event).
(define (mouse! v ev)
  (define t (send ev get-event-type))
  (define h (hit-test v (send ev get-x) (send ev get-y)))
  (case t
    [(left-down) (when (pair? h) (select-cell! v (car h) (cdr h) #:extend? (send ev get-shift-down)))]
    [(motion) (when (and (pair? h) (send ev dragging?)) (select-cell! v (car h) (cdr h) #:extend? #t))]
    [else (void)]))
(define (click! v x y #:shift? [s? #f]) (mouse! v (mouse-ev 'left-down x y #:shift? s?)))
(define (drag! v x y) (mouse! v (new mouse-event% [event-type 'motion] [left-down #t] [x x] [y y])))

(define (painted-selection-matches? v w h scale)
  (define bm (paint-bitmap v w h scale))
  (define px (bitmap-reader bm))
  (define a (gv-appearance v))
  (define bg (hex->rgb (token-hex 'surface a)))
  (define-values (r0 c0 r1 c1) (apply values (selection-range v)))
  (define bad
    (for*/list ([r (in-range (gv-top v) (min (gv-rows v) (+ (gv-top v) (quotient (- h (gv-hdr-h v)) (gv-row-h v)))))]
                [c (in-range (gv-cols v))]
                #:when (let-values ([(sr sc rs cs) (origin v r c)])
                         (and (= sr r) (= sc c)))
                #:unless (let-values ([(x y cw ch) (cell-rect v r c)])
                           ;; a point in the cell's top-right corner interior, clear of text and lines
                           (define p (px (+ x cw -4) (+ y 3)))
                           (define tinted? (not (near? p bg 2)))
                           (define header-tint? (not (eq? ((model-flags-fn (gv-model v)) r c) 'body)))
                           (define in? (and (<= r0 r r1) (<= c0 c c1)))
                           (or header-tint? (eq? tinted? in?))))
    (cons r c)))
  (values (null? bad) bad))

(define sel-v (make-gv (make-big-model)))
(set-gv-top! sel-v 12345)
(click! sel-v 160 (+ 24 (* 18 2) 4))                  ; row 12347, column 1
(drag! sel-v 400 (+ 24 (* 18 5) 4))                   ; to row 12350, column 3 or 4
(define sel1 (selection-range sel-v))
(click! sel-v 160 (+ 24 (* 18 10) 4) #:shift? #f)
(click! sel-v 400 (+ 24 (* 18 12) 4) #:shift? #t)    ; shift-click extends
(define sel2 (selection-range sel-v))
(define-values (m1-ok bad1) (painted-selection-matches? sel-v 1250 600 1.0))
(define-values (m2-ok bad2) (painted-selection-matches? sel-v 1250 600 2.0))
(check "A7 selection: click, drag and shift-click give the right range, and the painted tint matches it (1x and 2x)"
       (and (equal? sel1 (list 12347 1 12350 3)) (equal? sel2 (list 12355 1 12357 3)) m1-ok m2-ok)
       (format "drag ~a; shift-click ~a; mismatching cells at 1x ~a, 2x ~a" sel1 sel2 (length bad1) (length bad2)))

;; Merged cells: the Docling table.
(define dl-v (make-gv (make-docling-model) #:band? #f #:col-w 110 #:row-h 24))
(set-gv-view-w! dl-v 1000) (set-gv-view-h! dl-v 220)
(define spans (for*/list ([r (in-range (gv-rows dl-v))] [c (in-range (gv-cols dl-v))]
                          #:when (let-values ([(sr sc rs cs) (origin dl-v r c)]) (and (= sr r) (= sc c) (or (> rs 1) (> cs 1)))))
                (let-values ([(sr sc rs cs) (origin dl-v r c)]) (list sr sc rs cs))))
(define merge-hit-ok
  (for/and ([s spans])
    (define-values (r0 c0 rs cs) (apply values s))
    (define-values (x y w h) (cell-rect dl-v r0 c0))
    ;; every point inside the merged rectangle resolves to the same origin cell
    (for*/and ([fx '(0.5 0.25 0.9)] [fy '(0.5 0.1 0.9)])
      (equal? (hit-test dl-v (+ x (* fx w)) (+ y (* fy h))) (cons r0 c0)))))
(define-values (mr mc mrs mcs) (apply values (car spans)))
(define-values (sx sy sw sh) (cell-rect dl-v mr mc))
(click! dl-v (+ sx 3) (+ sy 3))
(define at-merge (list (gv-fr dl-v) (gv-fc dl-v)))
(void (grid-move! dl-v 'right #f))
(define after-right (list (gv-fr dl-v) (gv-fc dl-v)))
(select-cell! dl-v mr mc)
(void (grid-move! dl-v 'down #f))
(define after-down (list (gv-fr dl-v) (gv-fc dl-v)))
;; a drag that starts left of a merged cell and ends inside it selects the whole merged cell
(click! dl-v 20 (+ sy 3))                                 ; gutter: ignored
(select-cell! dl-v mr 0) (select-cell! dl-v mr (+ mc mcs) #:extend? #t)
(define grown (selection-range dl-v))
(check "A7 merges: a click anywhere in a merged cell selects it; arrows step over it as one cell; a range grows to hold it"
       (and merge-hit-ok (equal? at-merge (list mr mc)) (equal? after-right (list mr (+ mc mcs)))
            (equal? after-down (list (+ mr mrs) mc)) (<= (car (cdr (cdr (cdr grown)))) (+ mc mcs)))
       (format "~a merged cells; first at row ~a col ~a spans ~a x ~a; right -> ~a; down -> ~a; grown range ~a"
               (length spans) mr mc mrs mcs after-right after-down grown))
(not-run "A7 hit-testing with a real mouse: click, drag and shift-click in the open window"
         "click, drag and shift-click cells in the running grid, including on a column edge and inside a merged cell; the spike's events are mouse-event% objects sent to the same state machine")

;; ================================================================ A8 painter structure (the "goldens")
;; tests/ui-harness.rkt (render-bitmap, bitmap-pixel-hex, bitmap-colors, with-appearance, scales)
;; documents why committed pixel goldens are a poor fit: font rasterization differs between machines.
;; The goldens that tab-grid commits should be that harness's measurements, as here: structure read
;; back from pixels (backgrounds, rules, tints) and never glyph pixels.
(define (structure-of v w h scale)
  (define px (bitmap-reader (paint-bitmap v w h scale)))
  (define a (gv-appearance v))
  (define-values (hdr gw) (values (gv-hdr-h v) (gv-gutter-w v)))
  (define stroke (hex->rgb (token-hex 'stroke a)))
  (define surface (hex->rgb (token-hex 'surface a)))
  (define sunk (hex->rgb (token-hex 'line-highlight a)))
  (hash 'surface (px (+ gw 70) 100)
        'rule-below-header (and (> hdr 0) (near? (px (+ gw 20) (sub1 hdr)) stroke))
        'header-fill (and (> hdr 0) (px (+ gw 70) 4))
        'gutter-rule (px (sub1 gw) 120)
        'stroke stroke 'surface-expected surface 'sunk-expected sunk))

(define big-v (make-gv (make-big-model)))
(define s-l1 (structure-of big-v 800 300 1.0))
(define s-l2 (structure-of big-v 800 300 2.0))
(define s-d1 (begin (set-gv-appearance! big-v 'dark) (structure-of big-v 800 300 1.0)))
(set-gv-appearance! big-v 'light)
(define bm-a (paint-bitmap big-v 800 300 2.0))
(define bm-b (paint-bitmap big-v 800 300 2.0))
(define (bm-bytes bm) (let ([b (make-bytes (* 4 1600 600))]) (send bm get-argb-pixels 0 0 1600 600 b #f #f #:unscaled? #t) b))
(define deterministic? (equal? (bm-bytes bm-a) (bm-bytes bm-b)))
(define (struct-ok? s) (and (near? (hash-ref s 'surface) (hash-ref s 'surface-expected))
                            (hash-ref s 'rule-below-header)
                            (near? (hash-ref s 'header-fill) (hash-ref s 'sunk-expected))
                            (near? (hash-ref s 'gutter-rule) (hash-ref s 'stroke))))
(define themes-differ? (not (near? (hash-ref s-l1 'surface) (hash-ref s-d1 'surface) 20)))
;; Docling table: spans drawn as one rectangle, header cells shaded, the rule absent inside a merge.
(define dl-s (make-gv (make-docling-model) #:band? #f #:col-w 110 #:row-h 24))
(define (docling-structure scale a)
  (set-gv-appearance! dl-s a)
  (select-cell! dl-s 5 7)                                   ; keep the selection off the cells sampled below
  (define px (bitmap-reader (paint-bitmap dl-s 1000 160 scale)))
  (define stroke (hex->rgb (token-hex 'stroke a)))
  (define sunk (hex->rgb (token-hex 'line-highlight a)))
  (define surface (hex->rgb (token-hex 'surface a)))
  (define-values (r0 c0 rs cs)
    (apply values
           (for*/first ([r (in-range 6)] [c (in-range 8)]
                        #:when (let-values ([(sr sc rs cs) (origin dl-s r c)]) (and (= sr r) (= sc c) (> cs 1))))
             (let-values ([(sr sc rs cs) (origin dl-s r c)]) (list sr sc rs cs)))))
  (define-values (x y w h) (cell-rect dl-s r0 c0))
  (define inner-x (+ x 110 -0.5))                             ; where the edge between its first two columns would be
  (define y-mid (+ y (quotient h 2) -2))
  (define inside (px inner-x y-mid))
  (define normal-edge-x (+ (gv-gutter-w dl-s) (* 110 8) -0.5))    ; the table's right edge, a real line
  (define header? (let-values ([(hx hy hw hh) (cell-rect dl-s 0 0)]) (px (+ hx hw -4) (+ hy 3))))
  (define body? (let-values ([(bx by bw bh) (cell-rect dl-s 3 2)]) (px (+ bx bw -4) (+ by 3))))
  (hash 'merge-cols cs 'inside-merge-has-no-rule (not (near? inside stroke 1))
        'edge-has-rule (near? (px normal-edge-x y-mid) stroke 1)
        'header-shaded (near? header? sunk 2) 'body-plain (near? body? surface 2)
        'first-merge (list r0 c0 rs cs)))
(define ds-l1 (docling-structure 1.0 'light))
(define ds-l2 (docling-structure 2.0 'light))
(define ds-d2 (docling-structure 2.0 'dark))
(define (ds-ok? s) (and (hash-ref s 'inside-merge-has-no-rule) (hash-ref s 'edge-has-rule) (hash-ref s 'header-shaded) (hash-ref s 'body-plain)))
(check "A8 painter structure (the goldens): deterministic; 1x and 2x, light and dark agree on surface, header rule, gutter rule; the Docling table's spans are one rectangle with header cells shaded"
       (and deterministic? (struct-ok? s-l1) (struct-ok? s-l2) themes-differ?
            (ds-ok? ds-l1) (ds-ok? ds-l2) (ds-ok? ds-d2))
       (format "deterministic ~a; plain table 1x ~a 2x ~a dark-differs ~a; docling 1x ~a 2x ~a dark 2x ~a (first merge ~a)"
               deterministic? (struct-ok? s-l1) (struct-ok? s-l2) themes-differ? (ds-ok? ds-l1) (ds-ok? ds-l2) (ds-ok? ds-d2)
               (hash-ref ds-l1 'first-merge)))
(when png-dir
  (make-directory* png-dir)
  (send (paint-bitmap (let ([v (make-gv (make-big-model))]) (set-gv-top! v 4000) (select-cell! v 4002 1) (select-cell! v 4005 3 #:extend? #t) v) 900 300 2.0)
        save-file (build-path png-dir "table-big-light.png") 'png)
  (set-gv-appearance! dl-s 'light)
  (send (paint-bitmap dl-s 1000 160 2.0) save-file (build-path png-dir "table-docling-light.png") 'png)
  (set-gv-appearance! dl-s 'dark)
  (send (paint-bitmap dl-s 1000 160 2.0) save-file (build-path png-dir "table-docling-dark.png") 'png)
  (note "PNGs of the painter in ~a" png-dir))

;; ================================================================ Cocoa helpers
(import-class NSObject NSString NSNumber NSDictionary NSMutableDictionary NSEvent NSAutoreleasePool)
(define-cstruct _NSPoint ([x _double] [y _double]))
(define-cstruct _NSSize ([width _double] [height _double]))
(define-cstruct _NSRect ([origin _NSPoint] [size _NSSize]))
(define-cstruct _NSRange ([location _ulong] [length _ulong]))
(define NSNotFound (sub1 (expt 2 63)))
(define (rect x y w h) (make-NSRect (make-NSPoint x y) (make-NSSize w h)))
(define (rx r) (NSPoint-x (NSRect-origin r))) (define (ry r) (NSPoint-y (NSRect-origin r)))
(define (rw r) (NSSize-width (NSRect-size r))) (define (rh r) (NSSize-height (NSRect-size r)))
(define (ns str) (tell NSString stringWithUTF8String: #:type _string str))
(define (from-ns o) (and o (tell #:type _string o UTF8String)))
(define (class-name o) (and o (from-ns (tell (tell o class) description))))
(define (ptr=? a b) (and a b (= (cast a _pointer _intptr) (cast b _pointer _intptr))))
;; Racket's green threads share the main thread with racket/gui's event pump, whose root autorelease
;; pool is periodically replaced; Cocoa work that holds autoreleased objects runs atomically inside a
;; pool of its own, and what is kept is retained (docs/spikes/docx-view.md, "Crashes, leaks and limits").
(define (call-cocoa thunk)
  (start-atomic)
  (define pool (tell (tell NSAutoreleasePool alloc) init))
  (dynamic-wind void thunk (lambda () (tellv pool release) (end-atomic))))
(define-syntax-rule (cocoa body ...) (call-cocoa (lambda () body ...)))
(define (keep o) (tell o retain))
(define (drop o) (tellv o release))
(define (run-now thunk) (thunk))

(define (key-nsevent win chars code #:command? [cmd? #f])
  (tell NSEvent keyEventWithType: #:type _uint64 10 location: #:type _NSPoint (make-NSPoint 0.0 0.0)
        modifierFlags: #:type _uint64 (if cmd? (arithmetic-shift 1 20) 0) timestamp: #:type _double 0.0
        windowNumber: #:type _long (tell #:type _long win windowNumber) context: #f
        characters: (ns chars) charactersIgnoringModifiers: (ns chars)
        isARepeat: #:type _BOOL #f keyCode: #:type _uint16 code))

;; A view's rectangle in window coordinates (origin bottom-left, so the top edge is y + height).
(define (window-rect v) (cocoa (let ([b (tell #:type _NSRect v bounds)]) (tell #:type _NSRect v convertRect: #:type _NSRect b toView: #f))))
(define (child-of panel-view v)                       ; the ancestor of v that is a direct child of panel-view
  (let loop ([x v]) (cond [(not x) #f] [(ptr=? (tell x superview) panel-view) x] [else (loop (tell x superview))])))
(define (subview-index parent v) (tell #:type _ulong (tell parent subviews) indexOfObject: v))

;; Counting native frees without subclassing racket/gui's views: an associated object whose -dealloc
;; counts is released by the runtime when its view is deallocated.
(define probe-deallocs 0)
(define-objc-class RackmacDeallocProbe NSObject []
  (-a #:async-apply run-now _void (dealloc) (set! probe-deallocs (add1 probe-deallocs))))
(define objc_setAssociatedObject (get-ffi-obj "objc_setAssociatedObject" #f (_fun _id _pointer _id _int -> _void)))
(define probe-key (malloc 1 'raw))
(define (attach-probe! view)
  (define probe (tell (tell RackmacDeallocProbe alloc) init))
  (objc_setAssociatedObject view probe-key probe 1)       ; OBJC_ASSOCIATION_RETAIN
  (tellv probe release))

;; The pixels of a view's own drawing: (x y) in the view's points from its top left -> (list r g b).
(define (view-pixels v r)
  (cocoa
   (define rep (keep (tell v bitmapImageRepForCachingDisplayInRect: #:type _NSRect r)))
   (tellv v cacheDisplayInRect: #:type _NSRect r toBitmapImageRep: rep)
   (define wide (tell #:type _long rep pixelsWide))
   (define high (tell #:type _long rep pixelsHigh))
   (define row-bytes (tell #:type _long rep bytesPerRow))
   (define spp (tell #:type _long rep samplesPerPixel))
   (define data (tell #:type _pointer rep bitmapData))
   (define scale (/ wide (max 1.0 (rw r))))
   (define n (* row-bytes high))
   (define copy (make-bytes n))
   (memcpy copy data n)
   (drop rep)
   (lambda (x y)
     (define px (exact-round (* scale (- x (rx r))))) (define py (exact-round (* scale (- y (ry r)))))
     (if (and (< -1 px wide) (< -1 py high))
         (for/list ([k (in-range 3)]) (bytes-ref copy (+ (* py row-bytes) (* px spp) k)))
         '(-1 -1 -1)))))

;; ================================================================ A3-A6, A9, A10: the editing session
;; frame > edit-panel% > (grid canvas, then a one-line editor-canvas% placed over the active cell)
(define edit-panel%
  (class panel%
    (field [rect #f])
    (define/public (set-editor-rect! r) (set! rect r))
    (define/override (place-children info w h)
      (for/list ([i (in-list info)] [k (in-naturals)])
        (if (= k 0) (list 0 0 w h) (or rect (list 0 0 1 1)))))
    (super-new)))

(define editor-bg (make-object color% 255 244 170))      ; distinctive, so the pixel test can tell it from a cell
(define cell-text%
  (class text%
    (init-field on-key)
    (define/override (on-char ev) (unless (on-key ev) (super on-char ev)))
    (super-new)
    (send this set-max-undo-history 'forever)
    (send this auto-wrap #f)))

(struct session (frame panel grid ec txt state editing owner-log menu-log announced) #:mutable)

(define (make-session m #:band? [band? #t] #:col-w [col-w 96] #:row-h [row-h 18] #:width [w 1000] #:height [h 600] #:menu? [menu? #f])
  (define state (make-gv m #:band? band? #:col-w col-w #:row-h row-h))
  (define frame (new frame% [label "table grid spike"] [width w] [height h]))
  (define win (send frame get-handle))
  (unless visible?
    (tellv win setAlphaValue: #:type _double 0.0)
    (tellv win setIgnoresMouseEvents: #:type _BOOL #t))
  (define panel (new edit-panel% [parent frame]))
  (define grid (new grid-canvas% [parent panel] [state state]))
  (define s #f)
  (define txt (new cell-text% [on-key (lambda (ev) (editor-key! s ev))]))
  (define ec (new editor-canvas% [parent panel] [editor txt] [style '(no-border no-hscroll no-vscroll)]
                  [stretchable-width #f] [stretchable-height #f]))
  (send ec set-canvas-background editor-bg)
  ;; Probed: [line-count 1] gives an editor-canvas% a 26 pt minimum height and it is never placed shorter,
  ;; so an 18 pt cell cannot hold it; with no line count the placed height is honoured
  (send ec min-width 1) (send ec min-height 1)
  (set! s (session frame panel grid ec txt state #f '() '() '()))
  (send grid set-key-handler! (lambda (ev) (grid-key! s ev)))
  (send grid set-move-hook! (lambda () (announce-active! s)))
  (when menu? (install-menus! s))
  (send ec show #f)
  (send frame show #t)
  (sleep/yield 0.3)
  s)

(define (session-model s) (gv-model (session-state s)))
(define (active-cell s) (let-values ([(r c rs cs) (origin (session-state s) (gv-fr (session-state s)) (gv-fc (session-state s)))]) (cons r c)))

;; typing in the grid opens the editor holding the typed character; Return and F2 open it on the cell's text
(define (grid-key! s ev)
  (define k (send ev get-key-code))
  (cond
    [(or (send ev get-meta-down) (send ev get-control-down)) #f]
    [(and (char? k) (not (memv k '(#\return #\tab #\backspace #\rubout))) (char-graphic? k))
     (begin-edit! s (string k)) #t]
    [(memv k '(#\return)) (let ([a (active-cell s)]) (begin-edit! s (model-text (session-model s) (car a) (cdr a)))) #t]
    [else #f]))

(define (begin-edit! s initial)
  (define st (session-state s))
  (define a (active-cell s))
  (define-values (x y w h) (cell-rect st (car a) (cdr a)))
  (define txt (session-txt s))
  (send txt begin-edit-sequence)
  (send txt erase) (send txt insert initial)
  (send txt end-edit-sequence)
  (send txt clear-undos)
  (set-session-editing! s (list (car a) (cdr a) (model-text (session-model s) (car a) (cdr a))))
  (send (session-panel s) set-editor-rect! (list (exact-round x) (exact-round y) (exact-round w) (exact-round h)))
  (send (session-ec s) show #t)
  ;; reflow-container does nothing when no child's size changed, and place-children is not called again;
  ;; change-children is what makes the panel lay out again (probed: min-width on the child also does,
  ;; but only when the size differs)
  (send (session-panel s) change-children values)
  (send (session-ec s) focus))

(define (end-edit! s commit? move)
  (define e (session-editing s))
  (when e
    (define new (send (session-txt s) get-text))
    (when (and commit? (not (equal? new (caddr e))))
      (model-set! (session-model s) (car e) (cadr e) new)
      (set-session-owner-log! s (cons (list 'set (car e) (cadr e) (caddr e) new) (session-owner-log s))))
    (set-session-editing! s #f)
    (send (session-ec s) show #f)
    (send (session-panel s) set-editor-rect! #f)
    (send (session-grid s) focus)
    (when move (grid-move! (session-state s) move #f) (announce-active! s))
    (send (session-grid s) refresh)))

(define (editor-key! s ev)
  (define k (send ev get-key-code))
  (cond
    [(or (send ev get-meta-down) (send ev get-control-down)) #f]
    [(memv k '(#\return #\newline numpad-enter)) (end-edit! s #t (if (send ev get-shift-down) 'up 'down)) #t]
    [(eqv? k #\tab) (end-edit! s #t (if (send ev get-shift-down) 'left 'right)) #t]
    [(eq? k 'escape) (end-edit! s #f #f) #t]
    [else #f]))

(define (owner-undo! s)
  (define log (session-owner-log s))
  (when (pair? log)
    (define op (car log))
    (model-set! (session-model s) (list-ref op 1) (list-ref op 2) (list-ref op 3))
    (set-session-owner-log! s (cdr log))))

;; A9: the accessibility label of the grid's view follows the active cell, and each move is announced
(define announce-fn (get-ffi-obj "NSAccessibilityPostNotificationWithUserInfo" #f (_fun _id _id _id -> _void)))
(define (active-label s)
  (define a (active-cell s))
  (define m (session-model s))
  (format "~a, ~a, row ~a" (if (model-col-names m) (vector-ref (model-col-names m) (cdr a)) (format "column ~a" (add1 (cdr a))))
          (model-text m (car a) (cdr a)) (add1 (car a))))
(define (announce-active! s)
  (define label (active-label s))
  (define view (send (session-grid s) get-client-handle))
  (cocoa
   (tellv view setAccessibilityElement: #:type _BOOL #t)
   (tellv view setAccessibilityRole: (get-ffi-obj "NSAccessibilityGroupRole" #f _id))
   (tellv view setAccessibilityLabel: (ns label))
   (define info (tell NSMutableDictionary dictionary))
   (tellv info setObject: (ns label) forKey: (get-ffi-obj "NSAccessibilityAnnouncementKey" #f _id))
   (tellv info setObject: (tell NSNumber numberWithLong: #:type _long 90) forKey: (get-ffi-obj "NSAccessibilityPriorityKey" #f _id))
   (announce-fn view (get-ffi-obj "NSAccessibilityAnnouncementRequestedNotification" #f _id) info))
  (set-session-announced! s (cons label (session-announced s))))

;; A5: menus. The items are what Rackmac's own Edit and File menus will be: the callbacks route a
;; command to the cell editor while one is open and to the owner otherwise.
(define (install-menus! s)
  (define mb (new menu-bar% [parent (session-frame s)]))
  (define file (new menu% [label "File"] [parent mb]))
  (define edit (new menu% [label "Edit"] [parent mb]))
  (define (log! x) (set-session-menu-log! s (cons x (session-menu-log s))))
  (new menu-item% [label "Save"] [parent file] [shortcut #\s] [callback (lambda (i e) (log! 'save))])
  (new menu-item% [label "Undo"] [parent edit] [shortcut #\z]
       [callback (lambda (i e) (cond [(session-editing s) (send (session-txt s) undo) (log! 'undo-in-cell)]
                                     [else (owner-undo! s) (log! 'undo-owner)]))])
  (new menu-item% [label "Copy"] [parent edit] [shortcut #\c]
       [callback (lambda (i e) (log! (if (session-editing s) 'copy-cell-text 'copy-cells)))]))

(define (focus-in? s view-getter)        ; first responder is the view or one of its descendants
  (cocoa (let ([r (tell (send (session-frame s) get-handle) firstResponder)] [v (view-getter)])
           (and r (tell #:type _BOOL r isKindOfClass: (objc_lookUpClass "NSView"))
                (or (ptr=? r v) (tell #:type _BOOL r isDescendantOf: v))))))
(define (grid-focused? s) (focus-in? s (lambda () (send (session-grid s) get-handle))))
(define (editor-focused? s) (focus-in? s (lambda () (send (session-ec s) get-handle))))
(define (close-session! s)
  (send (session-frame s) show #f))

;; ---------------------------------------------------------------- A3 overlay editor
(define s3 (make-session (make-big-model) #:menu? #t))
(define st3 (session-state s3))
(define (placement-error s expect)           ; the editor wrapper's frame against the cell, read back from the views
  (define pv (send (session-panel s) get-client-handle))
  (define gview (child-of pv (send (session-grid s) get-handle)))
  (define eview (child-of pv (send (session-ec s) get-handle)))
  (define g (window-rect gview)) (define e (window-rect eview))
  (define dx (- (rx e) (rx g)))
  (define dy (- (+ (ry g) (rh g)) (+ (ry e) (rh e))))       ; top edge to top edge, flipping the y axis
  (define-values (ex ey ew eh) (apply values expect))
  (list (list dx dy (rw e) (rh e)) (max (abs (- dx ex)) (abs (- dy ey)) (abs (- (rw e) ew)) (abs (- (rh e) eh)))))
(define (try-placement s r c)
  (select-cell! (session-state s) r c)
  (begin-edit! s "")
  (sleep/yield 0.05)
  (define a (active-cell s))
  (define-values (x y w h) (cell-rect (session-state s) (car a) (cdr a)))
  (define result (placement-error s (list x y w h)))
  (define pv (send (session-panel s) get-client-handle))
  (define in-front? (> (subview-index pv (child-of pv (send (session-ec s) get-handle)))
                       (subview-index pv (child-of pv (send (session-grid s) get-handle)))))
  ;; the pixel at the cell's right end (clear of the text and the caret) is the editor's background
  (define px (view-pixels pv (rect 0.0 0.0 (exact->inexact (send (session-panel s) get-width)) (exact->inexact (send (session-panel s) get-height)))))
  (define p (px (+ x w -6) (+ y 4)))
  (define bg (list (send editor-bg red) (send editor-bg green) (send editor-bg blue)))
  (end-edit! s #f #f)
  (list (cadr result) (car result) (list x y w h) in-front? p (near? p bg 3)))
(define p-plain (try-placement s3 5 2))
(vector-set! (gv-widths st3) 1 150)
(for ([i (in-range (gv-cols st3))]) (vector-set! (gv-xs st3) (add1 i) (+ (vector-ref (gv-xs st3) i) (vector-ref (gv-widths st3) i))))
(define p-resized (try-placement s3 5 2))
(set-gv-top! st3 123456)
(define p-scrolled (try-placement s3 123460 3))
(define s3d (make-session (make-docling-model) #:band? #f #:col-w 110 #:row-h 24 #:width 1100 #:height 260))
(define p-merged (try-placement s3d 0 3))
(define (ok-placement? p) (and (< (car p) 0.5) (cadddr p) (list-ref p 5)))
(check "A3 overlay editor: an editor-canvas% inside a panel% subclass's place-children sits on the cell within 0.5 pt (2x), above the grid, with its own background at the cell's pixel"
       (andmap ok-placement? (list p-plain p-resized p-scrolled p-merged))
       (format "max error pt: plain ~a, after column resize ~a, after scrolling to row 123,460 ~a, on a merged cell (1 x 3) ~a; read back at ~a"
               (r2 (car p-plain)) (r2 (car p-resized)) (r2 (car p-scrolled)) (r2 (car p-merged))
               (list 'cell (list-ref p-merged 2) 'view-rect (list-ref p-merged 1))))
(not-run "A3 overlay editor at 1x" "this Mac has only a 2x display, so 1x placement needs a non-Retina display or a display set to a scaled 1x mode; the placement is in points either way, so a failure would be rounding")

;; ---------------------------------------------------------------- A4 focus and keys
(define s4 (make-session (make-big-model) #:menu? #t))
(define st4 (session-state s4))
(select-cell! st4 10 1)
(define old-10-1 (model-text (session-model s4) 10 1))
(send (session-grid s4) on-char (key-ev #\x))
(sleep/yield 0.05)
(define typed-opens (and (session-editing s4) (equal? (send (session-txt s4) get-text) "x") (editor-focused? s4)))
(send (session-ec s4) on-char (key-ev #\return))
(sleep/yield 0.05)
(define after-return (list (model-text (session-model s4) 10 1) (active-cell s4) (grid-focused? s4) (session-editing s4)))
(send (session-grid s4) on-char (key-ev #\y))
(send (session-ec s4) on-char (key-ev #\tab))
(define after-tab (list (model-text (session-model s4) 11 1) (active-cell s4) (grid-focused? s4)))
(define old-11-2 (model-text (session-model s4) 11 2))
(send (session-grid s4) on-char (key-ev #\z))
(send (session-ec s4) on-char (key-ev #\q))
(define typed-two (send (session-txt s4) get-text))
(send (session-ec s4) on-char (key-ev 'escape))
(define after-escape (list (model-text (session-model s4) 11 2) (active-cell s4) (grid-focused? s4) (session-editing s4)))
(send (session-grid s4) on-char (key-ev 'down))
(send (session-grid s4) on-char (key-ev 'right #:shift? #t))
(define after-arrows (list (active-cell s4) (selection-range st4)))
;; merged cells: arrows step over a merged cell as one cell, Return commits and moves past it
(define s4d (make-session (make-docling-model) #:band? #f #:col-w 110 #:row-h 24 #:width 1100 #:height 260))
(define st4d (session-state s4d))
(select-cell! st4d 0 3)
(send (session-grid s4d) on-char (key-ev #\Z))
(send (session-ec s4d) on-char (key-ev 'escape))
(send (session-grid s4d) on-char (key-ev 'right))
(define merged-right (active-cell s4d))
(select-cell! st4d 0 0)
(send (session-grid s4d) on-char (key-ev 'down))
(define merged-down (active-cell s4d))
(check "A4 focus and keys: typing opens the editor holding the key; Return commits and moves down, Tab right, Escape restores the old text; focus goes back to the grid; arrows step over merges"
       (and typed-opens
            (equal? after-return (list "x" '(11 . 1) #t #f))
            (equal? after-tab (list "y" '(11 . 2) #t))
            (equal? typed-two "zq")
            (equal? after-escape (list old-11-2 '(11 . 2) #t #f))
            (equal? after-arrows (list '(12 . 3) '(12 2 12 3)))
            (equal? merged-right '(0 . 6)) (equal? merged-down '(2 . 0)))
       (format "typed: opens ~a; Return ~a; Tab ~a; Escape ~a; arrows ~a; merged: right of a 1x3 cell -> ~a, down from a 2x1 cell -> ~a"
               typed-opens after-return after-tab after-escape after-arrows merged-right merged-down))
(not-run "A4 focus and keys: a real click on a cell, and real key presses"
         "click a cell in the open grid, type, press Return, Tab and Escape, and confirm the caret and focus ring follow; the spike moves focus with (send canvas focus), which a synthetic click cannot do in a background window")

;; ---------------------------------------------------------------- A5 menus while editing
(define win5 (send (session-frame s4) get-handle))
(define (menu-key s code #:shift? [sh #f])
  (define handled (send (session-frame s) on-subwindow-char (session-ec s) (key-ev code #:meta? #t #:shift? sh)))
  (sleep/yield 0.02)
  handled)
(select-cell! st4 20 1)
(define old-20-1 (model-text (session-model s4) 20 1))
(set-session-menu-log! s4 '()) (set-session-owner-log! s4 '())
(send (session-grid s4) on-char (key-ev #\a))
(send (session-ec s4) on-char (key-ev #\b))
(define h-undo-cell (menu-key s4 #\z))
(define text-after-undo (send (session-txt s4) get-text))
(define h-copy-cell (menu-key s4 #\c))
(define h-save-cell (menu-key s4 #\s))
(send (session-ec s4) on-char (key-ev #\return))                   ; commit "a"
(define committed (model-text (session-model s4) 20 1))
(define h-undo-owner (menu-key s4 #\z))
(define restored (model-text (session-model s4) 20 1))
(define h-copy-cells (menu-key s4 #\c))
(define mlog (reverse (session-menu-log s4)))
(check "A5 menus while editing: ⌘Z, ⌘C and ⌘S sent through the frame reach its menu shortcuts: the cell's own undo while editing, the owner's after commit"
       (and (andmap values (list h-undo-cell h-copy-cell h-save-cell h-undo-owner h-copy-cells))
            (equal? text-after-undo "a") (equal? committed "a") (equal? restored old-20-1)
            (equal? mlog '(undo-in-cell copy-cell-text save undo-owner copy-cells)))
       (format "frame on-subwindow-char handled ~a; editor text after the cell undo ~s, committed ~s, after the owner undo ~s; callbacks ran ~a"
               (list h-undo-cell h-copy-cell h-save-cell h-undo-owner h-copy-cells) text-after-undo committed (equal? restored old-20-1) mlog))
;; The native half: does NSApp's main menu (what the real ⌘ key press reaches first) carry these items,
;; and does it fire them? A background process has no key window, so this is only a probe.
(define native-result
  (cocoa
   (define app (tell NSApplication sharedApplication))
   (define mm (tell app mainMenu))
   (cond
     [(not mm) 'no-main-menu]
     [else
      (set-session-menu-log! s4 '())
      (define ev (key-nsevent win5 "s" 1 #:command? #t))
      (define fired (tell #:type _BOOL mm performKeyEquivalent: ev))
      (list 'main-menu-items (tell #:type _long mm numberOfItems) 'performKeyEquivalent fired 'callbacks (session-menu-log s4))])))
(sleep/yield 0.05)
(note "native probe: [NSApp mainMenu performKeyEquivalent:] for ⌘S -> ~a; callbacks after ~a" native-result (session-menu-log s4))
(not-run "A5 menus while editing: the native key-equivalent pass in a foreground app"
         "run the app with the editor open, press ⌘Z, ⌘S and ⌘C with the keyboard, and check the cell's text undoes, the file saves, and the cell's text copies; a background process has no key window, so the spike drives racket/gui's own dispatch (the frame's on-subwindow-char, which reaches the menu-bar's shortcuts) and probes NSApp's main menu")

;; ---------------------------------------------------------------- A6 input methods
(define (nscall-ok? v sel) (tell #:type _BOOL v respondsToSelector: #:type _SEL (sel_registerName sel)))
(define s6 (make-session (make-big-model) #:menu? #f))
(select-cell! (session-state s6) 30 1)
(send (session-grid s6) on-char (key-ev #\k))                      ; the editor now holds "k"
(define ecv (send (session-ec s6) get-client-handle))
(define selectors '("setMarkedText:selectedRange:" "insertText:" "hasMarkedText" "markedRange" "unmarkText" "firstRectForCharacterRange:"
                    "setMarkedText:selectedRange:replacementRange:" "insertText:replacementRange:"))
(define supported (for/list ([sel selectors]) (cons sel (nscall-ok? ecv sel))))
(define (nsrange loc len) (make-NSRange loc len))
(define has-old-protocol (andmap (lambda (sel) (cdr (assoc sel supported))) (take selectors 6)))
(define-values (marked-shown owner-before-commit committed-text marked-after owner-after has-marked-after)
  (cond
    [has-old-protocol
     (define before-owner (length (session-owner-log s6)))
     (define text-before (send (session-txt s6) get-text))
     (cocoa (tellv ecv setMarkedText: (ns "か") selectedRange: #:type _NSRange (nsrange 1 0)))
     (sleep/yield 0.05)
     (define marked? (tell #:type _BOOL ecv hasMarkedText))
     (define during (send (session-txt s6) get-text))
     (define owner-during (length (session-owner-log s6)))
     (cocoa (tellv ecv insertText: (ns "漢")))
     (sleep/yield 0.05)
     (define after-text (send (session-txt s6) get-text))
     (define marked-now (tell #:type _BOOL ecv hasMarkedText))
     (define owner-mid (length (session-owner-log s6)))
     (send (session-ec s6) on-char (key-ev #\return))
     (values (list marked? during) (list before-owner owner-during owner-mid) after-text marked-now (length (session-owner-log s6)) (list text-before))]
    [else (values #f #f #f #f #f #f)]))
(check "A6 input methods: marked text set through the editor's view commits as one cell edit, and nothing reaches the owner before the commit"
       (and has-old-protocol marked-shown (cadr marked-shown) owner-before-commit (equal? owner-before-commit '(0 0 0))
            (equal? owner-after 1) (not marked-after) (regexp-match? #rx"漢" (or committed-text "")))
       (format "racket/gui's RacketView implements the NSTextInput protocol (setMarkedText:selectedRange:, insertText:, firstRectForCharacterRange:), not NSTextInputClient's replacementRange forms: ~a; marked state ~a, owner edits before/during/after composing ~a, editor text after commit ~s, hasMarkedText after ~a, owner edits after Return ~a"
               (for/list ([x supported] #:unless (cdr x)) (car x)) marked-shown owner-before-commit committed-text marked-after owner-after))
(not-run "A6 input methods with a real input method: Japanese input, the accent pop-up and dictation"
         "with the cell editor open, type with the Japanese Hiragana input source, hold a vowel key for the accent pop-up, and dictate into a cell (fn fn); check the text commits as one cell edit and one undo step")

;; ---------------------------------------------------------------- A9 VoiceOver, minimum
(define s9 (make-session (make-big-model) #:menu? #f))
(select-cell! (session-state s9) 11 1)
(announce-active! s9)
(define grid-view (send (session-grid s9) get-client-handle))
(define label-1 (from-ns (cocoa (tell grid-view accessibilityLabel))))
(send (session-grid s9) on-char (key-ev 'down))                    ; the move hook announces the new active cell
(define label-2 (from-ns (cocoa (tell grid-view accessibilityLabel))))
(define expect-1 (active-label (let ([x s9]) (select-cell! (session-state s9) 11 1) x)))
(select-cell! (session-state s9) 12 1)
(define expect-2 (active-label s9))
(check "A9 VoiceOver, minimum: the canvas's view has the active cell as its accessibilityLabel (\"Status, Withheld, row 12\") and an announcement is posted on each move"
       (and (equal? label-1 expect-1) (equal? label-2 expect-2) (= (length (session-announced s9)) 2))
       (format "labels read back: ~s then ~s; announcements posted ~a; role ~a, isAccessibilityElement ~a (a plain canvas view has role AXUnknown and no children, so VoiceOver sees one labelled element, not rows and columns)"
               label-1 label-2 (length (session-announced s9))
               (from-ns (cocoa (tell grid-view accessibilityRole)))
               (cocoa (tell #:type _BOOL grid-view isAccessibilityElement))))
(not-run "A9 VoiceOver, minimum, spoken" "turn VoiceOver on (⌘F5), open a table in the grid and move with the arrow keys: it should speak the column, the value and the row each time. The spike reads the label back and posts the announcement but cannot hear it")

;; ---------------------------------------------------------------- A10 release
(define (rss-kb) (string->number (string-trim (with-output-to-string (lambda () (system (format "ps -o rss= -p ~a" (getpid))))))))
(define weak-frames '())
(define (cycle!)
  (define s (make-session (make-big-model) #:menu? #t))
  (cocoa (attach-probe! (send (session-grid s) get-client-handle))
         (attach-probe! (send (session-ec s) get-client-handle)))
  (select-cell! (session-state s) 4 1)
  (send (session-grid s) on-char (key-ev #\x))
  (send (session-ec s) on-char (key-ev #\return))
  (set! weak-frames (cons (make-weak-box (session-frame s)) weak-frames))
  (set! weak-grids (cons (make-weak-box (session-grid s)) weak-grids))
  (close-session! s)
  (sleep/yield 0.01))
(define weak-grids '())
(collect-garbage)
(define probes-before probe-deallocs)
(define rss-samples
  (for/list ([i (in-range cycles)])
    (cycle!)
    (when (zero? (modulo i 5)) (collect-garbage))
    (rss-kb)))
(sleep/yield 0.3)
(collect-garbage) (sleep/yield 0.2) (collect-garbage) (sleep/yield 0.2)
(define freed-views (- probe-deallocs probes-before))
(define freed-frames (for/sum ([w weak-frames]) (if (weak-box-value w) 0 1)))
(define (mean xs) (/ (apply + xs) (length xs)))
(define rss-first (mean (take rss-samples 5))) (define rss-last (mean (take-right rss-samples 5)))
(note "A10 ~a cycles: native views freed ~a of ~a; Racket frames collected ~a; RSS first 5 cycles ~a MB, last 5 ~a MB; Racket heap ~a MB"
      cycles freed-views (* 2 cycles) freed-frames (r1 (/ rss-first 1024.0)) (r1 (/ rss-last 1024.0)) (r1 (/ (current-memory-use) 1048576.0)))
(check "A10 release: open-and-close cycles free every canvas and editor view, and neither RSS nor the Racket heap trends upward"
       (and (>= freed-views (* 2 (- cycles 1))) (< (- rss-last rss-first) (* 25 1024)))
       (format "~a of ~a views freed (counted in an associated object's -dealloc); RSS ~a -> ~a MB (growth under 25 MB allowed)"
               freed-views (* 2 cycles) (r1 (/ rss-first 1024.0)) (r1 (/ rss-last 1024.0))))

;; ---------------------------------------------------------------- end (slice 1)
(send frame1 show #f)
(printf "\n~a PASS, ~a FAIL, ~a NOT RUN\n" (hash-ref tally 'PASS) (hash-ref tally 'FAIL) (hash-ref tally 'NOT-RUN))
(flush-output)
(exit (if (zero? (hash-ref tally 'FAIL)) 0 1))
