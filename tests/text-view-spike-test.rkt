#lang racket/base
;; The Phase 2 renderer spike (tools/text-view-spike/; docs/TEXT-ENGINE-DESIGN.md §6 and §8),
;; headless: criterion 4 (word wrap at the prose measure, and a `replace` decoration, a fold, that
;; the caret steps over) and criterion 6 (two views of one state, editing in one, the other
;; following), with the layout's own invariants. Criteria 1 and 2 are timings on a shown window:
;; tools/text-view-spike/bench.rkt.
(require "no-front.rkt")
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/gui/base racket/list racket/string "ui-harness.rkt"
         "../tools/text-view-spike/layout.rkt" "../tools/text-view-spike/view.rkt"
         "../rackmac/ui/gfx.rkt" "../rackmac/ui/tokens.rkt"
         (only-in "../rackmac/ui/layout.rkt" centered-inset prose-measure editor-inset-x)
         "../rackmac-text/main.rkt")

(define font view-font)
(define prose
  (string-append
   "The parties agree that the engagement begins on the date of this letter and continues until "
   "the matter is concluded or either party ends it by written notice. Fees are billed monthly.\n"
   "Short line.\n"
   "\n"
   (string-join (for/list ([i 60]) (format "word~a" i)) " ")))

(define (state-of str) (make-editor-state str #:extensions (list (history-extension) fold-extension)))
(define (fold-state s from to)
  (apply-transaction s (make-transaction s #:effects (list (effect fold-effect (cons from to))))))
(define (lay-of s wrap) (make-lay (editor-state-text s) (state-folds s) font #:wrap wrap))

;; every row of the document, from the top
(define (all-rows L) (rows-from L 0 100000))
(define (row-string L r)
  (apply string-append
         (for/list ([sg (row-segs r)])
           (if (eq? (seg-kind sg) 'fold) "[…]" (text-ref-string (lay-text L) (seg-from sg) (seg-to sg))))))

(test-case "a string's width is the sum of its characters' widths, so the width cache is exact"
  (define g (measure-gfx))
  (for ([s (list "The quick brown fox" "AVATAR To Ta Vo" "word and é 中 " "fi ffl —‘’")])
    (check-= (text-width g s font) (for/sum ([c s]) (text-width g (string c) font)) 0.001 s)))

;; ---- criterion 4: wrap at the prose measure ---------------------------------------------------

(test-case "criterion 4: prose wraps at the measure, centered by layout.rkt's centered-inset"
  (define-values (x-wide w-wide) (prose-wrap-width 1400 font prose-measure centered-inset))
  (define measure (* prose-measure (text-width (measure-gfx) "0" font)))
  (check-= w-wide measure 0.001 "a wide window wraps at the measure")
  (check-equal? x-wide (centered-inset 1400 measure) "and centers the column")
  (define-values (x-narrow w-narrow) (prose-wrap-width 400 font prose-measure centered-inset))
  (check-equal? x-narrow editor-inset-x "a narrow window keeps the normal inset")
  (check-= w-narrow (- 400 (* 2 editor-inset-x)) 0.001 "and wraps at the window less its insets")
  (define L (lay-of (state-of prose) w-wide))
  (define rows (all-rows L))
  (check-true (> (length rows) 4) "the long lines wrap")
  (for ([r rows])
    (define w (for/sum ([sg (row-segs r)]) (seg-w sg)))
    (define text (row-string L r))
    ;; a row fits, not counting the space it ends on (spaces hang past the edge)
    (check-true (<= (- w (if (string-suffix? text " ") (char-width L #\space) 0)) (+ w-wide 0.001))
                (format "row ~s fits: ~a > ~a" text w w-wide))
    (unless (row-hard? r)
      (check-true (string-suffix? text " ") (format "a soft break falls after a space: ~s" text)))))

(test-case "the rows cover the document exactly once, in order"
  (for ([wrap (list #f 300 120 30)])
    (define L (lay-of (state-of prose) wrap))
    (define rows (all-rows L))
    (check-equal? (row-start (car rows)) 0)
    (for ([a rows] [b (cdr rows)]) (check-equal? (row-next a) (row-start b)))
    (check-false (row-next (last rows)))
    (check-equal? (apply string-append
                         (for/list ([r rows])
                           (string-append (row-string L r) (if (and (row-hard? r) (row-next r)) "\n" ""))))
                  prose)))

(test-case "a word longer than the width breaks mid-word instead of looping"
  (define L (lay-of (state-of (make-string 500 #\x)) 100))
  (define rows (all-rows L))
  (check-true (> (length rows) 3))
  (for ([r rows]) (check-true (pair? (row-segs r)) "no empty row")))

(test-case "row-before steps back through a wrapped line and across line breaks"
  (define L (lay-of (state-of prose) 200))
  (define rows (all-rows L))
  (define cache (make-hash))
  (for ([a rows] [b (cdr rows)])
    (check-equal? (row-start (row-before L (row-start b) cache)) (row-start a)))
  (check-false (row-before L 0 cache)))

(test-case "row-pos-at inverts row-x-of on every row"
  (define L (lay-of (state-of prose) 300))
  (for ([r (all-rows L)])
    (define last (if (row-next r) (sub1 (row-next r)) (text-length (lay-text L))))
    (for ([p (in-range (row-start r) (add1 last))])
      (check-equal? (row-pos-at L r (row-x-of L r p)) p))))

(test-case "the row index carried through random edits agrees with one built afresh"
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed 535))
  (define words '("a" "the" "engagement" "x" "letter," "\n" "fee" "  " "conflicts" "\n\n"))
  (define (rand n) (parameterize ([current-pseudo-random-generator rng]) (random n)))
  (define (gen n) (apply string-append (for/list ([i n]) (string-append (list-ref words (rand (length words))) " "))))
  (for ([run 30])
    (define s0 (state-of (gen 300)))
    (define idx (make-row-index))
    (let loop ([s s0] [k 0])
      (when (< k 15)
        (define L (lay-of s 160))
        (define len (text-length (lay-text L)))
        ;; use the index (fills it), then check it against a fresh one at random places
        (for ([i 6])
          (define p (rand (add1 len)))
          (check-equal? (row-containing L p idx) (row-containing L p) (format "run ~a edit ~a pos ~a" run k p))
          (define r (row-containing L p))
          (check-equal? (row-before L (row-start r) idx) (row-before L (row-start r)) (format "before ~a" p)))
        (define from (if (zero? (rand 3)) len (rand (add1 len))))   ; a third at the very end
        (define to (min len (+ from (rand 6))))
        (define tr (make-transaction s #:changes (list (list from to (gen (rand 3))))))
        (row-index-map! idx (transaction-changes tr))
        (loop (apply-transaction s tr) (add1 k))))))

;; ---- criterion 4: a fold the caret steps over -------------------------------------------------

(define folded-text "Intro line\n## Section\nhidden one\nhidden two\n## Next\nend")
(define fold-from (+ (string-length "Intro line\n## Section")))          ; the break after the heading
(define fold-to (- (string-length folded-text) (string-length "\n## Next\nend")))

(test-case "criterion 4: a replace decoration draws as one placeholder and hides the lines it covers"
  (define s (fold-state (state-of folded-text) fold-from fold-to))
  (check-equal? (vector->list (state-folds s)) (list (cons fold-from fold-to)))
  (define L (lay-of s 400))
  (check-equal? (map (lambda (r) (row-string L r)) (all-rows L))
                '("Intro line" "## Section[…]" "## Next" "end")))

(test-case "criterion 4: the caret steps over a fold whole, both ways, and never lands inside it"
  (define s (fold-state (state-of folded-text) fold-from fold-to))
  (define L (lay-of s 400))
  (check-equal? (move-char L fold-from 1) fold-to "right from its start lands on its end")
  (check-equal? (move-char L fold-to -1) fold-from "left from its end lands on its start")
  (check-equal? (move-char L (sub1 fold-from) 1) fold-from)
  (check-equal? (move-char L (add1 fold-to) -1) fold-to)
  ;; walking the whole document right, then left, never stops inside the fold
  (define len (string-length folded-text))
  (define right (let loop ([p 0] [acc '()]) (if (= p len) (reverse (cons p acc)) (loop (move-char L p 1) (cons p acc)))))
  (define left (let loop ([p len] [acc '()]) (if (= p 0) (reverse (cons p acc)) (loop (move-char L p -1) (cons p acc)))))
  (for ([p (append right left)])
    (check-false (< fold-from p fold-to) (format "~a is inside the fold" p)))
  (check-equal? (length right) (- len (- fold-to fold-from) -2) "every other position is visited"))

(test-case "criterion 4: a fold maps through edits before it and inside the document's other lines"
  (define s0 (fold-state (state-of folded-text) fold-from fold-to))
  (define s1 (apply-transaction s0 (make-transaction s0 #:changes (list (list 0 0 "NEW ")))))
  (check-equal? (vector->list (state-folds s1)) (list (cons (+ 4 fold-from) (+ 4 fold-to))))
  (define L (lay-of s1 400))
  (check-equal? (row-string L (cadr (all-rows L))) "## Section[…]"))

(test-case "criterion 4: through the view: Right and Left keys step over the fold"
  (define d (make-shared-doc (fold-state (state-of folded-text) fold-from fold-to)))
  (define f (new frame% [label "spike"]))
  (define v (new text-view% [parent f] [doc d] [prose? #f] [fixed-size (cons 500 300)]))
  (send v set-caret! fold-from)
  (send v handle-key! 'right)
  (check-equal? (send v get-caret) fold-to)
  (send v handle-key! 'left)
  (check-equal? (send v get-caret) fold-from)
  (send v handle-key! 'down)
  (check-equal? (send v get-caret) (+ fold-to 1 (string-length "## Next"))
                "down from the folded heading goes to the next line, at the nearest x (its end)"))

;; ---- criterion 6: two views of one state ------------------------------------------------------

(define (render-view v w h)
  (render-bitmap w h (lambda (dc) (send v paint-to (->gfx dc) w h))))

(test-case "criterion 6: two views of one state: typing in one, the other shows it, each keeps its scroll"
  (define long (string-join (for/list ([i 200]) (format "Line ~a of the shared document." i)) "\n"))
  (define d (make-shared-doc (state-of long)))
  (define f (new frame% [label "spike"]))
  (define a (new text-view% [parent f] [doc d] [prose? #f] [fixed-size (cons 400 200)]))
  (define b (new text-view% [parent f] [doc d] [prose? #f] [fixed-size (cons 400 200)]))
  (send b scroll-by! (* 50 (lay-line-h (send b current-layout))))
  (define b-top (send b get-top))
  (check-true (> b-top 0) "b is scrolled down")
  (check-equal? (send a get-top) 0 "a is not")
  (define before-b (render-view b 400 200))
  ;; type at the top, in a: b's top line keeps its text, at its new offset
  (send a set-caret! 0)
  (for ([c "Hello "]) (send a handle-key! c))
  (check-true (string-prefix? (editor-state-string (shared-doc-state d)) "Hello Line 0"))
  (check-equal? (send b get-top) (+ b-top 6) "b's top moved with the text, so b still shows the same lines")
  (check-equal? (bitmap-colors (render-view b 400 200)) (bitmap-colors before-b) "b looks the same")
  ;; type inside b's view, in a: b draws the new text
  (send a set-caret! (+ b-top 6))
  (for ([c "XYZZY "]) (send a handle-key! c))
  (define top-row (car (send b visible-rows)))
  (check-equal? (row-string (send b current-layout) top-row) "XYZZY Line 50 of the shared document.")
  (check-not-equal? (bitmap-colors (render-view b 400 200)) (bitmap-colors before-b) "b repainted the edit")
  ;; and the other way: an edit in b reaches a
  (send b set-caret! 0)
  (send b handle-key! #\backspace)
  (send b handle-key! #\rubout)
  (check-true (string-prefix? (row-string (send a current-layout) (layout-row (send a current-layout) 0)) "ello Line 0"))
  (check-true (> (send a get-top) 0) "a scrolled itself to its caret, by line 50; b's scroll is b's own")
  (send a scroll-by! -100000)
  (check-equal? (send a get-top) 0)
  (check-equal? (row-string (send a current-layout) (car (send a visible-rows))) "ello Line 0 of the shared document."))

(test-case "the view paints on the surface token, with ink, at 1x and 2x"
  (define d (make-shared-doc (state-of prose)))
  (define v (new text-view% [parent (new frame% [label "spike"])] [doc d] [fixed-size (cons 900 300)]))
  (for ([scale scales])
    (define bm (render-bitmap 900 300 (lambda (dc) (send v paint-to (->gfx dc) 900 300)) #:scale scale))
    (write-tour-png! (format "text-view-spike-~ax" scale) bm)
    (check-equal? (dominant-color bm) (token-hex 'surface))
    (check-true (>= (ink-contrast bm (token-hex 'surface)) 4.5))))

(test-case "a frame made by moving the last one (a pure scroll) is pixel for pixel the frame drawn whole"
  (define long (string-join (for/list ([i 300]) (format "Line ~a: the engagement letter, its fees and its terms." i)) "\n"))
  (define (pixels img)
    (define s (send img get-backing-scale))
    (define pw (inexact->exact (ceiling (* s (send img get-width)))))
    (define ph (inexact->exact (ceiling (* s (send img get-height)))))
    (define buf (make-bytes (* 4 pw ph)))
    (send img get-argb-pixels 0 0 pw ph buf #f #f #:unscaled? #t)
    buf)
  (define f (new frame% [label "spike"]))
  (for ([scale '(1.0 2.0)])
    (define d (make-shared-doc (state-of long)))
    (define a (new text-view% [parent f] [doc d] [prose? #t] [fixed-size (cons 500 300)]))
    (define b (new text-view% [parent f] [doc d] [prose? #t] [fixed-size (cons 500 300)] [blit? #f]))
    (send a render-frame 500 300 scale)
    (for ([dy '(7 18 40 -25 -3 120 -200 1000 -100000)])
      (send a scroll-by! dy)
      (send b scroll-by! dy)
      (define pa (pixels (send a render-frame 500 300 scale)))
      (define pb (pixels (send b render-frame 500 300 scale)))
      (define row-bytes (* 4 (inexact->exact (* scale 500))))
      ;; the device rows that differ, so a failure says where
      ;; the frame is taller than the view (see render-frame): compare what the view shows
      (define bad (for/list ([y (in-range (inexact->exact (* scale 300)))]
                             #:unless (equal? (subbytes pa (* y row-bytes) (* (add1 y) row-bytes))
                                              (subbytes pb (* y row-bytes) (* (add1 y) row-bytes))))
                    y))
      (check-equal? bad '() (format "after scrolling ~a at ~ax: device rows that differ" dy scale)))))

(test-case "a frame after an edit, drawn as the last frame plus the rows that changed, is the frame drawn whole"
  (define text (string-join (for/list ([i 40]) (format "Clause ~a: the engagement letter, its fees and its terms." i)) "\n"))
  (define (pixels img)
    (define s (send img get-backing-scale))
    (define pw (inexact->exact (ceiling (* s (send img get-width)))))
    (define ph (inexact->exact (ceiling (* s (send img get-height)))))
    (define buf (make-bytes (* 4 pw ph)))
    (send img get-argb-pixels 0 0 pw ph buf #f #f #:unscaled? #t)
    buf)
  (define f (new frame% [label "spike"]))
  (for ([scale '(1.0 2.0)])
    (define d (make-shared-doc (state-of text)))
    (define a (new text-view% [parent f] [doc d] [prose? #t] [fixed-size (cons 500 300)]))
    (define b (new text-view% [parent f] [doc d] [prose? #t] [fixed-size (cons 500 300)] [blit? #f]))
    (define (len) (text-length (editor-state-text (shared-doc-state d))))
    (define (select! from to)
      (doc-dispatch! d (make-transaction (shared-doc-state d) #:selection (selection-single from to))))
    (define (delete! from to)
      (doc-dispatch! d (make-transaction (shared-doc-state d) #:changes (list (list from to ""))
                                         #:selection (selection-cursor from))))
    (define steps
      (list (cons "type at the end of the first row" (lambda () (send a set-caret! 40) (send a insert-string! "x")))
            (cons "type a word that wraps" (lambda () (send a insert-string! " and the retainer, payable monthly")))
            (cons "a new line" (lambda () (send a insert-string! "\n")))
            (cons "move the caret" (lambda () (send a handle-key! 'down) (send a handle-key! 'right)))
            (cons "select across rows" (lambda () (select! 30 160)))
            (cons "clear the selection" (lambda () (send a set-caret! 100)))
            (cons "join two lines" (lambda () (delete! 99 101)))
            (cons "scroll, then type" (lambda () (send a scroll-by! 23) (send b scroll-by! 23) (send a insert-string! "y")))
            (cons "delete to the end, so rows go" (lambda () (delete! 300 (len))))
            (cons "type at the end of the text" (lambda () (send a set-caret! (len)) (send a insert-string! "z")))))
    (send a render-frame 500 300 scale)
    (send b render-frame 500 300 scale)
    (for ([st (in-list steps)])
      ((cdr st))
      (define pa (pixels (send a render-frame 500 300 scale)))
      (define pb (pixels (send b render-frame 500 300 scale)))
      (define row-bytes (* 4 (inexact->exact (* scale 500))))
      (define bad (for/list ([y (in-range (inexact->exact (* scale 300)))]
                             #:unless (equal? (subbytes pa (* y row-bytes) (* (add1 y) row-bytes))
                                              (subbytes pb (* y row-bytes) (* (add1 y) row-bytes))))
                    y))
      (check-equal? bad '() (format "~a at ~ax: device rows that differ" (car st) scale))
      ;; and the frame was not simply drawn whole: one character typed draws its row (and the
      ;; caret's old row, here the same one)
      (when (equal? (car st) "type at the end of the text")
        (check-equal? (send a last-frame-kind) 1))
      (when (equal? (car st) "type at the end of the first row")
        (check-true (and (exact-integer? (send a last-frame-kind)) (<= (send a last-frame-kind) 2))))
      (check-equal? (send b last-frame-kind) 'whole))))
