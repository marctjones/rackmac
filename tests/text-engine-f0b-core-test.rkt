#lang racket/base
;; F0b (docs/TEXT-ENGINE-DESIGN.md §8, Phase 4, F0, "Draft briefs"): the core pieces the Wave F
;; features asked for. `line` decorations drawn by the view (a line-style's space above a row and its
;; label in the left margin, for F5); a gutter of line decorations whose kind the view draws just left
;; of the text and routes clicks to (F2's fold disclosure); a replace kind's or a gutter kind's click
;; returning effects, not only edits; and the text-style runs kept by mapping them through each edit,
;; equal to a sweep of every mark after random edits. Headless: views of a fixed size in a hidden frame.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require rackunit racket/class racket/draw racket/list racket/string
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view-core.rkt" "../rackmac/text-engine/view-rally.rkt"
         "../rackmac/text-engine/layout.rkt" "../rackmac/text-engine/view-kinds.rkt"
         "../rackmac/ext/markdown/md-engine-styles.rkt"
         "../rally/gfx.rkt" (only-in "../rackmac/ui/tokens.rkt" token)
         (only-in "../rackmac/text-engine/mark-style.rkt" make-mark-style)
         (only-in "../rackmac/ext/find/find-marks.rkt")   ; Find's 'match mark kind (not printed)
         "../rally/rally-text/main.rkt")

(define hidden #f)
(define font (engine-view-font #:size 15))

;; A field of line decorations for the tests, mapped through edits: line-add-effect adds one
;; (value: (cons pos spec)), line-clear-effect removes them all.
(define line-add-effect (effect-type 'test-line-add))
(define line-clear-effect (effect-type 'test-line-clear))
(define line-field
  (state-field 'test-lines
               #:init (lambda (s) (decoration-set))
               #:update (lambda (v tr s)
                          (for/fold ([v (decoration-set-map v (transaction-changes tr))]) ([e (transaction-effects tr)])
                            (cond [(effect-of? e line-add-effect)
                                   (decoration-set-add v (decoration-line (car (effect-value e)) (cdr (effect-value e))))]
                                  [(effect-of? e line-clear-effect) (decoration-set)]
                                  [else v])))))
(define line-provider (decoration-provider 'test-lines (lambda (s) (state-field-ref s line-field))))
(register-style-source! 'test-lines 'none)

(define (state-of str . lines)
  (define s (make-editor-state str #:extensions (list (history-extension) fold-extension line-field line-provider)))
  (if (null? lines)
      s
      (apply-transaction s (make-transaction s #:effects (for/list ([l (in-list lines)]) (effect line-add-effect l))))))
(define (view-of s #:w [w 600] #:h [h 400] #:prose? [prose? #f])
  (new text-view-rally% [parent hidden] [doc (make-shared-doc s)] [font font] [decorated? #t]
       [prose? prose?] [wrap? #t] [fixed-size (cons w h)]))
(define (rows v) (send v visible-rows 400))
(define (click! v x y)
  (send v on-event (new fake-mouse-event% [event-type 'left-down] [x x] [y y] [left-down #t]))
  (send v on-event (new fake-mouse-event% [event-type 'left-up] [x x] [y y])))
(define (state v) (shared-doc-state (send v get-doc)))
(define (text-of v) (text->string (editor-state-text (state v))))
(define (pixels img)
  (define w (send img get-width)) (define h (send img get-height))
  (define b (make-bytes (* 4 w h))) (send img get-argb-pixels 0 0 w h b) (values b w h))
;; how many pixels of role's color in the box x0..x1, y0..y1 of img
(define (count-in img role x0 y0 x1 y1)
  (define c (token role))
  (define-values (b w h) (pixels img))
  (for*/sum ([y (in-range (max 0 y0) (min h y1))] [x (in-range (max 0 x0) (min w x1))])
    (define i (* 4 (+ x (* y w))))
    (if (and (= (bytes-ref b (+ i 1)) (send c red)) (= (bytes-ref b (+ i 2)) (send c green)) (= (bytes-ref b (+ i 3)) (send c blue))) 1 0)))

;; how many pixels in the box are not the ground (ink of any color, anti-aliased text included)
(define (ink-in img x0 y0 x1 y1)
  (define c (token 'surface))
  (define-values (b w h) (pixels img))
  (for*/sum ([y (in-range (max 0 y0) (min h y1))] [x (in-range (max 0 x0) (min w x1))])
    (define i (* 4 (+ x (* y w))))
    (if (and (= (bytes-ref b (+ i 1)) (send c red)) (= (bytes-ref b (+ i 2)) (send c green)) (= (bytes-ref b (+ i 3)) (send c blue))) 0 1)))

(define text3 "First line\nSecond line\nThird line\n")
(define second (string-length "First line\n"))

;; ---- line-styles: space above, a label ---------------------------------------------------------

(test-case "a line-style's space above makes its line's first row taller, the text band lower"
  (define plain (view-of (state-of text3)))
  (define v (view-of (state-of text3 (cons (+ second 3) (line-style 1.0 #f #f)))))
  (define lh (lay-line-h (send v current-layout)))
  (define rs (rows v))
  (check-equal? (map row-h rs) (list lh (* 2 lh) lh lh) "only the second line's row, by one line height")
  (check-equal? (row-above (cadr rs)) lh)
  (check-equal? (map row-start rs) (map row-start (rows plain)) "the rows break where they did")
  ;; a click in the space above lands on the row, a click on its text where it is drawn
  (define y-band (+ 12 lh lh (quotient lh 2)))           ; pad-y 12, the first row, the space
  (check-equal? (send v position-at 2000 y-band) (+ second (string-length "Second line")))
  ;; the selection over the second line is drawn in its band, not in the space above it
  (send v set-selection! second (+ second 6))
  (define img (send v render-frame 600 400 1.0))
  (check-equal? (count-in img 'selection 0 (+ 12 lh) 600 (+ 12 lh lh)) 0 "nothing selected in the space")
  (check-true (> (count-in img 'selection 0 (+ 12 lh lh) 600 (+ 12 lh lh lh)) 100) "the band is selected"))


(test-case "several line-styles on a line: the most space, every label; a row that is not a line's first gets none"
  (define long (string-append (make-string 200 #\x) "\nshort\n"))
  (define v (view-of (state-of long (cons 5 (line-style 0.5 "Paragraph" #f)) (cons 9 (line-style 1.0 "Body" 'accent)))
                     #:w 400))
  (define lh (lay-line-h (send v current-layout)))
  (define rs (rows v))
  (check-equal? (row-above (car rs)) lh)
  (check-true (> (length rs) 3) "the long line wraps")
  (check-equal? (row-above (cadr rs)) 0 "its second row has no space above")
  (check-equal? (length (row-lines (car rs))) 2)
  (check-equal? (row-lines (cadr rs)) '()))

(test-case "a label is drawn in the left margin, and the text moves right only when the inset cannot hold it"
  (define s0 (state-of text3))
  (define s1 (state-of text3 (cons second (line-style #f "Section header" #f))))
  (define v0 (view-of s0)) (define v1 (view-of s1))
  (check-true (> (send v1 get-x-inset) (send v0 get-x-inset)) "the plain inset is too small: the text moves")
  (define lw (let-values ([(gw lw) (line-margins (state-line-decorations s1) font)]) lw))
  (check-true (> lw 50))
  (check-true (>= (send v1 get-x-inset) (+ lw (* 2 margin-gap))))
  (define lh (lay-line-h (send v1 current-layout)))
  (define img (send v1 render-frame 600 400 1.0))
  (check-true (> (ink-in img 0 (+ 12 lh) (- (send v1 get-x-inset) 2) (+ 12 lh lh)) 100) "the label's ink, left of the text")
  (check-equal? (ink-in img 0 12 (- (send v1 get-x-inset) 2) (+ 12 lh)) 0 "no label on the first line")
  ;; centered prose has room: the text stays where it was
  (define p0 (view-of s0 #:w 1400 #:prose? #t)) (define p1 (view-of s1 #:w 1400 #:prose? #t))
  (check-equal? (send p1 get-x-inset) (send p0 get-x-inset)))

(test-case "Print and Export as PDF draw the space above and the labels too"
  (define s (state-of (string-join (for/list ([i 30]) (format "Line ~a" i)) "\n")
                      (cons 0 (line-style 2.0 "Title" #f))))
  (define (pages h)
    (paint-state-pages! s (new bitmap-dc% [bitmap (make-bitmap 10 10)]) #:font font #:width 612 #:height h #:margin 72 #:decorated? #t))
  (define plain (state-of (string-join (for/list ([i 30]) (format "Line ~a" i)) "\n")))
  (define (pages-plain h)
    (paint-state-pages! plain (new bitmap-dc% [bitmap (make-bitmap 10 10)]) #:font font #:width 612 #:height h #:margin 72 #:decorated? #t))
  (define lh (lay-line-h (make-lay (editor-state-text plain) (vector) font)))
  ;; a page that holds exactly 10 rows: the space above takes two of them on the first
  (define h (+ 144 (* 10 lh)))
  (check-equal? (pages-plain h) 3)
  (check-equal? (pages h) 4))

;; ---- the gutter --------------------------------------------------------------------------------

(define gutter-clicks '())
(register-gutter-kind! 'test-disclosure
                       #:width (lambda (spec f) 14)
                       #:draw (lambda (g spec x y w h ctx) (fill-rect! g (token 'accent) x y w h))
                       #:click (lambda (spec pos s)
                                 (set! gutter-clicks (cons pos gutter-clicks))
                                 (case (cadr spec)
                                   [(fold)                          ; effects only: fold the rest of the line
                                    (list (effect fold-effect (cons (+ pos 5) (text-line-end (editor-state-text s) (text-offset->line (editor-state-text s) pos)))))]
                                   [(edit) (list (list pos pos "> ") (effect line-clear-effect #t))]
                                   [(transaction) (make-transaction s #:selection (selection-cursor pos))]
                                   [else #f])))

(define (gutter-xy v line-pos)
  ;; the middle of the gutter column on the row starting at line-pos
  (define L (send v current-layout))
  (define y (let loop ([rs (rows v)] [y 12])
              (if (= (row-start (car rs)) line-pos) (+ y (row-above (car rs)) (quotient (row-text-h (car rs)) 2)) (loop (cdr rs) (+ y (row-h (car rs)))))))
  (values (- (send v get-x-inset) margin-gap 7) y))

(test-case "a gutter kind is drawn just left of the text on its line's first row"
  (define v (view-of (state-of text3 (cons (+ second 2) (list 'test-disclosure 'fold)))))
  (define lh (lay-line-h (send v current-layout)))
  (define xi (send v get-x-inset))
  (check-true (>= xi (+ 14 (* 2 margin-gap))) "the gutter fits in the inset")
  (define img (send v render-frame 600 400 1.0))
  (check-equal? (count-in img 'accent (- xi margin-gap 14) (+ 12 lh) (- xi margin-gap) (+ 12 lh lh)) (* 14 lh) "filled, the band's height")
  (check-equal? (count-in img 'accent 0 12 xi (+ 12 lh)) 0 "nothing on the first line")
  (define-values (gx gy) (gutter-xy v second))
  (define-values (sp pos) (send v gutter-at gx gy))
  (check-equal? sp '(test-disclosure fold))
  (check-equal? pos second "the line's start")
  (define-values (sp2 pos2) (send v gutter-at (+ xi 5) gy))
  (check-false sp2 "on the text: not the gutter"))

(test-case "a gutter click whose result is effects: applied, no text changed, no undo step, the caret stays"
  (define v (view-of (state-of text3 (cons (+ second 2) (list 'test-disclosure 'fold)))))
  (send v set-caret! 3)
  (define-values (gx gy) (gutter-xy v second))
  (set! gutter-clicks '())
  (click! v gx gy)
  (check-equal? gutter-clicks (list second))
  (check-equal? (text-of v) text3)
  (check-equal? (vector->list (state-folds (state v))) (list (cons (+ second 5) (+ second 11))) "folded")
  (check-equal? (send v get-caret) 3 "the caret did not move")
  (check-false (history-can-undo? (state-history (state v))) "effects alone are no undo step"))

(test-case "a gutter click with edits and effects: one undo step; a transaction is dispatched as it is"
  (define v (view-of (state-of text3 (cons second (list 'test-disclosure 'edit)))))
  (define-values (gx gy) (gutter-xy v second))
  (click! v gx gy)
  (check-equal? (text-of v) (string-append "First line\n> Second line\nThird line\n"))
  (check-equal? (vector-length (state-line-decorations (state v))) 0 "the effect cleared the field")
  (send v undo!)
  (check-equal? (text-of v) text3 "one undo step")
  (define v2 (view-of (state-of text3 (cons second (list 'test-disclosure 'transaction)))))
  (define-values (x2 y2) (gutter-xy v2 second))
  (send v2 set-caret! 0)
  (click! v2 x2 y2)
  (check-equal? (send v2 get-caret) second "the kind's own transaction"))

;; ---- a replace kind's click returning effects ------------------------------------------------------

(define chip-add-effect (effect-type 'test-chip-add))
(register-replace-kind! 'test-chip
                        #:width (lambda (spec f) 30)
                        #:draw (lambda (g spec x y w h ctx) (fill-rect! g (token 'accent) x y w h))
                        #:click (lambda (spec from to s) (list (effect line-add-effect (cons from (line-style 1.0 "Opened" #f))))))
(define chip-field
  (state-field 'test-chips #:init (lambda (s) (decoration-set (list (decoration-replace 6 10 '(test-chip)))))
               #:update (lambda (v tr s) (decoration-set-map v (transaction-changes tr)))))

(test-case "a replace kind's click may return effects: no edit, no undo step"
  (define s (make-editor-state text3 #:extensions (list (history-extension) fold-extension line-field line-provider
                                                        chip-field (decoration-provider 'test-chips (lambda (s) (state-field-ref s chip-field))))))
  (register-style-source! 'test-chips 'none)
  (define v (view-of s))
  (define L (send v current-layout))
  (define seg (for/first ([sg (in-list (row-segs (car (rows v))))] #:when (eq? (seg-kind sg) 'fold)) sg))
  (check-true (and seg #t))
  (check-true (send v click-replace! seg))
  (check-equal? (text-of v) text3)
  (check-equal? (vector-length (state-line-decorations (state v))) 1 "the effect applied")
  (check-false (history-can-undo? (state-history (state v)))))

;; ---- the text-style runs, kept -------------------------------------------------------------------

;; Markdown's heading styles (md-engine-styles.rkt, a line field: 'lines) after random edits: the
;; runs kept by mapping equal a sweep of every mark, in the view and in text-style-runs-update.
(test-case "the runs kept through random edits equal a sweep of every mark"
  (define words '("# " "## " "Heading" "\n" "text " "### x\n" "#" " " "\n\n" "word" "**" "*" "`" "**b**" "_i_" "[l](u)"))
  (for ([seed (in-range 6)])
    (random-seed (+ 17 seed))
    (define d (make-shared-doc (make-engine-state "# Title\n\nBody text.\n\n## Part\nmore\n" #:kind 'markdown)))
    (define v (new text-view-rally% [parent hidden] [doc d] [font font] [decorated? #t] [fixed-size (cons 600 400)]))
    (send v current-layout)
    (for ([i (in-range 120)])
      (define s (shared-doc-state d))
      (define len (editor-state-length s))
      (define a (random (add1 len)))
      (define b (min len (+ a (if (zero? (random 3)) (random 6) 0))))
      (doc-dispatch! d (make-transaction s #:changes (list (list a b (list-ref words (random (length words)))))))
      (when (zero? (random 4)) (send v current-layout))        ; sometimes a frame between edits, sometimes not
      (check-equal? (send v current-text-styles) (text-style-runs->vector (state-text-styles (shared-doc-state d)))
                    (format "seed ~a, edit ~a" seed i))
      ;; and the rows its kept row index gives are a fresh view's
      (when (zero? (modulo i 10))
        (define fresh (new text-view-rally% [parent hidden] [doc (make-shared-doc (shared-doc-state d))] [font font]
                           [decorated? #t] [fixed-size (cons 600 400)]))
        ;; both scrolled the same way: to the top, then to the end (the rows found back from it)
        (for ([w (list v fresh)])
          (send w set-caret! 0) (send w show-caret!)
          (send w set-caret! (editor-state-length (shared-doc-state d))) (send w show-caret!))
        (check-equal? (map row-start (send v visible-rows 400)) (map row-start (send fresh visible-rows 400))
                      (format "rows, seed ~a, edit ~a" seed i))
        (send fresh detach!)))))

(test-case "a provider that says where it restyled is swept only there; one that says nothing, whole"
  (define style (text-style 1.5 #t #f #f #f))
  (define mark-effect (effect-type 'test-style-mark))
  (define (field name) (state-field name #:init (lambda (s) (decoration-set))
                                    #:update (lambda (v tr s)
                                               (for/fold ([v (decoration-set-map v (transaction-changes tr))]) ([e (transaction-effects tr)] #:when (effect-of? e mark-effect))
                                                 (decoration-set-add v (decoration-mark (car (effect-value e)) (cdr (effect-value e)) style))))))
  (define fa (field 'test-said)) (define fb (field 'test-unsaid))
  (define said '())
  (register-style-source! 'test-said (lambda (old new tr)
                                       (for/list ([e (transaction-effects tr)] #:when (effect-of? e mark-effect))
                                         (set! said (cons (effect-value e) said))
                                         (effect-value e))))
  (define (make f name) (make-editor-state "one two three four five" #:extensions (list f (decoration-provider name (lambda (s) (state-field-ref s f))))))
  (define s0 (make fa 'test-said))
  (define runs0 (state-text-styles s0))
  (define tr (make-transaction s0 #:effects (list (effect mark-effect (cons 4 7)))))
  (define s1 (apply-transaction s0 tr))
  (define-values (r1 where) (text-style-runs-update runs0 s0 s1 tr))
  (check-equal? where '((4 . 7)))
  (check-equal? (text-style-runs->vector r1) (text-style-runs->vector (state-text-styles s1)))
  (check-equal? (text-style-runs->vector r1) (vector (vector 4 7 style)))
  (define u0 (make fb 'test-unsaid))
  (define utr (make-transaction u0 #:effects (list (effect mark-effect (cons 0 3)))))
  (define u1 (apply-transaction u0 utr))
  (define-values (ru wu) (text-style-runs-update (state-text-styles u0) u0 u1 utr))
  (check-equal? wu 'all)
  (check-equal? (text-style-runs->vector ru) (vector (vector 0 3 style))))

(test-case "typing in prose keeps the row index: nothing is swept but the line typed in"
  (define d (make-shared-doc (make-engine-state (string-append "# Title\n\n" (string-join (for/list ([i 40]) (format "Paragraph ~a." i)) "\n\n")) #:kind 'markdown)))
  (define v (new text-view-rally% [parent hidden] [doc d] [font font] [decorated? #t] [fixed-size (cons 600 400)]))
  (send v current-layout)
  (define s (shared-doc-state d))
  (define-values (r where) (text-style-runs-update (state-text-styles s) s
                                                   (apply-transaction s (make-transaction s #:changes (list (list 20 20 "x"))))
                                                   (make-transaction s #:changes (list (list 20 20 "x")))))
  (check-true (list? where) "kept, not swept")
  (check-equal? (length where) 1 "the one line typed in"))

(test-case "the gutter is the screen's: Print draws the labels, not the gutter"
  (define s (state-of text3 (cons second (list 'test-disclosure 'fold)) (cons second (line-style #f "Label" #f))))
  (define bm (make-bitmap 612 300))
  (define dc (new bitmap-dc% [bitmap bm]))
  (send dc set-background (token 'surface)) (send dc clear)
  (check-equal? (paint-state-pages! s dc #:font font #:width 612 #:height 300 #:margin 72 #:decorated? #t) 1)
  (check-equal? (count-in bm 'accent 0 0 612 300) 0 "no gutter on paper")
  (check-true (> (ink-in bm 0 72 70 140) 50) "the label, in the left margin"))

;; ---- the hover route and the pointer's cursor (F3) ----
(define (move! v x y #:meta? [meta? #f])
  (send v on-event (new fake-mouse-event% [event-type 'motion] [x x] [y y] [meta-down meta?])))

(test-case "the hover handler hears the position under the pointer and the keys held, and sets the cursor"
  (define heard '())
  (define h (lambda (view pos mods)
                             (set! heard (cons (cons pos mods) heard))
                             (cond [(and pos (memq 'command mods)) 'hand]
                                   [(and pos (< pos 3)) 'arrow]
                                   [else #f])))
  (add-view-hover-handler! h)
  (define v (view-of (state-of text3)))
  (define lh (lay-line-h (send v current-layout)))
  (define xi (send v get-x-inset))
  (check-eq? (send v get-pointer-cursor) 'ibeam "the I-beam to start")
  (move! v (+ xi 1) (+ 12 (quotient lh 2)))
  (check-equal? (car heard) '(0) "position 0, no keys")
  (check-eq? (send v get-pointer-cursor) 'arrow)
  (move! v (+ xi 60) (+ 12 lh (quotient lh 2)) #:meta? #t)
  (check-true (> (caar heard) second) "on the second line")
  (check-equal? (cdar heard) '(command))
  (check-eq? (send v get-pointer-cursor) 'hand)
  ;; Command released with the pointer still: asked again, with no keys
  (send v on-char (new fake-key-event% [key-code 'release]))
  (check-equal? (cdar heard) '())
  (check-eq? (send v get-pointer-cursor) 'ibeam)
  ;; not while dragging a selection
  (define n (length heard))
  (send v on-event (new fake-mouse-event% [event-type 'left-down] [x (+ xi 1)] [y 20] [left-down #t]))
  (send v on-event (new fake-mouse-event% [event-type 'motion] [x (+ xi 40)] [y 20] [left-down #t]))
  (check-equal? (length heard) n "a drag is not a hover")
  (send v on-event (new fake-mouse-event% [event-type 'left-up] [x (+ xi 40)] [y 20]))
  (send v on-event (new fake-mouse-event% [event-type 'leave] [x -1] [y -1]))
  (check-equal? (car heard) '(#f) "left the view: #f")
  (check-eq? (send v get-pointer-cursor) 'ibeam)
  ;; a plain view never asks
  (define p (new text-view-rally% [parent hidden] [doc (make-shared-doc (state-of text3))] [font font] [fixed-size (cons 600 400)]))
  (define m (length heard))
  (move! p 40 20)
  (check-equal? (length heard) m "only decorated views")
  (remove-view-hover-handler! h))

(test-case "over the gutter the pointer is an arrow"
  (define v (view-of (state-of text3 (cons (+ second 2) (list 'test-disclosure 'fold)))))
  (define-values (gx gy) (gutter-xy v second))
  (move! v gx gy)
  (check-eq? (send v get-pointer-cursor) 'arrow)
  (move! v (+ (send v get-x-inset) 5) gy)
  (check-eq? (send v get-pointer-cursor) 'ibeam)
  ;; F3's and F2's hover handlers stay added (#571), so the view polls Command while the pointer is in
  ;; it: leave, or the poll keeps Racket from exiting
  (send v on-event (new fake-mouse-event% [event-type 'leave] [x -1] [y -1])))

(test-case "a provider declared marks-only is not gathered for replaces, widgets or lines; others are, once per set"
  (define e (effect-type 'test-kinds-add))
  (define (field name) (state-field name #:init (lambda (s) (decoration-set))
                                    #:update (lambda (v tr s)
                                               (for/fold ([v (decoration-set-map v (transaction-changes tr))])
                                                         ([x (transaction-effects tr)] #:when (effect-of? x e))
                                                 (decoration-set-add v (effect-value x))))))
  (define fm (field 'test-marks-only)) (define fa (field 'test-any-kinds))
  (register-style-source! 'test-marks-only 'none #:kinds '(mark))
  (register-style-source! 'test-any-kinds 'none)
  (define s0 (make-editor-state "one two three\nfour five"
                                #:extensions (list fm (decoration-provider 'test-marks-only (lambda (s) (state-field-ref s fm)))
                                                   fa (decoration-provider 'test-any-kinds (lambda (s) (state-field-ref s fa))))))
  ;; the same decorations in both: only the undeclared provider's count
  (define ds (list (decoration-replace 0 3 'fold) (decoration-widget 4 'test-w) (decoration-line 14 (line-style 1 #f #f))))
  (define s1 (for/fold ([s s0]) ([d (in-list ds)])
               (apply-transaction s (make-transaction s #:effects (list (effect e d))))))
  (define-values (folds specs) (state-replaces s1))
  (check-equal? folds (vector '(0 . 3)) "the marks-only provider's replace is not gathered")
  (check-equal? (state-widgets s1) (vector (vector 4 'test-w)))
  (check-equal? (vector-length (state-line-decorations s1)) 1)
  (define-values (folds2 specs2) (state-replaces s1))
  (check-equal? folds2 folds "gathered again from the cache: the same"))

(test-case "a 'strike mark-style draws a line through the text's middle, not under it"
  (define (marked style)
    (define f (state-field 'test-strike #:init (lambda (s) (decoration-set (list (decoration-mark 0 5 style))))
                           #:update (lambda (v tr s) (decoration-set-map v (transaction-changes tr)))))
    (view-of (make-editor-state text3 #:extensions (list f (decoration-provider 'test-strike (lambda (s) (state-field-ref s f)))))))
  (define (lines-of v)
    (define img (send v render-frame 600 400 1.0))
    (define xi (send v get-x-inset))
    (for/list ([y (in-range 0 60)] #:when (> (count-in img 'error xi y (+ xi 40) (add1 y)) 20)) y))
  (define v (marked (make-mark-style #:underline 'strike #:underline-color 'error)))
  (define lh (lay-line-h (send v current-layout)))
  (define strike (lines-of v))
  (define under (lines-of (marked (make-mark-style #:underline 'straight #:underline-color 'error))))
  (check-equal? (length strike) 1 "one line, 1 px")
  (check-equal? (length under) 1)
  (check-true (< (car strike) (- (car under) 4)) "well above the underline")
  (check-true (> (car strike) (+ 12 (quotient lh 4))) "below the text's top"))

(test-case "Print draws a mark-style's strike and wash, not Find's matches"
  (define (printed spec)
    (define f (state-field 'test-printed-mark #:init (lambda (s) (decoration-set (list (decoration-mark 0 5 spec))))
                           #:update (lambda (v tr s) (decoration-set-map v (transaction-changes tr)))))
    (define s (make-editor-state text3 #:extensions (list f (decoration-provider 'test-printed-mark (lambda (s) (state-field-ref s f))))))
    (define bm (make-bitmap 612 400))   ; one page: a bitmap-dc% keeps a page drawn under the next
    (define dc (new bitmap-dc% [bitmap bm]))
    (send dc set-background (token 'surface)) (send dc clear)
    (check-equal? (paint-state-pages! s dc #:font font #:width 612 #:height 400 #:margin 72 #:decorated? #t) 1)
    bm)
  (check-true (> (count-in (printed (make-mark-style #:underline 'strike #:underline-color 'error)) 'error 72 72 200 110) 20) "the strike prints")
  (check-true (> (count-in (printed (make-mark-style #:background 'match)) 'match 72 72 200 110) 100) "a wash prints")
  (check-equal? (count-in (printed 'match) 'match 72 72 200 110) 0 "Find's match does not"))
