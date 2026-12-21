#lang racket/base
;; Wave F, piece F0 (docs/TEXT-ENGINE-DESIGN.md §8, "Phase 4, F0"): the engine's view draws `replace`
;; decorations by their kind, widgets below their row, and text in several sizes on one page; a
;; replaced range is one unit to the caret, the selection, hit-testing and Find; a checkbox's click is
;; one undo step; the decorated view's frames made by moving or patching the last one equal frames
;; drawn whole. Headless: views of a fixed size in a hidden frame, driven through their methods. Then
;; a Markdown note opens in the engine, and saving writes the text, never what the view draws.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require rackunit racket/class racket/draw racket/file racket/list racket/string
         "../rackmac/editor.rkt" "../rackmac/ext/base/commands.rkt" "../rackmac/settings.rkt"
         "../rackmac/document-view.rkt" "../rackmac/modes.rkt"
         "../rackmac/ext/markdown/lang-markdown-engine.rkt"
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view-core.rkt" "../rackmac/text-engine/view-rally.rkt"
         "../rackmac/text-engine/layout.rkt" "../rackmac/text-engine/view-kinds.rkt"
         "../rackmac/ext/markdown/md-engine-folds.rkt" "../rackmac/ext/markdown/md-engine-styles.rkt"
         (only-in "../rackmac/text-engine/structure.rkt" structure-provider-transaction)
         (only-in "../rackmac/ext/markdown/md-structure.rkt" markdown-structure-provider)
         "../rally/gfx.rkt" (only-in "../rackmac/ui/tokens.rkt" token)
         (only-in "../rackmac/ui/layout.rkt" centered-inset prose-measure)
         "../rally/rally-text/main.rkt")

(define dir (make-temporary-file "f0-view-~a" 'directory))
(define (write-file! name content)
  (define p (build-path dir name))
  (call-with-output-file p (lambda (o) (if (bytes? content) (write-bytes content o) (write-string content o))) #:exists 'truncate)
  p)
;; a w x h PNG in the test folder
(define (write-png! name w h)
  (define bm (make-bitmap w h))
  (define dc (new bitmap-dc% [bitmap bm]))
  (send dc set-brush "SteelBlue" 'solid)
  (send dc draw-rectangle 0 0 w h)
  (send bm save-file (build-path dir name) 'png)
  (build-path dir name))

(define hidden #f)
(define font (engine-view-font))
;; A Markdown state as a tab has it: structure-install.rkt switches a new tab to Markdown's provider,
;; which F3's checkboxes and pictures read (F1's styles read it too).
(define (md-state str)
  (define s0 (make-engine-state str #:kind 'markdown))
  (apply-transaction s0 (structure-provider-transaction s0 markdown-structure-provider)))
(define (md-doc str) (make-shared-doc (md-state str)))
(define (md-view d #:w [w 700] #:h [h 500] #:blit? [blit? #t])
  (new text-view-rally% [parent hidden] [doc d] [font font] [decorated? #t] [resource-dir dir]
       [fixed-size (cons w h)] [blit? blit?]))
(define (text-of d) (text->string (editor-state-text (shared-doc-state d))))
(define (sel-of v) (let-values ([(a b) (send v get-selection)]) (cons a b)))
(define (replaces-of d)
  (for*/list ([p (in-list (state-decorations (shared-doc-state d)))]
              [dd (in-list (decoration-set->list (cdr p)))] #:when (eq? (decoration-kind dd) 'replace))
    (list (decoration-from dd) (decoration-to dd) (decoration-spec dd))))
;; The view's point over the replaced range that starts at pos: (values x y), found by asking the view.
(define (point-over v pos)
  (or (for*/first ([y (in-range 0 500 3)] [x (in-range 0 700 2)]
                   #:when (let-values ([(p sg) (send v hit-at x y)]) (and sg (= (seg-from sg) pos))))
        (list x y))
      (error 'point-over "no replaced range at ~a" pos)))
(define (click! v x y)
  (send v on-event (new fake-mouse-event% [event-type 'left-down] [x x] [y y] [left-down #t]))
  (send v on-event (new fake-mouse-event% [event-type 'left-up] [x x] [y y])))

(define (count-color img role)
  (define c (token role))
  (define w (send img get-width)) (define h (send img get-height))
  (define b (make-bytes (* 4 w h))) (send img get-argb-pixels 0 0 w h b)
  (for/sum ([i (in-range 0 (bytes-length b) 4)])
    (if (and (= (bytes-ref b (+ i 1)) (send c red)) (= (bytes-ref b (+ i 2)) (send c green)) (= (bytes-ref b (+ i 3)) (send c blue))) 1 0)))
(define (heading-size-of n) (text-style-size (heading-text-style n)))
(define (exact-ceiling x) (inexact->exact (ceiling x)))

;; ---- a replace decoration: the checkbox ---------------------------------------------------------

(define tasks "- [ ] Call the client\n- [x] Send the letter\nNotes after.\n")
(define box1 2) (define box2 (+ (string-length "- [ ] Call the client\n") 2))

(test-case "a task's [ ] and [x] are replace decorations of kind 'checkbox, and the text is untouched"
  (define d (md-doc tasks))
  (check-equal? (replaces-of d) (list (list box1 (+ box1 3) '(checkbox open)) (list box2 (+ box2 3) '(checkbox done))))
  (check-equal? (text-of d) tasks))

(test-case "caret walk: Right and Left never stop inside or before a checkbox (Formatted hides `- ` and the space after it)"
  (define d (md-doc tasks))
  (define v (md-view d))
  (define len (string-length tasks))
  (define (walk code)                                    ; until the caret stops moving
    (let loop ([acc (list (send v get-caret))] [n 0])
      (send v handle-key! code)
      (define c (send v get-caret))
      (if (or (= c (car acc)) (> n 200)) (reverse acc) (loop (cons c acc) (add1 n)))))
  (send v set-caret! 0)
  (check-equal? (send v get-caret) (+ box1 4) "the document's first stop is the first task's text")
  (define right (walk 'right))
  (check-equal? (last right) len)
  (define left (walk 'left))
  (check-equal? (last left) (+ box1 4))
  (for ([p (append right left)])
    (check-false (or (< p (+ box1 4)) (< (- box2 2) p (+ box2 4))) (format "~a is in a task's prefix" p)))
  (check-not-false (member (+ box2 4) right) "right from the first line's end lands on the next task's text")
  (check-equal? (length right) (- len (+ box1 4) 6 -1) "every other position is visited once: not the second line's prefix")
  (send v set-caret! box2)
  (check-equal? (send v get-caret) (+ box2 4) "a caret put before a box goes to the task's text"))

(test-case "selection: a caret or a selection put inside a checkbox goes to its edge, outward"
  (define d (md-doc tasks))
  (define v (md-view d))
  ;; a caret never stays before a box or between it and the hidden space after it: the task's text
  (send v set-caret! 15) (send v set-caret! (+ box1 1))
  (check-equal? (send v get-caret) (+ box1 4) "moving left: past the box to the task's text")
  (send v set-caret! 15) (send v set-caret! (+ box1 2))
  (check-equal? (send v get-caret) (+ box1 4) "from its other half too")
  (send v set-selection! 0 (+ box1 1))
  (check-equal? (sel-of v) (cons 0 (+ box1 3)) "a selection reaching into it takes all of it")
  (send v set-selection! 10 (+ box1 2))
  (check-equal? (sel-of v) (cons box1 10) "backwards too")
  (send v set-selection! (+ box1 1) 10)
  (check-equal? (sel-of v) (cons box1 10) "an anchor inside goes outward, away from the head")
  ;; Find puts its match through the document, not the view: the same choke point (doc-dispatch!)
  (define s (shared-doc-state d))
  (doc-dispatch! d (make-transaction s #:selection (selection-single (+ box2 1) (+ box2 2))))
  (check-equal? (sel-of v) (cons box2 (+ box2 3)) "a Find match inside a checkbox selects the whole unit")
  (check-equal? (send v selected-text) "[x]" "Copy copies the source text"))

(test-case "hit-testing: a click beside a checkbox puts the caret before or after it, never inside"
  (define d (md-doc "Plain [ ] not a task\n- [ ] task\n"))
  (define v (md-view d))
  (define b (+ (string-length "Plain [ ] not a task\n") 2))
  (define-values (x y) (apply values (point-over v b)))
  (for ([dx (in-range -30 40 1)])
    (define p (send v position-at (+ x dx) y))
    (check-false (< b p (+ b 3)) (format "x+~a gives ~a" dx p))))

(test-case "a click on a checkbox ticks it as one undo step; the caret stays; typing is not joined to it"
  (define d (md-doc tasks))
  (define v (md-view d))
  (send v set-caret! (string-length tasks))
  (for ([c "Hi"]) (send v handle-key! c))
  (define caret (send v get-caret))
  (define-values (x y) (apply values (point-over v box1)))
  (click! v x y)
  (check-equal? (text-of d) (string-append "- [x] Call the client\n- [x] Send the letter\nNotes after.\nHi"))
  (check-equal? (send v get-caret) caret "the click does not move the caret")
  (check-equal? (third (first (replaces-of d))) '(checkbox done) "the box shows the new state")
  (send v undo!)
  (check-equal? (text-of d) (string-append tasks "Hi") "one Undo undoes the click alone")
  (send v undo!)
  (check-equal? (text-of d) tasks "the next undoes the typing")
  (send v redo!) (send v redo!)
  (define-values (x2 y2) (apply values (point-over v box2)))
  (click! v x2 y2)
  (check-true (string-prefix? (text-of d) "- [x] Call the client\n- [ ] Send") "a ticked box clears"))

(test-case "a Command-click goes to the hook F3's links will set; taken, it leaves the caret alone"
  (define d (md-doc "See [the lease](lease.md) first.\n"))
  (define v (md-view d))
  (send v set-caret! 0)
  (define seen #f)
  (define h (lambda (view pos) (set! seen pos) #t))
  (add-view-command-click-handler! h)
  (send v on-event (new fake-mouse-event% [event-type 'left-down] [x 200] [y 20] [left-down #t] [meta-down #t]))
  (send v on-event (new fake-mouse-event% [event-type 'left-up] [x 200] [y 20]))
  (remove-view-command-click-handler! h)
  (check-equal? seen (send v position-at 200 20))
  (check-equal? (send v get-caret) 0 "the hook took it"))

;; ---- a widget: the image preview ----------------------------------------------------------------

(test-case "an image preview is a widget below its line: the row is taller, and holds no caret position"
  (write-png! "chart.png" 400 200)
  (write-png! "wide.png" 3000 100)
  (define str "Intro\n![chart](chart.png)\nAfter\n![wide](wide.png)\n![gone](missing.png)\nEnd")
  (define d (md-doc str))
  (define v (md-view d))
  (define L (send v current-layout))
  (define rows (rows-from L 0 10))
  (define base-h (row-h (first rows)))
  (check-equal? (row-h (first rows)) (lay-line-h L) "a line with no widget keeps the normal height")
  (define img (second rows))
  (check-equal? (map (lambda (w) (cdr (vector->list w))) (row-widgets img)) '((400 200)))
  (check-equal? (row-text-h img) base-h "the text band is a line's height")
  (check-equal? (row-h img) (+ base-h widget-gap 200 widget-gap) "the picture and its gaps below it")
  (define wide (fourth rows))
  (check-= (vector-ref (car (row-widgets wide)) 1) (lay-wrap L) 1 "a wide picture is scaled to the measure")
  (check-equal? (vector-ref (car (row-widgets (fifth rows))) 2) 36 "a missing picture is a quiet box")
  ;; clicks in the picture go to its line; Down from Intro goes to its line, then to After
  (define line2 (string-length "Intro\n"))
  (define line3 (+ line2 (string-length "![chart](chart.png)\n")))
  (define y-pic (+ 12 base-h base-h 100))
  (define p (send v position-at 200 y-pic))
  (check-true (<= line2 p (sub1 line3)) (format "a click on the picture lands on its line: ~a" p))
  (send v set-caret! 0)
  (send v handle-key! 'down)
  (check-true (<= line2 (send v get-caret) (sub1 line3)))
  (send v handle-key! 'down)
  (check-true (<= line3 (send v get-caret) (+ line3 5)) "the next Down skips the picture")
  (check-equal? (text-of d) str))

(test-case "a widget follows its line through an edit above it, and goes when its line is deleted"
  (write-png! "chart.png" 400 200)
  (define d (md-doc "A\n![c](chart.png)\nB"))
  (define v (md-view d))
  (send v set-caret! 0) (for ([c "New line\n"]) (send v handle-key! (if (char=? c #\newline) #\return c)))
  (define rows (rows-from (send v current-layout) 0 10))
  (check-equal? (length (row-widgets (third rows))) 1 "still under its line, now the third")
  (send v set-selection! (string-length "New line\nA\n") (string-length "New line\nA\n![c](chart.png)\n"))
  (send v delete-selection!)
  (check-true (andmap (lambda (r) (null? (row-widgets r))) (rows-from (send v current-layout) 0 10))))

;; ---- several sizes on one page, at the centered measure -------------------------------------------

(test-case "headings take their sizes; each row as tall as its largest text; prose at the centered measure"
  (define d (md-doc "# Title\n\n## Section\n\nBody text that is long enough to wrap at the measure when it goes on and on, as notes do, line after line after line.\n### Small\nEnd"))
  (define v (md-view d #:w 1200))
  (define L (send v current-layout))
  (define rows (rows-from L 0 20))
  (define (h-of i) (row-text-h (list-ref rows i)))
  (define lh (lay-line-h L))
  (check-true (> (h-of 0) (h-of 2) (h-of 6) lh) (format "h1 > h2 > h3 > body: ~a ~a ~a ~a" (h-of 0) (h-of 2) (h-of 6) lh))
  (check-equal? (h-of 4) lh "a body row keeps the plain height")
  (define title-seg (for/first ([s (row-segs (first rows))] #:when (<= (seg-from s) 2 (sub1 (seg-to s)))) s))
  (check-= (send (seg-font title-seg) get-size) (* (heading-size-of 1) (send font get-size)) 0.01)
  (check-eq? (send (seg-font title-seg) get-weight) 'bold)
  (check-eq? (seg-color title-seg) 'heading)
  (check-eq? (seg-kind (first (row-segs (first rows)))) 'hidden "the # is markup, hidden in Formatted")
  ;; a heading's style is its font, not a wash: no pixel of the match or selection colors under it
  (define img (send v render-frame 1200 500 1.0))
  (check-equal? (for/sum ([c (in-list '(match match-current))]) (count-color img c)) 0)
  ;; the measure: the view's font, centered
  (define-values (xi ww) (prose-wrap-width 1200 font prose-measure centered-inset))
  (check-= (lay-wrap L) ww 0.001)
  (check-true (> (length (filter (lambda (r) (not (row-hard? r))) rows)) 0) "the body wraps")
  (check-equal? (send v position-at (- xi 10) (+ 12 (h-of 0) 2)) (string-length "# Title\n") "left of the column: the line's start"))

(test-case "fonts of several sizes on one row share a baseline, and their widths are exact sums"
  (define t (string->text "small BIG small"))
  (define st (text-style 2.0 #t #f #f #f))
  (define L (make-lay t (vector) font #:wrap 2000 #:styles (list->rangeset (list (ent 6 9 st)))))
  (define r (layout-row L 0))
  (check-equal? (length (row-segs r)) 3)
  (define big (second (row-segs r)))
  (define m-small (lay-font-metrics L font)) (define m-big (lay-font-metrics L (seg-font big)))
  (check-true (> (row-text-h r) (lay-line-h L)))
  (check-equal? (row-text-h r) (exact-ceiling (* 1.25 (+ (vector-ref m-big 2) (max (vector-ref m-big 1) (vector-ref m-small 1))))))
  (check-true (>= (row-base r) (vector-ref m-big 2)) "the baseline is below the tallest ascent")
  (for ([f (list font (seg-font big))] [s (list "small " "BIG")])
    (check-= (text-width (measure-gfx) s f) (for/sum ([c s]) (text-width (measure-gfx) (string c) f)) 0.001
             "racket/draw draws a run as its characters: the per-font width cache is exact"))
  (check-= (seg-x (third (row-segs r))) (+ (seg-w (first (row-segs r))) (seg-w big)) 0.001)
  (check-equal? (row-pos-at L r (+ (seg-x big) 1)) 6)
  (check-equal? (row-x-of L r 9) (seg-x (third (row-segs r)))))

;; ---- the line-by-line fields: kept incrementally, equal to a fresh scan --------------------------

(test-case "the styles and inline fields after random edits equal those of a state built afresh from the text"
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed 7))
  (define (rand n) (parameterize ([current-pseudo-random-generator rng]) (random n)))
  (define pieces '("# " "## " "- [ ] " "- [x] " "[x]" "x" " " "\n" "word " "![p](pic.png)" "#" "]" "[" "-"))
  (define (decos s)
    (sort (for*/list ([p (in-list (state-decorations s))]
                      #:when (memq (car p) '(md-styles md-inline))
                      [dd (in-list (decoration-set->list (cdr p)))])
            (list (car p) (decoration-kind dd) (decoration-from dd) (decoration-to dd) (format "~s" (decoration-spec dd))))
          (lambda (a b) (string<? (format "~s" a) (format "~s" b)))))
  (for/fold ([s (md-state "# Start\n- [ ] one\nbody\n")]) ([i 400])
    (define len (editor-state-length s))
    (define from (rand (add1 len)))
    (define to (min len (+ from (rand 4))))
    (define ins (if (zero? (rand 3)) "" (list-ref pieces (rand (length pieces)))))
    (define s2 (apply-transaction s (make-transaction s #:changes (list (list from to ins)))))
    (define fresh (md-state (text->string (editor-state-text s2))))
    (unless (equal? (decos s2) (decos fresh))
      (fail (format "after edit ~a (~s at ~a..~a): ~s\nkept ~s\nfresh ~s\nbefore ~s" i ins from to (text->string (editor-state-text s2))
                    (decos s2) (decos fresh) (text->string (editor-state-text s)))))
    s2)
  (void))

;; ---- the fold: a section as one replaced range ---------------------------------------------------

(test-case "a section fold hides the section, the caret steps over it, and it survives an edit inside it"
  (define str "# A\nfirst\n\n## B\nsecond\n\n# C\nlast")
  (define d (md-doc str))
  ;; F2: sections come from the structure field, on Markdown's provider (structure-install.rkt
  ;; switches an opened tab to it), and end before the newline that precedes the next heading
  (doc-dispatch! d (structure-provider-transaction (shared-doc-state d) markdown-structure-provider))
  (define v (md-view d))
  (define r (section-range (shared-doc-state d) 0))
  (check-equal? r (cons 3 (string-length "# A\nfirst\n\n## B\nsecond\n")) "to the newline before the next heading")
  (doc-dispatch! d (fold-section-transaction (shared-doc-state d) 0))
  (define rows (rows-from (send v current-layout) 0 10))
  (check-equal? (length rows) 3 "# A …, # C, last")
  (send v set-caret! 3) (send v handle-key! 'right)
  (check-equal? (send v get-caret) (cdr r) "Right steps over the fold")
  ;; an edit inside the hidden text (as a command or an extension makes it): the fold stays
  (define s (shared-doc-state d))
  (doc-dispatch! d (make-transaction s #:changes (list (list 6 6 "XX"))))
  (check-equal? (state-folds (shared-doc-state d)) (vector (cons 3 (+ 2 (cdr r)))))
  (send v select-all!)
  (check-equal? (send v selected-text) (text-of d) "Copy copies the hidden text too"))

;; ---- frames: moved and patched equal the frame drawn whole --------------------------------------

(define (pixels img)
  (define w (send img get-width)) (define h (send img get-height))
  (define b (make-bytes (* 4 w h))) (send img get-argb-pixels 0 0 w h b) b)

(test-case "a decorated view's frames after scrolls and edits equal frames drawn whole, at 1x and 2x"
  (write-png! "chart.png" 400 120)
  (define str (string-append "# Notes\n\n- [ ] one\n- [x] two\n![c](chart.png)\n"
                             (string-join (for/list ([i 40]) (format "## Part ~a\nSome prose for part ~a that runs on a while.\n" i i)) "")))
  (for ([scale '(1.0 2.0)])
    (define d (md-doc str))
    (define a (md-view d #:w 600 #:h 400))
    ;; the frame a makes (moved or patched when it can), then the frame it draws whole at once
    (define kinds '())
    (define (same! tag)
      (define pa (pixels (send a render-frame 600 400 scale)))
      (set! kinds (cons (send a last-frame-kind) kinds))
      (send a invalidate!)
      (define pb (pixels (send a render-frame 600 400 scale)))
      (check-true (equal? pa pb) (format "~a at ~a" tag scale)))
    (same! 'first)
    (for ([dy '(7 31 55 120 -40 -13 300 -200)])
      (send a scroll-by! dy) (same! (list 'scroll dy)))
    (send a set-caret! (string-length "# Notes\n\n- [ ] one")) (send a show-caret!) (same! 'caret)
    (for ([c "abc"]) (send a handle-key! c) (same! (list 'typed c)))
    (send a insert-string! "\n# New heading\n") (send a show-caret!) (same! 'heading)
    (define-values (x y) (apply values (point-over a (string-length "# Notes\n\n- "))))
    (click! a x y) (same! 'click)
    (check-not-false (memq 'moved kinds) "some frames were moved")
    (check-true (ormap exact-integer? kinds) "some were patched row by row")))

;; ---- opening ------------------------------------------------------------------------------

(define f (open-test-window!))                ; hidden: show is never called
(define (pump [n 5]) (for ([i n]) (pump-for! 0.01)))
(define (open! p) (let ([b (open-file! p)]) (set-current-buffer! b) (pump) b))

(test-case "a note opens in the engine, decorated; saving writes exactly the text"
  (write-png! "pic.png" 200 100)
  (define bytes0 #"# Title\r\n\r\n- [ ] task\r\n![p](pic.png)\r\ncaf\303\251 \342\200\224 end")
  (define p (write-file! "on.md" bytes0))
  (define b (open! p))
  (check-eq? (send b get-mode) markdown-mode-name)
  (define d (engine-document-of b))
  (check-true (is-a? d engine-document%))
  (define v (send d current-view))
  (check-true (is-a? v text-view-rally%))
  (check-true (> (length (replaces-of (send v get-doc))) 0) "the checkbox is there")
  (send b set-modified #t)
  (check-true (save-buffer! b)) (pump)
  (check-equal? (file->bytes p) bytes0 "the same bytes: line endings and encoding kept, nothing drawn is saved")
  (kill-buffer! b))

;; A view scrolled down a paragraph that a narrow width broke into rows, then widened: the top moves
;; to the start of the row that now holds it, so the paragraph's start shows (it drew from mid-row before).
(test-case "after the view widens, the top is the start of the row that holds it"
  (for ([decorated? (in-list '(#t #f))])
    (define d (md-doc "Plain words here and more words after them"))
    (define v (new text-view-rally% [parent hidden] [doc d] [font font] [decorated? decorated?] [resource-dir dir]
                   [fixed-size (cons 60 40)]))
    (send v scroll-by! 200)
    (check-true (> (send v get-top) 0) "the narrow view scrolled into the paragraph")
    (set-field! fixed-size v (cons 900 500))
    (send v current-layout)                                 ; what drawing or a click does first
    (check-equal? (send v get-top) 0 (format "decorated? ~a: one row now, which starts at 0" decorated?))))
