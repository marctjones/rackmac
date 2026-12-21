#lang racket/base
;; Find's highlights in the new text engine (docs/TEXT-ENGINE-DESIGN.md §8, Phase 3, step 3): the
;; find bar's matches become `mark` decorations in an editor-state field (text-engine/find-marks.rkt)
;; that maps them through each edit, and the engine's view draws them under the text, the current
;; match distinct, in light and dark. The find bar's behaviour is run on a plain-text tab in the
;; engine: the same ranges and the same count while the document is edited, undone, and when the bar closes
;; or the tab changes. In the real, hidden main
;; window; edits go through the seam (buffer-api.rkt), never a keystroke to the window.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/gui/base racket/list
         (only-in "../rackmac/buffer-api.rkt" replace-range! buffer-selection buffer-substring buffer-length call-with-edit-group)
         (only-in "../rackmac/editor.rkt" current-document set-current-buffer! kill-buffer! open-file!)
         (only-in "../rackmac/ext/base/commands.rkt")
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/window-bars.rkt" set-current-bars-window! make-bars-window)
         (only-in "../rackmac/ext/find/find-bar.rkt" find-bar-session)
         (only-in "../rackmac/ext/find/find-session.rkt" find-session-match-count)
         (only-in "../rackmac/ext/find/find-bar.rkt" show-find-bar! hide-find-bar! set-find-options!
                  find! replace-all! main-find-bar)
                  (only-in "../rackmac/document-view.rkt" buffer-document)
         (only-in "../rackmac/ext/find/find-highlight.rkt" find-highlight-ranges set-find-highlights!)
         (only-in "../rackmac/ui/tokens.rkt" set-appearance! current-appearance token-hex)
         (only-in "../rally/gfx.rkt" make-image)
         "../rackmac/lang-plain-text.rkt"
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view.rkt"
         "../rackmac/ext/find/find-marks.rkt"
         "../rackmac-text/main.rkt")

(define f (make-main-frame))                ; hidden: show is never called
;; the find bar lives in the window bars (window-bars.rkt), drawn on Rally; here only its state
(set-current-bars-window! (make-bars-window))
(define dir (make-temporary-file "te-find-marks-~a" 'directory))
(define counter 0)
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))

;; A tab holding s, opened from a file, in the engine (the second argument is the case's engine name), current.
(define (tab s engine)
  (set! counter (add1 counter))
  (define p (build-path dir (format "find-~a.txt" counter)))
  (call-with-output-file p (lambda (o) (write-string s o)) #:exists 'truncate)
  (define b (open-file! p))
  (set-current-buffer! b)
  (check-true (and (engine-document-of b) #t) "the tab is in the engine")
  b)
(define (close! b) (send (buffer-document b) set-modified #f) (kill-buffer! b))
(define (ranges) (find-highlight-ranges (current-document)))
(define (count) (find-session-match-count (find-bar-session (main-find-bar))))

(define-syntax-rule (both name (engine-id) body ...)
  (for ([engine-id (in-list '(engine))])
    (test-case (format "~a (~a)" name engine-id) body ...)))

;; ---- the field, pure --------------------------------------------------------------------------

(define (st s) (make-editor-state s #:extensions (list (history-extension) find-marks-extension)))
(define (set-marks s rs) (apply-transaction s (find-marks-transaction s rs)))
(define (edit s from to str) (apply-transaction s (make-transaction s #:changes (list (list from to str)))))

(test-case "the field: set by the effect, mapped through each edit as `mark` decorations map"
  (define s1 (set-marks (st "cat dog cat bird cat") '((0 . 3) (8 . 11) (17 . 20))))
  (check-equal? (state-find-mark-ranges s1) '((0 . 3) (8 . 11) (17 . 20)))
  (check-equal? (map decoration-kind (state-decorations-in s1 0 20)) '(mark mark mark) "a provider gives them")
  (check-equal? (state-find-mark-ranges (edit s1 4 4 "big ")) '((0 . 3) (12 . 15) (21 . 24)) "moved by typing before them")
  (check-equal? (state-find-mark-ranges (edit s1 3 3 "s")) '((0 . 3) (9 . 12) (18 . 21)) "typed at an edge: outside")
  (check-equal? (state-find-mark-ranges (edit s1 9 9 "Z")) '((0 . 3) (8 . 12) (18 . 21)) "typed inside: inside")
  (check-equal? (state-find-mark-ranges (edit s1 7 12 "")) '((0 . 3) (12 . 15)) "all its text deleted: dropped")
  (check-equal? (state-find-mark-ranges (set-marks s1 '())) '() "an empty set clears them"))

(test-case "the field: empty ranges and ranges past the end make no mark; setting them is no edit"
  (define s0 (st "abc"))
  (define s1 (set-marks s0 '((0 . 0) (1 . 2) (2 . 9) (5 . 7))))
  (check-equal? (state-find-mark-ranges s1) '((1 . 2) (2 . 3)))
  (check-equal? (editor-state-string s1) "abc")
  (check-false (history-can-undo? (state-history s1)) "no undo step"))

;; ---- the find bar, on both engines ------------------------------------------------------------

(both "every match is highlighted, and stepping keeps them all" (engine)
  (define b (tab "cat dog cat bird cat\n" engine))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (ranges) '((0 . 3) (8 . 11) (17 . 20)))
  (check-equal? (count) 3)
  (find! 'forward #:from-start? #t)
  (check-equal? (call-with-values (lambda () (buffer-selection b)) cons) '(0 . 3))
  (check-equal? (ranges) '((0 . 3) (8 . 11) (17 . 20)))
  (hide-find-bar!)
  (check-equal? (ranges) '() "closed: nothing stays highlighted")
  (close! b))

(both "the highlights follow edits, and the count stays right" (engine)
  (define b (tab "cat dog cat bird cat\n" engine))
  (show-find-bar!)
  (set-find-options! "cat")
  (replace-range! 0 0 "A " b)                        ; typed before every match
  (check-equal? (ranges) '((2 . 5) (10 . 13) (19 . 22)))
  (check-equal? (count) 3)
  (replace-range! 8 8 "cat " b)                      ; a new match
  (check-equal? (ranges) '((2 . 5) (8 . 11) (14 . 17) (23 . 26)))
  (check-equal? (count) 4)
  (replace-range! 15 16 "o" b)                       ; "cat" -> "cot": one gone
  (check-equal? (ranges) '((2 . 5) (8 . 11) (23 . 26)))
  (check-equal? (count) 3)
  (send (buffer-document b) undo)
  (pump)
  (check-equal? (buffer-substring 0 (buffer-length b) b) "A cat docat g cat bird cat\n")
  (check-equal? (count) 4 "undone: the match is back")
  (check-equal? (ranges) '((2 . 5) (8 . 11) (14 . 17) (23 . 26)))
  (hide-find-bar!)
  (close! b))

(both "an edit group's matches are found once, at its end" (engine)
  (define b (tab "one cat\n" engine))
  (show-find-bar!)
  (set-find-options! "cat")
  (call-with-edit-group
   (lambda ()
     (replace-range! 0 0 "cat " b)
     (replace-range! 0 0 "cat " b))
   b)
  (check-equal? (ranges) '((0 . 3) (4 . 7) (12 . 15)))
  (check-equal? (count) 3)
  (hide-find-bar!)
  (close! b))

(both "Replace All leaves the new text's matches highlighted" (engine)
  (define b (tab "cat dog cat\n" engine))
  (show-find-bar!)
  (set-find-options! "cat" #:replace "cats")
  (replace-all!)
  (check-equal? (buffer-substring 0 (buffer-length b) b) "cats dog cats\n")
  (check-equal? (ranges) '((0 . 3) (9 . 12)))
  (check-equal? (count) 2)
  (hide-find-bar!)
  (close! b))

(both "another tab drops the first one's highlights" (engine)
  (define a (tab "cat cat\n" engine))
  (show-find-bar!)
  (set-find-options! "cat")
  (define da (current-document))
  (check-equal? (find-highlight-ranges da) '((0 . 3) (4 . 7)))
  (define b2 (tab "cat\n" engine))
  (set-find-options! "cat")
  (check-equal? (find-highlight-ranges da) '() "the first tab's are dropped")
  (check-equal? (ranges) '((0 . 3)))
  (hide-find-bar!)
  (close! b2)
  (close! a))

;; ---- the view ---------------------------------------------------------------------------------

(define (pixels img)
  (define s (send img get-backing-scale))
  (define pw (inexact->exact (ceiling (* s (send img get-width)))))
  (define ph (inexact->exact (ceiling (* s (send img get-height)))))
  (define buf (make-bytes (* 4 pw ph)))
  (send img get-argb-pixels 0 0 pw ph buf #f #f #:unscaled? #t)
  buf)
;; How many pixels of the frame are exactly the token's color.
(define (count-color buf role)
  (define n (string->number (substring (token-hex role) 1) 16))
  (define r (quotient n 65536)) (define g (modulo (quotient n 256) 256)) (define bl (modulo n 256))
  (for/sum ([i (in-range 0 (bytes-length buf) 4)])
    (if (and (= (bytes-ref buf (+ i 1)) r) (= (bytes-ref buf (+ i 2)) g) (= (bytes-ref buf (+ i 3)) bl)) 1 0)))

(define frame (new frame% [label "marks"]))
(define (marks-view text #:blit? [blit? #t])
  (define d (make-shared-doc (make-engine-state text)))
  (values d (new text-view% [parent frame] [doc d] [prose? #t] [fixed-size (cons 500 200)] [blit? blit?])))
(define (dispatch-marks! d rs) (doc-dispatch! d (find-marks-transaction (shared-doc-state d) rs)))
(define (select! d from to) (doc-dispatch! d (make-transaction (shared-doc-state d) #:selection (selection-single from to))))

(test-case "the view draws marks under the text, the current one distinct, in light and dark"
  (define was current-appearance)
  (for ([appearance '(light dark)])
    (set-appearance! appearance)
    (define-values (d v) (marks-view "The cat sat on the mat with another cat.\nA third cat.\n"))
    (send v appearance-changed!)
    (define plain (pixels (send v render-frame 500 200 1.0)))
    (check-equal? (count-color plain 'match) 0 (format "~a: no marks, no wash" appearance))
    (dispatch-marks! d '((4 . 7) (36 . 39) (49 . 52)))
    (define marked (pixels (send v render-frame 500 200 1.0)))
    (check-true (> (count-color marked 'match) 300) (format "~a: the matches are washed" appearance))
    (check-equal? (count-color marked 'match-current) 0 (format "~a: no current match without the selection on one" appearance))
    (select! d 36 39)                                ; as stepping to a match does
    (define current (pixels (send v render-frame 500 200 1.0)))
    (check-true (> (count-color current 'match-current) 50) (format "~a: the current match has its own wash" appearance))
    (check-true (> (count-color current 'warning) 40) (format "~a: and an outline: not color alone" appearance))
    (check-equal? (count-color current 'selection) 0 (format "~a: drawn as the match, not as a selection" appearance))
    (check-true (< (count-color current 'match) (count-color marked 'match)) "the other two keep the plain wash")
    (select! d 10 12)
    (define sel (pixels (send v render-frame 500 200 1.0)))
    (check-true (> (count-color sel 'selection) 0) (format "~a: an ordinary selection is still a selection" appearance))
    (check-equal? (count-color sel 'match-current) 0))
  (set-appearance! was))

(test-case "the marks follow typing in the view, and a frame drawn in rows is the frame drawn whole"
  (define text (apply string-append (for/list ([i 12]) (format "Clause ~a: the cat and the fees.\n" i))))
  (for ([scale '(1.0 2.0)])
    (define-values (d a) (marks-view text))
    (define b (new text-view% [parent frame] [doc d] [prose? #t] [fixed-size (cons 500 200)] [blit? #f]))
    (define (matches) (for/list ([m (regexp-match-positions* #rx"cat" (editor-state-string (shared-doc-state d)))]) m))
    (send a render-frame 500 200 scale)
    (define (same! why)
      (define pa (pixels (send a render-frame 500 200 scale)))
      (define pb (pixels (send b render-frame 500 200 scale)))
      (check-equal? pa pb (format "~a at ~ax" why scale)))
    (dispatch-marks! d (matches))
    (same! "marks set")
    (select! d 14 17)
    (same! "a current match")
    (send a set-caret! 10)
    (send a insert-string! "big ")
    (check-equal? (take (state-find-mark-ranges (shared-doc-state d)) 2) '((18 . 21) (50 . 53)) "mapped through the typing")
    (same! "after typing")
    (send a insert-string! "x")
    (same! "typing again")
    (check-true (number? (send a last-frame-kind)) "drawn as the rows that changed")
    (dispatch-marks! d '())
    (same! "cleared")
    (check-equal? (count-color (pixels (send a render-frame 500 200 scale)) 'match) 0)))

(test-case "an engine tab's view shows the find bar's matches"
  (define b (tab "cat dog cat\n" 'engine))
  (define d (engine-document-of b))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (state-find-mark-ranges (send d get-state)) '((0 . 3) (8 . 11)) "in the state the view draws")
  (check-equal? (send (send d current-view) get-doc) (send d get-shared-doc))
  (hide-find-bar!)
  (check-equal? (state-find-mark-ranges (send d get-state)) '())
  (check-false (send d is-modified?) "setting and clearing them is no edit")
  (check-false (send d can-undo?))
  (close! b))

(test-case "matches set inside an edit group are the group's end text's, carried by its one transaction"
  (define b (tab "one cat two cat\n" 'engine))
  (define d (engine-document-of b))
  (send d begin-edit-sequence)
  (send d insert "A " 0 0)
  (set-find-highlights! d '((6 . 9) (14 . 17)))      ; positions in the pending text
  (send d insert "B " 0 0)
  (send d end-edit-sequence)
  (check-equal? (buffer-substring 0 (buffer-length b) b) "B A one cat two cat\n")
  (check-equal? (find-highlight-ranges d) '((8 . 11) (16 . 19)) "mapped through the group's later edit")
  (check-true (send d can-undo?))
  (send d undo)
  (check-equal? (buffer-substring 0 (buffer-length b) b) "one cat two cat\n" "one undo step")
  (check-false (send d can-undo?))
  (check-equal? (find-highlight-ranges d) '((4 . 7) (12 . 15)) "and the marks mapped back with the text")
  (close! b))
