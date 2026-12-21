#lang racket/base
;; Editing Racket (rackmac/ext/code-languages/racket-editing.rkt): Tab and Enter indent by Racket's rules in a
;; Racket tab only, the caret moves and selects by expression, and the bracket at the caret is marked. Code
;; languages is loaded through the loader (rule 6: no static require of ext/ here).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file
         "../rackmac/api.rkt"   ; open-file!, the buffer functions
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/eval.rkt" load-builtin-extensions!)
         (only-in "../rackmac/keymap.rkt" parse-key-sequence)
         (only-in "../rackmac/mode.rkt" mode-keymaps)
         (only-in "../rackmac/keymap.rkt" lookup-key))

(define f (make-main-frame))
(send f reflow-container)                             ; geometry only; the frame is never shown
(void (load-builtin-extensions! #:only '("base" "code-languages")))   ; Base: Undo

(define dir (make-temporary-directory "rackmac-racket-edit~a"))
(define (open! name text)
  (define p (build-path dir name))
  (display-to-file text p #:exists 'replace)
  (define b (open-file! p))
  (set-current-buffer! b)
  b)
(define (text-of b) (buffer-substring 0 (buffer-length b) b))
(define (caret! b p) (set-buffer-selection! p p b))
(define (caret-of b) (let-values ([(s e) (buffer-selection b)]) e))

(test-case "Tab and Enter run the Racket commands in a Racket tab, and are unchanged in a text tab"
  (define (bound mode key)
    (let-values ([(kind cmd) (lookup-key (mode-keymaps mode) (parse-key-sequence key))]) cmd))
  (check-equal? (bound 'racket-mode "Tab") 'indent-racket-lines)
  (check-equal? (bound 'racket-mode "Enter") 'racket-newline)
  (check-not-equal? (bound 'text-mode "Tab") 'indent-racket-lines))

(test-case "Tab reindents the caret's line by Racket's rules, as one undo step"
  (define b (open! "a.rkt" "(define (f x)\n(+ x 1))\n"))
  (caret! b 15)
  (run-command 'indent-racket-lines)
  (check-equal? (text-of b) "(define (f x)\n  (+ x 1))\n")
  (check-equal? (caret-of b) 17 "the caret keeps its place in the line's text")
  (run-command 'undo)
  (check-equal? (text-of b) "(define (f x)\n(+ x 1))\n"))

(test-case "Tab with a selection reindents every selected line"
  (define b (open! "b.rkt" "(let ([a 1]\n[b 2])\n(list a\nb))\n"))
  (set-buffer-selection! 0 (buffer-length b) b)
  (run-command 'indent-racket-lines)
  (check-equal? (text-of b) "(let ([a 1]\n      [b 2])\n  (list a\n        b))\n"))

(test-case "Enter starts a line indented for where it is"
  (define b (open! "c.rkt" "(define (f x)"))
  (caret! b (buffer-length b))
  (run-command 'racket-newline)
  (check-equal? (text-of b) "(define (f x)\n  ")
  (check-equal? (caret-of b) (buffer-length b)))

(test-case "moving and selecting by expression"
  (define b (open! "d.rkt" "(f 'x \"s\" (g [h]))"))
  (caret! b 2)
  (run-command 'next-expression)
  (check-equal? (caret-of b) 5)
  (run-command 'next-expression)
  (check-equal? (caret-of b) 9)
  (run-command 'previous-expression)
  (check-equal? (caret-of b) 6)
  (caret! b 12)
  (run-command 'enclosing-form)
  (check-equal? (caret-of b) 10)
  (run-command 'select-expression)
  (let-values ([(s e) (buffer-selection b)]) (check-equal? (list s e) '(10 17))))

(test-case "the bracket at the caret and its partner are marked; an unmatched one is marked as an error"
  (define b (open! "e.rkt" "(a (b) c"))
  (caret! b 3)
  (run-command 'next-expression)                       ; any command refreshes the marks
  (check-equal? (buffer-decorations 'racket-bracket b) '((3 . 4) (5 . 6)))
  (caret! b 0)
  (run-command 'enclosing-form)                         ; not inside a form: the caret stays at 0
  (check-equal? (buffer-decorations 'racket-unmatched b) '((0 . 1)))
  (check-equal? (buffer-decorations 'racket-bracket b) '()))

(delete-directory/files dir)
