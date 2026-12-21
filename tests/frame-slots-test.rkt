#lang racket/base
;; The window's three chains (hardening 3): the sidebar's builders, the start screen's builders and the
;; file-drop handlers (frame.rkt, over owner.rkt's make-chain). Each was one slot that a second extension
;; replaced; now each registration is an entry, the newest first, and goes at its own extension's unload
;; whatever was registered before or after it. The Library fills all three (library/sidebar.rkt,
;; start-screen.rkt, drop-link.rkt).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/list
         "../rackmac/frame.rkt" (submod "../rackmac/frame.rkt" for-test) "../rackmac/owner.rkt")

(define setters (list register-sidebar! register-start-screen! set-file-drop-handler!))
(define names '("sidebar" "start screen" "file drop"))

(define (chain i) (list-ref (slot-values) i))
(define (innermost i) (let ([c (chain i)]) (and (pair? c) (car c))))

(define (loaded name fill! v)
  (define ext (make-extension name))
  (parameterize ([current-extension ext]) (fill! v))
  ext)

(for ([fill! (in-list setters)] [i (in-naturals)] [name (in-list names)])
  (test-case (format "the ~a chain: an extension's entry goes on unload, and the earlier one is innermost again" name)
    (define base (lambda _ 'base))
    (define mine (lambda _ 'mine))
    (fill! base)                                    ; no extension loading: nothing to undo
    (check-eq? (innermost i) base)
    (define ext (loaded (format "slot-~a" i) fill! mine))
    (check-eq? (innermost i) mine)
    (check-equal? (apply + (hash-values (extension-counts ext))) 1 "one undo recorded")
    (unload-extension! ext)
    (check-eq? (innermost i) base "back to what it held before"))

  (test-case (format "the ~a chain: unloading leaves an entry registered after the extension's" name)
    (define mine (lambda _ 'mine))
    (define later (lambda _ 'later))
    (define ext (loaded (format "slot-later-~a" i) fill! mine))
    (fill! later)                                   ; e.g. a reload's fresh registration
    (unload-extension! ext)
    (check-eq? (innermost i) later "not wiped")
    (check-false (memq mine (chain i)) "and the extension's entry is gone"))

  (test-case (format "the ~a chain: two extensions unload in either order and neither's entry comes back" name)
    (define a-v (lambda _ 'a))
    (define b-v (lambda _ 'b))
    (define before (chain i))
    (define a (loaded (format "slot-a-~a" i) fill! a-v))
    (define b (loaded (format "slot-b-~a" i) fill! b-v))
    (check-equal? (take (chain i) 2) (list b-v a-v) "newest first")
    (unload-extension! a)                           ; the outer one first: the inner keeps its place
    (check-eq? (innermost i) b-v)
    (unload-extension! b)                           ; the old slot put a's (unloaded) value back here
    (check-equal? (chain i) before "only what was there before")))

(test-case "a dropped file is offered to each handler, newest first, until one takes it"
  (define asked '())
  (define (handler name takes?) (lambda (b path pos) (set! asked (cons name asked)) takes?))
  (define outer (loaded "drop-outer" set-file-drop-handler! (handler 'outer #t)))
  (define inner (loaded "drop-inner" set-file-drop-handler! (handler 'inner #f)))
  (check-true (for/or ([h (in-list (chain 2))]) (h #f "x.txt" 0)))
  (check-equal? (reverse asked) '(inner outer) "the inner one declined, so the outer one was asked")
  (unload-extension! inner)
  (unload-extension! outer))
