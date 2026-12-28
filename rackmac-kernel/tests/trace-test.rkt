#lang racket/base
;; Following one command (#686): the calls it makes into other owners' code, how long they take, and the functions in which the time goes.
(require rackunit racket/list "../main.rkt" "support.rkt")

(define-command (outer) #:title "Outer" #:help "Asks another part and a service." (void (run-hook 'followed 1)))
(define-hook followed [n exact-integer?] #:doc "For this test.")
(define-command (fails) #:title "Fails" #:help "Fails." (error "no"))
(define-command (hangs) #:title "Hangs" #:help "Never ends." (let loop () (sleep 0.01) (loop)))

(define (spin-for ms)
  (define end (+ ms (current-inexact-monotonic-milliseconds)))
  (let loop ([n 0]) (if (< (current-inexact-monotonic-milliseconds) end) (loop (add1 n)) n)))
(define-values (_o status)
  (with-part 'slow-listener #:given '((wrap (hook followed)))
    (lambda () (add-hook! 'followed (lambda (_) (spin-for 40) (void))) (register! 'command 'its-own (make-command 'its-own (lambda (_) (spin-for 60) (void)) #:title "Own" #:help "Works.")))))

(check-equal? status 'loaded)
(define ref (open! "x"))
;; The trace of the command, which is run while `which?` waits for one.
(define (trace-of name #:which [which? (lambda (n) (eq? n name))] #:do [do (lambda () (run-command name (context-on ref)))])
  (define answer (make-channel))
  (follow-next! which? (lambda (t) (channel-put answer t)))
  (do)
  (sync/timeout 20 answer))

(test-case "a listener of a part's is a call into the part, with the time it took"
  (define t (trace-of 'outer))
  (check-equal? (trace-command t) 'outer)
  (check-equal? (trace-left-out t) 0)
  (define its (findf (lambda (c) (eq? (traced-call-owner c) 'slow-listener)) (trace-calls t)))
  (check-not-false its)
  (check-false (traced-call-failed? its))
  (check-true (<= 35 (traced-call-ms its) (trace-ms t)))
  (check-true (<= (traced-call-own-ms its) (traced-call-ms its))))

(test-case "the functions in which the time went are found inside a part"
  (define t (trace-of 'its-own))
  ;; by its place, since the compiler may have put a small function into the one that calls it
  (define spinning (filter (lambda (p) (let ([at (traced-place-site p)]) (and at (regexp-match? #rx"trace-test" (format "~a" (srcloc-source at)))))) (trace-places t)))
  (check-true (pair? spinning) (format "~s" (trace-places t)))
  (check-true (> (apply max (map traced-place-all-ms spinning)) (/ (trace-ms t) 3))))

(test-case "only the command that was meant is followed, and only once"
  (define heard (box '()))
  (follow-next! (lambda (n) (eq? n 'outer)) (lambda (t) (set-box! heard (cons (trace-command t) (unbox heard)))))
  (run-command 'its-own (context-on ref))
  (run-command 'outer (context-on ref))
  (run-command 'outer (context-on ref))
  (check-true (eventually (lambda () (pair? (unbox heard)))))
  (sleep 0.1)
  (check-equal? (unbox heard) '(outer))
  (follow-next! (lambda (_) #t) (lambda (_) (set-box! heard 'again)))
  (stop-following!)
  (run-command 'outer (context-on ref))
  (sleep 0.1)
  (check-equal? (unbox heard) '(outer)))

(test-case "one that fails or is stopped is told of too"
  (define failed (trace-of 'fails #:do (lambda () (with-handlers ([exn:fail? void]) (run-command 'fails (context-on ref))))))
  (check-equal? (and failed (trace-command failed)) 'fails)
  (define stopped
    (trace-of 'hangs #:do (lambda ()
                            (define t (thread (lambda () (run-command 'hangs (context-on ref)))))
                            (sleep 0.2)
                            (stop!)
                            (sync t))))
  (check-equal? (and stopped (trace-command stopped)) 'hangs)
  (check-equal? (run-command 'outer (context-on ref)) 'done))
