#lang racket/base
;; What the kept cells and the kernel's file cost (docs/REDESIGN.md §3.6), without a window and without any part: only the
;; kernel's own steps. Run: racket rackmac-kernel/bench/cell.rkt
(require racket/file racket/list "../private/cell.rkt" "../private/kernel-file.rkt")

(define steps 200000)
(define (microseconds thunk n)
  (collect-garbage)
  (define start (current-inexact-monotonic-milliseconds))
  (thunk)
  (/ (* 1000 (- (current-inexact-monotonic-milliseconds) start)) n))
;; The median of seven rounds, and the slowest.
(define (row label thunk [n steps] [unit "microseconds a step"])
  (define times (sort (for/list ([_ (in-range 7)]) (microseconds thunk n)) <))
  (define (r x) (real->decimal-string x 3))
  (printf "~a: median ~a, slowest ~a ~a\n" label (r (list-ref times 3)) (r (last times)) unit))

;; Two values taken in turn, of the size of a table of open documents.
(define a (for/hasheqv ([i (in-range 20)]) (values i (list i))))
(define b (hash-set a 0 '(changed)))
(define (swaps g #:before [before void])
  (for ([i (in-range steps)])
    (define old (cell-ref g))
    (before i)
    (cell-swap! g old (if (eq? old a) b a))))
(define (new-cell #:on-trial? on-trial?)
  (define c (make-cell 'documents a #:form 'hash #:ask-at (* 10 steps)))
  (define g (make-cell-grant c 'bench))
  (cell-appoint! c g #:on-trial? on-trial?)
  (values c g))

(module+ main
  (define-values (_plain plain) (new-cell #:on-trial? #f))
  (row "read and swap" (lambda () (swaps plain)))
  (row "read, keep the call and swap, on trial"
       (lambda ()
         (define-values (c g) (new-cell #:on-trial? #t))
         (swaps g #:before (lambda (i) (cell-keep-call! c i)))))
  (define-values (long long-grant) (new-cell #:on-trial? #t))
  (for ([i (in-range 100000)]) (cell-keep-call! long i))
  (row "going back with 100,000 kept calls, without playing them" (lambda () (cell-go-back! long long-grant)) 1000 "milliseconds")

  (define folder (make-temporary-file "rackmac-bench-~a" 'directory))
  (define file (build-path folder "kernel.rktd"))
  (define full
    (for/fold ([f (kernel-file-provide empty-kernel-file 'picker 'notes-picker)]) ([i (in-range 30)])
      (define digits (number->string i 16))
      (kernel-file-approve f (make-approval (string-append (make-string (- 64 (string-length digits)) #\0) digits) 'part
                                            '((documents titles) (view data) (call (command open-document)))))))
  (row "writing the file, thirty approvals" (lambda () (write-kernel-file! file full)) 1000 "milliseconds")
  (row "reading it" (lambda () (read-kernel-file file)) 1000 "milliseconds")
  (define-values (again problem) (read-kernel-file file))
  (printf "read back whole: ~a\n" (or problem (and (kernel-file-provider again 'picker) #t)))
  (delete-directory/files folder))
