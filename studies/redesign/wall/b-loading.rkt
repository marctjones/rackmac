#lang racket/base
;; Study (b) of docs/REDESIGN.md section 11: what loading thirty shipped parts costs at the start, each through the
;; loader and behind the wall, compiled from source and from a kept compiled form. The allowance is 50 ms
;; (DECISIONS.md, carried over, 2026-12-19). No window. Run: racket studies/redesign/wall/b-loading.rkt
(require racket/string "load-part.rkt")

;; A part of about 200 lines: forty small functions and a start that uses them.
(define (part-source i)
  (string-join
   (append
    (list "#lang rackmac/part" "(require racket/list racket/string racket/match)" "(provide start)")
    (for/list ([k (in-range 40)])
      (format (string-append "(define (f~a-~a xs)\n"
                             "  (define doubled (for/list ([x (in-list xs)]) (* 2 x)))\n"
                             "  (match doubled\n"
                             "    [(list a b rest ...) (string-join (map number->string (list* (+ a b) rest)) \", \")]\n"
                             "    [_ (string-append \"none \" (number->string (length doubled)))]))")
              i k))
    (list (format "(define (start) (list ~a))"
                  (string-join (for/list ([k (in-range 40)]) (format "(f~a-~a (list 1 2 3))" i k)) " "))))
   "\n"))

(define (ms thunk) (define t0 (current-inexact-milliseconds)) (define v (thunk)) (values v (- (current-inexact-milliseconds) t0)))

(module+ main
  (define n 30)
  (define sources (for/list ([i (in-range n)]) (part-source i)))
  (define names (for/list ([i (in-range n)]) (string->symbol (format "part~a" i))))
  (printf "Racket ~a. ~a parts of ~a lines each.\n" (version) n (length (string-split (car sources) "\n")))
  (define (check parts)
    (for ([p (in-list parts)])
      (when (load-refused? p) (error 'study (load-refused-message p)))
      (define r (call-part p (part-start p)))
      (unless (and (list? r) (= (length r) 40)) (error 'study "a part did not run: ~a" (if (call-ended? r) (call-ended-why r) r)))))
  (define-values (from-source t-source) (ms (lambda () (for/list ([name names] [s sources]) (load-part name s)))))
  (check from-source)
  (printf "from source, compiled at the start:  ~a ms in all, ~a ms a part\n" (round t-source) (/ (round (* 10 (/ t-source n))) 10.0))
  (define-values (kept t-compile) (ms (lambda () (for/list ([name names] [s sources]) (compile-part name s)))))
  (printf "compiling them to keep:              ~a ms in all; ~a bytes a part\n" (round t-compile) (bytes-length (car kept)))
  (for ([again (in-range 3)])
    (collect-garbage)
    (define-values (from-kept t-kept) (ms (lambda () (for/list ([name names] [s sources] [k kept]) (load-part name s #:compiled k #:declare-strong? #t)))))
    (check from-kept)
    (printf "from the kept compiled form:         ~a ms in all, ~a ms a part\n" (/ (round (* 10 t-kept)) 10.0) (/ (round (* 100 (/ t-kept n))) 100.0)))
  (define-values (_ t-calls) (ms (lambda () (check from-source))))
  (printf "calling start of all thirty:         ~a ms\n" (/ (round (* 10 t-calls)) 10.0)))
