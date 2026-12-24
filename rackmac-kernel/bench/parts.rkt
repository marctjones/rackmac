#lang racket/base
;; What parts cost (docs/REDESIGN.md §3.6, §16): loading thirty, from source and from the kept compiled forms, against the
;; 50 ms allowed at the start, the latter also in a new process, as at a start; one call into a part; and the same call while other parts' threads never rest. Through the
;; public door, and it stops with an error if a part does not load or gives the wrong answer. No window.
;; Run: racket rackmac-kernel/bench/parts.rkt
(require compiler/find-exe racket/file racket/list racket/runtime-path racket/string racket/system "../main.rkt")

(define-runtime-path this-file "parts.rkt")
(define count-of-parts 30)
;; With an argument this is the new process: the argument is the folder that the first one filled.
(define given (current-command-line-arguments))
(define fresh? (positive? (vector-length given)))
(define folder (if fresh? (string->path (vector-ref given 0)) (make-temporary-directory)))
(define kept (build-path folder "kept"))
(make-directory* kept)

(define (write-part! id . modules)
  (define home (build-path folder (symbol->string id)))
  (make-directory home)
  (with-output-to-file (build-path home "part.rktd") (lambda () (write `(part 1 (id ,id) (compartment language)))))
  (for ([m (in-list modules)])
    (with-output-to-file (build-path home (first m)) (lambda () (for-each displayln (cons "#lang rackmac/part" (rest m))))))
  home)

;; About 200 lines, as in the study, in two modules: forty small functions, and a start that uses them.
(define (sample-part! i)
  (define names (for/list ([k (in-range 40)]) (format "f~a-~a" i k)))
  (write-part! (string->symbol (format "part~a" i))
               (cons "functions.rkt"
                     (list* "(require racket/list racket/string racket/match)" (format "(provide ~a)" (string-join names " "))
                            (for/list ([name (in-list names)])
                              (string-append "(define (" name " xs)\n"
                                             "  (define doubled (for/list ([x (in-list xs)]) (* 2 x)))\n"
                                             "  (match doubled\n"
                                             "    [(list a b rest ...) (string-join (map number->string (list* (+ a b) rest)) \", \")]\n"
                                             "    [_ (string-append \"none \" (number->string (length doubled)))]))"))))
               (list "main.rkt" "(require \"functions.rkt\")" "(provide start)"
                     (format "(define (start granted) (list ~a))" (string-join (for/list ([n (in-list names)]) (format "(~a (list 1 2 3))" n)) " ")))))

(define (ms-of thunk)
  (define start (current-inexact-monotonic-milliseconds))
  (define v (thunk))
  (values v (- (current-inexact-monotonic-milliseconds) start)))
(define (tidy ms) (/ (round (* 10000 ms)) 10000.0))

(define (load-all homes)
  (define parts (for/list ([h (in-list homes)]) (load-part! h #:kept-in kept)))
  (for ([p (in-list parts)])
    (unless (equal? (part-started p) (make-list 40 "6, 6")) (error 'parts "~a gave ~s" p (part-started p))))
  parts)

(define (time-calls label part calls)
  (define add (part-started part))
  (define sorted
    (sort (for/list ([i (in-range calls)])
            (define-values (v ms) (ms-of (lambda () (call-part part add i 1))))
            (unless (eqv? v (add1 i)) (error 'parts "a call gave ~s" v))
            ms)
          <))
  (define (at share) (tidy (list-ref sorted (min (sub1 calls) (floor (inexact->exact (* share calls)))))))
  (printf "~a median ~a ms, 99% within ~a, worst ~a\n" label (at 0.5) (at 0.99) (at 1.0)))

(define (load-in-this-process)
  (define homes (for/list ([i (in-range count-of-parts)]) (build-path folder (format "part~a" i))))
  (define before (for/list ([f (in-list (directory-list kept #:build? #t))]) (file-or-directory-modify-seconds f)))
  ;; Loading the kernel leaves a collection owed, and it falls on whatever allocates next, so it is shown by itself.
  (define collected (current-gc-milliseconds))
  (define-values (_ ms) (ms-of (lambda () (load-all homes))))
  (define collecting (- (current-gc-milliseconds) collected))
  (unless (equal? before (for/list ([f (in-list (directory-list kept #:build? #t))]) (file-or-directory-modify-seconds f)))
    (error 'parts "the new process compiled the parts again"))
  (printf "from the kept forms, new process: ~a ms, ~a of them collecting memory\n" (tidy ms) collecting))

(define (deadline-check label)
  (define endless
    (load-part! (write-part! (string->symbol (format "endless-~a" label))
                             '("main.rkt" "(provide start)" "(define (start granted) (lambda () (let loop () (loop))))"))))
  (define times
    (for/list ([_ (in-range 2)])   ; a third would turn the part off
      (define-values (_v ms)
        (ms-of (lambda () (with-handlers ([exn:fail:kernel:owner? void]) (call-part endless (part-started endless) #:deadline-ms 100)
                            (error 'parts "an endless call returned")))))
      (tidy ms)))
  (end-part! endless)
  (printf "an endless call, deadline 100 ms, ~a: ended after ~a ms\n" label times))

(define (compare)
  (printf "Racket ~a, ~a parts of about 200 lines in two modules each.\n" (version) count-of-parts)
  (define homes (for/list ([i (in-range count-of-parts)]) (sample-part! i)))
  (define-values (first-parts from-source) (ms-of (lambda () (load-all homes))))
  (for-each end-part! first-parts)
  (printf "from source, compiled and kept: ~a ms\n" (tidy from-source))
  (for ([_ (in-range 5)])
    (collect-garbage)
    (define-values (parts from-kept) (ms-of (lambda () (load-all homes))))
    (for-each end-part! parts)
    (printf "from the kept forms:            ~a ms\n" (tidy from-kept)))

  (for ([_ (in-range 5)])
    (unless (system* (find-exe) this-file (path->string folder)) (error 'parts "the new process failed")))

  (define adder (load-part! (write-part! 'adder '("main.rkt" "(provide start)" "(define (start granted) (lambda (a b) (+ a b)))"))))
  (time-calls "a call, nothing else running:       " adder 5000)
  (define (hog id threads)
    (load-part! (write-part! id (list "main.rkt" "(provide start)"
                                      (format "(define (start granted) (for ([i (in-range ~a)]) (start-work (lambda () (let loop () (loop))))))" threads)))))
  (define one (hog 'one-hog 1))
  (time-calls "a call, 1 thread that never rests:  " adder 5000)
  (define more (for/list ([i (in-range 4)]) (hog (string->symbol (format "hog~a" i)) 4)))
  (time-calls "a call, 17 threads that never rest: " adder 5000)
  (deadline-check "busy")
  (for-each end-part! (cons one more))
  (time-calls "a call, after those parts are ended:" adder 5000)

  (deadline-check "quiet")
  (delete-directory/files folder))

(module+ main (if fresh? (load-in-this-process) (compare)))
