#lang racket/base
;; What evaluates what is typed in the console when that is apart from Rackmac (console-session.rkt starts it, held by the system as a script of
;; Run's is). What is typed comes on the standard input, where a program can read it too. The standard output has one message after another,
;; as `write` has them:
;;   (printed bytes)      what a program prints, errors too, and results
;;   (waiting #t)         the next expression is waited for; (waiting #f): one was read
;; It needs nothing but racket/base, and what is typed has all of `racket`.

(define (serve)
  (define messages (current-output-port))
  (define sending (make-semaphore 1))
  (define (send! m) (call-with-semaphore sending (lambda () (write m messages) (newline messages) (flush-output messages))))
  (define printed
    (make-output-port 'console always-evt
                      (lambda (bytes from to _now? _breakable?)
                        (when (< from to) (send! (list 'printed (subbytes bytes from to))))
                        (- to from))
                      void))
  (define in (current-input-port))
  (define space (make-base-namespace))
  (parameterize ([current-namespace space] [current-output-port printed] [current-error-port printed] [error-print-context-length 0])
    (namespace-require 'racket)
    (let loop ()
      (send! '(waiting #t))
      ;; after an error, also one of reading, the rest of what was typed with it is left out
      (define more?
        (call-with-continuation-prompt
         (lambda ()
           (with-handlers ([(lambda (e) (not (exn:break? e)))
                            (lambda (e)
                              (if (exn? e) ((error-display-handler) (exn-message e) e) (eprintf "raised ~e\n" e))
                              (skip-what-is-there! in)
                              #t)])
             (define form (parameterize ([read-accept-reader #t]) (read-syntax 'console in)))
             (cond
               [(eof-object? form) #f]
               [else
                (send! '(waiting #f))
                (regexp-try-match #px"^[ \t]*\n" in)     ; so that a read-line gets the next line, and not the end of this one
                (call-with-values (lambda () (eval (namespace-syntax-introduce form)))
                                  (lambda results (for ([r (in-list results)] #:unless (void? r)) (writeln-as-printed r))))
                #t])))
         (default-continuation-prompt-tag)
         (lambda _ #t)))
      (when more? (loop)))))

;; In one piece, and so in one message.
(define (writeln-as-printed v)
  (define its (open-output-string))
  (print v its)
  (newline its)
  (write-string (get-output-string its)))

(define (skip-what-is-there! in)
  (when (char-ready? in) (unless (eof-object? (read-char in)) (skip-what-is-there! in))))

(module+ main (serve))
