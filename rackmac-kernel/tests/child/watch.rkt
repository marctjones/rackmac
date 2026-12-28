#lang racket/base
;; Says how often a file was not there, looking as fast as it can until its input ends. For whole-file-test.rkt.
(define path (vector-ref (current-command-line-arguments) 0))
(define ended (thread (lambda () (let loop () (unless (eof-object? (read-byte)) (loop))))))
(define missing 0)
(displayln "ready")
(flush-output)
(let loop ()
  (for ([_ 200]) (unless (file-exists? path) (set! missing (add1 missing))))
  (sleep 0)
  (unless (thread-dead? ended) (loop)))
(displayln missing)
