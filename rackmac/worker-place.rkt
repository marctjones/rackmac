#lang racket/base
;; The body of the shared worker place (worker.rkt, stage A3, #616). Pure: no GUI, no state of the app's.
;; It runs one job at a time, in arrival order: a job names a module (an absolute path, as a string), a function it
;; provides, and the arguments; the place loads the module once and applies the function. The answer goes back on
;; the same channel: (vector id 'ok value) or (vector id 'error message). A job's arguments and its value must be
;; place messages (numbers, strings, symbols, pairs, vectors, immutable hashes, prefab structs ...).
(require (only-in racket/place place-channel-get place-channel-put))
(provide worker-main)

(define (worker-main ch)
  (let loop ()
    (define job (place-channel-get ch))
    (unless (eq? job 'stop)
      (define id (vector-ref job 0))
      (place-channel-put
       ch
       (with-handlers ([(lambda (e) #t)
                        (lambda (e) (vector id 'error (if (exn? e) (exn-message e) (format "raised ~e" e))))])
         (define f (dynamic-require (string->path (vector-ref job 1)) (vector-ref job 2)))
         (vector id 'ok (apply f (vector-ref job 3)))))
      (loop))))
