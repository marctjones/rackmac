#lang racket/base
;; The shared worker (stage A3, "typing never waits"; #616): one Racket place, a second OS thread, for work that must
;; not hold up the window: parsing a note for the Library index, and later spelling and other whole-note passes. One
;; place for every job (the plan's §8: one, measured before adding more), started on the first job.
;;
;; A job is a function a module provides, called with arguments in the place:
;;   (call-in-worker module-path 'name arg ...)
;; blocks the calling Racket thread (never the window's: call it from a background thread) until the place answers,
;; and returns the value or raises exn:fail with the job's message. The module must be pure (no GUI, no app state:
;; it is loaded fresh in the place), and the arguments and the value must be place messages (place-message-allowed?).
;; Jobs run one at a time, in the order they arrive.
;;
;; Without places (a Racket built without them) or with RACKMAC_WORKER=inline, a job runs in the calling thread,
;; which gives the same answers. A place that dies is started again for the next job; the jobs it held raise.
(require racket/contract/base racket/place racket/runtime-path)
(provide (contract-out
          [call-in-worker (->* ((or/c path-string? module-path-index?) symbol?) () #:rest list? any)]
          [worker-inline? (-> boolean?)]
          [stop-worker! (-> void?)]))

(define-runtime-module-path-index place-body "worker-place.rkt")

(define (worker-inline?)
  (or (not (place-enabled?)) (equal? (getenv "RACKMAC_WORKER") "inline")))

;; An absolute path string for the module, which the place can load.
(define (module-path-string m)
  (define p (if (module-path-index? m)
                (resolved-module-path-name (module-path-index-resolve m))
                (path->complete-path m)))
  (path->string (if (pair? p) (cadr p) p)))   ; a submodule's (list path name ...) is not expected; its file is used

;; The place, its channel and the reader thread that hands each answer to the caller waiting for it.
(define lock (make-semaphore 1))
(define the-place #f)
(define waiting (make-hasheqv))   ; id -> (cons place channel): the place the job went to, the channel its caller syncs on
(define next-id 0)

(define (start-place!)
  (define pl (dynamic-place (resolved-module-path-name (module-path-index-resolve place-body)) 'worker-main))
  (set! the-place pl)
  (thread
   (lambda ()
     (let loop ()
       (define msg (sync (handle-evt (place-dead-evt pl) (lambda (_) 'dead)) pl))
       (cond
         [(eq? msg 'dead)
          (call-with-semaphore lock
            (lambda ()
              (when (eq? the-place pl) (set! the-place #f))
              ;; only this place's jobs: a new place may already be serving others
              (for ([(id w) (in-hash (hash-copy waiting))] #:when (eq? (car w) pl))
                (channel-put/async (cdr w) (vector id 'error "the worker place stopped"))
                (hash-remove! waiting id))))]
         [else
          (define ch (call-with-semaphore lock (lambda () (begin0 (hash-ref waiting (vector-ref msg 0) #f)
                                                                  (hash-remove! waiting (vector-ref msg 0))))))
          (when ch (channel-put/async (cdr ch) msg))
          (loop)])))))

(define (channel-put/async ch v) (thread (lambda () (channel-put ch v))))

(define (call-in-worker m name . args)
  (cond
    ;; inline, an error is raised as the place's would be: the job's name and its message
    [(worker-inline?)
     (with-handlers ([exn:fail? (lambda (e) (error name "~a" (exn-message e)))])
       (apply (dynamic-require (string->path (module-path-string m)) name) args))]
    [else
     (unless (place-message-allowed? args)
       (raise-arguments-error 'call-in-worker "the arguments are not place messages" "arguments" args))
     (define ch (make-channel))
     (define id
       (call-with-semaphore lock
         (lambda ()
           (unless the-place (start-place!))
           (set! next-id (add1 next-id))
           (hash-set! waiting next-id (cons the-place ch))
           (place-channel-put the-place (vector next-id (module-path-string m) name args))
           next-id)))
     (define answer (channel-get ch))
     (case (vector-ref answer 1)
       [(ok) (vector-ref answer 2)]
       [else (error name "~a" (vector-ref answer 2))])]))

(define (stop-worker!)
  (call-with-semaphore lock
    (lambda ()
      (when the-place
        (place-channel-put the-place 'stop)
        (set! the-place #f)))))
