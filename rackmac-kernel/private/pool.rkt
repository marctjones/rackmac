#lang racket/base
;; The kernel's places (docs/KERNEL.md §10.4): started when first needed, kept, and shared by everything that computes in
;; the background. They belong to the kernel's custodian, not to whoever asked first (#866). A request whose asker is gone
;; costs only its place, which is ended and replaced when next needed.
(require racket/async-channel racket/future racket/match racket/place racket/runtime-path
         "ambient.rkt" "errors.rkt" "invoker.rkt")
(provide place-apply)

(define-runtime-module-path-index worker-module "place-worker.rkt")

;; busy: evt-carrying records of what each place is doing. waiting: requests, oldest first.
(struct request (message answer asker) #:authentic)
(struct busy (place request) #:authentic)

(define (manage)
  (let loop ([idle '()] [working '()] [waiting '()])
    (cond
      [(and (pair? waiting) (or (pair? idle) (< (length working) (place-limit))))
       (define p (if (pair? idle) (car idle) (dynamic-place (module-path-index->name worker-module) 'main)))
       (place-channel-put p (request-message (car waiting)))
       (loop (if (pair? idle) (cdr idle) '()) (cons (busy p (car waiting)) working) (cdr waiting))]
      [else
       (apply sync
              (handle-evt (thread-receive-evt) (lambda (_) (loop idle working (append waiting (list (thread-receive))))))
              (for/list ([b (in-list working)])
                (define p (busy-place b))
                (define rest (remq b working))
                (choice-evt
                 (handle-evt p (lambda (v) (answer! b v) (loop (cons p idle) rest waiting)))
                 (handle-evt (place-dead-evt p) (lambda (_) (answer! b '(failed "the place ended")) (loop idle rest waiting)))
                 (handle-evt (thread-dead-evt (request-asker (busy-request b))) (lambda (_) (place-kill p) (loop idle rest waiting))))))])))
(define (answer! b v) (async-channel-put (request-answer (busy-request b)) v))
(define (module-path-index->name i) (resolved-module-path-name (module-path-index-resolve i)))
(define (place-limit)
  (define n (kernel-setting 'kernel.place-count 0))
  (if (zero? n) (max 1 (sub1 (processor-count))) n))

(define manager (call-in-kernel (lambda () (thread manage))))

;; Applies the function `name` of the module to a message in a place, and waits. A place has no guard and no limits, so
;; only trusted code computes there (confined code gets places of its own, #911).
(define (place-apply module name message)
  (when (eq? (owner-layer (current-owner)) 'confined) (raise-refused "~a is confined and may not compute in a place" (owner-id (current-owner))))
  (unless (place-message-allowed? message) (raise-argument-error 'place-apply "place-message-allowed?" message))
  (define reply (make-async-channel))
  (thread-send manager (request (list module name message) reply (current-thread)))
  (match (async-channel-get reply)
    [(list 'done v) v]
    [(list 'failed why) (error name "~a" why)]))
