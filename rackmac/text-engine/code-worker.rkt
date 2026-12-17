#lang racket/base
;; The coloring worker (E1): one Racket thread that colors regions of an immutable text (a snapshot's)
;; with a Language's colorer (code-colorers.rkt) and posts what it finds. It reads the text and the
;; old marks with no lock: nothing can change a rope or a decoration set. It never touches a state, a
;; view or the GUI; `post!` (from the caller, rackmac/lang-code-engine.rkt) carries each batch to the
;; GUI thread, which maps it forward through the edits made meanwhile (code-colors.rkt).
;;
;; What it posts is a whole decoration set: the snapshot's marks with every window colored so far
;; replaced. Building it (removing the old marks of a window is a rebuild of the set, O(n)) is the
;; expensive part, so it is done here; the GUI thread only maps the set through the edits since the
;; snapshot. Each post holds every window colored so far, so the GUI thread can take any one of them.
;;
;; A Racket thread is not an OS thread: Racket preempts it, so the GUI thread runs between its steps
;; (measured on a 5 MB Racket file: the whole file lexes in about 0.3 s here, and the GUI thread waits
;; at most a few ms at a time meanwhile).
(require racket/list "../text-lib.rkt" "code-colors.rkt")
(provide (struct-out code-job) make-code-job submit-code-job! cancel-code-job! code-job-done?
         run-code-job)

;; text: the snapshot's text. regions: sorted (from . to) to color again. old: the snapshot's marks.
;; colorer: code-colorers.rkt's protocol. post!: (set windows final?) -> any, called on the worker's
;; thread. cancelled: a box. done: posted once the last batch is posted.
(struct code-job (text regions old colorer post! cancelled done))
(define (make-code-job text regions old colorer #:post! post!)
  (code-job text regions old colorer post! (box #f) (make-semaphore 0)))

(define batch-ms 30)

;; Runs the job in the calling thread (the worker's; a test's).
(define (run-code-job job)
  (define t (code-job-text job))
  (define post! (code-job-post! job))
  (define set (code-job-old job))
  (define windows '())
  (define pending? #f)
  (define t0 (current-inexact-milliseconds))
  (define (flush! final?)
    (post! set (reverse windows) final?)
    (set! pending? #f)
    (set! t0 (current-inexact-milliseconds)))
  (define (emit! bf bt spans)
    (when (unbox (code-job-cancelled job)) (raise 'cancelled))
    ;; the marks starting in the window go: O(log n + k), not a filter of every mark (which held the
    ;; GUI thread, whose OS thread the worker shares, for a quarter second per batch on 5 MB)
    (define-values (kept old-here) (decoration-set-remove-starting set bf bt))
    (define marks (filter values (map code-span->mark spans)))
    (set! set (if (null? marks) kept (apply decoration-set-add kept marks)))
    ;; the window the view restyles: the new tokens' text and the old ones', which may end past bt
    (set! windows (cons (cons bf (apply max bt (append (map cadr spans) (map decoration-to old-here)))) windows))
    (set! pending? #t)
    (when (> (- (current-inexact-milliseconds) t0) batch-ms) (flush! #f)))
  (with-handlers ([(lambda (e) (eq? e 'cancelled)) void]
                  [exn:fail? (lambda (e)
                               (log-error "code coloring: ~a" (exn-message e))
                               ;; the regions' old marks go rather than stay on text they no longer fit;
                               ;; their dirty lines are cleared by the final batch, so this is not retried
                               (with-handlers ([(lambda (e) (eq? e 'cancelled)) void])
                                 (for ([r (in-list (code-job-regions job))]) (emit! (car r) (cdr r) '()))))])
    ((code-job-colorer job) t (code-job-regions job) (code-job-old job) emit!))
  (unless (unbox (code-job-cancelled job)) (flush! #t))
  (semaphore-post (code-job-done job)))

;; ---- the worker thread ----------------------------------------------------------------------------

(define worker #f)
(define (worker-thread)
  (unless (and worker (not (thread-dead? worker)))
    (set! worker (thread (lambda () (let loop () (run-code-job (thread-receive)) (loop))))))
  worker)

(define (submit-code-job! job) (thread-send (worker-thread) job) job)
(define (cancel-code-job! job) (set-box! (code-job-cancelled job) #t))
(define (code-job-done? job) (and (sync/timeout 0 (semaphore-peek-evt (code-job-done job))) #t))
