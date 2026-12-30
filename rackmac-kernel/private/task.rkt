#lang racket/base
;; Work that is not typing (docs/KERNEL.md §10.4): tasks and timers.
(require "ambient.rkt" "errors.rkt" "invoker.rkt" "service.rkt" "workspace.rkt")
(provide task? task-name task-done-evt task-cancel! spawn-task schedule-after)

(struct task (name done cancel)
  #:authentic
  #:property prop:custom-write (lambda (t port mode) (fprintf port "#<task:~a>" (task-name t))))
(define (task-done-evt t) (wrap-evt (semaphore-peek-evt (task-done t)) (lambda (_) t)))
(define (task-cancel! t) (semaphore-post (task-cancel t)))

;; The thread is the kernel's and enters the owner. Another of the kernel's watches it, so that cancelling, Stop and unloading
;; the owner end it whatever it does, and its end is always announced. The kernel's own is a parallel thread, on a processor of
;; its own, so that a long computation takes no turns from the loop's (measured: a keystroke's 99th percentile is 0.2 ms
;; beside one, against 1.0 ms when they share). A part's is an ordinary one: its custodian can be shut down at any time, and
;; under a running parallel thread that can stop Racket for good (#935, rally #396).
;; All such tasks and the parts' own threads take one thread's turns together (ambient.rkt).
;; parallel?: #f for the kernel's own work that calls a part's code, which runs under that part's custodian.
(define (spawn-task work #:name [name (or (object-name work) 'task)] #:parallel? [parallel? #t])
  (define w (current-workspace))
  (start-task (current-owner) name (lambda () (work w)) #:parallel? parallel?))
(define (schedule-after ms thunk #:name [name (or (object-name thunk) 'timer)])
  (start-task (current-owner) name thunk #:after ms))

(define (start-task o name thunk #:after [ms 0] #:parallel? [parallel? #t])
  (define r (current-run))
  (when (owner-ended? o) (raise-refused "~a is not loaded" (owner-id o)))
  (define t (task name (make-semaphore) (make-semaphore)))
  (define (work)
    (with-handlers ([exn:fail:kernel:owner? void]   ; reported by the invoker
                    [(lambda (_) #t)
                     (lambda (e) (report! (report 'error o name (if (exn? e) (exn-message e) (format "~s" e)) e)))])
      (sleep (/ ms 1000))
      (parameterize ([current-run r] [current-load/use-compiled (reporting-loads o name (current-load/use-compiled))])
        (call-as-owner o thunk #:role 'task #:subject name))))
  (define (watch)
    (define worker
      (if (and parallel? (not (held? o)))
          (thread work #:pool 'own)
          (parameterize ([current-thread-group (if (getenv "UNGROUPED") (current-thread-group) background)]) (thread work))))
    (sync (thread-dead-evt worker)
          (semaphore-peek-evt (task-cancel t))
          (if r (active-run-stopped r) never-evt)
          (semaphore-peek-evt (owner-ended o)))
    (kill-thread worker)
    (semaphore-post (task-done t)))
  (call-in-kernel (lambda () (thread watch)))
  t)

;; A module loaded in the background may be half made when another thread uses it, or for good if the task is ended just
;; then (#923), so it is told to whoever can require it in time. It is not refused: a library that loads a part of itself
;; when first needed would keep the refusal. What a module loads in turn is not told again.
(define ((reporting-loads o name default) path expected)
  (unless (and (pair? expected) (not (car expected)))   ; only asking whether it is there
    (report! (report 'error o name (format "loaded ~a in the background; require it in the extension, so that it is loaded before" path) path)))
  (parameterize ([current-load/use-compiled default]) (default path expected)))
