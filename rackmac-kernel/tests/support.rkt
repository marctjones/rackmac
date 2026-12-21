#lang racket/base
;; What the kernel's tests share: documents opened on the running store, and owners, which only the loader makes.
(require "../main.rkt" (only-in "../private/register.rkt" make-owner load-owner!) (only-in "../private/ambient.rkt" kernel-owner)
         (only-in "../private/invoker.rkt" call-as-owner))
(provide open! open-view! text-now insert commit-as-task! context-on with-owner unload quiet-limits reports-about eventually make-owner
         load-owner! call-as-owner kernel-owner)

;; The kernel's own setup: outside a command, a change goes to the loop as a task's does.
(define (commit-as-task! tx) (task-commit! tx))

(define (open! string #:kind [kind 'text] #:source [source #f])
  (define w (current-workspace))
  (define ref (workspace-next-docref w))
  (define value (if (eq? kind 'text) (make-text-value string) string))
  (task-commit! (make-transaction 'workspace (open-change kind value source) #:base (workspace-version w)))
  ref)
(define (open-view! ref id #:selection [selection #f])
  (task-commit! (make-transaction 'workspace (view-change id (make-view-state ref #:selection selection)) #:base (workspace-version (current-workspace))))
  (task-commit! (make-transaction 'workspace (focus-change id) #:base (workspace-version (current-workspace)))))
(define (text-now ref) (text-value-string (workspace-ref (current-workspace) ref)))
(define (insert ref at s #:base [base (root-version (current-workspace) ref)] #:label [label #f] #:undoable? [undoable? #t])
  (make-transaction ref (text-change (list (list at at s))) #:base base #:label label #:undoable? undoable?))

;; A context in a view of the document, made for the occasion.
(define (context-on ref #:source [source 'script] #:subject [subject no-subject])
  (define id (string->symbol (format "view-of-~a" ref)))
  (unless (hash-has-key? (workspace-views (current-workspace)) id) (open-view! ref id))
  (make-context (current-workspace) #:view id #:source source #:subject subject))

(define quiet-limits (limits (* 64 1024 1024) 100 400 5000))
(define (with-owner id layer thunk #:limits [l quiet-limits])
  (define o (make-owner id layer #f #:limits l))
  (define status (load-owner! o thunk))
  (values o status))
(define (unload o) (unload-owner! o))

(define (reports-about id) (filter (lambda (r) (eq? (owner-id (report-owner r)) id)) (recent-reports 200)))
;; Waits for something that happens on another thread, for at most two seconds.
(define (eventually ok?)
  (let loop ([left 200]) (or (ok?) (and (positive? left) (begin (sleep 0.01) (loop (sub1 left)))))))
