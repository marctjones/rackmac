#lang racket/base
;; What the kernel's tests share: documents opened on the running store, and owners, which only the kernel makes.
(require "../main.rkt" (only-in "../private/register.rkt" add-owner!)
         (only-in "../private/ambient.rkt" kernel-owner kernel-custodian owner)
         (only-in "../private/compartment.rkt" make-compartment compartment-owner call-in-compartment)
         (only-in "../private/invoker.rkt" call-as-owner))
(provide open! open-view! text-now insert commit-as-task! context-on with-owner with-part unload quiet-limits reports-about eventually
         call-as-owner kernel-owner)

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
;; Each gives the owner, and 'loaded or (list 'failed message); a failure leaves nothing of it.
;; An owner held to no list, as the shell's code is.
(define (with-owner id thunk #:from [from 'installed])
  (define o (owner id from #f (make-custodian kernel-custodian) quiet-limits (hash) #f (make-semaphore)))
  (values o (status-of o (lambda () (call-as-owner o thunk #:role 'load)))))
;; A part, held to the requests given. Its code is the test's and not the part language's, so what stops it is the rest.
(define (with-part id thunk #:given [requests '()] #:limits [l quiet-limits])
  (define c (make-compartment id #f (make-base-empty-namespace) l #:asked requests #:approved requests))
  (define o (compartment-owner c))
  (values o (status-of o (lambda () (call-in-compartment c thunk #:deadline-ms (limits-load-ms l) #:subject 'start)))))
(define (status-of o start)
  (add-owner! o)
  (with-handlers ([exn:fail? (lambda (e) (unload-owner! o) (list 'failed (exn-message e)))])
    (start)
    'loaded))
(define (unload o) (unload-owner! o))

(define (reports-about id) (filter (lambda (r) (eq? (owner-id (report-owner r)) id)) (recent-reports 200)))
;; Waits for something that happens on another thread, for at most two seconds.
(define (eventually ok?)
  (let loop ([left 200]) (or (ok?) (and (positive? left) (begin (sleep 0.01) (loop (sub1 left)))))))
