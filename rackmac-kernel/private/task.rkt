#lang racket/base
;; Work that is not typing (docs/KERNEL.md §10.4): tasks, timers, and derived values kept up to date from snapshots.
(require (for-syntax racket/base syntax/parse) racket/contract/base racket/match
         "ambient.rkt" "errors.rkt" "invoker.rkt" "kstate.rkt" "loop.rkt" "pool.rkt" "register.rkt" "registry.rkt" "resolve.rkt"
         "scope.rkt" "service.rkt" "text-kind.rkt" "transaction.rkt" "value.rkt")
(provide task? task-name task-done-evt task-cancel! spawn-task schedule-after
         (struct-out derived-spec) make-derived-spec define-derived)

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
(define (spawn-task work #:name [name (or (object-name work) 'task)])
  (define w (current-workspace))
  (start-task (current-owner) name (lambda () (work w))))
(define (schedule-after ms thunk #:name [name (or (object-name thunk) 'timer)])
  (start-task (current-owner) name thunk #:after ms))

;; then: given what the owner's thunk returned, run as the kernel.
(define (start-task o name thunk #:after [ms 0] #:then [then void] #:run [r (current-run)])
  (when (owner-ended? o) (raise-refused "~a is not loaded" (owner-id o)))
  (define t (task name (make-semaphore) (make-semaphore)))
  (define (work)
    (with-handlers ([exn:fail:kernel:owner? void]   ; reported by the invoker
                    [(lambda (_) #t)
                     (lambda (e) (report! (report 'error o name (if (exn? e) (exn-message e) (format "~s" e)) e)))])
      (sleep (/ ms 1000))
      (parameterize ([current-run r] [current-load/use-compiled (reporting-loads o name (current-load/use-compiled))])
        (then (call-as-owner o thunk #:role 'task #:subject name)))))
  (define (watch)
    (define worker (thread work #:pool (and (not (held? o)) 'own)))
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

;; ---- derived values -------------------------------------------------------------------------------

;; kind: the document kind (and its children) it is for: text, or a child of it. compute: value -> the field's value, or
;; (list module name), a function of a place message (the kind's place-message) that runs in a place.
(struct derived-spec (name kind compute field debounce)
  #:transparent
  #:guard (struct-guard/c symbol? symbol? (or/c procedure? (list/c (or/c module-path? path?) symbol?)) symbol? exact-nonnegative-integer?))
(define (make-derived-spec name #:kind [kind 'text] #:compute compute #:field [field name] #:debounce [debounce 150])
  (derived-spec name kind compute field debounce))

(define-registry-kind derived
  #:key symbol? #:value derived-spec? #:combine 'all #:role 'task #:access '(documents read)
  #:prepare (lambda (r e)
              (define s (entry-value e))
              (unless (kind-is-a? (derived-spec-kind s) 'text r)
                (raise-arguments-error 'register! "a derived value is a field of a text kind" "derived value" (entry-key e) "kind" (derived-spec-kind s)))
              (when (and (pair? (derived-spec-compute s)) (held? (entry-owner e)))
                (raise-refused "~a is a part and may not compute in a place" (owner-id (entry-owner e))))
              s)
  #:doc "A value computed in the background from a document, and kept in one of its fields.")

(define-syntax (define-derived stx)
  (syntax-parse stx
    [(_ name:id (~alt (~once (~seq #:compute compute:expr)) (~optional (~seq #:kind kind:expr)) (~optional (~seq #:field field:expr))
                      (~optional (~seq #:debounce debounce:expr)) (~optional (~seq #:doc doc:expr))) ...)
     #`(define name
         (let ([s (make-derived-spec 'name #:compute compute (~? (~@ #:kind kind)) (~? (~@ #:field field)) (~? (~@ #:debounce debounce)))])
           (registered-value (register!* 'derived 'name s #:scope (in-kind (derived-spec-kind s)) #:doc (~? doc #f) #:site #,(site-of stx)))))]))

;; What the scheduler knows of one value of one document. version: the content it was last computed from, or is being.
;; due: when to compute, or #f. task: the one computing, or #f.
(struct progress (entry version due task) #:transparent)

;; A thread of the kernel's. Its state, by (cons docref entry-id), is the argument of its loop: each time the documents or
;; the registry change, or a time comes, it works out what is out of date and starts what is due.
(define (schedule)
  (sync kernel-started-evt)
  (let loop ([state (hash)])
    (define w (current-workspace))
    (define r (current-registry))
    (define now (current-inexact-monotonic-milliseconds))
    (define next (step-schedule state w r now))
    (define due (for/fold ([soonest #f]) ([p (in-hash-values next)] #:when (and (progress-due p) (not (progress-task p))))
                  (if soonest (min soonest (progress-due p)) (progress-due p))))
    (apply sync
           (store-evt (workspace-version w))
           (registry-evt (registry-generation r))
           (if due (alarm-evt due #t) never-evt)
           (for/list ([p (in-hash-values next)] #:when (progress-task p)) (task-done-evt (progress-task p))))
    (loop next)))

(define (step-schedule state w r now)
  (define wanted
    (if (null? (entries-of r 'derived))
        (hash)
        (for*/hash ([(ref record) (in-hash (workspace-documents w))]
                    [e (in-list (resolve-every 'derived (root-scope-chain w r ref)))])
          (values (cons ref (entry-id e)) (cons record e)))))
  (for ([(key p) (in-hash state)] #:unless (hash-has-key? wanted key)) (forget (car key) p w r))
  (for/hash ([(key found) (in-hash wanted)])
    (match-define (cons record e) found)
    (define version (document-record-content-version record))
    (define old (hash-ref state key #f))
    (define running (and old (progress-task old) (not (sync/timeout 0 (task-done-evt (progress-task old)))) (progress-task old)))
    (define p
      (cond [(and old (eqv? (progress-version old) version)) (struct-copy progress old [task running])]
            [else (progress e version (+ now (derived-spec-debounce (entry-value e))) running)]))
    (values key
            (if (and (progress-due p) (not running) (<= (progress-due p) now))
                (struct-copy progress p [due #f] [task (compute record e)])
                p))))

;; The entry is gone, so its value is out of the document too, unless another entry keeps the same field.
(define (forget ref p w r)
  (when (progress-task p) (task-cancel! (progress-task p)))
  (define field (derived-spec-field (entry-value (progress-entry p))))
  (define record (workspace-document w ref))
  (define kept? (for/or ([e (in-list (entries-of r 'derived))]) (eq? (derived-spec-field (entry-value e)) field)))
  (when (and record (not kept?) (hash-has-key? (text-value-fields (document-record-value record)) field))
    (commit-field ref record (remove-field field))))

(define (compute record e)
  (match-define (derived-spec name _kind how field _debounce) (entry-value e))
  (define value (document-record-value record))
  (define (work) (match how [(list module function) (place-apply module function (place-message-of value))] [_ (how value)]))
  (start-task (entry-owner e) name work #:run #f
              #:then (lambda (v)
                       (unless (and (hash-has-key? (text-value-fields value) field) (equal? (text-value-field value field) v))
                         (commit-field (document-record-ref record) record (set-field field v))))))
(define (place-message-of value) ((document-kind-place-message text-kind) value))

;; Computed for this version of the document: the text kind moves it past what was typed since, or it is dropped.
(define (commit-field ref record e)
  (define tx (make-transaction ref (text-change '() #:effects (list e)) #:base (document-record-version record) #:undoable? #f))
  ;; On a thread of its own: the scheduler does not wait for the loop. Dropped when stale; the next change computes again.
  (define (commit)
    (with-handlers ([exn:fail? (lambda (x) (report! (report 'error kernel-owner 'derived (exn-message x) x)))]) (task-commit! tx)))
  (void (call-in-kernel (lambda () (thread commit)))))

(void (call-in-kernel (lambda () (thread schedule))))
