#lang racket/base
;; Hooks: named moments that are not commits (docs/KERNEL.md §4.6). A hook is declared with a contract for each argument;
;; a procedure is checked against the declaration when it is added, whichever of the two arrives first.
(require (for-syntax racket/base syntax/parse) racket/contract/base
         "ambient.rkt" "errors.rkt" "grant.rkt" "invoker.rkt" "register.rkt" "registry.rkt" "service.rkt")
(provide (struct-out hook-spec) (struct-out hook-entry) define-hook add-hook! run-hook)

;; arguments: (listof (cons symbol contract)).
(struct hook-spec (name arguments doc) #:transparent #:guard (struct-guard/c symbol? (listof (cons/c symbol? contract?)) string?))
;; declared-by: the id of the owner that will declare the hook, when the procedure may come first; else #f.
(struct hook-entry (procedure declared-by) #:transparent)

(define (accepts? spec h) (takes? (hook-entry-procedure h) (length (hook-spec-arguments spec))))
(define (right-owner? h declaring) (or (not (hook-entry-declared-by h)) (eq? (hook-entry-declared-by h) (owner-id declaring))))
(define (fits? spec declaring h) (and (accepts? spec h) (right-owner? h declaring)))

(define-registry-kind hook
  #:key symbol? #:value hook-spec?
  #:prepare (lambda (r e)
              (when (newest-entry r 'hook (entry-key e)) (raise-arguments-error 'define-hook "the hook is declared already" "hook" (entry-key e)))
              (entry-value e))
  #:doc "A moment that extensions can add procedures to.")

;; Who hears another's hook sees what goes on there, as one who goes round it does.
(define-registry-kind hook-entry
  #:key symbol? #:value hook-entry? #:combine 'all
  #:access (lambda (r e) (if (own-name? r 'hook (entry-key e) (entry-owner e)) 'anyone (name-request 'wrap 'hook (entry-key e))))
  #:prepare
  (lambda (r e)
    (define h (entry-value e))
    (define declared (newest-entry r 'hook (entry-key e)))
    (cond
      [declared
       (unless (accepts? (entry-value declared) h)
         (raise-arguments-error 'add-hook! "the procedure does not take the hook's arguments"
                                "hook" (entry-key e) "arguments" (map car (hook-spec-arguments (entry-value declared))) "procedure" (hook-entry-procedure h)))
       (unless (right-owner? h (entry-owner declared))
         (raise-arguments-error 'add-hook! "the hook is declared by another owner"
                                "hook" (entry-key e) "expected" (hook-entry-declared-by h) "declared by" (owner-id (entry-owner declared))))]
      [(not (hook-entry-declared-by h))
       (raise-unknown "add-hook!: there is no hook named ~a (to add before it is declared, name its owner with #:declared-by)" (entry-key e))])
    h)
  #:doc "A procedure added to a hook.")

(define-syntax (define-hook stx)
  (syntax-parse stx
    [(_ name:id [argument:id contract:expr] ... #:doc doc:expr)
     #`(define name
         (declare-hook! (hook-spec 'name (list (cons 'argument contract) ...) doc) #,(site-of stx)))]))
(define (declare-hook! spec site)
  (define name (hook-spec-name spec))
  (register!* 'hook name spec #:doc (hook-spec-doc spec) #:site site)
  ;; Those that came first are checked now, and told; run-hook passes them over.
  (for ([e (in-list (entries-for (current-registry) 'hook-entry name))] #:unless (fits? spec (current-owner) (entry-value e)))
    (report! (report 'error (entry-owner e) name "its procedure does not fit the hook as it was declared, and will not run" e)))
  spec)

(define (add-hook! name procedure #:declared-by [declared-by #f] #:doc [doc #f])
  (void (register!* 'hook-entry name (hook-entry procedure declared-by) #:doc doc)))

;; Every procedure of the hook, in the order they were added, each as its owner. One that fails is reported and the rest
;; run. Only who declared the hook or the kernel may run it.
(define (run-hook name . arguments)
  (define r (current-registry))
  (define declared (newest-entry r 'hook name))
  (unless declared (raise-unknown "run-hook: there is no hook named ~a" name))
  (define spec (entry-value declared))
  (unless (may-manage? (current-owner) (entry-owner declared))
    (raise-refused "~a may not run the hook ~a of ~a" (owner-id (current-owner)) name (owner-id (entry-owner declared))))
  (unless (= (length arguments) (length (hook-spec-arguments spec)))
    (raise-arguments-error 'run-hook "wrong number of arguments for the hook" "hook" name "expected" (map car (hook-spec-arguments spec)) "given" arguments))
  (define checked
    (for/list ([a (in-list (hook-spec-arguments spec))] [v (in-list arguments)]) (contract (cdr a) v 'run-hook name (car a) #f)))
  (for ([e (in-list (reverse (entries-for r 'hook-entry name)))] #:when (fits? spec (entry-owner declared) (entry-value e)))
    (with-handlers ([exn:fail:kernel:owner? void]
                    [exn:fail? (lambda (x) (report! (report 'error (entry-owner e) name (exn-message x) x)))])
      (apply (hook-entry-procedure (entry-value e)) checked))))
