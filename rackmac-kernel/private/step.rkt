#lang racket/base
;; Recording steps (docs/KERNEL.md §7.9): an invocation as an S-expression a person can read, and back.
;;
;;   save                                 a command with nothing given
;;   (run go-to-line 12)                  with values: plain data as it is, in order
;;   (key "Tab")                          a key in a region: what it does is found again at the caret
;;   (extend-selection step)              the same with Shift held
;;
;; and, for a value that is not plain data or came from the screen:
;;   #:subject   #:none   #:document       read from the subject again; left out; the document the step is run on
;;   (#:ref document (file "/a/b.txt"))   the reference form of the value's presentation type
;;   (#:at task (file "/a/b.md") 17)      where the thing was: a type, a document or `workspace`, and part keys
;;   (#:list arg ...)   (#:value datum)   several; a list that would read as one of these
(require racket/match
         "command.rkt" "context.rkt" "data-reader.rkt" "errors.rkt" "key-chord.rkt" "presentation-type.rkt" "presented.rkt"
         "registry.rkt" "resolve.rkt" "value.rkt")
(provide step-datum? invocation->step step->invocation)

(define (step-datum? v)
  (match v
    [(? symbol?) #t]
    [(list 'extend-selection step) (step-datum? step)]
    [(list 'key (? string?)) #t]
    [(list 'run (? symbol?) arguments ...) (andmap data? arguments)]
    [_ #f]))

(define (raise-unrecordable fmt . args) (raise (exn:fail:kernel (apply format fmt args) (current-continuation-marks))))

(define (invocation->step inv)
  (match-define (invocation name arguments ctx key _by) inv)
  (define w (context-workspace ctx))
  (define step
    (cond
      [key (list 'key (key-chord->string key))]
      [(null? arguments) name]
      [else
       (define declared (command-arguments (entry-value (command-of name (context-scope ctx)))))
       (list* 'run name (for/list ([v (in-list arguments)] [a (in-list declared)]) (value->datum v (argument-type a) name w)))]))
  (if (context-extend? ctx) (list 'extend-selection step) step))

(define (value->datum v type name w)
  (define (again x) (value->datum x type name w))
  (match v
    [(or '#:subject '#:none '#:document) v]
    [(presented value address _ presented-type) (or (address->datum address (or presented-type (presentation-type-name type)) w) (again value))]
    [_
     (define reference (and (presentation-type-accepts? type v) (presentation-type-reference type)))
     (cond
       [reference (list '#:ref (presentation-type-name type) (reference v w))]
       [(and (pair? v) (keyword? (car v)) (data? v)) (list '#:value v)]
       [(data? v) v]
       [(list? v) (cons '#:list (map again v))]
       [else (raise-unrecordable "~a: its argument cannot be written in a recording: ~e" name v)])]))

(define (address->datum a type w)
  (define (root->datum root) (if (eq? root 'workspace) root (and (workspace-document w root) (document-reference (workspace-document w root) w))))
  (define root (root->datum (address-root a)))
  ;; Under the workspace a number is a document's; further down it is a part's own key.
  (define keys (for/list ([k (in-list (address-path a))] [i (in-naturals)])
                 (cond [(and (eqv? i 0) (eq? root 'workspace) (document-number? k)) (let ([d (root->datum k)]) (and d (list '#:document d)))]
                       [(data? k) k]
                       [else #f])))
  (and root (andmap values keys) (list* '#:at type root keys)))

;; Values are found again in the context's workspace; one that is not there stops the replay with what was expected.
(define (step->invocation step ctx)
  (match step
    [(? symbol? name) (make-invocation name ctx)]
    [(list 'extend-selection inner)
     (step->invocation inner (struct-copy context ctx [extend? #t]))]
    [(list 'key (? string? s))
     (define chord (string->key-chord s))
     (define e (resolve 'key-binding chord (context-scope ctx)))
     (unless e (raise-unknown "the recording pressed ~a, and it does nothing here" s))
     (match-define (invocation-template name arguments) (entry-value e))
     (make-invocation name ctx #:arguments arguments #:key chord)]
    [(list 'run (? symbol? name) data ...)
     (define declared (command-arguments (entry-value (command-of name (context-scope ctx)))))
     (when (> (length data) (length declared)) (raise-arguments-error name "the recording gives more arguments than the command declares" "step" step))
     (make-invocation name ctx #:arguments (for/list ([d (in-list data)] [a (in-list declared)]) (datum->value d (argument-type a) ctx)))]))

(define (datum->value d type ctx)
  (define w (context-workspace ctx))
  (define r (scope-chain-registry (context-scope ctx)))
  (define (type-of name) (let ([e (newest-entry r 'presentation-type name)]) (if e (entry-value e) type)))
  (define (expected t) (raise-unknown "the recording expected a ~a here, and there is none" (presentation-type-noun t)))
  (match d
    [(list '#:value v) v]
    [(list '#:list ds ...) (map (lambda (x) (datum->value x type ctx)) ds)]
    [(list '#:ref name datum)
     (define t (type-of name))
     (or (and (presentation-type-dereference t) ((presentation-type-dereference t) datum w)) (expected t))]
    [(list '#:at name root keys ...)
     (define (number-at datum) (let ([record (document-dereference datum w)]) (if record (document-record-ref record) (expected (type-of name)))))
     (define a (address (if (eq? root 'workspace) root (number-at root))
                        (for/list ([k (in-list keys)]) (match k [(list '#:document datum) (number-at datum)] [_ k]))))
     (define v (resolve-address w a))
     (if v (presented v a (root-version w (address-root a)) name) (expected (type-of name)))]
    [_ d]))
