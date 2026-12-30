#lang racket/base
;; Functions that can be changed while the part they are in goes on (docs/REDESIGN.md §3.10). In a part that somebody writes or changed, each function that is defined
;; at the top of a module is behind a procedure that looks up the function when it is called. So a new definition, or something that goes round it, is used by all
;; that was given the function before: a command, a key, a view. Rackmac's own parts are compiled without this until a part of the person's goes round one of
;; their functions (start.rkt).
(require (for-syntax racket/base) "ambient.rkt" "compartment.rkt" "errors.rkt" "grant.rkt" "invoker.rkt" "registry.rkt")
(provide live-define live-form live-functions keep-with-functions! kept-with-functions function-key function-key-parts parts-gone-round own-grant)

;; ---- the functions of a part ------------------------------------------------------------------------

;; key: function-key's. own: the function as it is now. standing: what stands for it, and what arity that has; it is made anew when the function takes other
;; arguments. used: (vector generation wraps procedure in-window): what a call goes to, as long as the registry is of that generation; in-window: the same for a call on the
;; window's thread, or #f when that is no other.
(struct held-function (key owner [own #:mutable] [standing #:mutable] [used #:mutable]) #:authentic)

;; Owner -> its functions by module and name, in a box of the part's (ambient.rkt). Those of parts that have ended go when another part comes.
(define tables (box (hasheq)))
(define (table-of o)
  (define its (hash-ref (unbox tables) o #f))
  (cond [its (kept-value its)]
        [else
         (define kept (keep-for o (box (hash))))
         (let retry ()
           (define old (unbox tables))
           (define left (for/hasheq ([(x its) (in-hash old)] #:unless (owner-ended? x)) (values x its)))
           (unless (box-cas! tables old (hash-set left o kept)) (retry)))
         (kept-value kept)]))
(define (functions-of o) (let ([kept (hash-ref (unbox tables) o #f)]) (or (and kept (let ([its (kept-value kept)]) (and its (unbox its)))) (hash))))
;; The names of the functions of a loaded part that can be changed and gone round, each as (cons module name).
(define (live-functions o) (filter (lambda (k) (and (pair? k) (string? (car k)))) (hash-keys (functions-of o))))
;; Something else that is kept for as long as the part is there, under a symbol.
(define (keep-with-functions! o key value) (change-table! (table-of o) (lambda (t) (hash-set t key value))))
(define (kept-with-functions o key) (hash-ref (functions-of o) key #f))
(define (change-table! table f) (let retry () (define old (unbox table)) (unless (box-cas! table old (f old)) (retry))))

;; A grant for a door that the person's own part did not ask for, made when it is first needed, or #f. One for each request, as long as the part is there.
(define (own-grant o request)
  (define q (let still ([v request]) (cond [(string? v) (string->immutable-string v)] [(pair? v) (cons (still (car v)) (still (cdr v)))] [else v])))   ; a part could change it later
  (and (its-own? o) (known-request? q) (permission-of-door q)
       (or (kept-with-functions o (list 'grant q))
           (begin (keep-with-functions! o (list 'grant q) (make-grant q (owner-id o) (owner-custodian o) #:asks? #t))
                  (kept-with-functions o (list 'grant q))))))

;; What names a function of a part in the registry and in a request: "markdown/main.rkt/bold".
(define (function-key part module name) (string->immutable-string (format "~a/~a/~a" part module name)))
(define (function-key-parts key)
  (define m (and (string? key) (regexp-match #rx"^([^/]+)/([^/]+[.]rkt)/(.+)$" key)))
  (and m (list (string->symbol (cadr m)) (caddr m) (string->symbol (cadddr m)))))
;; The parts whose functions these requests are to go round.
(define (parts-gone-round requests)
  (for*/list ([q (in-list requests)] #:when (and (eq? 'wrap (car q)) (eq? 'function (caadr q))) [parts (in-value (function-key-parts (cadadr q)))] #:when parts) (car parts)))

;; What the definition gives its name: proc behind a function that is there already, or a new one. fixed: makes a procedure that takes as many arguments as proc,
;; when it takes no others, given what to call; it is much faster. #f for one that has optional arguments or keywords.
(define (live-procedure module name proc fixed)
  (define o (current-owner))
  (cond
    [(not (held? o)) proc]
    [else
     (define table (table-of o))
     (define at (cons module name))
     (define there (hash-ref (unbox table) at #f))
     (cond
       [(and there (same-arguments? (held-function-own there) proc))
        (set-own! there proc)
        (held-function-standing there)]
       [else
        (define f (or there (held-function (function-key (owner-id o) module name) o proc #f #f)))
        (set-own! f proc)
        (define standing (if fixed (fixed f) (any-arguments f proc)))
        (set-held-function-standing! f standing)
        (change-table! table (lambda (t) (hash-set t at f)))
        standing])]))
(define (set-own! f proc)
  (set-held-function-own! f proc)
  (set-held-function-used! f #f))
(define (same-arguments? a b)
  (define-values (needs-a takes-a) (procedure-keywords a))
  (define-values (needs-b takes-b) (procedure-keywords b))
  (and (= (procedure-arity-mask a) (procedure-arity-mask b)) (equal? needs-a needs-b) (equal? takes-a takes-b)))
(define (any-arguments f proc)
  (define all
    (make-keyword-procedure (lambda (names values . args) (keyword-apply (target f) names values args))
                            (lambda args (apply (target f) args))))
  (define-values (needs takes) (procedure-keywords proc))
  (define mask (procedure-arity-mask proc))
  (procedure-rename (if (null? takes) (procedure-reduce-arity-mask all mask) (procedure-reduce-keyword-arity-mask all mask needs takes)) (object-name proc)))

;; ---- what a call goes to ----------------------------------------------------------------------------

(define (target f)
  (define used (held-function-used f))
  (define its (if (and used (eqv? (vector-ref used 0) (registry-generation (current-registry)))) used (find-target! f used)))
  (or (and (vector-ref its 3) (in-window-call?) (vector-ref its 3)) (vector-ref its 2)))
(define (find-target! f used)
  (define r (current-registry))
  (define key (held-function-key f))
  (define wraps (filter (lambda (e) (holds? (entry-owner e) (name-request 'wrap 'function key))) (entries-for r 'wrap (cons 'function key))))
  (define same? (and used (equal? (map entry-id wraps) (map entry-id (vector-ref used 1)))))
  (define goes-to
    (cond [(null? wraps) (held-function-own f)]
          [same? (vector-ref used 2)]
          [else (with-wraps f (reverse wraps))]))
  (define in-window
    (cond [(null? wraps) #f]
          [same? (vector-ref used 3)]
          [(andmap (lambda (e) (may-run-in-place? (entry-owner e))) wraps) (with-wraps-in-window f (reverse wraps) goes-to)]
          [else #f]))
  (define its (vector (registry-generation r) wraps goes-to in-window))
  (set-held-function-used! f its)
  its)
;; The oldest is innermost, as for the wraps of an entry (register.rkt). One that fails as it is put round has been reported, and is left out.
(define (with-wraps f wraps)
  (for/fold ([proc (own (held-function-own f) (held-function-owner f) 'command)]) ([w (in-list wraps)])
    (with-handlers ([exn:fail? (lambda (_) proc)])
      (own ((entry-value w) proc) (entry-owner w) 'command))))

;; On the window's thread, where a part's code runs in place because elements and signals may be used there alone, all that goes round the function runs in place too: each as
;; its owner and by its clock, on this thread. So it is only for parts that may deal with elements. What one is given is cut down to what it may see, as everywhere. elsewhere: what a call goes to
;; that comes from another thread, as from work that one of them began.
(define (with-wraps-in-window f wraps elsewhere)
  (define subject (caddr (function-key-parts (held-function-key f))))
  (define (placed proc o)
    (make-keyword-procedure
     (lambda (names values-given . args)
       (if (in-window-call?) (call-placed proc o subject names values-given args) (keyword-apply elsewhere names values-given args)))))
  (for/fold ([proc (placed (held-function-own f) (held-function-owner f))]) ([w (in-list wraps)])
    (define o (entry-owner w))
    (define around (with-handlers ([exn:fail? (lambda (_reported) #f)]) (call-in-place o subject (lambda () ((owned-proc (entry-value w)) proc)))))
    (if (procedure? around) (placed around o) proc)))

;; ---- the definition ---------------------------------------------------------------------------------

;; (live-define "main.rkt" (name . arguments) body ...) or (live-define "main.rkt" name (lambda ...)).
(define-syntax (live-define stx)
  (syntax-case stx ()
    [(_ module (head . arguments) body ...) (quasisyntax/loc stx (live-define module head #,(datum->syntax #f (list* #'lambda #'arguments #'(body ...)) stx)))]
    [(_ module name function)
     (let* ([formals (syntax-case #'function () [(_ formals . _) #'formals] [_ #f])]
            [names (and formals (syntax->list formals))]
            [named (lambda (e) (syntax-property e 'inferred-name (syntax-e #'name)))]
            [plain? (and names (andmap identifier? names))])
       (with-syntax ([proc (named #'function)]
                     [fixed (if plain?
                                (with-syntax ([(argument ...) (generate-temporaries names)])
                                  (with-syntax ([standing (named #'(lambda (argument ...) ((target f) argument ...)))]) #'(lambda (f) standing)))
                                #'#f)])
         #'(define name (live-procedure module 'name proc fixed))))]))

;; form: one at the top of a module, as it was read. The same with live-define in the place of `define` when it defines a function.
(define (live-form module form)
  (define parts (syntax->list form))
  (define (symbol-of stx) (syntax-e stx))
  (cond
    [(not (and parts (>= (length parts) 3) (eq? 'define (symbol-of (car parts))))) form]
    [(or (pair? (syntax-e (cadr parts)))
         (and (= (length parts) 3) (identifier? (cadr parts))
              (let ([value (syntax-e (caddr parts))]) (and (pair? value) (identifier? (car value)) (memq (symbol-of (car value)) '(lambda λ))))))
     (datum->syntax form (list* #'live-define module (cdr parts)) form form)]
    [else form]))
