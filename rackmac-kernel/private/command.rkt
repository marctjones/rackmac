#lang racket/base
;; Commands (docs/KERNEL.md §7): declaring one, its context, filling its arguments and describing it. Running one is the
;; loop's (loop.rkt).
(require (for-syntax racket/base racket/syntax syntax/parse) racket/async-channel racket/contract/base racket/list racket/match racket/promise racket/string
         "ambient.rkt" "context.rkt" "document-services.rkt" "errors.rkt" "grant.rkt" "invoker.rkt" "key-chord.rkt" "kinds.rkt"
         "presentation-type.rkt" "presented.rkt" "register.rkt" "registry.rkt" "resolve.rkt" "scope.rkt" "value.rkt" "workspace.rkt")
(provide (struct-out command) make-command access-to-run (struct-out argument) make-argument define-command call-command command-of
         command-asks-for
         make-context context-value context-record context-setting context-argument-address context-refresh context-is
         make-invocation check-may-run cancelled cancelled? call-with-answers next-answer have-answers? current-answers
         fill-arguments complete-arguments (struct-out filled) commands-for command-condition call-invocation
         (struct-out command-limit) make-command-limit limits-at not-here)

;; repeatable?: whether Repeat may take a run of it. open?: whether any part may run it, because it touches nothing but its
;; arguments; another command takes a grant.
(struct command (name title help arguments applies procedure repeatable? open?)
  #:transparent
  #:guard (struct-guard/c symbol? string? string? list? procedure? procedure? boolean? boolean?))
;; type: presentation-type?. default: (context -> value) or #f, a proposed answer. many?: the argument is a list of them.
(struct argument (name type prompt default optional? from-subject? many?)
  #:transparent
  #:guard (struct-guard/c symbol? presentation-type? string? (or/c #f procedure?) boolean? boolean? boolean?))

(define (make-argument name type #:prompt [prompt #f] #:default [default #f] #:optional? [optional? #f]
                       #:from-subject? [from-subject? #f] #:many? [many? #f])
  (unless (presentation-type? type) (raise-argument-error 'make-argument "presentation-type?" type))
  (argument name type (or prompt (capital (presentation-type-noun type))) default optional? from-subject? many?))
(define (capital s) (if (string=? s "") s (string-append (string-upcase (substring s 0 1)) (substring s 1))))

(define (always _ctx) #t)
(define (make-command name procedure #:title title #:help help #:arguments [arguments '()] #:applies [applies always]
                      #:repeatable? [repeatable? #t] #:open? [open? #f])
  (define twice (check-duplicates (map argument-name arguments)))
  (when twice (raise-arguments-error 'make-command "an argument is declared twice" "command" name "argument" twice))
  (command name title help arguments applies procedure repeatable? open?))

(define-registry-kind command
  #:key symbol? #:value command? #:role 'command
  #:prepare
  (lambda (r e)
    (define c (entry-value e))
    (unless (eq? (command-name c) (entry-key e))
      (raise-arguments-error 'register! "a command is registered under its own name" "key" (entry-key e) "name" (command-name c)))
    (unless (takes? (command-procedure c) (add1 (length (command-arguments c))))
      (raise-arguments-error 'register! "the procedure does not take the context and the declared arguments" "command" (entry-key e)
                             "arguments" (map argument-name (command-arguments c))))
    ;; A predicate is asked for every menu, so it has a callback's limits, not a body's.
    (define applies (command-applies c))
    (struct-copy command c [applies (if (owned? applies) (owned-as applies 'callback) applies)]))
  #:doc "Something a person can do.")

;; That a command which is there for documents of several kinds can do nothing in some of them, such as those whose file has no place for what it makes. It is
;; then grey, and whoever chooses it all the same is told why. note: the same in a word or two, for a menu, or #f. when: whether it is so now, of a
;; context; #f when it always is.
(struct command-limit (why note when)
  #:transparent
  #:guard (struct-guard/c string? (or/c #f string?) (or/c #f procedure?)))
(define (make-command-limit why #:note [note #f] #:when [when #f]) (command-limit why note when))
(define-registry-kind command-limit
  #:key symbol? #:value command-limit? #:combine 'all #:role 'callback
  #:access (lambda (r e) (if (own-name? r 'command (entry-key e) (entry-owner e)) 'anyone (name-request 'replace 'command (entry-key e))))
  #:doc "Why a command can do nothing in a scope.")

(define-registry-kind key-binding
  #:key key-chord? #:value invocation-template?
  #:access (lambda (r e) (access-to-run r (list (invocation-template-command (entry-value e))) (entry-owner e)))
  #:taken 'leave-out   ; the command is there without its key
  #:doc "What a key does, in a scope.")

;; What a part has to have been given to register something that runs these commands with a person's power, such as a key or an
;; item of a menu: nothing for its own and the open ones, and for another's the grant to call it. The first that it lacks.
(define (access-to-run r names o)
  (or (for/first ([name (in-list names)] #:unless (may-have-run? r name o)) (name-request 'call 'command name)) 'anyone))
(define (may-have-run? r name o)
  (define e (newest-entry r 'command name))
  (or (own-name? r 'command name o) (and e (command-open? (entry-value e))) (holds? o (name-request 'call 'command name))))

;; ---- define-command (§7.1) ------------------------------------------------------------------------

(begin-for-syntax
  (define-splicing-syntax-class argument-option
    #:attributes (code)
    (pattern (~seq #:prompt e:expr) #:with code #'(#:prompt e))
    (pattern (~seq #:default e:expr) #:with code #'(#:default e))
    (pattern (~seq #:optional) #:with code #'(#:optional? #t))
    (pattern (~seq #:from-subject) #:with code #'(#:from-subject? #t))
    (pattern (~seq #:many) #:with code #'(#:many? #t)))
  (define-syntax-class argument-spec
    #:attributes (id code)
    #:description "an argument, [name type option ...]"
    (pattern [id:id type:expr o:argument-option ...]
      #:with (part ...) (apply append (map syntax->list (syntax->list #'(o.code ...))))
      #:with code #'(make-argument 'id type part ...))
    (pattern id:id
      #:fail-when #'id (format "the argument ~a has no type: write [~a type]" (syntax-e #'id) (syntax-e #'id))
      #:with code #'#f)
    (pattern [id:id]
      #:fail-when #'id (format "the argument ~a has no type: write [~a type]" (syntax-e #'id) (syntax-e #'id))
      #:with code #'#f)))

;; The body sees its context as `ctx`, and its arguments by name.
(define-syntax (define-command stx)
  (syntax-parse stx
    [(_ (name:id a:argument-spec ...)
        (~alt (~once (~seq #:title title:expr) #:name "#:title option") (~once (~seq #:help help:expr) #:name "#:help option")
              (~optional (~seq #:applies applies:expr)) (~optional (~seq #:repeatable? repeatable:expr))
              (~optional (~seq #:open? open:expr))
              (~optional (~seq #:scope scope:expr))) ...
        body:expr ...+)
     #:with ctx (format-id #'name "ctx" #:source #'name)
     #`(define name
         (begin
           (register!* 'command 'name
                       (make-command 'name (let ([name (lambda (ctx a.id ...) body ...)]) name)
                                     #:title title #:help help #:arguments (list a.code ...)
                                     (~? (~@ #:applies applies)) (~? (~@ #:repeatable? repeatable)) (~? (~@ #:open? open)))
                       #:scope (~? scope everywhere) #:doc help #:site #,(site-of stx))
           (command-caller 'name)))]))

(define (command-caller name)
  (procedure-rename (lambda (ctx . arguments) (call-command name ctx arguments)) name))

(define (command-of name chain)
  (or (resolve 'command name chain) (raise-unknown "there is no command named ~a" name)))

;; A command has its own owner's power, so a part may have run only its own, those it was given, and the open ones (#937).
(define (check-may-run e by)
  (define c (entry-value e))
  (unless (or (same-owner? by (entry-owner e)) (command-open? c))
    (need! by (name-request 'call 'command (command-name c)) (format "run the command ~a" (command-name c)))))

;; The command's body, with its wraps, inside whatever run is going on (§7.8): no hooks, nothing recorded. Gives the
;; invocations it returned, which follow it.
(define (call-command name ctx arguments)
  (define by (current-owner))
  (define e (command-of name (context-scope ctx)))
  (define c (entry-value e))
  (check-may-run e by)
  (define here (if (held? by) (asked-by (context-refresh ctx) by) ctx))
  (define declared (command-arguments c))
  (unless (<= (length arguments) (length declared)) (too-many c arguments))
  (define all
    (for/list ([a (in-list declared)] [i (in-naturals)])
      (cond [(and (argument-optional? a) (< i (length arguments)) (not (list-ref arguments i))) #f]
            [(< i (length arguments)) (check-argument c a (let ([v (list-ref arguments i)]) (if (presented? v) (presented-value v) v)))]
            [(argument-optional? a) #f]
            [else (raise-arguments-error name "an argument is missing" "argument" (argument-name a))])))
  (body-result name (apply (wrapped-value e (command-procedure c)) here all)))

(define (body-result name v)
  (define results (cond [(void? v) '()] [(list? v) v] [else (list v)]))
  (for ([r (in-list results)] #:unless (invocation? r))
    (raise-arguments-error name "a command returns invocations, or nothing" "returned" r))
  results)

(define (command-asks-for c)
  (string-join (for/list ([a (in-list (command-arguments c))] #:unless (argument-from-subject? a))
                 (define noun (presentation-type-noun (argument-type a)))
                 (string-append (cond [(argument-many? a) "one or more of "] [(regexp-match? #rx"^[aeiouAEIOU]" noun) "an "] [else "a "]) noun
                                (if (argument-optional? a) " (optional)" "")))
               ", "))

;; ---- context (§7.4) -------------------------------------------------------------------------------

(define (make-context w #:view [view (workspace-focus w)] #:subject [subject no-subject] #:source [source 'script]
                      #:extend? [extend? #f])
  (define v (and view (hash-ref (workspace-views w) view #f)))
  (when (and view (not v)) (raise-arguments-error 'make-context "there is no such view" "view" view))
  (context w view (and v (view-state-ref v)) subject (make-scope-chain w (current-registry) view) source extend?
           (caller-named (current-owner) source) #f (hasheq)))
;; Who had a command run, as it is told.
(define (caller-named by source) (if (and (not (held? by)) (memq source person-sources)) 'person (owner-id by)))

;; The same context over the whole workspace as it is now: for a body that committed and goes on, and for what a part had
;; run. The invoker cuts it down again for a callee that is a part.
(define (context-refresh ctx)
  (define w (current-workspace))
  (define r (current-registry))
  (define chain (context-scope ctx))
  (cond
    [(and (eq? w (context-workspace ctx)) (eq? w (scope-chain-workspace chain)) (eq? r (scope-chain-registry chain))) ctx]
    [else
     (define view (and (hash-has-key? (workspace-views w) (context-view ctx)) (context-view ctx)))
     (struct-copy context ctx [workspace w] [scope (if view (make-scope-chain w r view) (root-scope-chain w r (context-document ctx)))])]))
(define (context-is ctx #:run [run (context-run ctx)] #:addresses [addresses (context-addresses ctx)] #:source [source (context-source ctx)]
                    #:subject [subject (context-subject ctx)])
  (struct-copy context ctx [run run] [addresses addresses] [source source] [subject subject]))

(define (context-record ctx) (and (context-document ctx) (workspace-document (context-workspace ctx) (context-document ctx))))
(define (context-value ctx)
  (define r (context-record ctx))
  (and r (document-record-value r)))
(define (context-setting ctx name) (setting-ref name (context-scope ctx)))
(define (context-argument-address ctx name) (hash-ref (context-addresses ctx) name #f))

;; ---- cancel and answers (§7.3) --------------------------------------------------------------------

(struct cancel-value () #:property prop:custom-write (lambda (v port mode) (write-string "#<cancelled>" port)))
(define cancelled (cancel-value))
(define (cancelled? v) (eq? v cancelled))

;; A channel holding the answers still to be used, so that the command's thread and the test's see the same ones.
(define current-answers (make-parameter #f))
(define (have-answers?) (and (current-answers) #t))
(define (call-with-answers answers thunk)
  (define left (make-async-channel))
  (for ([a (in-list answers)]) (async-channel-put left (list a)))
  (begin0 (parameterize ([current-answers left]) (thunk))
          (let ([unused (let loop () (match (async-channel-try-get left) [(list a) (cons a (loop))] [_ '()]))])
            (unless (null? unused) (raise-arguments-error 'call-with-answers "some answers were not asked for" "left over" unused)))))
;; #f is the answer that cancels.
(define (next-answer c a)
  (match (async-channel-try-get (current-answers))
    [(list #f) cancelled]
    [(list v) (check-argument c a v)]
    [_ (raise-arguments-error (command-name c) "no answer is left for an argument" "argument" (argument-prompt a))]))

;; ---- filling arguments (§7.3, PRESENTATIONS.md §8.2) ----------------------------------------------

(define (value-of v) (if (presented? v) (presented-value v) v))
(define (accepts? a v)
  (define t (argument-type a))
  (if (argument-many? a)
      (and (list? v) (andmap (lambda (x) (presentation-type-accepts? t (value-of x))) v))
      (presentation-type-accepts? t (value-of v))))
(define (check-argument c a v)
  (unless (accepts? a v)
    (raise-arguments-error (command-name c) (format "expected ~a~a" (if (argument-many? a) "a list, each a " "a ") (presentation-type-noun (argument-type a)))
                           "argument" (argument-name a) "given" (value-of v)))
  v)
(define (too-many c given)
  (raise-arguments-error (command-name c) "more arguments than the command declares" "declared" (map argument-name (command-arguments c)) "given" given))

;; What the subject offers for the argument, or #f.
(define (from-subject a s)
  (define focus (subject-focus s))
  (define selection (subject-selection s))
  (cond
    [(argument-many? a) (for/first ([v (in-list (list selection (if focus (list focus) '())))] #:when (and (pair? v) (accepts? a v))) v)]
    [else (for/first ([v (in-list (append (if focus (list focus) '()) (if (= (length selection) 1) selection '())
                                          (if (subject-range s) (list (subject-range s)) '())))]
                      #:when (accepts? a v))
            v)]))

;; given: one per argument: a value, a `presented`, '#:subject, '#:document, '#:none or '#:missing. missing: the arguments to ask for.
(struct filled (given missing) #:transparent)

;; Without asking. '#:subject stays '#:subject here, so that a recording reads the subject again; one that the subject
;; cannot fill is missing.
(define (fill-arguments c given ctx)
  (define declared (command-arguments c))
  (when (> (length given) (length declared)) (too-many c given))
  (define slots
    (for/list ([a (in-list declared)] [i (in-naturals)])
      (define v (if (< i (length given)) (list-ref given i) '#:missing))
      (cond
        ;; A command that changes a document is handed the one it is run on.
        [(and (memq v '(#:missing #:document)) (eq? (argument-type a) document-handle-type)) (if (context-document ctx) '#:document '#:missing)]
        [(and (memq v '(#:missing #:subject)) (or (argument-from-subject? a) (eq? v '#:subject)) (from-subject a (context-subject ctx))) '#:subject]
        [(memq v '(#:missing #:subject #:none)) (if (argument-optional? a) '#:none '#:missing)]
        [else (check-argument c a v)])))
  (filled slots (for/list ([a (in-list declared)] [v (in-list slots)] #:when (eq? v '#:missing)) a)))

;; What a command may do with the document it is run on, and with no other.
(define (hand-document number) (call-service 'documents 'hand number '(read commit-one)))

;; What the body gets: (values arguments addresses), or the name of an argument whose thing on screen no longer exists.
(define (complete-arguments c slots ctx)
  (define w (context-workspace ctx))
  (let loop ([as (command-arguments c)] [slots slots] [values-so-far '()] [addresses (hasheq)])
    (cond
      [(null? as) (values (reverse values-so-far) addresses)]
      [else
       (define a (car as))
       (define raw (match (car slots) ['#:none #f] ['#:document (hand-document (context-document ctx))] ['#:subject (from-subject a (context-subject ctx))] [v v]))
       (define now (cond [(presented? raw) (refresh-presented w raw)]
                         [(and (argument-many? a) (list? raw)) (map (lambda (x) (if (presented? x) (refresh-presented w x) x)) raw)]
                         [else raw]))
       (define gone? (or (and (presented? raw) (not now)) (and (argument-many? a) (list? raw) (for/or ([x now] [r raw]) (and (presented? r) (not x))))))
       (cond
         [(or gone? (and (not (eq? (car slots) '#:none)) (not (accepts? a now)))) (values #f (argument-name a))]
         [else
          (define where (cond [(presented? now) (presented-address now)]
                              [(and (list? now) (ormap presented? now)) (map (lambda (x) (and (presented? x) (presented-address x))) now)]
                              [else #f]))
          (loop (cdr as) (cdr slots) (cons (if (and (argument-many? a) (list? now)) (map value-of now) (value-of now)) values-so-far)
                (if where (hash-set addresses (argument-name a) where) addresses))])])))

;; ---- invocations (§7.7) ---------------------------------------------------------------------------

;; What a part passes on when it has a command run: the document it was given and its own name, never the person's (docs/
;; REDESIGN.md §3.4, rule 2).
(define (asked-by ctx by)
  (struct-copy context ctx [source 'script] [caller (owner-id by)] [extend? #f]))

;; Only the kernel's own code says that a person's key or click started something; from a part it is a script's.
(define (make-invocation name ctx #:arguments [arguments '()] #:key [key #f])
  (define by (current-owner))
  (invocation name arguments (if (held? by) (asked-by ctx by) ctx) key by))

;; Runs an invocation inside the command that is running, as call-command does, with its arguments found as they are for a run of its own. Nobody
;; can be asked by then, so an argument that is missing or gone is an error, and so is a command that does not apply. Gives what follows it.
(define (call-invocation inv)
  (define name (invocation-command inv))
  (define ctx (context-refresh (invocation-context inv)))
  (define c (entry-value (command-of name (context-scope ctx))))
  (define (cannot why) (raise-refused "\u201c~a\u201d ~a" (regexp-replace* #rx"&(.)" (command-title c) "\\1") why))
  (cond [((limits-at ctx) name) => (lambda (l) (raise-refused "~a" (not-here c l)))])
  (unless (applies? c ctx) (cannot "does not apply here"))
  (match-define (filled slots missing) (fill-arguments c (invocation-arguments inv) ctx))
  (unless (null? missing) (cannot (format "needs ~a" (argument-prompt (car missing)))))
  (define-values (arguments addresses) (complete-arguments c slots ctx))
  (unless arguments (cannot "is for something that no longer exists"))
  (call-command name (context-is ctx #:addresses addresses) arguments))

;; ---- what can be done with a value (PRESENTATIONS.md §8.3) ----------------------------------------

;; The commands with an argument that takes the values from the subject, and that apply; the type's default first, then
;; by owner and title.
(define (commands-for ctx values)
  (define s (if (= (length values) 1) (subject (car values) '() #f) (subject #f values #f)))
  (define here (context-is ctx #:subject s))
  (define chain (context-scope ctx))
  (define r (scope-chain-registry chain))
  (define default (and (pair? values) (default-command (car values) r)))
  (define found
    (for*/list ([name (in-list (remove-duplicates (map entry-key (entries-of r 'command)) eq?))]
                [e (in-value (resolve 'command name chain))]
                #:when e
                [c (in-value (entry-value e))]
                #:when (for/or ([a (in-list (command-arguments c))]) (and (argument-from-subject? a) (from-subject a s) #t))
                #:when (applies? c here))
      e))
  (define (key e)
    (list (if (eq? (entry-key e) default) 0 1) (symbol->string (owner-id (entry-owner e))) (command-title (entry-value e))))
  (define (key<? a b)
    (cond [(not (= (first a) (first b))) (< (first a) (first b))]
          [(not (string=? (second a) (second b))) (string<? (second a) (second b))]
          [else (string-ci<? (third a) (third b))]))
  (map entry-value (sort found key<? #:key key #:cache-keys? #t)))
(define (default-command p r)
  (let loop ([type (and (presented? p) (presented-type p))] [seen '()])
    (define e (and type (not (memq type seen)) (newest-entry r 'presentation-type type)))
    (and e (or (presentation-type-default (entry-value e)) (loop (presentation-type-parent (entry-value e)) (cons type seen))))))
;; A predicate that fails has been reported, and its command does not apply.
(define (applies? c ctx)
  (and (not ((limits-at ctx) (command-name c))) (with-handlers ([exn:fail? (lambda (_) #f)]) (and ((command-applies c) ctx) #t))))
(provide applies?)
;; Which limit a command has in this context, by its name, or #f. A question that several limits have is asked once.
(define (limits-at ctx)
  (define chain (context-scope ctx))
  (define (holds? when) (with-handlers ([exn:fail? (lambda (_) #f)]) (and (when ctx) #t)))
  (define answers     ; condition -> promise of a boolean
    (delay (for*/hash ([e (in-list (resolve-every 'command-limit chain))] [when (in-value (command-limit-when (entry-value e)))] #:when when)
             (values (condition when) (delay (holds? when))))))
  (define (so? l) (let ([when (command-limit-when l)]) (or (not when) (force (hash-ref (force answers) (condition when))))))
  (lambda (name) (for/or ([e (in-list (resolve-all 'command-limit name chain))]) (and (so? (entry-value e)) (entry-value e)))))
;; What the person is told. Without the mark of the letter that a menu underlines.
(define (not-here c limit) (format "~a: ~a" (regexp-replace* #rx"&(.)|\u2026" (command-title c) (lambda (_ letter) (or letter ""))) (command-limit-why limit)))
;; What a command's condition is known by: the same for those that have the same procedure for it, whose answers in one context are the same.
(struct condition (asks)
  #:property prop:equal+hash (list (lambda (a b _) (equal? (asked a) (asked b))) (lambda (a _) (equal-hash-code (asked a))) (lambda (a _) 1)))
(define (asked c) (let ([asks (condition-asks c)]) (if (owned? asks) (owned-proc asks) asks)))
(define (command-condition c) (condition (command-applies c)))

;; ---- the asker (§7.6) -----------------------------------------------------------------------------

(declare-service! 'asker
                  (-> command? (listof argument?) context? (->* ((or/c cancelled? list?)) (#:ended (or/c #f (-> any/c any))) any) any)
                  (lambda (c missing ctx answer)
                    (raise-arguments-error (command-name c) "it asks for something, and nothing here can ask: use call-with-answers"
                                           "asks for" (string-join (map argument-prompt missing) ", ")))
                  "Asks a person for a command's missing arguments. #:ended is told how the command ended then: as run-command gives it, or (cons 'raise exception).")
