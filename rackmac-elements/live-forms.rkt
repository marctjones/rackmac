#lang racket/base
;; TRIAL: `(require rackmac/live)`, the forms of Rally's language for interfaces for a part: a copy of rally/private/language/syntax.rkt (rally #597) without windows and the module's own form. What
;; differs is marked HAND. The controls are those of rackmac/elements, which passed-names.rkt marks, and what runs is live-running.rkt.
(require (for-syntax racket/base racket/list syntax/parse "passed-names.rkt" "../rally/rally/private/base/nearest-name.rkt")
         "live-running.rkt" (only-in "../rally/rally/private/tree/signal.rkt" signal signal? signal-set! writable-signal?) "owners.rkt"
         (only-in "elements.rkt" computed slider list-view tree progress wrap-row grid stack scroll-area row column text-field text-area number-field combo-box text button checkbox switch radio-group choice image icon-button action action-with))
(provide state (rename-out [derived derive]) part each snapshot signal-of      ; derived is a name of rackmac/shell already
         (rename-out [app #%app]))

(begin-for-syntax
  ;; What the name of a state, a derived value or a parameter is bound to. variable: it holds the signal, or for a parameter perhaps a constant.
  ;; may-set: 'yes, 'no, or 'perhaps, which shows only when the program runs
  (struct live (variable may-set)
    #:property prop:set!-transformer
    (lambda (self stx)
      (syntax-parse stx
        #:literals (set!)
        [(set! x v)
         (when (eq? (live-may-set self) 'no) (raise-syntax-error #f "it follows from state, and can't be set" stx #'x))
         (quasisyntax/loc stx (live-set! 'x #,(live-variable self) v))]
        [(x a ...) (datum->syntax stx (cons (quasisyntax/loc #'x (live-ref #,(live-variable self))) #'(a ...)) stx)]
        [x:id (quasisyntax/loc stx (live-ref #,(live-variable self)))])))
  ;; a part: applied, its arguments are followed; anywhere else it is a procedure of plain values
  (struct part-name (variable names)
    #:property prop:procedure
    (lambda (self stx)
      (syntax-parse stx
        [(x a ...) (check-options! stx #'x (syntax->list #'(a ...)) (part-name-names self))
                   (quasisyntax/loc stx (without-reading (lambda () (#%app #,(part-name-variable self) #,@(follow-all (syntax->list #'(a ...)) (lambda (k) 'given))))))]
        [_ (part-name-variable self)])))

  ;; a procedure of Rally's of which these arguments may be a signal: keywords, and numbers of positional ones
  #;(struct following (real keys names)
    #:property prop:procedure
    (lambda (self stx)
      (syntax-case stx ()
        [(_ a ...) (quasisyntax/loc stx (#%app #,(following-real self) #,@(follow-all (syntax->list #'(a ...)) (lambda (k) (and (memv k (following-keys self)) 'value)))))]
        [_ (following-real self)])))

  (define window-options '(title edited? file width height theme follow-appearance can-close? on-close on-activate menu-bar? x y screen placement min-width min-height resizable? owner modal? icon document focus menus on-open))
  (define (value-of id) (syntax-local-value id (lambda () #f)))
  (define (live-of s) (and (identifier? s) (let ([v (value-of s)]) (and (live? v) v))))
  (define (check-options! stx who args names)
    (for ([a (in-list args)] #:when (keyword? (syntax-e a)))
      (define given (string->symbol (keyword->string (syntax-e a))))
      (unless (memq given names)
        (define meant (nearest-name given names))
        (raise-syntax-error (syntax-e who) (if meant (format "no option ~s; did you mean #:~a?" (syntax-e a) meant) (format "no option ~s" (syntax-e a))) stx a))))

  (define-syntax-rule (is? id name ...) (or (free-identifier=? id #'name) ...))
  (define (head-of s) (define e (syntax-e s)) (and (pair? e) (identifier? (car e)) (car e)))
  ;; The first live name that s reads when it is evaluated: not in a procedure, nor where the program says snapshot
  (define (read-now s)
    (let find ([s s])
      (cond [(live-of s) s]
            [(identifier? s) #f]
            [(head-of s) => (lambda (h) (if (or (is? h lambda λ case-lambda quote quote-syntax snapshot signal-of) (makes-element? h) #f) #f (or (find h) (find-in (cdr (syntax-e s)) find))))]
            [else (find-in (syntax-e s) find)])))
  (define (find-in e find)
    (cond [(pair? e) (or (find-in (car e) find) (find-in (cdr e) find))]
          [(syntax? e) (find e)]
          [else #f]))
  (define (constant? s)
    (cond [(identifier? s) (not (live-of s))]
          [(head-of s) => (lambda (h) (or (is? h lambda λ case-lambda quote snapshot) (makes-element? h)))]
          [else (not (pair? (syntax-e s)))]))
  (define (makes-element? h) (define v (value-of h)) (or (and (passed-on? v) ((passed-on-names v)) #t) (part-name? v)))      ; HAND

  ;; An argument. kind: 'value, or 'child for one that may be an element, or 'given for a part's, which gets a state itself, to set it
  (define (follow-one s kind)
    (cond
      [(constant? s) s]
      [(and (live-of s) (eq? kind 'given)) (live-variable (live-of s))]
      [(and (live-of s) (eq? kind 'value)) #`(follow-name #,(live-variable (live-of s)))]
      [(eq? kind 'given) (follow-one s 'value)]
      [(eq? kind 'value) (quasisyntax/loc s (follow (lambda () #,s)))]
      [else (or (choice-of-children s kind) (quasisyntax/loc s (follow-child (lambda () #,s) #,@(several kind))))]))
  ;; What puts several children of a row or a column in place of one: kind is its name and its options that say how they stand, or 'child
  (define (several kind)
    (if (pair? kind) (list #`(lambda (them) (#%app #,(car kind) #,@(cdr kind) them))) '()))
  (define (child-of who args)
    (if (is? who row column) (cons who (append* (for/list ([k '(#:gap #:align)]) (define v (after-keyword args k)) (if v (list (datum->syntax #f k) (follow-one v 'value)) '())))) 'child))
  ;; An if, cond, case, when or unless with one expression in each branch: what is shown stays while the branch does
  (define (choice-of-children s kind)
    (define (choose which branches)
      (quasisyntax/loc s (choose-child (lambda () #,which) (vector #,@(for/list ([b (in-list branches)]) #`(lambda () #,(follow-one b kind))))
                                   #,@(several kind))))
    (syntax-parse s
      #:literals (if when unless cond else case)
      [(if c a b) (choose #'(if c 0 1) (list #'a #'b))]
      [(when c a) (choose #'(if c 0 #f) (list #'a))]
      [(unless c a) (choose #'(if c #f 0) (list #'a))]
      [(cond [c a] ... [else b])
       #:with (n ...) (range (length (syntax->list #'(c ...))))
       (choose #`(cond [c 'n] ... [else '#,(length (syntax->list #'(c ...)))]) (append (syntax->list #'(a ...)) (list #'b)))]
      [(cond [c a] ...) #:with (n ...) (range (length (syntax->list #'(c ...)))) (choose #'(cond [c 'n] ... [else #f]) (syntax->list #'(a ...)))]
      [(case v [(d ...) a] ... (~optional [else b]))
       #:with (n ...) (range (length (syntax->list #'(a ...))))
       (choose #`(case v [(d ...) 'n] ... [else '#,(if (attribute b) (length (syntax->list #'(a ...))) #f)]) (append (syntax->list #'(a ...)) (if (attribute b) (list #'b) '())))]
      [_ #f]))
  ;; args: with keywords. kind-of: a keyword, or the number of a positional one -> 'value, 'child or #f, which leaves it as it is
  (define (follow-all args kind-of)
    (let loop ([as args] [n 0])
      (cond [(null? as) '()]
            [(and (keyword? (syntax-e (car as))) (pair? (cdr as)))
             (define kind (kind-of (syntax-e (car as))))
             (list* (car as) (if kind (follow-one (cadr as) kind) (cadr as)) (loop (cddr as) n))]
            [else (define kind (kind-of n))
                  (cons (if kind (follow-one (car as) kind) (car as)) (loop (cdr as) (add1 n)))])))
  (define (after-keyword args k)
    (cond [(null? args) #f] [(and (eq? (syntax-e (car args)) k) (pair? (cdr args))) (cadr args)] [else (after-keyword (cdr args) k)]))
  (define (first-positional args)
    (cond [(null? args) #f] [(keyword? (syntax-e (car args))) (and (pair? (cdr args)) (first-positional (cddr args)))] [else (car args)]))

  ;; What a control shows and a person changes, and the event that tells of it, when the program gave no such event itself
  (define shown-and-told '((#:checked? . #:on-change) (#:value . #:on-change) (#:selected . #:on-change) (#:selected . #:on-select) (#:position . #:on-change) (#:open? . #:on-dismiss)))
  (define (writes who names args stx)
    (define (has? event) (memq (string->symbol (keyword->string event)) names))
    (define-values (target event)
      (cond [(is? who text-field text-area number-field combo-box) (values (first-positional args) '#:on-change)]
            [else (define found (for/first ([p (in-list shown-and-told)] #:when (and (after-keyword args (car p)) (has? (cdr p)))) p))
                  (values (and found (after-keyword args (car found))) (and found (cdr found)))]))
    (define its (and target (live-of (bare target))))
    (cond
      [(or (not its) (not (has? event)) (after-keyword args event)) '()]
      [(eq? (live-may-set its) 'no)
       (raise-syntax-error (syntax-e who) (format "~a follows from state, so nothing could keep what a person enters here; give a state, or say with ~s what happens" (syntax-e target) event) stx target)]
      [else (list (datum->syntax #f event)
                  (if (eq? event '#:on-dismiss) #`(closer #,(live-variable its)) #`(writer #,(live-variable its))))]))

  ;; Without the plain-value that the other notation puts around a value
  (define (bare s) s)
  ;; The forms of a body, whose definitions of plain values are looked at
  (define (checked-body forms)
    (for/list ([f (in-list forms)])
      (define h (head-of f))
      (syntax-parse f
        [(d x:id v:expr) #:when (is? #'d define) (quasisyntax/loc f (checked-define x v #,f))]
        [_ f]))))

(define (closer v) (and (writable-signal? v) (lambda () (signal-set! v #f) (void))))

;; What is wrong with a control however the program runs: found while it is compiled
(define-for-syntax (check-control! who names args stx)
  (define (say message at) (raise-syntax-error (syntax-e who) message stx at))
  (when (and (is? who text-field text-area number-field combo-box slider radio-group choice icon-button list-view tree progress)
             (not (after-keyword args '#:name)) (not (after-keyword args '#:labelled-by)))
    (say "it needs a #:name: what a screen reader calls it, which nothing else in the window tells" #f))
  (let loop ([as args])
    (cond [(null? as) (void)]
          [(and (keyword? (syntax-e (car as))) (pair? (cdr as)))
           (define h (head-of (cadr as)))
           (when (and h (is? h set!) (regexp-match? #rx"^(on-|action$)" (keyword->string (syntax-e (car as)))))
             (say (format "~s wants a procedure, and this would be done at once: (lambda () ~s)" (syntax-e (car as)) (syntax->datum (cadr as))) (cadr as)))
           (loop (cddr as))]
          [else (when (and (is? who row column wrap-row grid stack scroll-area) (or (string? (syntax-e (car as))) (number? (syntax-e (car as)))))
                  (say (format "~s is no element; to show it write (text ~s)" (syntax-e (car as)) (if (string? (syntax-e (car as))) (syntax-e (car as)) (format "~a" (syntax-e (car as))))) (car as)))
                (loop (cdr as))])))

;; ---- applications -----------------------------------------------------------------------------------

(define-syntax (app stx)
  (define call (cdr (syntax-e stx)))
  (define its (and (syntax? call) (syntax-property call 'rally-constructor)))
  (cond
    [its
     (define who (car its))
     (define args (cdr (syntax->list call)))
     (check-options! (datum->syntax call (cons who args) call) who args (cons 'key (cdr its)))      ; HAND: Rally checks its own as it expands them
     (check-control! who (cdr its) args (datum->syntax call (cons who args) call))      ; as it is written, for the message
     ;; what these show first is no element. Any other may hold some, which shows when it runs
     (define first-kind (if (is? who text checkbox switch text-field text-area number-field combo-box radio-group choice image icon-button) 'value (child-of who args)))
     (define child-kind (child-of who args))
     (quasisyntax/loc stx
       (without-reading (lambda () (#%app #,(car (syntax-e call)) #,@(follow-all args (lambda (k) (cond [(keyword? k) (if (eq? k '#:key) #f 'value)] [(eqv? k 0) first-kind] [else child-kind])))
                                          #,@(writes who (cdr its) args call)))))]
    [else (syntax-case stx () [(_ . more) (syntax/loc stx (#%app . more))])]))

;; ---- definitions ------------------------------------------------------------------------------------

(define-syntax (state stx)
  (syntax-parse stx
    [(_ name:id #:from s:expr) #'(begin (define its (state-from 'name s)) (define-syntax name (live #'its 'perhaps)))]
    [(_ name:id v:expr) #'(begin (define its (call-as-part-with v (lambda (first-one) (signal first-one #:name 'name)))) (define-syntax name (live #'its 'yes)))]
    [(_ name:id) (raise-syntax-error #f "a state needs a value to begin with" stx)]))
(define (call-as-part-with v make) (call-as-part (lambda () (make v))))      ; HAND: the value is worked out as the part
(define (state-from name s)
  (unless (signal? s) (raise-argument-error 'state "signal?" s))
  s)
(define-syntax (derived stx)
  (syntax-parse stx
    [(_ name:id v:expr) #'(begin (define its (derived-of (lambda () v) 'name)) (define-syntax name (live #'its 'no)))]))
(define-syntax-rule (snapshot e) (value-now (lambda () e)))
(define-syntax (signal-of stx)
  (syntax-parse stx
    [(_ x:id) #:when (live-of #'x) #`(a-signal #,(live-variable (live-of #'x)))]
    [(_ e:expr) (quasisyntax/loc stx (derived-of (lambda () e) #f))]))
(define (a-signal v) (if (signal? v) v (computed (lambda () v))))

;; (define x v) among the definitions of a module, a window or a part. original: the form as it is written
(define-syntax (checked-define stx)
  (syntax-parse stx
    [(_ x v original)
     (define h (head-of #'v))
     (cond
       [(read-now #'v)
        => (lambda (s)
             (define-values (define-name snapshot-form) (if (and h (eq? (syntax-e h) 'quoted-groups)) (values "def" "snapshot(...)") (values "define" "(snapshot ...)")))     ; Rhombus's (translate.rkt)
             (raise-syntax-error #f (format "this reads ~a once, and would not follow it: write derived in place of ~a, or ~a around the value to keep what it is now" (syntax-e s) define-name snapshot-form) #'original s))]
       [(or (not (pair? (syntax-e #'v))) (and h (is? h lambda λ case-lambda quote snapshot signal-of))) #'original]
       [else
        (define where (format "~a:~a:~a" (let ([s (syntax-source #'original)]) (if (path? s) (let-values ([(_b name _d) (split-path s)]) name) s)) (syntax-line #'original) (syntax-column #'original)))
        #`(begin (define-values () (begin (start-noting!) (values)))
                 original
                 (define-values () (begin (stop-noting! 'x #,where) (values))))])]))

;; ---- parts ------------------------------------------------------------------------------

(begin-for-syntax
  (define-splicing-syntax-class option (pattern (~seq k:keyword v:expr)))
  ;; a parameter as a procedure's, and what its name is bound to in the body
  (define-splicing-syntax-class parameter
    #:attributes (name variable [formal 1] keyword)
    (pattern (~seq (~optional k:keyword) (~or* name:id [name:id default:expr]))
             #:with variable (car (generate-temporaries #'(name)))
             #:attr keyword (and (attribute k) (string->symbol (keyword->string (syntax-e #'k))))
             #:with (formal ...) #`(#,@(if (attribute k) (list #'k) '()) #,(if (attribute default) #'[variable default] #'variable)))))

;; Its forms, then its element, which follows state as an argument does
(define-syntax (body stx)
  (syntax-parse stx
    [(_ form ...)
     (define forms (syntax->list #'(form ...)))
     #`(let () #,@(checked-body (drop-right forms 1)) (child #,(last forms)))]))
(define-syntax (child stx) (syntax-case stx () [(_ e) (follow-one #'e 'child)]))
(define-syntax-rule (with-parameters ([name variable] ...) e)
  (let-syntax ([name (live #'variable 'perhaps)] ...) e))

(define-syntax (part stx)
  (syntax-parse stx
    [(_ (name:id p:parameter ...) form:expr ...+)
     #:with (keyword ...) (filter values (attribute p.keyword))
     (quasisyntax/loc stx
       (begin (define its (let ([name (lambda (p.formal ... ...) (with-parameters ([p.name p.variable] ...) (body form ...)))]) name))
              (define-syntax name (part-name #'its '(keyword ...)))))]
    [(_ (name:id p:parameter ...)) (raise-syntax-error #f "a part needs an element, after its definitions" stx)]))

(define-syntax (each stx)
  (syntax-parse stx
    [(_ ([x:id items:expr]) #:key key:expr o:option ... form:expr ...+)
     (quasisyntax/loc stx
       (without-reading (lambda ()
         (each-child #,(follow-one #'items 'value) (lambda (x) key) (lambda (variable) (let-syntax ([x (live #'variable 'no)]) (body form ...)))
                     '(o.k ...) (list #,@(for/list ([v (in-list (syntax->list #'(o.v ...)))]) (follow-one v 'value)))))))]
    [(_ ([x:id items:expr]) . _) (raise-syntax-error #f "an item needs a #:key, first of all: what tells it from the others while the list changes, as (task-id t)" stx)]
    [_ (raise-syntax-error #f "(each ([name items]) #:key key option ... element) is wanted" stx)]))

