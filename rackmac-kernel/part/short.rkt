#lang racket/base
;; What makes a small part short (docs/REDESIGN.md §3.10): a command with its name, its help and its key in one form at the top of a module, words for the text
;; that a command is run in, and going round a command or a function of another part. It reaches nothing that the longer forms of the part language do not reach, since it is
;; written with them, and each checks whoever calls it.
;;
;; Running one of these forms again in a part that goes on running takes the place of what it registered before.
(require (for-syntax racket/base) racket/list racket/string
         (only-in "../private/ambient.rkt" current-owner owner-id) (only-in "../private/grant.rkt" owner-grant)
         (only-in "../private/context.rkt" invocation? invocation-template-command) (only-in "../private/document-services.rkt" document-handle-type)
         (only-in "../private/register.rkt" owner-entries unregister!) (only-in "../private/live.rkt" function-key own-grant) "../private/part-doors.rkt" (only-in "../private/registry.rkt" entry-doc entry-id entry-key entry-kind entry-scope entry-value)
         (only-in "../private/documents.rkt" snapshot-value snapshot-version) "text.rkt")
(provide define-command bind-key! wrap-command! wrap-function! granted
         in-text? whole-text selected-text caret-position replace-text! replace-selection! insert-text!)

;; ---- registering ------------------------------------------------------------------------------------

;; Registers it in the place of what the part had there. doc: with the key of a command, what tells it from one that the part bound itself.
(define (put! kind key value scope #:old [old? (lambda (e) (equal? (entry-key e) key))])
  (define gone (filter (lambda (e) (and (eq? (entry-kind e) kind) (equal? (entry-scope e) scope) (old? e))) (owner-entries (current-owner))))
  (for ([e (in-list gone)]) (unregister! (entry-id e)))
  (void (register! kind key value #:scope scope)))

(define (bind-key! key name #:scope [scope everywhere])
  (unless (string? key) (raise-argument-error 'bind-key! "string?" 0 key name))
  (unless (symbol? name) (raise-argument-error 'bind-key! "symbol?" 1 key name))
  (put! 'key-binding (key-chord key) (invocation-template name '()) scope))

;; Calls around with what the command or function does, and then what that was called with: (lambda (next context argument ...) ...).
(define (wrap-command! name around)
  (unless (symbol? name) (raise-argument-error 'wrap-command! "symbol?" 0 name around))
  (put-round! 'wrap-command! (cons 'command name) around))
;; The part by its id, the file of it, and the name that the function has there.
(define (wrap-function! part file name around)
  (unless (symbol? part) (raise-argument-error 'wrap-function! "symbol?" 0 part file name around))
  (unless (string? file) (raise-argument-error 'wrap-function! "string?" 1 part file name around))
  (unless (symbol? name) (raise-argument-error 'wrap-function! "symbol?" 2 part file name around))
  (put-round! 'wrap-function! (cons 'function (function-key part file name)) around))
(define (put-round! who key around)
  (unless (procedure? around) (raise-argument-error who "procedure?" around))
  (put! 'wrap key
        (lambda (next)
          (make-keyword-procedure (lambda (names values . arguments) (keyword-apply around names values next arguments))
                                  (lambda arguments (apply around next arguments))))
        everywhere))

;; The part's own grant for what its manifest asks for.
;; A part of the person's own is given any that is for a door, and they are asked when it is used.
(define (granted request)
  (define o (current-owner))
  (or (owner-grant o request)
      (own-grant o request)
      (raise-user-error (format "The part ~a was not given ~s. Load it again to be asked for it." (owner-id o) request))))

;; ---- a command --------------------------------------------------------------------------------------

;; (define-command (name ctx [argument type option ...] ...) "Help." option ... body ...). An argument's options are make-argument's.
(define-syntax (define-command stx)
  (define (wrong what [part stx]) (raise-syntax-error 'define-command what stx part))
  (define options '(#:title #:key #:applies #:scope #:repeatable?))
  (syntax-case stx ()
    [(_ (name ctx argument ...) rest ...)
     (let ()
       (unless (identifier? #'name) (wrong "expected the name of the command" #'name))
       (unless (identifier? #'ctx) (wrong "expected a name for the context, such as ctx" #'ctx))
       ;; the help and the options in any order, and then the body
       (define-values (given help body)
         (let loop ([left (syntax->list #'(rest ...))] [given (hasheq)] [help #f])
           (cond [(and (pair? left) (not help) (string? (syntax-e (car left))) (pair? (cdr left))) (loop (cdr left) given (car left))]
                 [(and (pair? left) (keyword? (syntax-e (car left))))
                  (define option (syntax-e (car left)))
                  (unless (memq option options) (wrong "there is no such option" (car left)))
                  (when (hash-has-key? given option) (wrong "this option is given twice" (car left)))
                  (when (null? (cdr left)) (wrong "expected a value after it" (car left)))
                  (loop (cddr left) (hash-set given option (cadr left)) help)]
                 [else (values given help left)])))
       (when (null? body) (wrong "the command does nothing: expected a body"))
       (define specs
         (for/list ([a (in-list (syntax->list #'(argument ...)))])
           (define parts (syntax->list a))
           (unless (and parts (>= (length parts) 2) (identifier? (car parts))) (wrong "expected an argument as [name type]" a))
           parts))
       (define (option k default) (hash-ref given k default))
       (with-syntax ([(id ...) (map car specs)] [((type its-option ...) ...) (map cdr specs)]
                     [help (or help #'#f)] [(form ...) body]
                     [title (option '#:title #'#f)] [key (option '#:key #'#f)] [applies (option '#:applies #'always)] [scope (option '#:scope #'everywhere)]
                     [repeatable? (option '#:repeatable? #'#t)])
         #'(begin
             (define (name ctx id ...) form ...)
             (add-command! 'name (lambda arguments (apply name arguments)) (list (make-argument 'id type its-option ...) ...) title help key applies scope repeatable?))))]
    [(_ name . _) (identifier? #'name) (wrong "expected (name ctx), as in (define-command (greet ctx) ...)" #'name)]
    [_ (wrong "expected (define-command (name ctx) \"What it does.\" body ...)")]))
(define (always _ctx) #t)

(define (add-command! name proc arguments title help key applies scope repeatable?)
  (define its-title (or title (title-of name)))
  ;; The document comes last, so that whoever has the command run gives its own arguments. One of the part's commands that another of them runs works on the same.
  (define (run ctx . given)
    (define-values (values documents) (split-at given (length arguments)))
    (define document (car documents))
    (define outer (now))
    (parameterize ([now (cond [document (place (current-owner) document its-title (context-selection ctx) (box '()))]
                              [(and outer (eq? (place-owner outer) (current-owner))) outer]
                              [else #f])])
      (define result (apply proc ctx values))
      (if (or (invocation? result) (and (pair? result) (list? result) (andmap invocation? result))) result (void))))
  (put! 'command name
        (make-command name run #:title its-title #:help (or help (string-append its-title "."))
                      #:arguments (append arguments (list (make-argument 'document document-handle-type #:optional? #t))) #:applies applies #:repeatable? repeatable?)
        scope)
  (define (its-key? e) (and (eq? (entry-doc e) of-the-command) (eq? (invocation-template-command (entry-value e)) name)))
  (for ([e (in-list (owner-entries (current-owner)))] #:when (and (eq? (entry-kind e) 'key-binding) (its-key? e))) (unregister! (entry-id e)))
  (when key (register! 'key-binding (key-chord key) (invocation-template name '()) #:scope scope #:doc of-the-command)))
(define of-the-command "The key that the command was defined with.")
(define (title-of name) (string-titlecase (string-replace (symbol->string name) "-" " ")))

;; ---- the text it is run in --------------------------------------------------------------------------

;; What the command that runs works on. owner: the part, whose alone it is. selection: (list from to) in the text as it was when the command began, or #f. edits: the changes that it made
;; since, the newest first, each as (list from to length), so that what was selected is still found.
(struct place (owner document label selection edits))
(define now (make-parameter #f))
(define (place-now)
  (or (now) (raise-user-error "This command is for a document, and none is in front.")))
(define (read-now)
  (define snapshot (call-service 'documents 'read (place-document (place-now))))
  (unless (document? (snapshot-value snapshot)) (raise-user-error "This command is for text, and the document in front is something else."))
  snapshot)

;; Whether the command is run in a text: for #:applies.
(define (in-text? ctx) (document? (context-value ctx)))
(define (whole-text _ctx) (rope->string (document-text (snapshot-value (read-now)))))
(define (selection-now)
  (define p (place-now))
  (for/fold ([places (or (place-selection p) '(0 0))]) ([e (in-list (reverse (unbox (place-edits p))))]) (map (lambda (at) (moved at e)) places)))
;; What was at the end of a changed place is after what was put there; what was at its start stays before it.
(define (moved at e)
  (define-values (from to length) (apply values e))
  (cond [(< at to) (min at from)]
        [(and (= at to from)) (+ at length)]
        [else (+ at (- length (- to from)))]))
(define (selected-text _ctx)
  (define all (document-text (snapshot-value (read-now))))
  (apply substring (rope->string all) (selection-now)))
(define (caret-position _ctx) (second (selection-now)))

(define (replace-text! _ctx from to words)
  (unless (exact-nonnegative-integer? from) (raise-argument-error 'replace-text! "exact-nonnegative-integer?" from))
  (unless (exact-nonnegative-integer? to) (raise-argument-error 'replace-text! "exact-nonnegative-integer?" to))
  (unless (string? words) (raise-argument-error 'replace-text! "string?" words))
  (define p (place-now))
  (define snapshot (read-now))
  (define size (rope-length (document-text (snapshot-value snapshot))))
  (unless (<= from to size) (raise-arguments-error 'replace-text! "there is no such place in the text" "from" from "to" to "length of the text" size))
  (unless (call-service 'documents 'commit-one (place-document p) (snapshot-version snapshot) (text-change (snapshot-value snapshot) (list (list from to words)))
                        (hasheq 'label (place-label p)))
    (raise-user-error "The text could not be changed."))
  (set-box! (place-edits p) (cons (list from to (string-length words)) (unbox (place-edits p)))))
(define (replace-selection! ctx words) (let ([at (selection-now)]) (replace-text! ctx (first at) (second at) words)))
(define (insert-text! ctx words) (let ([at (caret-position ctx)]) (replace-text! ctx at at words)))
