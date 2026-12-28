#lang racket/base
;; Libraries that the program with the window offers to parts (docs/ELEMENTS.md): the kernel requires nothing of Rally's window,
;; so what a part draws with comes from outside it. A part gets the program's own copy, and only when its source names it.
(require racket/list "ambient.rkt" "errors.rkt" "register.rkt" "registry.rkt")
(provide offer-library! offered-for library-identities attach-libraries! alias-module offered-names offered? offered-file exported defined-in)

;; path: the module's file, declared and running in the namespace. needs: the request that a part has to have been given, or #f.
;; identity: which build it is, for the forms of parts that are kept compiled. alias: a compiled module with the library's name
;; that passes on all that the file provides.
(struct library (path namespace needs identity alias) #:authentic)
(define-registry-kind part-library
  #:key symbol? #:value library? #:access 'kernel #:doc "A library that a part may require, from the program that has the window.")

;; The names a part can write are the part language's (part/language.rkt); this says what is behind one.
(define (offer-library! name path namespace #:needs [needs #f] #:identity identity)
  (when (held? (current-owner)) (raise-refused "offer-library!: ~a may not" (owner-id (current-owner))))
  (define alias
    (parameterize ([current-namespace (variable-reference->empty-namespace (#%variable-reference))])
      (namespace-attach-module namespace path)
      (alias-module name path)))
  (void (register! 'part-library name (library path namespace needs identity alias))))

;; Compiled in a namespace that has the module of that path: one named `name` that passes on all it provides.
(define (alias-module name path)
  (define file `(file ,(path->string path)))
  (compile (datum->syntax #f `(,#'module ,name '#%kernel (#%require ,file) (#%provide (all-from ,file))))))

;; Name -> library: those that some of the texts, as bytes, name, and that whoever holds these requests may have.
(define (offered-for texts requests)
  (define (named? name)
    (define rx (byte-regexp (regexp-quote (string->bytes/utf-8 (symbol->string name)))))
    (for/or ([t (in-list texts)]) (regexp-match? rx t)))
  (for*/hasheq ([e (in-list (entries-of (current-registry) 'part-library))]
                [l (in-value (entry-value e))]
                #:when (and (or (not (library-needs l)) (member (library-needs l) requests)) (named? (entry-key e))))
    (values (entry-key e) l)))
(define (library-identities libraries)
  (sort (for/list ([(name l) (in-hash libraries)]) (list name (library-identity l))) symbol<? #:key first))

;; Library -> the names it exports, for those that are offered.
(define (offered-names)
  (for/hasheq ([e (in-list (entries-of (current-registry) 'part-library))])
    (define l (entry-value e))
    (values (entry-key e) (parameterize ([current-namespace (library-namespace l)]) (exported (library-path l))))))
;; What a module that is declared in the current namespace exports.
(define (exported path)
  (define-values (variables syntaxes) (module->exports path))
  (for*/list ([group (in-list (append variables syntaxes))] #:when (eqv? (car group) 0) [e (in-list (cdr group))]) (car e)))

;; Where a name that a module exports is defined: (cons file name), or #f. A module says for each which one it has it from, and that one again.
(define (defined-in path name)
  (let from ([place path] [name name] [more 20])
    (define-values (variables syntaxes) (module->exports (make-resolved-module-path place)))
    (define its
      (for*/first ([group (in-list (append variables syntaxes))] #:when (eqv? (car group) 0) [e (in-list (cdr group))] #:when (eq? (car e) name)) e))
    (define origin (and its (pair? (cadr its)) (car (cadr its))))
    (define file (if (pair? place) (car place) place))
    (cond [(or (not its) (zero? more)) #f]
          [origin (from (place-of (if (pair? origin) (car origin) origin) place) (if (pair? origin) (caddr origin) name) (sub1 more))]
          [(path? file) (cons file name)]
          [else #f])))
;; What an index in a module's exports stands for.
(define (place-of index from)
  (define-values (name base) (module-path-index-split index))
  (if name
      (resolved-module-path-name (module-path-index-resolve (module-path-index-join name (make-resolved-module-path (if (module-path-index? base) (place-of base from) from)))))
      from))
(define (offer-of library) (findf (lambda (e) (eq? (entry-key e) library)) (entries-of (current-registry) 'part-library)))
(define (offered? library) (and (offer-of library) #t))
(define (offered-file library name)
  (define l (entry-value (offer-of library)))
  (parameterize ([current-namespace (library-namespace l)]) (defined-in (library-path l) name)))

(define (attach-libraries! libraries fresh)
  (for ([l (in-hash-values libraries)])
    (namespace-attach-module (library-namespace l) (library-path l) fresh)
    (parameterize ([current-namespace fresh]) (eval (library-alias l)))))
