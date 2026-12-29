#lang racket/base
;; Libraries that the program with the window offers to parts (docs/ELEMENTS.md): the kernel requires nothing of Rally's window,
;; so what a part draws with comes from outside it. A part gets the program's own copy, and only when its source names it.
(require racket/list "ambient.rkt" "errors.rkt" "register.rkt" "registry.rkt")
(provide offer-library! offered-for library-requests library-identities library-files attach-libraries! offered-names offered? offered-file exported defined-in)

;; path: the module's file, declared and running in the namespace. needs: the request that a part has to have been given, or #f.
;; identity: which build it is, for the forms of parts that are kept compiled.
(struct library (path namespace needs identity) #:authentic)
(define-registry-kind part-library
  #:key symbol? #:value library? #:access 'kernel #:doc "A library that a part may require, from the program that has the window.")

;; The names a part can write are the part language's (part/language.rkt); this says what is behind one.
(define (offer-library! name path namespace #:needs [needs #f] #:identity identity)
  (when (held? (current-owner)) (raise-refused "offer-library!: ~a may not" (owner-id (current-owner))))
  (void (register! 'part-library name (library path namespace needs identity))))

;; Name -> library: those that some of the texts, as bytes, name, and that whoever holds these requests may have.
(define (offered-for texts requests)
  (define named (for*/hasheq ([t (in-list texts)] [name (in-list (regexp-match* library-name t))]) (values (string->symbol (bytes->string/utf-8 name #\?)) #t)))
  (for*/hasheq ([e (in-list (entries-of (current-registry) 'part-library))]
                [l (in-value (entry-value e))]
                #:when (and (hash-ref named (entry-key e) #f) (or (not (library-needs l)) (member (library-needs l) requests))))
    (values (entry-key e) l)))
;; What a part has to have been given to require the libraries that the texts name.
(define (library-requests texts)
  (define named (append-map (lambda (t) (regexp-match* library-name t)) texts))
  (for*/list ([e (in-list (entries-of (current-registry) 'part-library))]
              #:when (and (library-needs (entry-value e)) (member (string->bytes/utf-8 (symbol->string (entry-key e))) named)))
    (library-needs (entry-value e))))
;; Each text is searched once for whatever has the look of one, since all the parts are searched at every start.
(define library-name #rx#"rackmac/[a-z-]+")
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

;; Name -> file, for space.rkt.
(define (library-files libraries) (for/hasheq ([(name l) (in-hash libraries)]) (values name (library-path l))))
(define (attach-libraries! libraries fresh)
  (for ([l (in-hash-values libraries)]) (namespace-attach-module (library-namespace l) (library-path l) fresh))
  (library-files libraries))
