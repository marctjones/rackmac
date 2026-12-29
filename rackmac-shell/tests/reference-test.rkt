#lang racket/base
;; The reference for people who write parts (docs/guide/reference.scrbl, rackmac #952) has every name that a part can write and that is
;; not Racket's: an entry with an example that runs, or, for a name of Rally's that is passed on, a line in a table. The page is read
;; and not built here; the examples run when it is built.
(require "isolated.rkt" rackunit racket/file racket/list racket/match racket/runtime-path racket/set racket/string scribble/reader)
(define-runtime-path root "../..")
(define (in-root . steps) (simplify-path (apply build-path root steps)))

;; ---- what a part can write --------------------------------------------------------------------------

;; name -> whether it is Rackmac's own, for what this module exports and Racket does not have, or has as something else.
(define (names-of file)
  (define path (in-root file))
  (parameterize ([current-namespace (make-base-namespace)])
    (dynamic-require path (void))
    (define-values (variables syntaxes) (module->exports path))
    (for*/hasheq ([group (in-list (append variables syntaxes))] #:when (eqv? (car group) 0) [e (in-list (cdr group))]
                  #:unless (or (and (in-racket? (car e)) (not (from-the-kernel? (cadr e)))) (regexp-match? #rx"^struct:" (symbol->string (car e)))))
      (values (car e) (not (from-rally? (cadr e)))))))
(define (in-racket? name) (or (memq name '(require #%module-begin)) (and (identifier-binding (namespace-symbol->identifier name)) #t)))
(define (from-the-kernel? origins)
  (for/or ([o (in-list origins)])
    (define-values (name _base) (module-path-index-split (if (pair? o) (car o) o)))
    (and (string? name) (regexp-match? #rx"private/part-doors[.]rkt$" name))))
(define (from-rally? origins)
  (for/or ([o (in-list origins)])
    (define-values (name _base) (module-path-index-split (if (pair? o) (car o) o)))
    (and (string? name) (regexp-match? #rx"rally/" name))))

;; These two are made of Rally's names, which the page reads from them when it is built (passed-on.rkt).
(define read-when-built '("rackmac-elements/elements.rkt" "rackmac-elements/editor.rkt"))
(define libraries
  (list* "rackmac-elements/views.rkt" "rackmac-shell/entries.rkt" "rackmac-kernel/part/language.rkt"
         (for/list ([l '("text" "documents" "undo" "data")]) (format "rackmac-kernel/part/~a.rkt" l))))

;; ---- the page ---------------------------------------------------------------------------------------

(define (read-page name)
  (parameterize ([read-accept-reader #t])
    (call-with-input-file (in-root (format "docs/guide/~a.scrbl" name)) (lambda (in) (read-line in) (syntax->datum (read-syntax-inside name in))))))
(define page (read-page "reference"))
(define (forms-named names [in page]) (let find ([f in]) (cond [(and (pair? f) (memq (car f) names)) (list f)] [(pair? f) (append (find (car f)) (find (cdr f)))] [else '()])))
(define (joined . parts) (string->symbol (apply string-append (map (lambda (p) (if (symbol? p) (symbol->string p) p)) parts))))

(define (entries-of page)
  (for/fold ([found (seteq)]) ([f (in-list (forms-named '(defproc defproc* defform defthing defstruct*) page))])
    (match f
      [(list (or 'defproc 'defform) head _ ...) (set-add found (car head))]
      [(list 'defproc* (list (list head _) ...) _ ...) (set-union found (list->seteq (map car head)))]
      [(list 'defthing name _ ...) (set-add found name)]
      [(list 'defstruct* name fields _ ...)
       (define own (if (pair? name) (car name) name))
       (set-union found (list->seteq (list* own (joined own "?") (for/list ([field (in-list fields)]) (joined own "-" (car field))))))])))
(define entries (entries-of page))
;; The words of the tables and lists.
(define lines (for*/seteq ([f (in-list (forms-named '(tt)))] [s (in-list (cdr f))] #:when (string? s) [word (in-list (string-split s))]) (string->symbol word)))

;; Every symbol in the examples, and in the programs that the page shows or names: those run in tests, or as part of Rackmac.
(define (symbols-in v) (cond [(symbol? v) (seteq v)] [(pair? v) (set-union (symbols-in (car v)) (symbols-in (cdr v)))] [else (seteq)]))
(define (read-all string) (for/list ([form (in-port read (open-input-string string))]) form))
(define at-work
  (for/fold ([found (symbols-in (for*/list ([f (in-list (forms-named '(example)))]) (read-all (string-append* (filter string? (cdr f))))))])
            ([file (in-list (remove-duplicates (regexp-match* #rx"(?:docs/guide/parts|rackmac-parts)/[a-z-]+/main[.]rkt" (format "~s" page))))])
    (set-union found (symbols-in (read-all (substring (file->string (in-root file)) (string-length "#lang rackmac/part")))))))

;; A struct is at work when its constructor, its predicate or one of its readers is.
(define (structs-of page) (for/list ([f (in-list (forms-named '(defstruct*) page))]) (if (pair? (cadr f)) (car (cadr f)) (cadr f))))
(define structs (structs-of page))
(define (at-work? name [used-names at-work] [among structs])
  (or (set-member? used-names name)
      (for/or ([s (in-list among)] #:when (or (eq? name s) (string-prefix? (symbol->string name) (format "~a-" s)) (eq? name (joined s "?"))))
        (for/or ([used (in-set used-names)]) (or (eq? used s) (string-prefix? (symbol->string used) (format "~a-" s)))))))

;; ---- the checks -------------------------------------------------------------------------------------

(define (sorted names) (sort names symbol<?))
(for ([file (in-list libraries)])
  (define names (names-of file))
  (test-case (format "~a is in the reference" file)
    (check-true (positive? (hash-count names)))
    (check-equal? (sorted (for/list ([(n own?) (in-hash names)] #:unless (or (set-member? entries n) (and (not own?) (set-member? lines n)))) n)) '()
                  "neither an entry nor, for Rally's, a line")
    (check-equal? (sorted (for/list ([(n own?) (in-hash names)] #:when (and (set-member? entries n) own? (not (at-work? n)))) n)) '() "no example")))

(test-case "the page reads the names of Rally's elements and editor from the libraries"
  (check-equal? (map third (forms-named '(passed-on))) (for/list ([f (in-list read-when-built)]) (string-append "../../" f))))

(test-case "no entry is for a name that a part does not have"
  (define all (for*/seteq ([file (in-list (append read-when-built libraries))] [n (in-hash-keys (names-of file))]) n))
  (check-equal? (sorted (for/list ([n (in-set entries)] #:unless (set-member? all n)) n)) '()))

;; The page about notes is for programs, and its examples have all of Racket.
(test-case "the grammar of outlines is in its page, each name with an example"
  (define names (append (hash-keys (names-of "rackmac-markdown/outline.rkt")) (hash-keys (names-of "rackmac-markdown/workflow.rkt"))))
  (define outline (read-page "outline"))
  (define shown (symbols-in (forms-named '(examples) outline)))
  (check-equal? (sorted (remove-duplicates (for/list ([n (in-list names)] #:unless (set-member? (entries-of outline) n)) n))) '())
  (check-equal? (sorted (remove-duplicates (for/list ([n (in-list names)] #:unless (or (set-member? shown n) (at-work? n shown (structs-of outline)))) n))) '()))
