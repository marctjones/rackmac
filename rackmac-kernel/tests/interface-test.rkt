#lang racket/base
;; The contract and documentation gate (#878, docs/KERNEL.md §2 rules 1 and 6): every value a public module exports is
;; under contract-out or on the short list below, and every export is documented in the manual with a running example.
;;
;; contract-out exports a macro whose binding is a generated `contract-out/contract-id-NAME`; the binding tells a
;; contracted value from a real macro, as tests/api-contract-lint-test.rkt found. The canaries say so if that changes.
(require rackunit racket/list racket/match racket/path racket/runtime-path racket/set racket/string scribble/reader)

(define-runtime-path package-dir "..")
(define-runtime-path manual "../scribblings/rackmac-kernel.scrbl")

;; name -> why it has no contract. The only reason taken is a measured cost on a hot path.
(define bare-allowed
  (hasheq 'text-value-length "read on every keystroke; a contract cost 11 to 25 % there (docs/KERNEL.md §12.5)"
          'text-value-ref "the same"))

(define public-modules
  (for/list ([f (in-list (directory-list package-dir))] #:when (regexp-match? #rx"[.]rkt$" (path->string f)) #:unless (member (path->string f) '("info.rkt" "main.rkt")))
    (path->string f)))
;; Public, but not in main.rkt: only the program with the window requires it (docs/KERNEL.md §9.7).
(define apart '("window.rkt"))
(define main-file (simple-form-path (build-path package-dir "main.rkt")))

;; ---- the exports ----------------------------------------------------------------------------------

;; name -> 'contracted, 'bare, 'macro or 'struct, for one public module.
(define (exports-of file)
  (parameterize ([current-namespace (make-base-empty-namespace)])
    (define module-path (simple-form-path (build-path package-dir file)))
    (dynamic-require module-path (void))
    (define-values (variables syntaxes) (module->exports module-path))
        ;; A struct's descriptor comes with contract-out's struct form; the structs that must not be forged are sealed.
    (define names (for*/list ([group (in-list (append variables syntaxes))] #:when (eqv? (car group) 0) [e (in-list (cdr group))]
                              #:unless (string-prefix? (symbol->string (car e)) "struct:"))
                    (car e)))
    (define variable-names (for*/seteq ([group (in-list variables)] [e (in-list (cdr group))]) (car e)))
    (namespace-require `(for-label (file ,(path->string module-path))))
    (for/hasheq ([name (in-list names)])
      (define source (match (identifier-label-binding (namespace-symbol->identifier name)) [(list* _ source-name _) source-name] [_ name]))
      (values name
              (cond [(string-prefix? (symbol->string source) "contract-out/contract-id-") 'contracted]
                    [(set-member? variable-names name) 'bare]
                    [else 'syntax])))))
(define exports (for/hash ([f (in-list public-modules)]) (values f (exports-of f))))

(test-case "the way contracted exports are told apart still works"
  (check-equal? (hash-ref (hash-ref exports "value.rkt") 'workspace-ref) 'contracted)
  (check-equal? (hash-ref (hash-ref exports "value.rkt") 'text-value-ref) 'bare)
  (check-equal? (hash-ref (hash-ref exports "command.rkt") 'define-command) 'syntax))

(test-case "every exported value has a contract"
  (for* ([(file names) (in-hash exports)] [(name how) (in-hash names)] #:when (eq? how 'bare))
    (check-true (hash-has-key? bare-allowed name) (format "~a exports ~a without a contract" file name))))

(test-case "main.rkt exports what the public modules do"
  (check-equal? (list->seteq (hash-keys (exports-of "main.rkt")))
                (for*/seteq ([(file names) (in-hash exports)] #:unless (member file apart) [name (in-hash-keys names)]) name)))

;; ---- the manual -----------------------------------------------------------------------------------

(define manual-forms
  (parameterize ([read-accept-reader #t])
    (call-with-input-file manual (lambda (in) (read-line in) (syntax->datum (read-syntax-inside manual in))))))

;; The names a definition form defines.
(define (defined-by form)
  (match form
    [(list 'defproc (or (? keyword?) _) ... ) (let ([head (findf pair? (cdr form))]) (list (head-name head)))]
    [(list 'defproc* heads _ ...) (map (lambda (h) (head-name (car h))) heads)]
    [(list 'defthing (? symbol? name) _ ...) (list name)]
    [(list (or 'defform 'defform/subs 'defidform) rest ...)
     (define head (findf (lambda (x) (or (symbol? x) (pair? x))) (filter-not-options rest)))
     (list (if (pair? head) (car head) head))]
    [(list 'defstruct* name fields _ ...)
     (define struct-name (if (pair? name) (car name) name))
     (append (list struct-name (symbol-append struct-name '?))
             (for/list ([f (in-list fields)]) (symbol-append struct-name '- (car f)))
             (if (memq '#:omit-constructor form) '() (list struct-name)))]
    [_ '()]))
(define (head-name head) (let loop ([h head]) (if (pair? h) (loop (car h)) h)))
(define (filter-not-options l)   ; drops #:id x, #:literals (...) and the like
  (cond [(null? l) '()] [(and (keyword? (car l)) (pair? (cdr l))) (filter-not-options (cddr l))] [else (cons (car l) (filter-not-options (cdr l)))]))
(define (symbol-append . parts) (string->symbol (apply string-append (map symbol->string parts))))
(define (inside? name form) (let search ([f form]) (or (eq? f name) (and (pair? f) (or (search (car f)) (search (cdr f)))))))

(define definition-forms '(defproc defproc* defthing defform defform/subs defidform defstruct*))
;; name -> whether its entry, or the deftogether it is in, has an @examples block.
(define documented
  (let walk ([f manual-forms] [found (hasheq)] [example? #f])
    (match f
      [(list 'deftogether defs body ...) (walk defs found (inside? 'examples body))]
      [(list (? (lambda (x) (memq x definition-forms))) _ ...)
       (define with? (or example? (inside? 'examples f)))
       (for/fold ([found found]) ([name (in-list (defined-by f))]) (hash-update found name (lambda (old) (or old with?)) #f))]
      [(cons a d) (walk d (walk a found example?) example?)]
      [_ found])))

(test-case "every export is in the manual, with an example"
  (define all (for*/seteq ([names (in-hash-values exports)] [name (in-hash-keys names)]) name))
  (define (missing ok?) (sort (for/list ([name (in-set all)] #:unless (ok? name)) name) symbol<?))
  (check-equal? (missing (lambda (n) (hash-has-key? documented n))) '() "exports with no entry in the manual")
  (check-equal? (missing (lambda (n) (hash-ref documented n #t))) '() "entries with no @examples block")
  (check-equal? (sort (for/list ([n (in-hash-keys documented)] #:unless (set-member? all n)) n) symbol<?) '() "entries for what is not exported"))
