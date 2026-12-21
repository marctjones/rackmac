#lang racket/base
;; The built-in extensions, found rather than listed (EXT-LOADER, docs/EXT-LOADER-DESIGN.md §2): every
;; rackmac/ext/<name>.rkt and rackmac/ext/<name>/main.rkt is a built-in, so adding one edits no other file.
;;
;; Two macros read rackmac/ext/ when the module using them compiles:
;; - `(define-builtin-extensions id)` (eval.rkt) defines `id` as the list of `builtin`s in load order, each with a
;;   `define-runtime-module-path-index`, so `raco exe` embeds every built-in in Rackmac.app (no sources ship there,
;;   so the bundle can only load what was listed when it compiled);
;; - `(builtin-compile-deps)` (app.rkt), or `(builtin-compile-deps "base" ...)` for just those, declares a submodule `compile-deps` that requires each built-in and is never
;;   instantiated, so `raco make` of the app compiles them too. Not in eval.rkt: api.rkt's closure reaches eval.rkt,
;;   so a require of an extension there is a load cycle;
;; - `(require-builtin-extensions "../rackmac/ext")` (tests/builtins.rkt, fast-path rule 6) requires every built-in
;;   statically, by its path relative to the using file: a test that wants every built-in instantiated as plain modules.
;;
;; The order: essential ones first, then by priority (lower first), then by name. An extension declares either, if
;; at all, in a submodule of literals, read from its source text (never instantiated):
;;   (module load-order racket/base (provide priority essential?) (define priority 50) (define essential? #t))
;; Defaults: priority 100, not essential.
;;
;; `raco make` does not notice a new file in a directory or a changed priority: a compiled list can be stale in a
;; checkout. eval.rkt therefore also lists rackmac/ext/ at run time in a checkout (`scan-extensions`) and loads what
;; is on disk; Rackmac.app's build compiles afresh.
(require (for-syntax racket/base) racket/runtime-path)
(provide define-builtin-extensions builtin-compile-deps require-builtin-extensions
         (struct-out builtin) scan-extensions extension-entry-name default-priority)

(module scan racket/base
  (require racket/list racket/path racket/string)
  (provide scan-extensions read-load-order extension-entry-name default-priority)

  (define default-priority 100)

  ;; The extension a file under ext/ is: "matters" for matters.rkt, the folder's name for <name>/main.rkt. No ".rkt".
  (define (extension-entry-name rel)        ; rel: "matters.rkt" or "text-tools/main.rkt", under ext/
    (regexp-replace #rx"[.]rkt$" (car (string-split rel "/")) ""))

  ;; (values priority essential?) from a source file's `load-order` submodule; the defaults when it has none or
  ;; cannot be read (a file that does not read fails later, at load, with its own message).
  (define (read-load-order file)
    (define forms
      (with-handlers ([exn:fail? (lambda (e) '())])
        (call-with-input-file file
          (lambda (in)
            (port-count-lines! in)
            (parameterize ([read-accept-reader #t] [read-accept-lang #t])
              (define m (syntax->datum (read-syntax file in)))
              (if (and (pair? m) (eq? (car m) 'module) (>= (length m) 3))
                  (let ([body (cdddr m)])
                    (if (and (= 1 (length body)) (pair? (car body)) (eq? (caar body) '#%module-begin))
                        (cdar body)
                        body))
                  '()))))))
    (define sub
      (for/first ([f (in-list forms)]
                  #:when (and (pair? f) (memq (car f) '(module module*)) (pair? (cdr f)) (eq? (cadr f) 'load-order)))
        f))
    (define (literal name ok? default)
      (or (and sub
               (for/first ([f (in-list (cdddr sub))]
                           #:when (and (list? f) (= 3 (length f)) (eq? (car f) 'define) (eq? (cadr f) name)
                                       (ok? (caddr f))))
                 (list (caddr f))))
          (list default)))
    (values (car (literal 'priority real? default-priority))
            (car (literal 'essential? boolean? #f))))

  ;; Every extension in directory `ext`: (list name rel priority essential?) in load order, rel relative to ext's
  ;; parent ("ext/matters.rkt", "ext/markdown-inline/main.rkt"). A folder without main.rkt is not an extension.
  (define (scan-extensions ext)
    (define entries
      (if (directory-exists? ext)
          (for*/list ([p (in-list (sort (directory-list ext) path<?))]
                      [full (in-value (build-path ext p))]
                      [rel (in-value
                            (cond
                              [(and (file-exists? full) (regexp-match? #rx"[.]rkt$" (path->string p)))
                               (path->string p)]
                              [(and (directory-exists? full) (not (equal? (path->string p) "compiled"))
                                    (file-exists? (build-path full "main.rkt")))
                               (string-append (path->string p) "/main.rkt")]
                              [else #f]))]
                      #:when rel)
            (define-values (priority essential?) (read-load-order (build-path ext rel)))
            (list (extension-entry-name rel) (string-append "ext/" rel) priority essential?))
          '()))
    (sort entries
          (lambda (a b)
            (cond
              [(not (eq? (fourth a) (fourth b))) (fourth a)]                  ; essential first
              [(not (= (third a) (third b))) (< (third a) (third b))]
              [else (string<? (first a) (first b))])))))

(require 'scan (for-syntax 'scan))

;; name: "matters" or "text-tools"; rel: "ext/matters.rkt" (beside the module using the macro);
;; mpi: its module path index (a file in a checkout, an embedded name in Rackmac.app).
(struct builtin (name rel mpi priority essential?) #:transparent)

(begin-for-syntax
  ;; rackmac/ext/ beside the module the macro is used in.
  (define (ext-dir-of stx)
    (define src (syntax-source stx))
    (unless (path? src) (raise-syntax-error #f "used in a module that has no file" stx))
    (let-values ([(dir name d?) (split-path src)]) (build-path dir "ext"))))

(define-syntax (define-builtin-extensions stx)
  (syntax-case stx ()
    [(_ id)
     (let* ([entries (scan-extensions (ext-dir-of stx))]
            [mpis (generate-temporaries (map car entries))])
       (with-syntax ([(mpi ...) mpis]
                     [(rel ...) (map (lambda (e) (datum->syntax stx (cadr e))) entries)]
                     [(name ...) (map car entries)]
                     [(priority ...) (map caddr entries)]
                     [(essential? ...) (map cadddr entries)])
         #'(begin
             (define-runtime-module-path-index mpi rel) ...
             (define id (list (builtin name rel mpi priority essential?) ...)))))]))

(define-syntax (builtin-compile-deps stx)
  (syntax-case stx ()
    [(_ name ...)   ; no names: every built-in; else just those (rally-app.rkt's)
     (let* ([names (map syntax-e (syntax->list #'(name ...)))]
            [entries (for/list ([e (in-list (scan-extensions (ext-dir-of stx)))]
                                #:when (or (null? names) (member (car e) names)))
                       e)])
       (unless (= (length entries) (if (null? names) (length entries) (length names)))
         (raise-syntax-error #f "no built-in extension by one of these names" stx))
       (with-syntax ([(rel ...) (map (lambda (e) (datum->syntax stx (cadr e))) entries)]
                     [compile-deps (datum->syntax stx 'compile-deps)]
                     [racket/base (datum->syntax stx 'racket/base)]
                     [require (datum->syntax stx 'require)]
                     [only-in (datum->syntax stx 'only-in)])
         #'(module compile-deps racket/base (require (only-in rel) ...))))]))

(define-syntax (require-builtin-extensions stx)
  (syntax-case stx ()
    [(_ dir)
     (let* ([src (syntax-source stx)]
            [base (and (path? src) (let-values ([(d n x) (split-path src)]) d))]
            [ext (and base (simplify-path (build-path base (syntax-e #'dir))))])
       (unless ext (raise-syntax-error #f "used in a module that has no file" stx))
       (with-syntax ([(rel ...) (for/list ([e (in-list (scan-extensions ext))])
                                  (datum->syntax stx (string-append (syntax-e #'dir) "/" (substring (cadr e) 4))))]
                     [require (datum->syntax stx 'require)])
         #'(require rel ...)))]))
