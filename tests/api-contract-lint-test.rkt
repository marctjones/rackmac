#lang racket/base
;; CONTRACT-LIST (docs/PLAN-2026-12-18-BEYOND-EMACS.md, wave 4; ratchet R3): sort every export of
;; `rackmac/api` as a macro, a function under a contract, or a bare export named on a list below with a
;; reason. A NEW bare export fails this test; a name on the list that is no longer a bare export of the
;; API (gone, renamed by wave 3's R, now contracted or a macro) is printed and ignored. It fixes nothing
;; in rackmac/: contracting the bare names is wave 8's CONTRACTS, which empties or shortens the list.
;;
;; HOW THE EXPORTS ARE FOUND AND SORTED (from the compiled module, never by grep):
;;  1. `module->exports` on api.rkt's declared module (declared, not instantiated: no GUI starts) gives
;;     the names it provides, split into variables and syntax.
;;  2. NOT every "syntax" export is a macro in the sense of this list: `contract-out` itself exports each
;;     contracted function as a macro that expands to the wrapped value. So the syntax list alone would
;;     call 145 contracted functions macros. The binding says which it is: `identifier-label-binding`
;;     (a `for-label` require, which loads declarations only) returns the module and the name an export
;;     was DEFINED under, and `contract-out` defines the wrapped value under a generated name
;;     `contract-out/contract-id-<name>.N`, in whichever module wrote the `contract-out` (api.rkt,
;;     buffer-api.rkt, library/index-api.rkt), which also covers a contracted re-export. That name
;;     is how this test tells "contracted" from a true macro (`define-command`, `pick`, ...).
;;     The check is a prefix test on a name Racket's contract library generates, so the test first checks
;;     two canaries (a function contracted in api.rkt, and one re-exported from buffer-api.rkt) and
;;     says plainly if a Racket upgrade has changed the convention.
;;  3. The runtime route does not work, and is not used: `has-contract?`/`value-contract` find no contract
;;     on a value that `contract-out` wrapped, because it wraps with optimized wrappers that carry none.
;;  4. What is left (a variable export, not contracted) is "bare". The names of `racket/class`, which api.rkt
;;     re-exports whole (`all-from-out racket/class`), are one group by rule: they are not Rackmac's to
;;     contract. The rest must be on `own-bare` with a one-line reason.
;;
;; WHAT IT DOES NOT SEE: a macro's expansion. `pick`, `add-toolbar-item!`, `add-status-segment!`,
;; `add-context-item!`, `register-mode!`, `register-panel!`, `bind-key!` and `setting-set!` are macros
;; (they record the call site), so this list counts them as macros; the functions they call are not
;; under contracts. They are printed under "macros" so the gap stays visible.
;; A contracted export may still say `any/c` for a tab or document; that is not judged here (CONTRACTS).
;;
;; To try a change to the API without touching api.rkt, point the test at a copy beside it (the copy must
;; sit in rackmac/ so its relative requires resolve):
;;   RACKMAC_API_LINT_MODULE=/path/to/rackmac/api-scratch.rkt raco test tests/api-contract-lint-test.rkt
;; Compile first (`raco make rackmac/api.rkt`); from source alone this loads a great deal.
(require rackunit racket/list racket/path racket/runtime-path racket/string)

(define-runtime-path default-api "../rackmac/api.rkt")
(define api-file
  (simplify-path (path->complete-path (or (getenv "RACKMAC_API_LINT_MODULE") default-api))))
(define rackmac-dir (path-only api-file))

;; ---- the list ------------------------------------------------------------------------------------
;; (bare "reason" 'name ...) : bare exports that are Rackmac's own, each with the reason it has no contract.
(struct bare-group (reason names))
(define (bare reason . names) (bare-group reason names))
(define own-bare
  (list
   (bare "a value (a number), not a function"
         'rackmac-api-version)
   (bare "no arguments; a contract would only state the result"
         'active-kind)
   (bare "takes the command struct `find-command` returns; no contract yet"
         'command-enabled? 'command-title 'command-icon 'command-help)
   (bare "a hook name in, a string or boolean out (or no argument); an unknown name answers #f; no contract yet"
         'hook-names 'hook-description 'hook-public?)
   (bare "takes a panel name (symbol); no contract yet"
         'panel-shown?)
   (bare "accessors of the row struct `panel-row` builds; the struct itself rejects a wrong argument"
         'panel-row-key 'panel-row-cells 'panel-row-data 'panel-row-children)
   (bare "checks its argument by hand (`raise-argument-error`) instead of by contract"
         'set-theme! 'toggle-theme!)
   (bare "a class or interface value; a contract would not guard it (methods are checked where sent)"
         'basic-document% 'document<%> 'document-view<%>)
   (bare "accessors and predicates of the Library's result structs (index-api.rkt exports no constructors); the struct rejects a wrong argument, but index-api.rkt's header says its exports carry contracts and these do not"
         'index-note? 'index-note-path 'index-note-title 'index-note-name
         'index-heading? 'index-heading-path 'index-heading-level 'index-heading-text 'index-heading-pos
         'index-heading-line
         'index-link? 'index-link-path 'index-link-kind 'index-link-target 'index-link-heading
         'index-link-resolved 'index-link-pos 'index-link-line 'index-link-context
         'index-task? 'index-task-path 'index-task-kind 'index-task-state 'index-task-keyword
         'index-task-text 'index-task-due 'index-task-pos 'index-task-line
         'index-date? 'index-date-path 'index-date-date 'index-date-keyword 'index-date-pos
         'index-date-line 'index-date-context
         'index-hit? 'index-hit-path 'index-hit-title 'index-hit-snippet)))

(define reason-of (make-hasheq))
(for* ([g (in-list own-bare)] [n (in-list (bare-group-names g))])
  (when (hash-ref reason-of n #f) (error 'api-contract-lint "~a is on the bare list twice" n))
  (hash-set! reason-of n (bare-group-reason g)))

;; ---- read the compiled module --------------------------------------------------------------------
(struct export (name kind source-file source-name))   ; kind: 'contracted 'macro 'bare

(define (inside? file dir)
  (define d (explode-path dir))
  (define f (explode-path file))
  (and (>= (length f) (length d)) (equal? (take f (length d)) d)))

;; The exports of the module in `api-file`, sorted, and the names of racket/class.
(define (read-exports api-file)
  (parameterize ([current-namespace (make-base-empty-namespace)])
    (module-declared? api-file #t)   ; declare (compiled .zo) without instantiating
    (define-values (vars stxs) (module->exports api-file))
    (define (names-of l)
      (for*/list ([ph (in-list l)] [e (in-list (cdr ph))])
        (unless (eqv? (car ph) 0)
          (error 'api-contract-lint "~a is exported at phase ~a; sort it by hand" (car e) (car ph)))
        (car e)))
    (define var-names (names-of vars))
    (define stx-names (names-of stxs))
    (namespace-require `(for-label ,api-file))
    (define (source-of n)
      (define b (identifier-label-binding (namespace-symbol->identifier n)))
      (unless (pair? b) (error 'api-contract-lint "no binding found for the export ~a" n))
      (define resolved (resolved-module-path-name (module-path-index-resolve (car b))))
      (values (if (path? resolved) resolved #f) (cadr b)))
    (define es
      (for/list ([n (in-list (append var-names stx-names))])
        (define-values (file src-name) (source-of n))
        (define contracted? (regexp-match? #rx"^contract-out/" (symbol->string src-name)))
        (export n
                (cond [contracted? 'contracted] [(memq n stx-names) 'macro] [else 'bare])
                file src-name)))
    (module-declared? 'racket/class #t)
    (define-values (cv cs) (module->exports 'racket/class))
    (values es (for*/hasheq ([l (in-list (list cv cs))] [ph (in-list l)] [e (in-list (cdr ph))])
                 (values (car e) #t)))))
(define-values (exports racket-class-names) (read-exports api-file))

(define (by-name n) (for/first ([e (in-list exports)] #:when (eq? (export-name e) n)) e))
(define (kind-count k) (count (lambda (e) (eq? (export-kind e) k)) exports))
(define (rackmac-owned? e) (and (export-source-file e) (inside? (export-source-file e) rackmac-dir)))
(define (rel e) (path->string (find-relative-path rackmac-dir (export-source-file e))))

(define bare-exports (filter (lambda (e) (eq? (export-kind e) 'bare)) exports))
(define class-bare (filter (lambda (e) (and (hash-ref racket-class-names (export-name e) #f)
                                            (not (rackmac-owned? e))))
                           bare-exports))
(define own-bare-found (filter (lambda (e) (hash-ref reason-of (export-name e) #f)) bare-exports))
(define unlisted (filter (lambda (e) (not (or (memq e class-bare) (memq e own-bare-found)))) bare-exports))

;; ---- the report ----------------------------------------------------------------------------------
(define (print-report)
  (printf "\n== rackmac/api: ~a exports: ~a under a contract, ~a macros, ~a bare ==\n"
          (length exports) (kind-count 'contracted) (kind-count 'macro) (kind-count 'bare))
  (printf "R3 (exports neither a macro nor under a contract): ~a named on the list below, ~a more from `racket/class` re-exported whole (~a in all)\n"
          (length own-bare-found) (length class-bare) (length bare-exports))
  (printf "\nbare exports on the list, by the module they come from:\n")
  (define groups (group-by (lambda (e) (if (rackmac-owned? e) (rel e) "(outside rackmac/)"))
                           own-bare-found))
  (for ([g (in-list (sort groups string<? #:key (lambda (g) (rel (car g)))))])
    (printf "  ~a (~a): ~a\n" (rel (car g)) (length g)
            (string-join (map (lambda (e) (symbol->string (export-name e)))
                              (sort g symbol<? #:key export-name)) " ")))
  (printf "\nmacros of Rackmac's own (their expansions are not examined; the function behind one may be bare):\n  ~a\n"
          (string-join
           (for/list ([e (in-list exports)] #:when (and (eq? (export-kind e) 'macro) (rackmac-owned? e)))
             (symbol->string (export-name e)))
           " "))
  (printf "\nbare names of `racket/class`, listed by rule rather than by name: ~a\n" (length class-bare))
  ;; stale entries: printed and ignored (wave 3's R renames things)
  (define stale
    (for/list ([(n why) (in-hash reason-of)]
               #:unless (let ([e (by-name n)]) (and e (eq? (export-kind e) 'bare))))
      (define e (by-name n))
      (format "~a (~a)" n (if e (format "now ~a" (export-kind e)) "no longer exported"))))
  (unless (null? stale)
    (printf "\nlisted but not a bare export any more (ignored; remove from the list): ~a\n"
            (string-join (sort stale string<?) ", ")))
  (newline))
(print-report)

;; ---- the checks ----------------------------------------------------------------------------------
(test-case "the way contracted exports are recognised still works (canaries)"
  ;; if these fail, Racket's contract-out no longer names its wrapper contract-out/contract-id-*:
  ;; fix the prefix test above, do not loosen the lists
  (define (kind n) (let ([e (by-name n)]) (and e (export-kind e))))
  (check-eq? (kind 'run-command) 'contracted "a function contracted in api.rkt itself")
  (check-eq? (kind 'insert-text) 'contracted "a function contracted in buffer-api.rkt and re-exported")
  (check-eq? (kind 'define-command) 'macro "a real macro")
  (check-true (pair? bare-exports) "bare exports were found (racket/class's alone are dozens)")
  (check > (kind-count 'contracted) 100 "contracted exports were found"))

(test-case "every export is a macro, under a contract, or on the bare list with a reason"
  (check-equal?
   (for/list ([e (in-list unlisted)])
     (format "~a (from ~a)" (export-name e)
             (if (export-source-file e)
                 (if (rackmac-owned? e) (rel e) (path->string (export-source-file e)))
                 "a primitive module")))
   '()
   (string-append "a new bare export of rackmac/api: give it a contract (a function), make it a macro "
                  "that reaches a contracted function, or add it to `own-bare` with a one-line reason")))

(test-case "everything on the list that is still exported has a reason"
  (for ([e (in-list own-bare-found)])
    (check-true (non-empty-string? (hash-ref reason-of (export-name e))) (symbol->string (export-name e)))))

;; ==== the public library modules: rackmac/markdown-api (MD-LIB; docs/MARKDOWN-API-DESIGN.md §4) =========
;; A second target, sorted by the same compiled-module method, with a RULE and no name list. Every export of
;; the module must be (a) a function under a contract (`contract-out`, here or in the library it re-exports,
;; which is not wrapped twice), (b) a macro, (c) a struct accessor or predicate, checked on the VALUE with
;; `struct-accessor-procedure?` / `struct-predicate-procedure?`, or (d) one of the `extension-set` values below,
;; each named with its reason. Anything else fails: a struct CONSTRUCTOR, a bare function, a new value.
;; Why (c) is bare: a reader such as `block-start` is called 386 000 times in one walk of a 312 KB note, and a
;; contract wrapper costs about 35 ns a call whatever it checks (6 ms bare, 18 to 23 ms contracted: the design
;; note's §4, 61 interleaved rounds); the struct already raises on a wrong argument. R3 (above) is `rackmac/api`'s
;; count and does not include these. To try another public module, add it to `library-modules`.
(define library-modules (list "../rackmac/markdown-api.rkt" "../rackmac/text-api.rkt"
                             "../rackmac/services-api.rkt"))
(define library-values
  (hasheq 'all-extensions "a value (the extension set with every extension on), not a function"
          'no-extensions "a value (the extension set with none on), not a function"
          'gfm-extensions "a value (GitHub Flavored Markdown's extension set), not a function"
          ;; rackmac/text-api (TEXT-API): the hot readers of immutable text, bare on purpose (+5% to +15% a name in a
          ;; decoration build when contracted; a bad argument already raises Racket's own error), and values
          'text-ref-string "a hot reader of immutable text, called per line in a decoration build; bare on purpose (cost check)"
          'text-line->offset "a hot reader of immutable text, called per line in a decoration build; bare on purpose (cost check)"
          'text-line-end "a hot reader of immutable text, called per line in a decoration build; bare on purpose (cost check)"
          'empty-decoration-set "a value (the decoration set with nothing in it), not a function"
          'user-event-annotation "an annotation type (a value a transaction is tagged with), not a function"
          'add-to-history-annotation "an annotation type (a value a transaction is tagged with), not a function"
          ;; rackmac/services-api (SERVICES): parameters, which an extension reads or parameterizes; a contract would wrap the parameter
          'current-platform "a parameter (the platform symbol), not a function"
          'current-extension "a parameter (the extension being loaded), not a function"
          'large-file-threshold "a parameter (the syntax-coloring cutoff), not a function"
          'time-annotation "an annotation type (a value a transaction is tagged with), not a function"
          ;; rackmac/markdown-api (STYLE-WORDS): the fold's empty effects, a struct instance
          'plain-fx "a value (the style effects of no role), not a function; listed by name because its module needs doc-style.rkt (racket/gui), which this lint cannot instantiate"
          'fx? "a reader of the fx struct (role-styles.rkt), bare like the nodes' (one fold a run); listed by name because its module needs doc-style.rkt, which loads racket/gui, and this lint instantiates a library file alone"
          'fx-size "a reader of the fx struct (role-styles.rkt), bare like the nodes' (one fold a run); listed by name because its module needs doc-style.rkt, which loads racket/gui, and this lint instantiates a library file alone"
          'fx-bold? "a reader of the fx struct (role-styles.rkt), bare like the nodes' (one fold a run); listed by name because its module needs doc-style.rkt, which loads racket/gui, and this lint instantiates a library file alone"
          'fx-italic? "a reader of the fx struct (role-styles.rkt), bare like the nodes' (one fold a run); listed by name because its module needs doc-style.rkt, which loads racket/gui, and this lint instantiates a library file alone"
          'fx-face "a reader of the fx struct (role-styles.rkt), bare like the nodes' (one fold a run); listed by name because its module needs doc-style.rkt, which loads racket/gui, and this lint instantiates a library file alone"
          'fx-fg "a reader of the fx struct (role-styles.rkt), bare like the nodes' (one fold a run); listed by name because its module needs doc-style.rkt, which loads racket/gui, and this lint instantiates a library file alone"
          'fx-bg "a reader of the fx struct (role-styles.rkt), bare like the nodes' (one fold a run); listed by name because its module needs doc-style.rkt, which loads racket/gui, and this lint instantiates a library file alone"
          'fx-underline "a reader of the fx struct (role-styles.rkt), bare like the nodes' (one fold a run); listed by name because its module needs doc-style.rkt, which loads racket/gui, and this lint instantiates a library file alone"))

;; The module's value for an export: the DEFINING module's instance (a pure library file: no app, no GUI).
(define (defined-value e)
  (parameterize ([current-namespace (make-base-namespace)])
    (dynamic-require (export-source-file e) (export-source-name e))))
;; Why an export of a library module is not allowed, or #f.
(define (library-export-problem e)
  (case (export-kind e)
    [(contracted macro) #f]
    [else
     (cond
       [(hash-ref library-values (export-name e) #f) #f]
       [(not (export-source-file e)) "bare, and from a primitive module"]
       [else
        (define v (defined-value e))
        (cond [(struct-accessor-procedure? v) #f]
              [(struct-predicate-procedure? v) #f]
              [(struct-constructor-procedure? v) "a struct constructor, bare: put it under a contract"]
              [(procedure? v) "a function with no contract"]
              [else "a value that is not one of the extension sets"])])]))

(for ([rel (in-list library-modules)])
  (define file (simplify-path (path->complete-path (build-path (path-only api-file) rel))))
  (define-values (es _classes) (read-exports file))
  (define problems
    (for*/list ([e (in-list es)] [why (in-value (library-export-problem e))] #:when why)
      (format "~a: ~a" (export-name e) why)))
  (define (struct-name? e)
    (and (eq? (export-kind e) 'bare) (not (hash-ref library-values (export-name e) #f))
         (not (library-export-problem e))))
  (define (count-kind k) (count (lambda (e) (eq? (export-kind e) k)) es))
  (printf "== ~a: ~a exports: ~a under a contract, ~a macros, ~a struct accessors and predicates, ~a extension-set values, ~a other ==\n"
          (path->string (find-relative-path rackmac-dir file)) (length es) (count-kind 'contracted) (count-kind 'macro)
          (count struct-name? es) (count (lambda (e) (hash-ref library-values (export-name e) #f)) es)
          (length problems))
  (test-case (format "every export of ~a is under a contract, a macro, a struct accessor or predicate, or a named value"
                     (path->string (find-relative-path rackmac-dir file)))
    (check-equal? problems '()))
  (when (regexp-match? #rx"markdown-api" (path->string file))
   (test-case (format "~a: the sorting works (canaries)" (path->string (find-relative-path rackmac-dir file)))
    (define (kind n) (let ([e (for/first ([e (in-list es)] #:when (eq? (export-name e) n)) e)]) (and e (export-kind e))))
    (check-eq? (kind 'parse-document) 'contracted "a library function under contract-out, re-exported as it is")
    (check-eq? (kind 'leaf-block?) 'contracted "a library function this module wraps")
    (check-eq? (kind 'link-target-at) 'contracted "a core function this module wraps")
    (check-eq? (kind 'edit) 'contracted "a constructor under a contract")
    (check-eq? (kind 'block-start) 'bare "a struct accessor, bare on purpose")
    (check-eq? (kind 'all-extensions) 'bare "a value")
    (check-true (> (length es) 100) "the exports were found"))))

;; rackmac/text-api's own canaries (the module is not Markdown's: other names, the same sorting)
(let ()
  (define file (simplify-path (path->complete-path (build-path (path-only api-file) "../rackmac/text-api.rkt"))))
  (define-values (es _classes) (read-exports file))
  (define (kind n) (let ([e (for/first ([e (in-list es)] #:when (eq? (export-name e) n)) e)]) (and e (export-kind e))))
  (test-case "text-api: the sorting works (canaries)"
    (check-eq? (kind 'text-length) 'contracted "a function under contract-out")
    (check-eq? (kind 'effect) 'contracted "a struct constructor, wrapped here")
    (check-eq? (kind 'decoration-from) 'bare "a struct accessor, bare on purpose")
    (check-eq? (kind 'text?) 'bare "a predicate, bare on purpose")
    (check-eq? (kind 'empty-decoration-set) 'bare "a value")
    (check-true (> (length es) 80) "the exports were found")))

;; rackmac/services-api's own canaries (SERVICES)
(let ()
  (define file (simplify-path (path->complete-path (build-path (path-only api-file) "../rackmac/services-api.rkt"))))
  (define-values (es _classes) (read-exports file))
  (define (kind n) (let ([e (for/first ([e (in-list es)] #:when (eq? (export-name e) n)) e)]) (and e (export-kind e))))
  (test-case "services-api: the sorting works (canaries)"
    (check-eq? (kind 'mac?) 'contracted "a function under contract-out")
    (check-eq? (kind 'find-buffer-by-path) 'contracted "an editor lookup under contract-out")
    (check-eq? (kind 'mode-name) 'bare "a struct accessor, bare on purpose")
    (check-eq? (kind 'extension?) 'bare "a struct predicate, bare on purpose")
    (check-eq? (kind 'current-platform) 'bare "a parameter, a named value")
    (check-true (>= (length es) 30) "the exports were found")))
