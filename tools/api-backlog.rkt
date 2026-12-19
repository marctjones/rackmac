#lang racket/base
;; The API backlog, found by a tool and not by guess (docs/PLAN-2026-12-18-BEYOND-EMACS.md, wave 4, BACKLOG).
;;
;; Counted against the old doors (api.rkt, the three *-api.rkt, lang/*: `door-module?` below) until GATE's F1 rows
;; replace them; the fast path's rule 1 made every core module public (tools/layers.rkt's `public-module?`).
;; A built-in feature that is not under `ext/` is held to no such rule: it requires whatever core module it
;; likes. This tool says WHAT it takes. For every feature module (R1's patterns, plus the other file-format
;; modules the layer table of tools/layers.rkt puts in `formats`), it lists each identifier that the module
;; uses and that comes from a private core module (a module of `rackmac/` other than api.rkt and lang/*),
;; grouped by the module it was required from, with the number of feature modules that use it. It prints
;; R1, the number of feature modules outside ext/, and the table.
;;
;;   racket tools/api-backlog.rkt                 R1, the counts, the table, the top 10
;;   racket tools/api-backlog.rkt --modules       also, for each feature module, what it takes
;;   racket tools/api-backlog.rkt --public        also the identifiers that api.rkt already exports
;;   racket tools/api-backlog.rkt --top N         the top N (default 10)
;;
;; HOW IT READS. It EXPANDS each module (all of them in one namespace, with the compilation manager, so
;; a first run compiles what is stale and a re-run is quick) and looks at the identifiers of the expanded
;; code with `identifier-binding`. That is the binding as the expander resolved it, so `only-in`,
;; `rename-in`, `prefix-in`, `all-from-out` and a macro that reads a require are all seen right: the
;; answer is the module the identifier was REQUIRED FROM (the binding's "nominal" module: a feature that
;; requires `editor.rkt` takes `current-buffer` from editor.rkt, whatever module defines it) and the name
;; that module exports it under. A use of a MACRO is found through the `'origin` property that the
;; expander leaves on what a macro produced, so `define-command` counts as a use of command.rkt.
;; Identifiers that a macro itself introduces (what `define-command` expands to) are not the feature's
;; and are not counted: only identifiers written in the feature's own text are.
;;
;; WHAT IT DOES NOT SEE. A name a macro consumes only as data and that leaves no `'origin` (a struct name in a
;; `match` pattern, say, is seen; a name inside a `quote` is not and should not be). `lazy-require` and
;; `dynamic-require` (run-time requires: the same blind spot as tools/layers.rkt). Submodules (`module+ test`):
;; a test's needs are not the feature's. A module required only for its effect (a registration at
;; instantiation) uses no identifier, so it is listed apart ("required for effect") by `--modules`.
;;
;; "Already public": api.rkt exports a name that this feature takes from a private module (`current-buffer`
;; is in api.rkt as it is in editor.rkt). Those are not backlog; the table leaves them out (`--public`
;; lists them), and R1's tally counts them apart.
(require racket/list racket/string racket/path racket/match racket/format
         compiler/cm
         "layers.rkt")

(provide feature-modules r1-module? collect-backlog uses-of (struct-out use))

;; ---------------------------------------------------------------------------------------------
;; Which modules are features

;; R1's patterns: `md-*`, `docling-*`, `docx-*`, `lang-*`, and text-engine/md-engine-* (an `md-` module too), as
;; the plan words them, read the way tools/layers.rkt's `layer-of` reads them: the file or the directory
;; right under rackmac/ or rackmac/text-engine/ starts with it (`docling.rkt`, `docling/` count: they are Docling's).
(define r1-rx
  #rx"^rackmac/(text-engine/)?(md-|docling|docx-|lang-)[^/]*([.]rkt|/.*)?$")

;; Not under ext/, not a public module (lang/*, markdown-api), not a module a public one re-exports
;; (tools/layers.rkt's `door-fronted-modules`), not a library: the modules R1 counts if they match.
(define (door-module? rel)
  (or (and (member rel '("rackmac/api.rkt" "rackmac/markdown-api.rkt" "rackmac/services-api.rkt" "rackmac/text-api.rkt")) #t)
      (regexp-match? #rx"^rackmac/lang/" rel)))
(define (r1-module? rel)
  (and (regexp-match? r1-rx rel)
       (not (door-module? rel))
       (not (door-fronted-module? rel))
       (not (eq? (layer-of rel) 'ext))
       (not (memq (layer-of rel) '(text libs)))))

;; Feature modules, as relative paths: R1's, then the other format modules the table knows (the `formats`
;; layer outside R1's patterns: tables, strike, doc-style; and the file formats still in text-engine/:
;; code-*, csv-structure, docling-*). `ext/` and the public modules are never features.
(define (feature-modules)
  (for*/list ([p (in-list (source-files))]
              [rel (in-value (relative-to-root p))]
             #:when (and (regexp-match? #rx"^rackmac/" rel)
                         (or (r1-module? rel)
                             (and (not (door-module? rel))
                                  (or (eq? (layer-of rel) 'formats)
                                      (and (misplaced rel) #t))))))
    rel))

;; ---------------------------------------------------------------------------------------------
;; Expanding a module and finding its uses

;; One use: the feature module (relative path), the module the identifier was required from (relative
;; path, or a string for a library), the name that module exports it under, and where it is defined.
(struct use (from nominal name defined-in defined-name) #:transparent)

(define ns #f)
(define (the-namespace)
  (unless ns (set! ns (make-base-namespace)))
  ns)

;; The complete path or primitive name a module path index stands for, or #f.
(define (mpi->name mpi)
  (define r (module-path-index-resolve mpi))
  (define n (resolved-module-path-name r))
  (cond [(path? n) (simple-form-path n)]
        [(and (pair? n) (path? (car n))) (simple-form-path (car n))]
        [else n]))

;; A name from `mpi->name` as a relative path of this checkout, or #f when it is a library or a primitive.
(define (name->rel n)
  (and (path? n)
       (let ([rel (relative-to-root n)])
         (and (not (regexp-match? #rx"^[.][.]" rel)) rel))))

;; The expanded form of the module in file `p`. The module is not declared, only expanded.
(define (expand-file p)
  (define-values (dir name must-be-dir?) (split-path p))
  (define stx
    (parameterize ([read-accept-reader #t] [read-accept-lang #t])
      (call-with-input-file p
        (lambda (in)
          (port-count-lines! in)
          (read-syntax p in)))))
  (parameterize ([current-namespace (the-namespace)]
                 [current-load-relative-directory dir]
                 [current-module-declare-name (make-resolved-module-path p)])
    (expand stx)))

;; Every identifier of the expanded module that the author wrote and that is bound to an import, as
;; (cons identifier phase). Skips quoted data, requires, provides and submodules.
(define (written-identifiers expanded)
  (define found '())
  (define (note! id phase)
    (when (syntax-original? id) (set! found (cons (cons id phase) found))))
  (define (origins! v phase)
    (cond [(pair? v) (origins! (car v) phase) (origins! (cdr v) phase)]
          [(identifier? v) (note! v phase)]
          [(syntax? v) (origins! (syntax-e v) phase)]
          [else (void)]))
  (define (walk s phase)
    ;; 'origin: the macros a form came from. 'disappeared-use: names a macro read and then dropped from its
    ;; output (a struct name in a `match` pattern, `struct-copy`, `define-values` of a struct, a keyword
    ;; use): the expansion no longer holds them, the property does.
    (for ([key (in-list '(origin disappeared-use))])
      (define o (syntax-property s key))
      (when o (origins! o phase)))
    (define e (syntax-e s))
    (cond
      [(identifier? s) (note! s phase)]
      [(pair? e)
       (define h (car e))
       (define head (and (identifier? h) (syntax-e h)))
       (cond
         [(memq head '(quote quote-syntax #%require #%provide #%declare module module* #%variable-reference)) (void)]
         [(memq head '(begin-for-syntax define-syntaxes)) (walk-list (cdr e) (add1 phase))]
         [else (walk-list e phase)])]
      [(vector? e) (for ([x (in-vector e)]) (walk x phase))]
      [(box? e) (walk (unbox e) phase)]
      [else (void)]))
  (define (walk-list l phase)
    (cond [(pair? l) (walk (car l) phase) (walk-list (cdr l) phase)]
          [(null? l) (void)]
          [(syntax? l) (walk l phase)]
          [else (void)]))
  ;; the module's body: (module name lang (#%plain-module-begin form ...))
  (define body
    (syntax-case expanded ()
      [(_ _ _ (_ form ...)) (syntax->list #'(form ...))]
      [_ '()]))
  (for ([f (in-list body)]) (walk f 0))
  found)

;; The uses of module `rel` that come from a module of this checkout, as a list of `use`.
(define (uses-of rel)
  (define p (simple-form-path (build-path repo-root rel)))
  (define self (name->rel p))
  (define expanded (expand-file p))
  (define seen (make-hash))
  ;; A module path index the expander made is relative to the module that holds it: resolving it needs the
  ;; module's own name and directory, the same two parameters the expansion ran under.
  (define-values (dir name must-be-dir?) (split-path p))
  (parameterize ([current-namespace (the-namespace)]
                 [current-load-relative-directory dir]
                 [current-module-declare-name (make-resolved-module-path p)])
    (for/fold ([acc '()] #:result (reverse acc))
              ([item (in-list (written-identifiers expanded))])
      (define id (car item))
      (define b (or (identifier-binding id (cdr item))
                    (identifier-binding id 0)))
      (cond
        [(and (pair? b) (= (length b) 7))
         (define nominal (name->rel (mpi->name (caddr b))))
         (define defined (name->rel (mpi->name (car b))))
         (cond
           [(and nominal (not (equal? nominal self)) (not (hash-ref seen (cons nominal (cadddr b)) #f)))
            (hash-set! seen (cons nominal (cadddr b)) #t)
            (cons (use rel nominal (cadddr b) defined (cadr b)) acc)]
           [else acc])]
        [else acc]))))

;; ---------------------------------------------------------------------------------------------
;; api.rkt's exports

;; The names `rackmac/api` exports (any phase-0 name, macro or not), each with the module that defines it
;; (relative path; #f when it is not of this checkout).
(define (api-exports)
  (define api (simple-form-path (build-path repo-root "rackmac" "api.rkt")))
  (parameterize ([current-namespace (the-namespace)])
    (namespace-require/expansion-time api)
    (define-values (vars stxs) (module->exports api))
    (for*/hasheq ([group (in-list (list vars stxs))]
                  [phase+names (in-list group)]
                  #:when (eqv? (car phase+names) 0)
                  [entry (in-list (cdr phase+names))])
      (define b (identifier-binding (namespace-symbol->identifier (car entry)) 0))
      (values (car entry) (and (pair? b) (name->rel (mpi->name (car b))))))))

;; A contract wrapper (`contract-out`) is defined in the module that provides it, under a name of its own:
;; for those, the defining module cannot tell the identifier apart from the one it wraps.
(define wrapper-modules '("rackmac/api.rkt" "rackmac/buffer-api.rkt"))

;; Is the use's identifier one that api.rkt already exports? The same name, and the same defining module,
;; unless either side is a contract wrapper (then the name has to do).
(define (public-use? u api)
  (and (hash-has-key? api (use-name u))
       (let ([a (hash-ref api (use-name u))] [d (use-defined-in u)])
         (or (equal? a d) (member a wrapper-modules) (member d wrapper-modules)))
       #t))

;; ---------------------------------------------------------------------------------------------
;; The run

;; Compiles what is stale, as `raco make` does, writing compiled/ files. One caching compiler for all of them:
;; the plain compilation-manager load handler re-checks every dependency for every module it loads, which
;; takes minutes here, and the cache makes the same check once.
(define (compile-all! paths)
  (define compile (make-caching-managed-compile-zo))
  (parameterize ([current-namespace (the-namespace)])
    (for ([p (in-list paths)]) (compile (simple-form-path p)))))

;; (values features uses api skipped): `api` is the hash `api-exports` makes, `skipped` the modules that
;; would not expand (an error went to stderr; the tool says so and exits 1, so a ratchet is never undercounted).
(define (collect-backlog)
  (define features (feature-modules))
  (compile-all! (cons (build-path repo-root "rackmac" "api.rkt") (map (lambda (r) (build-path repo-root r)) features)))
  (parameterize ([current-namespace (the-namespace)])
    (define api (api-exports))
    (define skipped '())
    (define uses
      (append*
       (for/list ([rel (in-list features)])
         (with-handlers ([exn:fail? (lambda (e)
                                      (eprintf "api-backlog: skipped ~a: ~a\n" rel (exn-message e))
                                      (set! skipped (cons rel skipped))
                                      '())])
           (uses-of rel)))))
    (values features uses api (reverse skipped))))

;; Is a use a use of a PRIVATE core module, as the brief and eval.rkt define it? Its nominal module is in
;; rackmac/ and is not api.rkt or lang/*.
(define (private? u)
  (define n (use-nominal u))
  (and (string? n) (regexp-match? #rx"^rackmac/" n) (not (door-module? n))
       (not (eq? (layer-of n) 'ext))))

;; A use of one of the libraries (rackmac-text/, -markdown/, -docx/, -lens/) by its own path. These are
;; not "private core" by eval.rkt's rule, which refuses only rackmac/: an extension may require them today,
;; yet they are not on the API either. They are listed apart and counted in no headline number.
(define (direct-library? u)
  (define n (use-nominal u))
  (and (string? n) (regexp-match? #rx"^rackmac-" n)))

;; What a private identifier belongs to, so that the table says where an API is wanted:
;;   core     the shell, the engine, the pure core, and the services a feature lean on (editor, command,
;;            view-kinds, gfx, headings, annotations ...): the real API backlog
;;   library  the shims of the libraries that sit in rackmac/ (text-lib, markdown-lib, docx-lib): MD-LIB's
;;            question, not the shell's
;;   family   another feature module (docling/model.rkt, md-doc.rkt ...): it moves with the feature, so it is
;;            no API unless a firm's extension would want it too
(define (use-class u features)
  (define n (use-nominal u))
  (cond [(memq (layer-of n) '(text libs)) 'library]
        [(member n features) 'family]
        [else 'core]))

;; ---------------------------------------------------------------------------------------------
;; Printing

(define (rpad s n) (~a s #:min-width n #:align 'right))

(define (main args)
  (define show-modules? (and (member "--modules" args) #t))
  (define show-public? (and (member "--public" args) #t))
  (define top-n (let ([m (member "--top" args)]) (if (and m (pair? (cdr m))) (string->number (cadr m)) 10)))
  (define-values (features uses api skipped) (collect-backlog))
  (define priv (filter private? uses))
  (define (public? u) (public-use? u api))
  (define backlog (filter (lambda (u) (not (public? u))) priv))
  (define already (filter public? priv))
  (define direct-libs (filter direct-library? uses))
  (define (of-class c us) (filter (lambda (u) (eq? (use-class u features) c)) us))

  (define r1 (filter r1-module? features))
  (define r1-pure (filter (lambda (m) (eq? (layer-of m) 'pure)) r1))
  (define others (filter (lambda (m) (not (member m r1))) features))
  (define (modules-using us) (remove-duplicates (map use-from us)))
  (define (count-of us) (length (remove-duplicates (map (lambda (u) (cons (use-nominal u) (use-name u))) us))))

  (printf "API backlog: what the feature modules outside ext/ take from modules an extension may not require\n")
  (printf "(private = a module of rackmac/ other than api.rkt and lang/*; checked ~a)\n\n"
          (date->string* (current-date*)))
  (printf "R1 = ~a   feature modules outside ext/ in R1's patterns: md-*, docling-*, docx-*, lang-*, text-engine/md-engine-*\n" (length r1))
  (printf "          (~a of those are GUI-free modules headed \"Pure (no GUI)\"; MD-LIB makes the Markdown libraries public and they stop counting)\n"
          (length r1-pure))
  (let* ([fam (lambda (rx) (length (filter (lambda (m) (regexp-match? rx m)) r1)))]
         [md (fam #rx"^rackmac/(text-engine/)?md-")])
    (printf "          by family: Markdown ~a (md-*, md-engine-*; the plan's target for it is 0), Docling ~a, Word ~a, Languages ~a (lang-*)\n"
            md (fam #rx"^rackmac/(text-engine/)?docling") (fam #rx"^rackmac/docx-") (fam #rx"^rackmac/lang-")))
  (printf "Feature modules not under ext/: ~a   (R1's ~a, and ~a more that the layer table counts as file formats: tables, strike, doc-style, code-*, csv-structure)\n"
          (length features) (length r1) (length others))
  (unless (null? skipped)
    (printf "  *** ~a module(s) would not expand and are NOT counted: ~a\n" (length skipped) (string-join skipped " ")))
  (printf "  ~a of them take at least one private identifier; ~a take one that api.rkt does not export\n"
          (length (modules-using priv)) (length (modules-using backlog)))
  (printf "  ~a distinct private identifiers are taken, ~a of them not on api.rkt (the backlog), ~a already on it\n\n"
          (count-of priv) (count-of backlog) (count-of already))

  (printf "The backlog, by what the identifier belongs to:\n")
  (printf "  ~a ~a ~a   what\n" (rpad "ids" 5) (rpad "mods" 5) (rpad "class" 8))
  (for ([c (in-list '(core library family))]
        [what (in-list '("the shell, engine, pure core and services: the API backlog proper"
                         "libraries and their shims: MD-LIB's question"
                         "another feature module: moves with the feature"))])
    (printf "  ~a ~a ~a   ~a\n" (rpad (count-of (of-class c backlog)) 5) (rpad (length (modules-using (of-class c backlog))) 5)
            (rpad c 8) what))
  (newline)

  (print-table "CORE: what a feature takes from the shell, engine, pure core and services; api.rkt does not export it"
               (of-class 'core backlog))
  (newline)
  (print-table "LIBRARIES: taken from a library's shim in rackmac/ (text-lib, markdown-lib, docx-lib)"
               (of-class 'library backlog))
  (newline)
  (print-table "FAMILY: taken from another feature module (they move together; an API only if a firm's extension would want it)"
               (of-class 'family backlog))
  (newline)
  (print-table (format "LIBRARIES BY THEIR OWN PATH (rackmac-*/; ~a feature modules; eval.rkt does not refuse them, api.rkt does not export them; in no number above)"
                       (length (modules-using direct-libs)))
               direct-libs)
  (when show-public?
    (newline)
    (print-table "ALREADY PUBLIC: identifiers of private modules that api.rkt exports under the same name" already))

  (newline)
  (print-top (format "TOP ~a private identifiers by the number of feature modules using them (the whole backlog)" top-n) backlog top-n)
  (newline)
  (print-top (format "TOP ~a of the CORE (without the libraries and the features' own modules)" top-n) (of-class 'core backlog) top-n)

  (define effect-only
    (for/list ([m (in-list features)])
      (cons m (effect-only-requires m uses))))
  (newline)
  (printf "REQUIRED BUT NO IDENTIFIER TAKEN: ~a require edges of ~a feature modules to a private module that none of their identifiers comes from\n"
          (apply + (map (lambda (e) (length (cdr e))) effect-only))
          (length (filter (lambda (e) (pair? (cdr e))) effect-only)))
  (printf "  (a require kept for its effect, such as a registration when the module is instantiated; or one a macro adds; or a use the\n")
  (printf "   walker missed, a method send such as (send d current-view) for one. `--modules` lists them.)\n")

  (when show-modules?
    (newline)
    (printf "PER FEATURE MODULE: backlog identifiers by the module they come from, and the requires that take none\n")
    (for ([m (in-list features)])
      (define mine (filter (lambda (u) (equal? (use-from u) m)) priv))
      (define mine-backlog (filter (lambda (u) (not (public? u))) mine))
      (printf "  ~a [~a]: ~a backlog, ~a public\n" m (layer-of m) (length mine-backlog) (- (length mine) (length mine-backlog)))
      (for ([n (in-list (remove-duplicates (map use-nominal mine-backlog)))])
        (printf "      ~a: ~a\n" n
                (string-join (for/list ([u (in-list mine-backlog)] #:when (equal? (use-nominal u) n))
                               (symbol->string (use-name u)))
                             " ")))
      (define none (cdr (assoc m effect-only)))
      (unless (null? none)
        (printf "      requires, takes none: ~a\n" (string-join none " ")))))
  (unless (null? skipped) (exit 1)))

;; The private modules of this checkout that module `rel` requires and that none of its uses comes from.
(define (effect-only-requires rel uses)
  (define taken (for/list ([u (in-list uses)] #:when (equal? (use-from u) rel)) (use-nominal u)))
  (define p (simple-form-path (build-path repo-root rel)))
  (sort (remove-duplicates
         (for*/list ([r (in-list (module-requires p))]
                     #:when (checkout-file? r)
                     [to (in-value (relative-to-root r))]
                     #:when (and (regexp-match? #rx"^rackmac/" to) (not (door-module? to))
                                 (not (eq? (layer-of to) 'ext))
                                 (not (equal? to rel))
                                 (not (member to taken))))
           to))
        string<?))

;; (list nominal name count) rows, most used first.
(define (identifier-rows us)
  (define by-key (make-hash))
  (for ([u (in-list us)])
    (hash-update! by-key (cons (use-nominal u) (use-name u)) (lambda (l) (cons (use-from u) l)) '()))
  (sort (for/list ([(k v) (in-hash by-key)])
          (list (car k) (cdr k) (length (remove-duplicates v))))
        (lambda (a b)
          (cond [(> (caddr a) (caddr b)) #t]
                [(< (caddr a) (caddr b)) #f]
                [else (string<? (format "~a ~a" (car a) (cadr a)) (format "~a ~a" (car b) (cadr b)))]))))

(define (print-top title us n)
  (printf "~a\n" title)
  (for ([row (in-list (take* (identifier-rows us) n))] [i (in-naturals 1)])
    (match-define (list nominal name count) row)
    (printf "  ~a. ~a feature modules  ~a   (from ~a)\n" (rpad i 2) (rpad count 2) name nominal)))

;; The table: a block per module the identifiers were required from, the module with most users first; in a
;; block, the identifiers with the count of feature modules using them, most used first, a count to a line.
(define (print-table title us)
  (printf "~a\n" title)
  (define rows (identifier-rows us))
  (define nominals
    (sort (remove-duplicates (map car rows))
          (lambda (a b)
            (define ca (count-modules us a))
            (define cb (count-modules us b))
            (if (= ca cb) (string<? a b) (> ca cb)))))
  (for ([n (in-list nominals)])
    (define mine (filter (lambda (r) (equal? (car r) n)) rows))
    (define defined (remove-duplicates (for/list ([u (in-list us)] #:when (and (equal? (use-nominal u) n) (use-defined-in u)
                                                                                (not (equal? (use-defined-in u) n))))
                                         (use-defined-in u))))
    (printf "\n~a   [~a; ~a identifiers; used by ~a feature modules]~a\n"
            n (layer-of n) (length mine) (count-modules us n)
            (if (null? defined) "" (format "\n    defined in: ~a" (string-join (sort defined string<?) ", "))))
    (for ([count (in-list (remove-duplicates (map caddr mine)))])
      (printf "  ~a: ~a\n" (rpad count 2)
              (string-join (for/list ([r (in-list mine)] #:when (= (caddr r) count)) (symbol->string (cadr r))) " "))))
  (when (null? rows) (printf "  (none)\n")))

(define (count-modules us nominal)
  (length (remove-duplicates (for/list ([u (in-list us)] #:when (equal? (use-nominal u) nominal)) (use-from u)))))

(define (take* l n) (if (> (length l) n) (take l n) l))

(define (current-date*) (seconds->date (current-seconds)))
(define (date->string* d)
  (format "~a-~a-~a" (date-year d) (~a (date-month d) #:min-width 2 #:pad-string "0")
          (~a (date-day d) #:min-width 2 #:pad-string "0")))

(module+ main
  (main (vector->list (current-command-line-arguments))))
