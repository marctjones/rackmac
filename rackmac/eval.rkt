#lang racket/base
;; Live evaluation and extension loading. Extensions and live code run in one namespace that
;; shares the editor's own module instances (attached, not re-instantiated), so a command
;; defined in init.rkt lands in the running editor's registry.
;;
;; Extension files: <config>/init.rkt, then every <config>/ext/*.rkt and <config>/ext/*/main.rkt (a folder
;; extension: main.rkt and the modules beside it) in name order. Each
;; is loaded as its own "extension" so everything it registers can be unloaded again, and a
;; reload replaces rather than duplicates. While an extension loads, `require` is restricted
;; to the public API (rackmac/api, rackmac/markdown-api, rackmac/text-api, rackmac/services-api and rackmac/lang/*): private core modules, and the
;; libraries a public module fronts (rackmac-markdown/, rackmac-text/), are refused.
(require racket/class racket/port racket/list racket/string racket/path racket/runtime-path
         "editor.rkt" "platform.rkt" "owner.rkt" "builtin-extensions.rkt"
         (only-in (submod "owner.rkt" for-loader) undo-error-reporter))
(provide eval-string load-init! load-extension! unload-all-extensions!
         load-builtin-extensions! builtin-extension-names
         loaded-extensions eval-namespace extension-ref)

(define-namespace-anchor anchor)

;; This file's directory on disk, or #f when there is none: inside Rackmac.app (#286, `raco
;; exe`) the modules are embedded, their names are not files, and no sources ship.
(define here
  (let ([name (resolved-module-path-name
               (variable-reference->resolved-module-path (#%variable-reference)))])
    (and (path? name)
         (let-values ([(base n dir?) (split-path name)])
           (and (path? base) (directory-exists? base) base)))))

;; rackmac/api as this module's own sibling, however the app was started (checkout, installed
;; package, or the app bundle, where a built file path would name nothing). Not 'rackmac/api
;; by collection: a checkout run must never pick up an installed copy (two registries).
;; A module as `require` and `dynamic-require` name it: a file, or an embedded module's symbol name.
(define (mpi->module-spec mpi)
  (let ([n (resolved-module-path-name (module-path-index-resolve mpi))])
    (if (path? n) n (list 'quote n))))
(define-runtime-module-path-index api-mpi "api.rkt")
(define api-module (mpi->module-spec api-mpi))

;; THE TWO LISTS A PUBLIC MODULE ADDS ITSELF TO (one entry each).
;;
;; 1. Public core modules (core names, as `core-name` gives them): an extension may require these; every other
;;    module of rackmac/ is private. api.rkt and lang/* are public too (lang/ by its directory, below).
(define public-core-modules
  '("api.rkt"
    "markdown-api.rkt"
    "services-api.rkt"
    "text-api.rkt"))
;; 2. Attached modules: what `make-editor-namespace` attaches from the app, so an extension gets the app's own
;;    instance of each (and of everything they require). A public module should be here: left out, it is loaded
;;    again in the extension's namespace, a second instance of the door (markdown-api's `md-doc.rkt` too; what
;;    api.rkt's own closure holds is shared already). Found as api.rkt is, so `raco exe` embeds them.
(define-runtime-module-path-index markdown-api-mpi "markdown-api.rkt")
(define-runtime-module-path-index services-api-mpi "services-api.rkt")
(define-runtime-module-path-index text-api-mpi "text-api.rkt")
(define attached-core-modules
  (list api-mpi
        markdown-api-mpi
        services-api-mpi
        text-api-mpi))
;; 3. Refused libraries: a library outside rackmac/ that a public module fronts. An extension may not require it
;;    directly: the public module is the contracted door (and a second instance of the library would not be the
;;    app's); the message names the door.
;;    (directory of the library beside rackmac/, the public module to use instead)
(define refused-libraries
  '(("rackmac-markdown" "rackmac/markdown-api")
    ("rackmac-text" "rackmac/text-api")))

;; ---- the app bundle's embedded libraries ----------------------------------------------------
;; In Rackmac.app every library (racket/base, rackmac/api, rackmac/lang/reader, ...) is embedded
;; in the executable, and raco exe's module name resolver knows them only in the app's own
;; module registry. Extensions load in a fresh registry (so a reload re-runs them), where that
;; resolver finds nothing and there are no collection directories to fall back on. This
;; resolver wrapper answers a library path (or a lookup made by an embedded module) from the
;; app's registry and attaches the app's own instance, so `#lang rackmac` and
;; `(require rackmac/api)` reach the running editor exactly as in a checkout. Installed only
;; when the modules are embedded; outside the bundle nothing changes.
(define embedded? (not (path? (resolved-module-path-name
                               (variable-reference->resolved-module-path (#%variable-reference))))))

(define app-namespace (namespace-anchor->empty-namespace anchor))   ; shares the app's registry

(define (library-path? mp)
  (or (symbol? mp)
      (and (pair? mp) (eq? (car mp) 'lib))
      (and (pair? mp) (eq? (car mp) 'submod) (pair? (cdr mp)) (library-path? (cadr mp)))))

(define (embedded-name? r)
  (and (resolved-module-path? r)
       (let ([n (resolved-module-path-name r)]) (symbol? (if (pair? n) (car n) n)))))

(define (share-embedded-libraries orig)
  (case-lambda
    [(r ns) (orig r ns)]
    [(mp rel stx load?)
     (define app-registry (namespace-module-registry app-namespace))
     (define from-app
       (and (not (eq? (namespace-module-registry (current-namespace)) app-registry))
            (or (library-path? mp) (embedded-name? rel))
            (with-handlers ([exn:fail? (lambda (e) #f)])
              (define r (parameterize ([current-namespace app-namespace]) (orig mp rel stx #f)))
              (and (embedded-name? r) r))))
     (cond
       [from-app
        ;; A submodule the app lacks (the `reader` probe `#lang` makes) is left undeclared.
        (when (and load?
                   (parameterize ([current-namespace app-namespace]) (module-declared? from-app #f))
                   (not (module-declared? from-app #f)))
          ;; Attaching needs an instance; instantiate it in the app first (as a shared
          ;; registry would), so its dependencies, rackmac/api above all, stay the app's own.
          (parameterize ([current-namespace app-namespace]) (dynamic-require from-app #f))
          (namespace-attach-module app-namespace from-app (current-namespace)))
        from-app]
       [else (orig mp rel stx load?)])]))

(when embedded?
  (current-module-name-resolver (share-embedded-libraries (current-module-name-resolver))))

;; The first-party extensions that ship inside the app: rackmac/ext/*.rkt and rackmac/ext/*/main.rkt, found when
;; this module compiles (builtin-extensions.rkt) and each made a define-runtime-module-path-index there, so the app
;; bundle (no sources on disk) loads the same ones and raco exe embeds them. In load order.
(define-builtin-extensions compiled-builtins)
(define (runtime-module mpi)
  (let ([n (resolved-module-path-name (module-path-index-resolve mpi))])
    (if (path? n) n (list 'quote n))))
;; (list name file spec-thunk): in a checkout, what is on disk now (a .zo compiled before an extension was added
;; lists the old ones: raco make does not notice a new file in a directory); in the bundle, the compiled list.
(define (builtin-extensions)
  (define compiled
    (for/list ([b (in-list compiled-builtins)])
      (list (builtin-name b) (builtin-rel b) (lambda () (runtime-module (builtin-mpi b))))))
  (cond
    [here
     (for/list ([e (in-list (scan-extensions (build-path here "ext")))])
       (define known (assoc (car e) compiled))
       (define file (build-path here (cadr e)))
       (list (car e) (cadr e) (if known (caddr known) (lambda () file))))]
    [else compiled]))
(define (builtin-extension-names) (map car (builtin-extensions)))

(define (make-editor-namespace)
  (define src (namespace-anchor->empty-namespace anchor))
  (define ns (make-empty-namespace))
  ;; #f (instantiate), not (void) (visit only): attaching an uninstantiated module leaves
  ;; the extension with a second, empty copy of the registries.
  (for ([m (append (list 'racket/base 'racket/class 'racket/gui/base 'racket/list 'racket/string)
                   (map mpi->module-spec attached-core-modules))])
    (parameterize ([current-namespace src]) (dynamic-require m #f))
    (namespace-attach-module src m ns))
  (parameterize ([current-namespace ns])
    (namespace-require 'racket/base)
    (namespace-require api-module))
  ns)

;; Run Selection's namespace (eval-string). Extensions no longer load here: each load batch has its own
;; (docs/EXT-LOADER-DESIGN.md §3), so one can be reloaded without the others.
(define ns #f)
(define (eval-namespace)
  (unless ns (set! ns (make-editor-namespace)))
  ns)

;; Evaluate `str` in the editor namespace; return the printed output plus non-void results.
;; Text that starts with #lang (a whole module, e.g. the init file) is declared as a module
;; under a fresh name and instantiated; anything else is evaluated form by form.
(define run-counter 0)
(define (lang-text? str) (regexp-match? #px"^(?:\\s|;[^\n]*\n)*#lang " str))

(define (eval-string str)
  (define out (open-output-string))
  (define vals
    (parameterize ([current-namespace (eval-namespace)]
                   [current-output-port out]
                   [current-error-port out])
      (define in (open-input-string str))
      (cond
        [(lang-text? str)
         (set! run-counter (add1 run-counter))
         (define name (make-resolved-module-path (string->symbol (format "rackmac-run-~a" run-counter))))
         (define form (parameterize ([read-accept-reader #t] [read-accept-lang #t]) (read-syntax 'run in)))
         (parameterize ([current-module-declare-name name]) (eval form))
         (dynamic-require name #f)
         '()]
        [else
         (let loop ([acc '()])
           (define form (read in))
           (if (eof-object? form)
               (reverse acc)
               (loop (append (reverse (call-with-values (lambda () (eval form)) list)) acc))))])))
  (string-join
   (filter (lambda (s) (not (string=? s "")))
           (cons (get-output-string out)
                 (for/list ([v (in-list vals)] #:unless (void? v)) (format "~v" v))))
   "\n"))

;; ---- restricting what extensions may require -------------------------------
;; This is hygiene, not a sandbox: it stops an extension from *requiring* private core
;; modules (so the API stays the contract), but extension code runs with the editor's full
;; privileges, and `eval-string` (Run Selection) is not restricted at all.
;;
;; One rule for a checkout and for the app bundle. A resolved module name is first turned into
;; its core name, the module's path inside rackmac/ ("editor.rkt", "lang/reader.rkt",
;; "ext/tags.rkt"), or #f for anything else (Racket's libraries, rackmac-text, an extension's
;; own files). Then the core name alone decides: ext/ is not core (the first-party extensions
;; are held to the public API like anyone's), api.rkt and lang/ are public, the rest is private.
;; - In a checkout the name is a file, compared by identity (device + inode), not by path
;;   text, so a different spelling, letter case or symlink of the same file is still recognised.
;; - In Rackmac.app (`here` is #f) there are no files: raco exe names each embedded module
;;   after its collection path, e.g. '|#%embedded:rackmac/editor:| for rackmac/editor.rkt, and
;;   every spelling of a requirement (rackmac/editor, (lib "rackmac/editor.rkt"), the quoted
;;   name itself) resolves to that one name. The prefix is read from this module's own name.

(define (rkt-file? p) (regexp-match? #rx"[.]rkt$" (path->string p)))
(define (identity p) (with-handlers ([exn:fail? (lambda (e) #f)]) (file-or-directory-identity p)))
(define (slashed p) (string-join (map path->string (explode-path p)) "/"))

;; checkout: file identity -> core name, for every .rkt under rackmac/ (ext/ included)
(define core-names-on-disk
  (if here
      (for/hash ([p (in-directory here)] #:when (rkt-file? p))
        (values (identity p) (slashed (find-relative-path here p))))
      (hash)))

;; app bundle: "#%embedded:rackmac/" (from this module's own '|#%embedded:rackmac/eval:|), or #f.
;; A parameter only so tests/lang-test.rkt can run the bundle's rule in a checkout (submodule
;; `for-tests`); nothing else sets it.
(define embedded-prefix
  (make-parameter
   (let ([n (resolved-module-path-name (variable-reference->resolved-module-path (#%variable-reference)))])
     (and (symbol? n)
          (let ([m (regexp-match #rx"^(.*/)eval:$" (symbol->string n))]) (and m (cadr m)))))))
(module+ for-tests (provide embedded-prefix core-name library-of restrict-to-public-api compiled-builtin-names))
(define (compiled-builtin-names) (map builtin-name compiled-builtins))

;; The core name of a resolved module name (a path, a symbol, or either with a submodule), or #f.
(define (core-name n)
  (let ([n (if (pair? n) (car n) n)])
    (cond
      [(path? n) (hash-ref core-names-on-disk (identity n) #f)]
      [(and (symbol? n) (embedded-prefix))
       (define s (symbol->string n))
       (define prefix (embedded-prefix))
       (and (string-prefix? s prefix)
            (let ([m (regexp-match #rx"^([^:]+):$" (substring s (string-length prefix)))])
              (and m (string-append (cadr m) ".rkt"))))]
      [else #f])))

(define (core-module? n)
  (define c (core-name n))
  (and c (not (string-prefix? c "ext/"))))
(define (private-core-module? n)
  (define c (core-name n))
  (and (core-module? n) (not (member c public-core-modules)) (not (string-prefix? c "lang/"))))

;; ---- the refused libraries ------------------------------------------------------------------
;; The library a module belongs to ("rackmac-markdown"), or #f. In a checkout: a .rkt file under the directory
;; beside rackmac/, by file identity as `core-names-on-disk` does. In the app bundle: raco exe names a library's
;; modules by collection path, `#%embedded:rackmac-markdown/main:`, the same form as the core's
;; `#%embedded:rackmac/editor:` (the bundle's names for these libraries have not been looked at in a built
;; app: tests/markdown-api-test.rkt feeds this the name, and MD-1's bundle smoke run checks it).
(define library-names-on-disk
  (if here
      (for*/hash ([lib (in-list refused-libraries)]
                  [dir (in-value (simplify-path (build-path here 'up (car lib))))]
                  #:when (directory-exists? dir)
                  [p (in-directory dir)] #:when (rkt-file? p))
        (values (identity p) (car lib)))
      (hash)))
(define (library-of n)
  (let ([n (if (pair? n) (car n) n)])
    (cond
      [(path? n) (hash-ref library-names-on-disk (identity n) #f)]
      [(and (symbol? n) (embedded-prefix))
       (define s (symbol->string n))
       (define head (cadr (regexp-match #rx"^(.*:)[^:]*/$" (embedded-prefix))))
       (for/first ([lib (in-list refused-libraries)]
                   #:when (string-prefix? s (string-append head (car lib) "/")))
         (car lib))]
      [else #f])))
(define (library-door lib) (cadr (assoc lib refused-libraries)))

(define (module-name->path r)
  (define n (and (resolved-module-path? r) (resolved-module-path-name r)))
  (if (pair? n) (car n) n))       ; (list path 'submodule)

;; Wraps the module name resolver: a requirement that reaches a private core module from
;; OUTSIDE the core (i.e. from an extension) is an error, raised before the module is
;; loaded. Requirements core modules make of each other, including those introduced by
;; macros from the public API, are fine.
(define (restrict-to-public-api orig)
  (case-lambda
    [(r ns) (orig r ns)]                                     ; notification form: pass through
    [(mp rel stx load?)
     (define resolved (orig mp rel stx #f))                  ; resolve only; do not load yet
     (define target (module-name->path resolved))
     (define from (let ([p (module-name->path rel)])
                    ;; A module still being compiled on demand (no .zo yet) is known to the
                    ;; resolver by a generated name like 'rackmac[3]; the loader declares it
                    ;; under its file. An embedded module's symbol is its own name: a core module's, or
                    ;; (Rackmac.app) a fronted library's own, whose requires of each other are its own business.
                    (if (or (path? p) (core-name p) (library-of p)) p (module-name->path (current-module-declare-name)))))
     (when (and (private-core-module? target) (not (core-module? from)))
       (error 'require "extensions may only use rackmac/api, not the private core module ~a"
              (core-name target)))
     ;; a library is reached through its public module: refused from an extension, fine from the core and
     ;; from the library's own files
     (let ([lib (library-of target)])
       (when (and lib (not (core-module? from)) (not (library-of from)))
         (error 'require "extensions may not require the library ~a/ directly: use ~a"
                lib (library-door lib))))
     (if load? (orig mp rel stx #t) resolved)]))

;; ---- extensions ----------------------------------------------------------

(define loaded '())                     ; oldest first
(define (loaded-extensions)                 ; an extension unloaded by unload-extension! drops out
  (set! loaded (filter extension-loaded? loaded))
  loaded)
;; An undo that raised while unloading: the Activity log, with the extension's name (the rest still ran).
(undo-error-reporter
 (lambda (name e) (log-message "Unloading ~a: ~a" name (if (exn? e) (exn-message e) e))))

(define (unload-all-extensions!)
  (for ([e (in-list (reverse loaded))]) (unload-extension! e))
  (set! loaded '()))

;; Load one extension file. On failure everything it had registered is unloaded again and
;; the error is reported (never raised). Returns the extension, or #f.
;; `spec` is what to require: the file's path, or for a built-in inside the app bundle a (quote name).
;; #:namespace: the batch's namespace (load-builtin-extensions!, load-init!); alone, a fresh one, so a module
;; loaded before is instantiated again (a namespace instantiates a module once).
(define (load-extension! path #:module [spec path] #:name [name (extension-name-of path)]
                         #:namespace [ens (make-editor-namespace)])
  (define ext (make-extension name path))
  (with-handlers ([exn:fail? (lambda (e)
                               (unload-extension! ext)
                               (message "~a failed: ~a" name (exn-message e))
                               #f)])
    (parameterize ([current-namespace ens]
                   [current-extension ext]
                   [current-module-name-resolver (restrict-to-public-api (current-module-name-resolver))])
      (when (embedded-module-spec? spec) (declare-from-app! spec))
      (dynamic-require spec #f))
    (hash-set! extension-modules ext (cons ens spec))
    (set! loaded (append loaded (list ext)))
    ext))

;; An extension's name from its file: "init.rkt", "notes.rkt", or a folder extension's folder ("markdown-inline")
;; for its main.rkt.
(define (extension-name-of path)
  (define-values (dir file d?) (split-path path))
  (if (and (equal? (path->string file) "main.rkt") (path? dir))
      (let-values ([(up folder d?) (split-path dir)]) (path->string folder))
      (path->string file)))

;; ext -> (namespace . the spec it was required by): where its own instance lives, for `extension-ref`.
(define extension-modules (make-weak-hasheq))

;; The value `sym` an extension's entry module exports, from that extension's own instance (requiring its file
;; again from elsewhere would make a second instance). `which` is a loaded extension or its name ("matters.rkt",
;; "markdown-inline", or the symbol 'matters).
(define (extension-ref which sym)
  (define ext
    (if (extension? which)
        which
        (let ([want (if (symbol? which) (symbol->string which) which)])
          (or (for/first ([e (in-list loaded)]
                          #:when (member (extension-name e) (list want (string-append want ".rkt"))))
                e)
              (error 'extension-ref "no loaded extension named ~a" which)))))
  (define m (hash-ref extension-modules ext (lambda () (error 'extension-ref "~a is not loaded" (extension-name ext)))))
  (parameterize ([current-namespace (car m)]) (dynamic-require (cdr m) sym)))

;; Inside Rackmac.app a built-in is an embedded module, `(quote |#%embedded:rackmac/ext/...:|)`,
;; and raco exe declares those in the app's own module registry only: the extensions' fresh
;; registry has never seen it ("instantiate: unknown module"). Its declaration, not an instance,
;; is attached from the app, so it is instantiated afresh here, and again after a reload drops
;; the namespace. The modules it requires that this namespace already holds as the app's
;; instances (rackmac/api and the core behind it, attached by make-editor-namespace) stay the
;; app's. In a checkout `spec` is a file and none of this runs.
(define (embedded-module-spec? spec)
  (and embedded? (pair? spec) (eq? (car spec) 'quote) (pair? (cdr spec)) (symbol? (cadr spec))))
(define (declare-from-app! spec)
  (parameterize ([current-namespace app-namespace]) (module-declared? spec #t))
  (namespace-attach-module-declaration app-namespace spec (current-namespace)))

;; The built-in extensions, in load order, through the same loader as the user's. Returns the extensions loaded (a
;; failed one is reported and left out). Called by load-init!, before init.rkt. #:only, a list of names (strings
;; or symbols, with or without ".rkt"), loads just those (tests/builtin-extensions.rkt).
(define (load-builtin-extensions! #:only [only #f])
  (define (wanted? name)
    (or (not only)
        (for/or ([w (in-list only)])
          (define s (if (symbol? w) (symbol->string w) w))
          (member name (list s (string-append s ".rkt"))))))
  (define batch (make-editor-namespace))
  (for*/list ([b (in-list (builtin-extensions))]
              #:when (wanted? (car b))
              [spec (in-value ((caddr b)))]
              [e (in-value (load-extension! (build-path (or here (current-directory)) (cadr b))
                                            #:module spec #:name (car b) #:namespace batch))]
              #:when e)
    (hash-set! builtin-records e #t)
    e))
(define builtin-records (make-weak-hasheq))       ; the loaded extensions that are built-ins
(define (builtin-record? e) (hash-ref builtin-records e #f))

(define (extension-files)
  (define init (init-file-path))
  (define dir (build-path (config-dir) "ext"))
  (append (if (file-exists? init) (list init) '())
          (if (directory-exists? dir)
              (for/list ([e (in-list (sort (scan-extensions dir) string<? #:key cadr))])
                (build-path (config-dir) (cadr e)))
              '())))

;; Reload Extensions, and the launch: unloads the person's files and loads them again (init.rkt, then
;; <config>/ext/), together in a fresh namespace. Built-ins already loaded stay loaded; one not loaded (the first
;; call, or unloaded since) loads.
(define (load-init!)
  (for ([e (in-list (reverse (loaded-extensions)))] #:unless (builtin-record? e)) (unload-extension! e))
  (set! ns #f)
  (define present (map extension-name (loaded-extensions)))
  (define missing (filter (lambda (n) (not (member n present))) (builtin-extension-names)))
  (unless (null? missing) (load-builtin-extensions! #:only missing))
  (define batch (make-editor-namespace))
  (define files (extension-files))
  (cond
    [(null? files)
     ;; Nothing to report at startup; the Activity log says where customizations would go.
     (log-message "No customization files yet. \"Customize with Code\" creates ~a." (path->string (init-file-path)))]
    [else
     (define results (for/list ([f (in-list files)]) (load-extension! f #:namespace batch)))
     (when (andmap values results)          ; on failure the failure message stays visible
       (message "Loaded ~a extension file~a" (length files) (if (= 1 (length files)) "" "s")))]))
