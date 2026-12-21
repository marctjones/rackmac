#lang racket/base
;; Live evaluation and extension loading. Extensions and live code run in one namespace that
;; shares the editor's own module instances (attached, not re-instantiated), so a command
;; defined in init.rkt lands in the running editor's registry.
;;
;; Extension files: <config>/init.rkt, then every <config>/ext/*.rkt and <config>/ext/*/main.rkt (a folder
;; extension: main.rkt and the modules beside it) in name order; before them the built-ins (rackmac/ext/). Each is
;; loaded as its own "extension" so everything it registers can be unloaded again, and a reload replaces rather than
;; duplicates. While an extension loads, `require` follows the fast path's rules (docs/FAST-PATH-PLAN-2026-12-19.md
;; §2): a third-party extension gets the stable doors only, a built-in the internal tier too, no one `private-modules`
;; (rule 1), except that the person's own files get the internal tier when they turn on own-extensions-use-internals
;; (#843, decisions §15); a third party also runs under its declared capabilities (capabilities.rkt, A6); the core modules and libraries it requires
;; are the app's own instances (rule 2), and another extension is reached through its api.rkt only (rule 4).
(require racket/class racket/port racket/list racket/string racket/path racket/runtime-path
         (for-syntax racket/base setup/getinfo)
         "editor.rkt" "platform.rkt" "owner.rkt" "builtin-extensions.rkt"
         (only-in (submod "owner.rkt" for-loader) set-undo-error-reporter! set-extension-guard!
                  mark-uses-internals! record-uses-internals?)
         "hook.rkt" (only-in "settings.rkt" define-setting setting-ref)
         (only-in "capabilities.rkt" read-capabilities no-capabilities make-extension-guard)
         (only-in (submod "editor.rkt" for-loader) set-open-preparer!)
         (only-in "doors.rkt" stable-core-door?)
         (only-in "menu-registry.rkt" call-with-menus-held))
(provide eval-string load-init! load-extension! unload-all-extensions!
         load-builtin-extensions! builtin-extension-names failed-builtin-extensions left-out-builtin-extensions
         defer-builtins! load-deferred-builtins! ensure-builtin-for-path!
         builtin-load-times
         builtins-wanted
         unload-extension/dependents! reload-extension! extension-dependents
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

;; Rule 1's private tier: no extension may require these (core names, as `core-name` gives them), the app's launch
;; and the loader itself. One entry a line. (A built-in may require the rest; a third party, the doors only.)
(define private-modules
  '("main.rkt"
    "app.rkt"
    "eval.rkt"
    "smoke.rkt"
    "no-front.rkt"
    "builtin-extensions.rkt"))
;; The libraries beside rackmac/ in the checkout (and embedded in Rackmac.app): public too, and shared (rule 2).
;; Found, not named (hardening 6): every directory beside rackmac/ whose info.rkt makes it the collection of
;; its own name, read when this module compiles, so the app bundle (where no checkout is beside it) has the
;; same list. A new sibling package is picked up at the next compile of this module (`raco make` after adding).
(define-syntax (found-sibling-libraries stx)
  (define src (syntax-source stx))
  (define-values (dir name dir?) (if (path? src) (split-path src) (values #f #f #f)))
  (define root (and (path? dir) (simplify-path (build-path dir 'up))))
  (define found
    (if (and root (directory-exists? root))
        (sort
         (for*/list ([p (in-list (directory-list root))]
                     [n (in-value (path->string p))]
                     #:unless (equal? n "rackmac")
                     #:when (file-exists? (build-path root p "info.rkt"))
                     [info (in-value (get-info/full (build-path root p)))]
                     #:when (and info (equal? (info 'collection (lambda () #f)) n)))
           n)
         string<?)
        '()))
  (datum->syntax stx (list 'quote found)))
(define sibling-libraries (found-sibling-libraries))
;; Attached when a namespace is made (not only on first use): the doors Run Selection's namespace starts with, so
;; `eval-string` and the tests that read through `eval-namespace` see the app's instances. Everything else an
;; extension requires is attached on first use by `extension-resolver`. Found as api.rkt is, so raco exe embeds them.
(define-runtime-module-path-index services-api-mpi "services-api.rkt")
(define-runtime-module-path-index text-api-mpi "text-api.rkt")
(define attached-core-modules
  (list api-mpi
        services-api-mpi
        text-api-mpi))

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
(define app-custodian (current-custodian))   ; a core module instantiated on an extension's first use is the app's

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
              (and (embedded-name? r) (not (extension-module? (resolved-module-path-name r))) r))))
     ;; An extension's own embedded module reached after load by dynamic-require or lazy-require (spell.rkt's spell-mac.rkt):
     ;; raco exe declares it in the app's registry only, and the load's declare-from-app! walk saw no static require of it.
     (define own-late (and load? (not from-app) (late-own-module mp rel stx orig)))
     (cond
       [own-late (declare-from-app! (list 'quote (resolved-module-path-name own-late))) own-late]
       [from-app
        ;; A submodule the app lacks (the `reader` probe `#lang` makes) is left undeclared.
        (when (and load?
                   (parameterize ([current-namespace app-namespace]) (module-declared? from-app #f))
                   (not (module-declared? from-app #f)))
          ;; Attaching needs an instance; instantiate it in the app first (as a shared
          ;; registry would), so its dependencies, rackmac/api above all, stay the app's own.
          (parameterize ([current-namespace app-namespace]) (dynamic-require from-app #f))
          (namespace-attach-module app-namespace from-app (attach-target)))
        from-app]
       [else (orig mp rel stx load?)])]))

;; The first-party extensions that ship inside the app: rackmac/ext/*.rkt and rackmac/ext/*/main.rkt, found when
;; this module compiles (builtin-extensions.rkt) and each made a define-runtime-module-path-index there, so the app
;; bundle (no sources on disk) loads the same ones and raco exe embeds them. In load order.
(define-builtin-extensions compiled-builtins)
(define (runtime-module mpi)
  (let ([n (resolved-module-path-name (module-path-index-resolve mpi))])
    (if (path? n) n (list 'quote n))))
;; (list name file spec-thunk opens): opens, the file extensions a deferred built-in opens, or #f (#618). In a checkout, what is on disk now (a .zo compiled before an extension was added
;; lists the old ones: raco make does not notice a new file in a directory); in the bundle, the compiled list.
(define (builtin-extensions)
  (define compiled
    (for/list ([b (in-list compiled-builtins)])
      (list (builtin-name b) (builtin-rel b) (lambda () (runtime-module (builtin-mpi b))) (builtin-opens b))))
  (cond
    [here
     (for/list ([e (in-list (scan-extensions (build-path here "ext")))])
       (define known (assoc (car e) compiled))
       (define file (build-path here (cadr e)))
       (list (car e) (cadr e) (if known (caddr known) (lambda () file)) (cadddr e)))]
    [else compiled]))
(define (builtin-extension-names) (map car (builtin-extensions)))

(define (make-editor-namespace)
  (define src (namespace-anchor->empty-namespace anchor))
  (define ns (make-empty-namespace))
  (hash-set! editor-registries (namespace-module-registry ns) #t)
  ;; #f (instantiate), not (void) (visit only): attaching an uninstantiated module leaves
  ;; the extension with a second, empty copy of the registries.
  (for ([m (append (list 'racket/base 'racket/class 'racket/list 'racket/string)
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
                   [current-module-name-resolver (extension-resolver (current-module-name-resolver) #:check? #f)]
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

;; ---- what an extension may require, and whose instance it gets ------------------------------------------
;; Hygiene, not a sandbox: extension code runs with the editor's full privileges. The rules (fast-path §2):
;; - rule 1, three tiers (decisions §15, enforced since A6): a third-party extension gets the stable doors
;;   (doors.rkt) and other extensions' api.rkt; built-ins also get the internal tier, every other module of rackmac/
;;   outside ext/ and the sibling libraries; `private-modules` are refused to all. The person's own files (init.rkt and
;;   <config>/ext/) get the internal tier too while own-extensions-use-internals is on (#843): trust is whose code it
;;   is, stability is which modules Rackmac promises to keep. Each one that uses it is marked (owner.rkt) and labelled;
;; - rule 2: a core module, a sibling library or a collection library is the app's own instance, attached from the
;;   app's registry on first use (instantiated there first if the app has not yet), never loaded a second time;
;; - rule 4: another extension's modules are refused except its api.rkt, which is that extension's own instance and
;;   only once that extension is loaded (a dependent loads after it, and goes when it goes).
;;
;; One rule for a checkout and for the app bundle. A resolved module name is first turned into its core name, the
;; module's path inside rackmac/ ("editor.rkt", "lang/reader.rkt", "ext/tags.rkt"), or #f for anything else.
;; - In a checkout the name is a file, compared by identity (device + inode), not by path text, so a different
;;   spelling, letter case or symlink of the same file is still recognised.
;; - In Rackmac.app (`here` is #f) there are no files: raco exe names each embedded module after its collection
;;   path, e.g. '|#%embedded:rackmac/editor:| for rackmac/editor.rkt, and every spelling of a requirement resolves
;;   to that one name. The prefix is read from this module's own name.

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
;; Tests only (submodule `for-tests`; nothing else sets it): a directory whose folders the resolver takes as built-ins
;; under ext/, so tests/ext-loader-test.rkt can check rule 4 with throwaway extensions without writing into
;; rackmac/ext/ (which concurrent sweeps and the lints read). A file there is named "ext/<its path below the directory>".
(define test-builtin-root (make-parameter #f))
(define (name-under root p)
  (and root
       (let ([rel (find-relative-path (simple-form-path root) (simple-form-path p))])
         (and (relative-path? rel)
              (not (equal? (car (explode-path rel)) 'up))
              (string-append "ext/" (slashed rel))))))
(define (test-builtin-name p) (name-under (test-builtin-root) p))
;; A file of the person's own <config>/ext/ is named as a built-in's is, "ext/<its path below ext/>", so rule 4 holds
;; between the person's extensions too: another one's api.rkt is shared and recorded as a dependency, any other file
;; of it is refused (hardening 13 (a), #643). Before, their files had no name and were never checked.
(define (person-extension-name p)
  (define dir (build-path (config-dir) "ext"))
  (and (directory-exists? dir) (name-under dir p)))
(module+ for-tests
  (provide test-builtin-root embedded-prefix core-name library-of extension-resolver compiled-builtin-names extension-dependents
           add-dependent! share-from-extension! exn:needs-extension?
           (struct-out exn:fail:internal-module)))
(define (compiled-builtin-names) (map builtin-name compiled-builtins))

;; The core name of a resolved module name (a path, a symbol, or either with a submodule), or #f.
(define (core-name n)
  (let ([n (if (pair? n) (car n) n)])
    (cond
      [(path? n) (or (hash-ref core-names-on-disk (identity n) #f) (test-builtin-name n) (person-extension-name n))]
      [(and (symbol? n) (embedded-prefix))
       (define s (symbol->string n))
       (define prefix (embedded-prefix))
       (and (string-prefix? s prefix)
            ;; raco exe marks some names with a ">" before the colon (rackmac/app is '|#%embedded:rackmac/app>:|)
            (let ([m (regexp-match #rx"^([^:>]+)>?:$" (substring s (string-length prefix)))])
              (and m (string-append (cadr m) ".rkt"))))]
      [else #f])))

(define (core-module? n)
  (define c (core-name n))
  (and c (not (string-prefix? c "ext/"))))
(define (extension-module? n)
  (define c (core-name n))
  (and c (string-prefix? c "ext/")))
(define (private-module? n)
  (define c (core-name n))
  (and c (member c private-modules) #t))
;; The built-in a core name under ext/ belongs to: "matters" for "ext/matters.rkt", "text-tools" for
;; "ext/text-tools/selection-tools.rkt"; #f for anything else.
(define (extension-of c)
  (define m (and c (regexp-match #rx"^ext/([^/]+?)(?:[.]rkt)?(?:/|$)" c)))
  (and m (cadr m)))
(define (extension-api? c) (and c (regexp-match? #rx"^ext/[^/]+/api[.]rkt$" c)))

;; ---- the sibling libraries -----------------------------------------------------------------------------------
;; The library a module belongs to ("rackmac-markdown"), or #f. In a checkout: a .rkt file under the directory
;; beside rackmac/, by file identity as `core-names-on-disk` does. In the app bundle: raco exe names a library's
;; modules by collection path, `#%embedded:rackmac-markdown/main:`, the same form as the core's.
(define library-names-on-disk
  (if here
      (for*/hash ([lib (in-list sibling-libraries)]
                  [dir (in-value (simplify-path (build-path here 'up lib)))]
                  #:when (directory-exists? dir)
                  [p (in-directory dir)] #:when (rkt-file? p))
        (values (identity p) lib))
      (hash)))
(define (library-of n)
  (let ([n (if (pair? n) (car n) n)])
    (cond
      [(path? n) (hash-ref library-names-on-disk (identity n) #f)]
      [(and (symbol? n) (embedded-prefix))
       (define s (symbol->string n))
       (define head (cadr (regexp-match #rx"^(.*:)[^:]*/$" (embedded-prefix))))
       (for/first ([lib (in-list sibling-libraries)]
                   #:when (string-prefix? s (string-append head lib "/")))
         lib)]
      [else #f])))

(define (module-name->path r)
  (define n (and (resolved-module-path? r) (resolved-module-path-name r)))
  (if (pair? n) (car n) n))       ; (list path 'submodule)

;; Raises when `target` (a resolved name) may not be required by `from` (the requiring module's resolved name, or
;; #f for the extension's entry, required by the loader). The core's own requires are never checked.
(struct exn:fail:internal-module exn:fail (module))
;; Whether the extension loading now is a third party's: the person's own, init.rkt, or any loaded by
;; load-extension! without #:builtin? #t. Built-ins keep the internal tier (rule 1).
(define third-party-records (make-weak-hasheq))
(define (third-party-loading?)
  (define me (current-extension))
  (and me (hash-ref third-party-records me #f)))

;; #843 (owner's decision, 2026-12-21; decisions §15): the person's own code is trusted, it only lacks a stability
;; promise. Read when an extension loads: a change takes effect at the next Reload Extensions.
(define-setting own-extensions-use-internals
  #:contract boolean?
  #:default #f
  #:category "Extensions"
  #:label "My own extensions may use Rackmac's internal modules"
  #:doc (string-append
         "Your init.rkt and the files in your ext folder may require Rackmac's internal modules, as Rackmac's own "
         "extensions do. Each one that does is labelled \"uses internals\" in List Extensions and Explain: an update "
         "of Rackmac may change those modules and break it, and the failure names it. Extensions you installed from "
         "someone else keep the stable doors. Takes effect at Reload Extensions."))
;; The person's own records loading with the internal tier (their own file, the setting on when it loaded).
(define internal-tier-records (make-weak-hasheq))
(define (internal-tier-loading?)
  (define me (current-extension))
  (and me (hash-ref internal-tier-records me #f)))
;; A file the person wrote: their init.rkt, or a file of their <config>/ext/. Anything else a third party loads (a
;; file given to load-extension!, the smoke's) counts as installed. An installer must put packages elsewhere.
;; Decided by folder, not provenance: a workaround until extensions can be installed (tech-debt #848).
(define (own-extension-file? path)
  (and (path? path)
       (or (let ([i (identity path)]) (and i (equal? i (identity (init-file-path)))))
           (and (person-extension-name path) #t))))

(define (check-require! target from)
  (define t (module-name->path target))
  (define f (and from (module-name->path from)))
  (unless (and f (core-module? f))
    (when (private-module? t)
      (error 'require "extensions may not require ~a: it is private to the app (main, app, eval, smoke, no-front, builtin-extensions)"
             (core-name t)))
    ;; a core module's for-loader and for-tests submodules are the loader's and the tests' seams, not an API
    (define sub (let ([n (and (resolved-module-path? target) (resolved-module-path-name target))])
                  (and (pair? n) (core-module? t) (ormap (lambda (s) (memq s '(for-loader for-tests))) (cdr n)))))
    (when sub
      (error 'require "extensions may not require the ~a submodule of ~a: it is the app's own seam"
             (car sub) (core-name t)))
    (define tc (core-name t))
    ;; Three tiers (rule 1, A6): a third-party extension gets the stable doors and other extensions' api.rkt only
    ;; Only the extension's own code is held to the doors: a sibling library's requires, and a built-in's (its api.rkt
    ;; reached through rule 4, and what that requires), are their business.
    (when (and (third-party-loading?) f (not (library-of f)) (not (builtin-module? f)) (not (extension-module? t)))
      (define lib (and (not tc) (library-of t)))
      (when (or (and tc (not (stable-core-door? tc))) lib)
        (define me (current-extension))
        (cond
          [(internal-tier-loading?) (mark-uses-internals! me)]
          [else
           (raise (exn:fail:internal-module
                   (format "require: a third-party extension may not require ~a: it is internal to Rackmac. Use rackmac/api or another stable door (DEVELOPMENT.md rule 1); if none has what you need, ask for a door.~a"
                           (or (and tc (string-append "rackmac/" (regexp-replace #rx"[.]rkt$" tc ""))) lib)
                           (if (own-extension-file? (extension-path me))
                               " For your own files, the setting \"My own extensions may use Rackmac's internal modules\" allows it."
                               ""))
                   (current-continuation-marks)
                   (or tc lib)))])))
    (define owner (extension-of tc))
    (when (and owner
               (not (equal? owner (extension-of (and f (core-name f)))))
               (not (extension-api? tc))
               f)                          ; the loader's own require of an entry is not another extension's
      (error 'require "~a belongs to the extension ~a: another extension may require only its api.rkt" tc owner))))

;; Whether a module is answered from the app (rule 2): the core outside ext/, the sibling libraries, and Racket's
;; collection libraries (by collection path). An extension's own files, the person's, are loaded fresh.
(define (app-shared? mp target)
  (define t (module-name->path target))
  (or (core-module? t) (and (library-of t) #t) (library-path? mp)))

;; The namespace an extension's shared module is attached to: the current one, unless the resolver runs while an
;; extension's source compiles on demand (no .zo, or a stale one). A require transformer (only-in, prefix-in) expands
;; at phase 1, where current-namespace is the load's namespace shifted to base phase 1, and namespace-attach-module
;; refuses a source and a destination of different phases. The load's own namespace has the same registry at phase 0.
(define current-load-namespace (make-parameter #f))
(define (attach-target)
  (define ns (current-namespace))
  (if (eqv? (namespace-base-phase ns) 0) ns (or (current-load-namespace) ns)))

;; Attach the app's instance of `r` (a resolved name) to the current namespace, instantiating it in the app first.
;; #f when the app has no such module (a `reader` submodule probe a library lacks): the caller loads it as usual.
(define (share-from-app! r)
  (define spec (resolved->module-path r))
  (cond
    ;; Declared here is not enough: attaching a module brings the declarations of what it requires for syntax, with
    ;; no instance, and an extension that then required one at run time got an instance of its own. A module that
    ;; required the app's instance later could not be attached ("a different instance is already in the
    ;; destination namespace"): code-languages, Docling and Markdown loaded together hit it on racket/vector. So
    ;; the app's instance is attached whenever the app has the module; attaching one already here does nothing.
    ;; by module path: given a resolved name, (module-declared? r #t) declares nothing and answers #f, so a module the
    ;; app had not loaded yet was loaded a second time, the extension's (GATE part 2 found it)
    [(parameterize ([current-namespace app-namespace] [current-module-name-resolver app-resolver])
       (with-handlers ([exn:fail? (lambda (e) #f)]) (module-declared? spec #t)))
     ;; the app's, not the extension's: what the module registers at its top level and the threads it starts must
     ;; survive the extension's unload (no current-extension, the app's custodian)
     (parameterize ([current-namespace app-namespace] [current-module-name-resolver app-resolver]
                    [current-extension #f] [current-custodian app-custodian])
       (dynamic-require spec #f))
     (unless (eq? (namespace-module-registry app-namespace) (namespace-module-registry (current-namespace)))
       (namespace-attach-module app-namespace r (attach-target)))
     #t]
    [else #f]))

;; The module path that names the resolved name `r`: its file, (quote name) for an embedded module, or a submod form.
(define (resolved->module-path r)
  (define n (resolved-module-path-name r))
  (define (one x) (if (path? x) x (list 'quote x)))
  (if (pair? n) `(submod ,(one (car n)) ,@(cdr n)) (one n)))

;; Rule 4: the extension `owner`'s api.rkt, `r`, from the namespace `owner` loaded in; the extension loading now is
;; recorded as its dependent. Refused when `owner` is not loaded.
(define (share-from-extension! owner r)
  (define o (loaded-extension-named owner))
  (unless o
    (raise (exn:needs-extension
            (format "require: ~a needs the extension ~a, which is not loaded (left out, failed, or loads later: give it a lower load-order priority)"
                    (let ([me (current-extension)]) (if me (extension-name me) "this extension")) owner)
            (current-continuation-marks) owner)))
  (define me (current-extension))
  (when (and me (not (eq? me o))) (add-dependent! o me))
  (define ons (car (hash-ref extension-modules o)))
  (unless (module-declared? r #f)
    ;; the owner's custodian too: what api.rkt's closure starts belongs to the owner, not to the dependent that asked
    (parameterize ([current-namespace ons] [current-extension o]
                   [current-custodian (or (extension-custodian o) (current-custodian))])
      ;; Inside Rackmac.app an api.rkt that the owner's main.rkt does not import was never declared in the owner's
      ;; namespace (only what the import walk reached was): declare it the way a built-in's entry is
      (when (and (embedded-module-spec? (resolved->module-path r)) (not (module-declared? r #f)))
        (declare-from-app! (resolved->module-path r)))
      (dynamic-require r #f))
    (unless (eq? (namespace-module-registry ons) (namespace-module-registry (current-namespace)))
      (namespace-attach-module ons r (attach-target)))))

;; The resolver while an extension loads (and, with #:check? #f, for Run Selection): every rule above.
(struct exn:needs-extension exn:fail (owner))

(define (extension-resolver orig #:check? [check? #t])
  (case-lambda
    [(r ns) (orig r ns)]                                     ; notification form: pass through
    [(mp rel stx load?)
     (define resolved (orig mp rel stx #f))                  ; resolve only; do not load yet
     (define target (module-name->path resolved))
     (when check?
       ;; A module still being compiled on demand (no .zo yet) is known to the resolver by a generated name like
       ;; 'rackmac[3]; the loader declares it under its file.
       (define from (let ([p (module-name->path rel)])
                      (if (or (path? p) (core-name p) (library-of p)) rel (current-module-declare-name))))
       (check-require! resolved from))
     (define tc (core-name target))
     (cond
       [(not load?) resolved]
       [(and check? (extension-api? tc) (extension-of tc)
             (not (equal? (extension-of tc) (extension-of (core-name (module-name->path rel)))))
             ;; share-from-extension! requires the api.rkt in its owner's namespace with the owner current, and that
             ;; require (a resolved name, no `rel`) is the owner's own: answering it here again never ends
             (not (let ([me (current-extension)]) (and me (equal? (extension-name me) (extension-of tc))))))
        (share-from-extension! (extension-of tc) resolved)
        resolved]
       [(and (app-shared? mp resolved) (share-from-app! resolved)) resolved]
       [else (orig mp rel stx #t)])]))

(when embedded?
  (current-module-name-resolver (share-embedded-libraries (current-module-name-resolver))))
;; The app's own resolver: a module loaded as the app's (share-from-app!) loads with it, not with an extension's, which
;; would send the module's own requires, and the module itself while it is being declared, back to share-from-app!.
(define app-resolver (current-module-name-resolver))

;; The registries of the load batches and Run Selection's namespace (make-editor-namespace).
(define editor-registries (make-weak-hasheq))
;; A module an extension requires after its load (a lazy require on its worker thread, as the Library's db-lazy.rkt
;; does) is shared from the app like one it requires while loading: without this, the default resolver loaded a
;; second copy of racket/vector into the extension's registry, and every later module of that batch that the app
;; shares failed to attach ("a different declaration is already in the destination namespace"). The loader's own
;; parameterize (load-extension!) still adds the API checks.
(let ([sharing (extension-resolver app-resolver #:check? #f)])
  (current-module-name-resolver
   (case-lambda
     [(r ns) (app-resolver r ns)]
     [(mp rel stx load?)
      (if (hash-ref editor-registries (namespace-module-registry (current-namespace)) #f)
          (sharing mp rel stx load?)
          (app-resolver mp rel stx load?))])))

;; ---- extensions ----------------------------------------------------------

(define loaded '())                     ; oldest first
(define (loaded-extensions)                 ; an extension unloaded by unload-extension! drops out
  (set! loaded (filter extension-loaded? loaded))
  loaded)
;; An undo that raised while unloading: the Activity log, with the extension's name (the rest still ran).
(set-undo-error-reporter!
 (lambda (name e) (log-message "Unloading ~a: ~a" name (if (exn? e) (exn-message e) e))))

;; A launch point runs its functions in load order (hook.rkt): an extension's rank is its place here.
(set-launch-rank! (lambda (e) (or (index-of loaded e eq?) (length loaded))))

(define (unload-all-extensions!)
  (call-with-menus-held   ; one menu rebuild for the whole load or unload (Windows leaks each rebuilt menu)
   (lambda ()
     (for ([e (in-list (reverse loaded))]) (unload-extension! e))
     (set! loaded '()))))

;; Load one extension file. On failure everything it had registered is unloaded again and
;; the error is reported (never raised). Returns the extension, or #f.
;; `spec` is what to require: the file's path, or for a built-in inside the app bundle a (quote name).
;; #:namespace: the batch's namespace (load-builtin-extensions!, load-init!); alone, a fresh one, so a module
;; loaded before is instantiated again (a namespace instantiates a module once).
(define (load-extension! path #:module [spec path] #:name [name (extension-name-of path)]
                         #:namespace [ens (make-editor-namespace)] #:builtin? [builtin? (builtin-path? path)])
  (call-with-menus-held   ; one menu rebuild for the whole load or unload (Windows leaks each rebuilt menu)
   (lambda ()
     (define ext (make-extension name path))
     (unless builtin? (hash-set! third-party-records ext #t))
     (when (and (not builtin?) (own-extension-file? path) (setting-ref 'own-extensions-use-internals))
       (hash-set! internal-tier-records ext #t))
     ;; A6: a third party loads, and later runs (call-as-extension), under the capabilities it declares
     (define guard
       (if builtin?
           (current-security-guard)
           (let* ([file (and (path? path) (file-exists? path) path)]
                  [g (make-extension-guard name (if file (read-capabilities file) no-capabilities)
                                           (and file (let ([d (path-only (simplify-path (path->complete-path file)))])
                                                       (and d (simplify-path d))))
                                           #:open-documents open-document-paths
                                           #:code (list (if here
                                                            (simplify-path (build-path here 'up))
                                                            (let ([x (path-only (simplify-path (path->complete-path (find-system-path 'exec-file))))])
                                                              (or x (current-directory))))))])
             (set-extension-guard! ext g)
             g)))
     (define cust (make-custodian))       ; its threads, ports and subprocesses started while loading (#407)
     (set-extension-custodian! ext cust)
     (with-handlers ([exn:fail? (lambda (e)
                                  (unload-extension! ext)
                                  (cond
                                    [(and (exn:needs-extension? e)
                                          (let ([o (exn:needs-extension-owner e)])   ; left out, or a left-out one's dependent
                                            (or (member o (left-out)) (assoc o left-out-dependents))))
                                     (log-message "~a left out: it depends on ~a" name (exn:needs-extension-owner e))
                                     (set! left-out-dependents
                                           (append (filter (lambda (l) (not (equal? (car l) name))) left-out-dependents)
                                                   (list (list name (exn:needs-extension-owner e)))))]
                                    ;; #843: an update that breaks one of the person's files that uses internals says so
                                    [(record-uses-internals? ext)
                                     (message "~a failed: ~a\n~a uses Rackmac's internal modules, which may have changed in this update."
                                              name (exn-message e) name)
                                     (set! last-failure (exn-message e))]
                                    [else (message "~a failed: ~a" name (exn-message e))
                                          (set! last-failure (exn-message e))])
                                  #f)])
       (parameterize ([current-namespace ens]
                      [current-load-namespace ens]
                      [current-extension ext]
                      [current-custodian cust]
                      [current-security-guard guard]
                      [current-module-name-resolver (extension-resolver (current-module-name-resolver))])
         ;; known before it runs, so a dependent loading later in this batch finds it (rule 4)
         (hash-set! extension-modules ext (cons ens spec))
         (when (embedded-module-spec? spec) (declare-from-app! spec))
         (dynamic-require spec #f))
       (set! loaded (append loaded (list ext)))
       ;; loaded after a launch point passed (a reload, a late load): its functions for those points run now (hook.rkt)
       (run-passed-launch-points! ext)
       ext))))

;; An extension's name from its file, without ".rkt": "init", "notes", or a folder extension's folder
;; ("text-tools") for its main.rkt.
(define (builtin-path? path) (and (path? path) (builtin-module? path)))
(define (open-document-paths) (filter path? (for/list ([b (in-list (all-buffers))]) (send b get-path))))
;; A module of a built-in: a file of rackmac/ext/ (or of the tests' stand-in for it), or one embedded in the app under
;; ext/. The person's ext/ folder is named "ext/..." too (rule 4), but is third-party.
(define (builtin-module? n)
  (define c (cond
              [(path? n) (or (hash-ref core-names-on-disk (identity n) #f) (test-builtin-name n))]
              [(symbol? n) (core-name n)]
              [else #f]))
  (and c (string-prefix? c "ext/") #t))
(define (extension-name-of path)
  (define-values (dir file d?) (split-path path))
  (if (and (equal? (path->string file) "main.rkt") (path? dir))
      (let-values ([(up folder d?) (split-path dir)]) (path->string folder))
      (regexp-replace #rx"[.]rkt$" (path->string file) "")))

;; The loaded extension of that name (a string or symbol), or #f.
(define (loaded-extension-named which)
  (define want (if (symbol? which) (symbol->string which) which))
  (findf (lambda (e) (equal? (extension-name e) want)) (loaded-extensions)))

;; Rule 4: who requires whose api.rkt, recorded by the resolver as they load. ext -> its dependents, oldest first.
(define dependents (make-weak-hasheq))
(define (add-dependent! o me)
  (define ds (hash-ref dependents o '()))
  (unless (memq me ds) (hash-set! dependents o (append ds (list me)))))
;; Every loaded extension that depends on `e`, directly or through another, in load order.
(define (extension-dependents e)
  (define found (make-hasheq))
  (let walk ([e e])
    (for ([d (in-list (hash-ref dependents e '()))] #:when (extension-loaded? d) #:unless (hash-ref found d #f))
      (hash-set! found d #t)
      (walk d)))
  (filter (lambda (x) (hash-ref found x #f)) (loaded-extensions)))

;; ext -> (namespace . the spec it was required by): where its own instance lives, for `extension-ref`.
(define extension-modules (make-weak-hasheq))
;; share-embedded-libraries' late load: mp resolved in the app, when it is an embedded module of a loaded extension's own
;; folder, asked for from that extension's own namespace (rule 4), declared in the app and not yet here; else #f.
(define (late-own-module mp rel stx orig)
  (define r (with-handlers ([exn:fail? (lambda (e) #f)]) (parameterize ([current-namespace app-namespace]) (orig mp rel stx #f))))
  (define n (and r (embedded-name? r) (resolved-module-path-name r)))
  (define m (let ([o (and (symbol? n) (extension-module? n) (loaded-extension-named (extension-of (core-name n))))])
              (and o (hash-ref extension-modules o #f))))
  (and m (eq? (namespace-module-registry (car m)) (namespace-module-registry (current-namespace)))
       (parameterize ([current-namespace app-namespace]) (module-declared? r #f)) (not (module-declared? r #f)) r))

;; The value `sym` an extension's entry module exports, from that extension's own instance (requiring its file
;; again from elsewhere would make a second instance). `which` is a loaded extension or its name ("matters",
;; "text-tools", or the symbol 'matters).
(define (extension-ref which sym)
  (define ext
    (if (extension? which)
        which
        (or (loaded-extension-named which) (error 'extension-ref "no loaded extension named ~a" which))))
  (define m (hash-ref extension-modules ext (lambda () (error 'extension-ref "~a is not loaded" (extension-name ext)))))
  (parameterize ([current-namespace (car m)]) (dynamic-require (cdr m) sym)))

;; Inside Rackmac.app a built-in is an embedded module, `(quote |#%embedded:rackmac/ext/...:|)`, and raco exe declares
;; those in the app's own module registry only: the extensions' fresh registry has never seen it ("instantiate:
;; unknown module"). Its declaration, not an instance, is attached from the app, so it is instantiated afresh here,
;; and again after a reload. Attaching a declaration also declares everything it imports, *uninstantiated*: a core
;; module would then be instantiated a second time when the extension runs (rule 2 broken without a word). So first
;; its imports are walked in the app's registry: the extension's own modules are followed, another extension's
;; api.rkt is taken from that extension (rule 4), and everything else is attached as the app's instance; only then
;; is the declaration attached, and finds them there. In a checkout `spec` is a file and none of this runs: each
;; require reaches `extension-resolver` as the module loads.
(define (embedded-module-spec? spec)
  (and embedded? (pair? spec) (eq? (car spec) 'quote) (pair? (cdr spec)) (symbol? (cadr spec))))
(define (declare-from-app! spec)
  (define resolve (current-module-name-resolver))
  ;; module->imports gives a collection path with no base (resolved from the top) and a relative one joined to the
  ;; importing module's own (unresolved) index, so that one is resolved against `self` by name.
  (define (import-name mpi self)
    (define-values (p base) (module-path-index-split mpi))
    (cond
      [(not p) self]
      [(not base) (module-path-index-resolve mpi)]
      [(let-values ([(bp bb) (module-path-index-split base)]) (not bp)) (resolve p self #f #f)]
      [else (module-path-index-resolve mpi)]))
  (define seen (make-hash))
  (parameterize ([current-namespace app-namespace]) (module-declared? spec #t))
  (define top (make-resolved-module-path (cadr spec)))
  (let walk ([r top] [from #f])
    (unless (hash-ref seen (resolved-module-path-name r) #f)
      (hash-set! seen (resolved-module-path-name r) #t)
      (check-require! r from)
      (define c (core-name (resolved-module-path-name r)))
      (cond
        [(and (extension-api? c) from
              (not (equal? (extension-of c) (extension-of (core-name (resolved-module-path-name from))))))
         (share-from-extension! (extension-of c) r)]
        [(extension-module? (resolved-module-path-name r))
         (define imports (parameterize ([current-namespace app-namespace]) (module->imports r)))
         (for* ([phase+mpis (in-list imports)] #:when (eqv? (car phase+mpis) 0)
                [mpi (in-list (cdr phase+mpis))])
           (walk (parameterize ([current-namespace app-namespace])
                   (with-handlers ([exn:fail? (lambda (e)
                                                (error 'load "~a's import ~s: ~a" (resolved-module-path-name r)
                                                       (let-values ([(p b) (module-path-index-split mpi)]) p)
                                                       (exn-message e)))])
                     (import-name mpi r)))
                 r))]
        [else (share-from-app! r)])))
  (namespace-attach-module-declaration app-namespace spec (current-namespace)))

;; Which built-ins load: RACKMAC_BUILTINS unset or empty, all; "none", none (F4: the core alone); "-a,-b", all but
;; those (F5: leave one out), and any extension that requires a left-out one's api.rkt is left out with it (it is
;; refused when it asks, and logged as left out, not failed). Read here, so Rackmac.app reads it too.
(define (builtins-wanted)
  (define v (string-trim (or (getenv "RACKMAC_BUILTINS") "")))
  (cond
    [(equal? v "") 'all]
    [(equal? v "none") 'none]
    [else (cons 'except (for/list ([s (in-list (string-split v ","))]) (regexp-replace #rx"^-" (string-trim s) "")))]))
(define (left-out) (let ([w (builtins-wanted)]) (if (pair? w) (cdr w) '())))

;; The built-ins that failed to load at the last load: (list name message), in load order. A failure is also in
;; the Activity log and runs the hook extension-load-failed; launch goes on (fast-path §2 rule 9, risk 8).
(define failed '())
(define (failed-builtin-extensions) failed)
;; The extensions left out because one they require was left out by RACKMAC_BUILTINS (F5): (list name owner), in
;; load order. Neither failed nor loaded; smoke's F5 check expects them gone.
(define left-out-dependents '())
(define (left-out-builtin-extensions) left-out-dependents)
(define last-failure #f)


;; The built-in extensions, in load order, through the same loader as the user's. Returns the extensions loaded (a
;; failed one is reported, recorded and left out). Called by app.rkt's main before the window is made, and by
;; load-init! for any not loaded. #:only, a list of names (strings or symbols: "matters", 'text-tools), loads just
;; those (tests/with-builtin-extensions.rkt), whatever RACKMAC_BUILTINS says.
(define (load-builtin-extensions! #:only [only #f])
  (load-builtins! only (and (not only) deferring?)))

;; Deferred built-ins (#618): with `defer-builtins!` called first (app.rkt's launch), a built-in whose load-order lists
;; the files it `opens` is left out of the start-up load. It loads when one of those files is about to open
;; (ensure-builtin-for-path!, editor.rkt's open-file! asks) or with the rest once the window is up
;; (load-deferred-builtins!), whichever is first. Without the call (tests, Reload Extensions) all load as before.
(define deferring? #f)
(define (defer-builtins!) (set! deferring? #t))
(define (deferred-builtin? b) (and (pair? (cdddr b)) (cadddr b) #t))
(define (load-deferred-builtins!)
  (when deferring?
    (set! deferring? #f)
    (load-builtins! #f #f)))
;; Loads the deferred built-in that opens files like p, if one is still waiting. Returns whether it loaded one.
(define (ensure-builtin-for-path! p)
  (define ext (let ([x (path-get-extension p)]) (and x (string-downcase (substring (bytes->string/utf-8 x #\?) 1)))))
  (define b (and deferring? ext
                 (for/first ([b (in-list (builtin-extensions))]
                             #:when (and (deferred-builtin? b) (member ext (cadddr b))
                                         (not (loaded-extension-named (car b)))))
                   b)))
  (and b (pair? (load-builtins! (list (car b)) #f)) #t))

(set-open-preparer! ensure-builtin-for-path!)   ; a file a deferred built-in opens loads it first

(define (load-builtins! only defer?)
  (call-with-menus-held   ; one menu rebuild for the whole load
   (lambda ()
     (define wanted (builtins-wanted))
     (define (wanted? name)
       (if only
           (for/or ([w (in-list only)]) (equal? name (if (symbol? w) (symbol->string w) w)))
           (case wanted
             [(all) #t]
             [(none) #f]
             [else (not (member name (cdr wanted)))])))
     (define batch (make-editor-namespace))
     (for*/list ([b (in-list (builtin-extensions))]
                 #:when (wanted? (car b))
                 #:unless (and defer? (deferred-builtin? b))
                 #:unless (loaded-extension-named (car b))
                 [e (in-value (load-builtin! b batch))]
                 #:when e)
       e))))
;; How long each built-in's last load took, in ms, oldest first: (list (cons name ms) ...). Measured inside the batch, so
;; it counts the extension's own modules and what they bring, not the batch's namespace (tools/bench.rkt).
(define load-times '())
(define (builtin-load-times) load-times)
(define (load-builtin! b ns)
  (define t0 (current-inexact-milliseconds))
  (begin0 (load-builtin/untimed! b ns)
    (set! load-times (append (filter (lambda (t) (not (equal? (car t) (car b)))) load-times)
                             (list (cons (car b) (- (current-inexact-milliseconds) t0)))))))
(define (load-builtin/untimed! b ns)
  (set! failed (filter (lambda (f) (not (equal? (car f) (car b)))) failed))
  (set! left-out-dependents (filter (lambda (f) (not (equal? (car f) (car b)))) left-out-dependents))
  (set! last-failure #f)
  (define e (load-extension! (build-path (or here (current-directory)) (cadr b))
                             #:module ((caddr b)) #:name (car b) #:namespace ns #:builtin? #t))
  (cond
    [e (hash-set! builtin-records e #t) e]
    [last-failure
     (set! failed (append failed (list (list (car b) last-failure))))
     (run-hook 'extension-load-failed (car b) last-failure)
     #f]
    [else #f]))
(define builtin-records (make-weak-hasheq))       ; the loaded extensions that are built-ins
(define (builtin-record? e) (hash-ref builtin-records e #f))

;; Unloads `e` and, first, every extension that depends on it (rule 4), newest first. Returns them, oldest first.
(define (unload-extension/dependents! e)
  (call-with-menus-held   ; one menu rebuild for the whole load or unload (Windows leaks each rebuilt menu)
   (lambda ()
     (define all (append (list e) (extension-dependents e)))
     (for ([x (in-list (reverse all))]) (unload-extension! x))
     all)))

;; Reload one extension (#407): it and its dependents go (dependents first), then it loads again from the same file
;; or embedded module in a fresh namespace (a new instance of its own modules; the core stays the app's), then its
;; dependents, each at its old place in the load order. `which`: a loaded extension or its name. Returns the
;; reloaded extensions (a failed one is reported and left out).
(define (reload-extension! which)
  (call-with-menus-held   ; one menu rebuild for the whole load or unload (Windows leaks each rebuilt menu)
   (lambda ()
     (define e (if (extension? which) which (loaded-extension-named which)))
     (unless e (error 'reload-extension! "no loaded extension named ~a" which))
     (define order (map extension-name (loaded-extensions)))
     (define gone (unload-extension/dependents! e))
     (define ns (make-editor-namespace))
     (define again
       (for*/list ([x (in-list gone)]
                   [n (in-value (extension-name x))]
                   [b (in-value (and (builtin-record? x) (assoc n (builtin-extensions))))]
                   [new (in-value (if b
                                      (load-builtin! b ns)
                                      (load-extension! (extension-path x) #:name n #:namespace ns)))]
                   #:when new)
         new))
     (define (rank x) (or (index-of order (extension-name x)) (length order)))
     (set! loaded (sort (loaded-extensions) < #:key rank))
     again)))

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
  (call-with-menus-held   ; one menu rebuild for the whole load or unload (Windows leaks each rebuilt menu)
   (lambda ()
     (for ([e (in-list (reverse (loaded-extensions)))] #:unless (builtin-record? e)) (unload-extension! e))
     (set! ns #f)
     (load-builtin-extensions!)              ; those not loaded yet (RACKMAC_BUILTINS still applies)
     (define batch (make-editor-namespace))
     (define files (extension-files))
     (cond
       [(null? files)
        ;; Nothing to report at startup; the Activity log says where customizations would go.
        (log-message "No customization files yet. \"Customize with Code\" creates ~a." (path->string (init-file-path)))]
       [else
        (define results (for/list ([f (in-list files)]) (load-extension! f #:namespace batch)))
        (when (andmap values results)          ; on failure the failure message stays visible
          (message "Loaded ~a extension file~a" (length files) (if (= 1 (length files)) "" "s")))]))))
