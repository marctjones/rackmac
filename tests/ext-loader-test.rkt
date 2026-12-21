#lang racket/base
;; EXT-LOADER (docs/EXT-LOADER-DESIGN.md): an extension may be a folder; the built-in list writes itself (and
;; `raco make` of the app compiles every built-in); tests load built-ins through the real loader.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in compiler/cm managed-compile-zo) rackunit racket/file racket/list racket/path racket/port racket/runtime-path
         "../rackmac/command.rkt" "../rackmac/eval.rkt" "../rackmac/owner.rkt" "../rackmac/builtin-extensions.rkt"
         (only-in (submod "../rackmac/eval.rkt" for-tests) compiled-builtin-names add-dependent! share-from-extension! exn:needs-extension?
                  extension-resolver embedded-prefix test-builtin-root)
         "../rackmac/hook.rkt" (only-in (submod "../rackmac/hook.rkt" for-tests) forget-launch!)
         (only-in "../rackmac/pasteboard.rkt" current-pasteboard-reader)
         (only-in "../rackmac/editor.rkt" messages-buffer) (only-in "../rackmac/buffer-caret.rkt" buffer-text)
         (only-in "../rackmac/hook-names.rkt" declare-hook!)
         (only-in "../rackmac/settings.rkt" setting-set!) (only-in "../rackmac/loader-info.rkt" extension-infos)
         (only-in "../tools/layers.rkt" edge-rule submodule-rule)
         (only-in "../rackmac/extension-budget.rkt" extension-reporter set-extension-reporter! reset-report-throttle!)
         "with-builtin-extensions.rkt")

(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))

(define home (make-temporary-file "rackmac-home~a" 'directory))
;; The hooks this file's throwaway extensions add to: rackmac/api's add-hook! takes declared names only (A2)
(for ([h (in-list '(elt-probe elt-late lp-probe zz-cust-thread lp-point-probe))])
  (declare-hook! h '(box) "a probe of tests/ext-loader-test.rkt"))
(void (putenv "RACKMAC_HOME" (path->string home)))
(define (write! rel . lines)
  (define p (build-path home rel))
  (make-directory* (path-only p))
  (display-to-file (apply string-append lines) p #:exists 'truncate))
;; Everything in the home but the Library's index, which the loaded Library keeps open: Windows refuses to delete an
;; open file (#628), and the index is not what these tests are about.
(define (clean!)
  (make-directory* home)
  (for ([p (in-list (directory-list home #:build? #t))]
        #:unless (regexp-match? #rx"^library-index" (path->string (file-name-from-path p))))
    (delete-directory/files p #:must-exist? #f)))

;; ---- 1. a folder is an extension -------------------------------------------------------------------------------

(test-case "a person's folder extension of two files loads, named after its folder"
  (clean!)
  (write! "ext/notes-kit/main.rkt" "#lang racket/base\n(require \"helper.rkt\")\n")
  (write! "ext/notes-kit/helper.rkt"
          "#lang racket/base\n(require rackmac/api)\n(define-command (elt-folder-cmd) #:menu #f (void))\n")
  (write! "ext/notes-kit/notes.txt" "not an extension\n")
  (write! "ext/no-main/helper.rkt" "#lang racket/base\n(error 'no-main \"a folder without main.rkt is not loaded\")\n")
  (load-init!)
  (check-not-false (find-command 'elt-folder-cmd) "the sibling's command is in the running registry")
  (define kit (findf (lambda (e) (equal? (extension-name e) "notes-kit")) (loaded-extensions)))
  (check-not-false kit "named after the folder")
  (check-equal? (hash-ref (extension-counts kit) 'command 0) 1 "the sibling's registration is the folder extension's")
  (check-false (findf (lambda (e) (member (extension-name e) '("no-main" "helper"))) (loaded-extensions)))
  (clean!) (load-init!)
  (check-false (find-command 'elt-folder-cmd) "reloading without the folder takes its command away"))

(test-case "a person's extension requires another's api.rkt: it loads, goes with it, and nothing else of it is reachable"
  ;; Hardening 13 (a), #643: rule 4 for a person's own ext/, in a fresh RACKMAC_HOME, through load-init!.
  (clean!)
  (write! "ext/pa/api.rkt" "#lang racket/base\n(provide pa-token)\n(define pa-token (gensym 'pa))\n")
  (write! "ext/pa/helper.rkt" "#lang racket/base\n(provide pa-secret)\n(define pa-secret 1)\n")
  (write! "ext/pa/main.rkt" "#lang racket/base\n(require rackmac/api)\n(define-command (pa-cmd) #:menu #f (void))\n")
  (write! "ext/pb/main.rkt" "#lang racket/base\n(require rackmac/api \"../pa/api.rkt\")\n(provide seen)\n"
          "(define seen pa-token)\n(define-command (pb-cmd) #:menu #f (void))\n")
  (write! "ext/pc/main.rkt" "#lang racket/base\n(require rackmac/api \"../pa/helper.rkt\")\n"
          "(define-command (pc-cmd) #:menu #f (void))\n")
  (define said '())
  (define (echo! s) (set! said (cons s said)))
  (add-hook! 'echo echo!)
  (load-init!)
  (remove-hook! 'echo echo!)
  (define (named n) (findf (lambda (e) (equal? (extension-name e) n)) (loaded-extensions)))
  (check-not-false (named "pb") "pb loads with pa's api.rkt")
  (check-true (symbol? (extension-ref "pb" 'seen)) "and sees pa's token")
  (check-equal? (map extension-name (extension-dependents (named "pa"))) '("pb") "pb depends on pa")
  (check-false (named "pc") "pc may not require pa's helper.rkt")
  (check-false (find-command 'pc-cmd))
  (check-not-false (for/or ([s (in-list said)]) (regexp-match? #rx"helper[.]rkt" s))
                   (format "the refusal names the file: ~s" said))
  (check-equal? (map extension-name (unload-extension/dependents! (named "pa"))) '("pa" "pb")
                "unloading pa takes pb with it")
  (check-false (named "pb"))
  (check-false (find-command 'pb-cmd))
  ;; left out: pa's folder is gone, so pb is not loaded either, and says why in the Activity log only
  (delete-directory/files (build-path home "ext" "pa"))
  (load-init!)
  (check-false (named "pb") "pb is left out with pa")
  (check-false (find-command 'pb-cmd))
  (clean!) (load-init!))

(test-case "the lint: a folder's modules require each other; another extension only through its api.rkt"
  (check-false (edge-rule "rackmac/ext/text-tools/main.rkt" "rackmac/ext/text-tools/links.rkt"))
  (check-false (edge-rule "rackmac/ext/text-tools/a/b.rkt" "rackmac/ext/text-tools/main.rkt"))
  (check-false (edge-rule "rackmac/ext/text-tools/main.rkt" "rackmac/api.rkt"))
  (check-false (edge-rule "rackmac/ext/text-tools/main.rkt" "rackmac/editor.rkt") "rule 1: the core is public")
  (check-false (edge-rule "rackmac/ext/text-tools/main.rkt" "rackmac-markdown/main.rkt") "and the sibling libraries")
  (check-false (edge-rule "rackmac/ext/templates/main.rkt" "rackmac/ext/library/api.rkt") "rule 4")
  (check-regexp-match #rx"only through its api.rkt"
                      (edge-rule "rackmac/ext/text-tools/main.rkt" "rackmac/ext/tags.rkt"))
  (check-regexp-match #rx"only through its api.rkt"
                      (edge-rule "rackmac/ext/templates/main.rkt" "rackmac/ext/library/recents.rkt"))
  (check-regexp-match #rx"private to the app" (edge-rule "rackmac/ext/text-tools/main.rkt" "rackmac/app.rkt"))
  (check-regexp-match #rx"nothing requires a built-in" (edge-rule "rackmac/editor.rkt" "rackmac/ext/tags.rkt"))
  (check-regexp-match #rx"for-loader submodule" (submodule-rule "rackmac/ext/tags.rkt" "rackmac/owner.rkt" 'for-loader))
  (check-regexp-match #rx"for-tests submodule" (submodule-rule "rackmac/ext/tags.rkt" "rackmac/hook.rkt" 'for-tests))
  (check-false (submodule-rule "rackmac/ext/tags.rkt" "rackmac/editor.rkt" 'reader) "another submodule is fine")
  (check-false (submodule-rule "rackmac/eval.rkt" "rackmac/owner.rkt" 'for-loader) "the core's own seams are its own")
  (check-false (submodule-rule "rackmac/ext/tables/main.rkt" "rackmac/ext/tables/model.rkt" 'for-tests)
               "an extension's own submodules"))

;; ---- 2. the built-in list writes itself ------------------------------------------------------------------------

(test-case "the list compiled into eval.rkt is what is on disk, in load order"
  (define on-disk (map car (scan-extensions (build-path root "rackmac" "ext"))))
  (check-equal? (compiled-builtin-names) on-disk)
  (check-equal? (builtin-extension-names) on-disk)
  (check-not-false (member "matters" on-disk))
  (check-not-false (member "tags" on-disk)))

(test-case "load order: priority, then name; a folder needs main.rkt"
  (define dir (make-temporary-file "rackmac-ext~a" 'directory))
  (define (put! rel text) (make-directory* (path-only (build-path dir rel))) (display-to-file text (build-path dir rel)))
  (put! "zeta.rkt" "#lang racket/base\n")
  (put! "alpha.rkt" "#lang racket/base\n")
  (put! "early.rkt" "#lang racket/base\n(module load-order racket/base (provide priority) (define priority 10))\n")
  (put! "recovery/main.rkt"
        "#lang racket/base\n(module load-order racket/base (provide priority) (define priority 5))\n")
  (put! "lazy.rkt"
        "#lang racket/base\n(module load-order racket/base (provide priority opens) (define priority 60) (define opens '(\"docx\")))\n")
  (put! "loose/helper.rkt" "#lang racket/base\n")
  (put! "compiled/x_rkt.zo" "")
  (check-equal? (scan-extensions dir)
                '(("recovery" "ext/recovery/main.rkt" 5 #f)
                  ("early" "ext/early.rkt" 10 #f)
                  ("lazy" "ext/lazy.rkt" 60 ("docx"))   ; (name rel priority opens), #618
                  ("alpha" "ext/alpha.rkt" 100 #f)
                  ("zeta" "ext/zeta.rkt" 100 #f)))
  (delete-directory/files dir))

(test-case "raco make of the app compiles every built-in: app.rkt's compile-deps submodule imports each"
  ;; raco make follows a module's compiled imports, its submodules' included; reading app.rkt's .zo shows what it
  ;; will reach, without deleting and rebuilding anything in the shared tree.
  (define code (parameterize ([read-accept-compiled #t])
                 (call-with-input-file (build-path root "rackmac" "compiled" "app_rkt.zo") read)))
  (define deps (for/first ([s (in-list (append (module-compiled-submodules code #t) (module-compiled-submodules code #f)))]
                           #:when (equal? (module-compiled-name s) '(app compile-deps)))
                 s))
  (check-not-false deps "app.rkt has a compile-deps submodule")
  (define imported
    (for*/list ([phase+mpis (in-list (module-compiled-imports deps))] [mpi (in-list (cdr phase+mpis))])
      (let-values ([(name base) (module-path-index-split mpi)]) name)))
  (for ([e (in-list (scan-extensions (build-path root "rackmac" "ext")))])
    (check-not-false (member (cadr e) imported) (format "compile-deps imports ~a" (cadr e)))))

(test-case "tests/builtins.rkt requires every built-in statically (rule 6's generated module)"
  ;; read from its .zo, not required: this file calls the loader, and rule 6 forbids both in one file. Nothing
  ;; requires builtins.rkt and tools/move-feature.rkt deletes its .zo, so it is compiled here first (raco make's way).
  (managed-compile-zo (build-path root "tests" "builtins.rkt"))
  (define code (parameterize ([read-accept-compiled #t])
                 (call-with-input-file (build-path root "tests" "compiled" "builtins_rkt.zo") read)))
  (define imported
    (for*/list ([phase+mpis (in-list (module-compiled-imports code))] [mpi (in-list (cdr phase+mpis))])
      (let-values ([(name base) (module-path-index-split mpi)]) name)))
  (for ([e (in-list (scan-extensions (build-path root "rackmac" "ext")))])
    (check-not-false (member (string-append "../rackmac/" (cadr e)) imported) (format "builtins.rkt requires ~a" (cadr e)))))

(test-case "no built-in is declared or instantiated in the app's registry before the loader runs"
  ;; compile-deps is a submodule nothing instantiates: requiring the app must not make a first instance of a
  ;; built-in, or the loader's would be the second.
  (define ns (make-base-empty-namespace))
  (parameterize ([current-namespace ns])
    (dynamic-require (build-path root "rackmac" "app.rkt") #f)
    (check-true (module-declared? (simplify-path (build-path root "rackmac" "eval.rkt")) #f)
                "the control: a core module, named the same way, is there")
    (for ([e (in-list (scan-extensions (build-path root "rackmac" "ext")))])
      (check-false (module-declared? (simplify-path (build-path root "rackmac" (cadr e))) #f)
                   (format "~a is not in the app's registry" (cadr e))))))

;; ---- 4. the tests' helper --------------------------------------------------------------------------------------

(test-case "with-builtin-extensions loads through the real loader and unloads after"
  (clean!) (unload-all-extensions!)
  (with-builtin-extensions '(library markdown matters)    ; Matters requires Library's and Markdown's api.rkt (rule 4)
    (check-equal? (map extension-name (loaded-extensions)) '("library" "markdown" "matters"))
    (check-not-false (find-command 'show-matters))
    (check-equal? ((extension-ref (quote matters) (quote matter-field))) "matter"
                  "extension-ref reaches the loaded instance's exports"))
  (check-false (find-command 'show-matters) "unloaded after the body")
  (check-equal? (loaded-extensions) '())
  (check-exn #rx"asked for" (lambda () (with-builtin-extensions '(no-such-extension) (void)))))

;; ---- 5. rules 2 and 4, unload, reload, failure ------------------------------------------------------------------

(test-case "rule 2: a person's extension gets the app's instance through a door"
  (clean!)
  (write! "ext/inst.rkt" "#lang racket/base\n(require rackmac/api)\n"
          "(add-hook! 'elt-probe (lambda (b) (set-box! b 'seen)))\n")
  (load-init!)
  (define seen (box #f))
  (run-hook 'elt-probe seen)
  (check-equal? (unbox seen) 'seen "the hook it added through rackmac/api is in the app's registry")
  (clean!) (load-init!))

(test-case "rule 1's tiers (A6): a person's extension is refused an internal module, and the refusal names it"
  (clean!)
  (write! "ext/reach.rkt" "#lang racket/base\n(require rackmac/pasteboard)\n(provide r)\n(define r current-pasteboard-reader)\n")
  (write! "ext/lib-reach.rkt" "#lang racket/base\n(require rally/rally-text/main)\n")
  (load-init!)
  (check-false (member "reach" (map extension-name (loaded-extensions))) "not loaded")
  (check-false (member "lib-reach" (map extension-name (loaded-extensions))) "a sibling library is internal too")
  (define activity (buffer-text (messages-buffer)))
  (check-regexp-match #rx"reach failed: require: a third-party extension may not require rackmac/pasteboard" activity)
  (check-regexp-match #rx"lib-reach failed: require: a third-party extension may not require rally" activity)
  (clean!) (load-init!))

(test-case "#843: the person's own extension may require rackmac/editor only with the setting on; an installed one never"
  ;; The check from the issue: a test extension in the config folder requires rackmac/editor and loads only with
  ;; own-extensions-use-internals on; an installed package (a file outside the config folder) with the same require
  ;; is refused either way. The private tier stays refused to all.
  (define (loaded? n) (and (member n (map extension-name (loaded-extensions))) #t))
  (define inside "#lang racket/base\n(require rackmac/editor)\n(provide m)\n(define m messages-buffer)\n")
  (clean!)
  (write! "ext/own-inside.rkt" inside)
  (write! "ext/own-doors.rkt" "#lang racket/base\n(require rackmac/api)\n")
  (write! "ext/own-private.rkt" "#lang racket/base\n(require rackmac/app)\n")
  (define installed-dir (make-temporary-directory "rackmac-installed~a"))
  (define installed (build-path installed-dir "pkg-inside.rkt"))
  (display-to-file inside installed)

  (setting-set! 'own-extensions-use-internals #f)
  (load-init!)
  (check-false (loaded? "own-inside") "off (the default): refused, as any third party's")
  (check-regexp-match #rx"own-inside failed: require: a third-party extension may not require rackmac/editor.*My own extensions may use Rackmac's internal modules"
                      (buffer-text (messages-buffer)))
  (check-false (load-extension! installed) "installed, setting off: refused")

  (setting-set! 'own-extensions-use-internals #t)
  (load-init!)
  (check-true (loaded? "own-inside") "on: the person's own file loads with the internal tier")
  (check-true (extension-uses-internals? "own-inside") "and is marked")
  (check-equal? (for/first ([i (in-list (extension-infos))] #:when (equal? (hash-ref i 'name) "own-inside"))
                  (hash-ref i 'uses-internals?))
                #t "List Extensions reads the mark")
  (check-true (loaded? "own-doors"))
  (check-false (extension-uses-internals? "own-doors") "a file that keeps to the doors is not marked")
  (check-false (loaded? "own-private") "the private tier is refused to all")
  (define e (load-extension! installed))
  (check-false e "installed, setting on: still refused")
  (check-false (extension-uses-internals? "pkg-inside"))

  ;; an update that breaks one of them reports it by name
  (write! "ext/own-inside.rkt" inside "(error 'own-inside \"broke\")\n")
  (load-init!)
  (check-regexp-match #rx"own-inside uses Rackmac's internal modules, which may have changed in this update"
                      (buffer-text (messages-buffer)))

  (setting-set! 'own-extensions-use-internals #f)
  (delete-directory/files installed-dir)
  (clean!) (load-init!))

(test-case "rule 1's tiers: a built-in keeps the internal tier, and gets the app's instance (rule 2)"
  (define dir (make-temporary-directory "rackmac-tier~a"))
  (define p (build-path dir "inside.rkt"))
  (display-to-file "#lang racket/base\n(require rackmac/pasteboard)\n(provide r)\n(define r current-pasteboard-reader)\n" p)
  (define e (load-extension! p #:builtin? #t))
  (check-not-false e)
  (check-eq? (extension-ref e 'r) current-pasteboard-reader)
  (unload-extension! e)
  (delete-directory/files dir))

(test-case "rule 4 in the loader: an extension's api.rkt is refused while that extension is not loaded"
  (check-exn exn:needs-extension? (lambda () (share-from-extension! "no-such-ext" (make-resolved-module-path 'x)))))

(test-case "rule 4: the owner's own require of its api.rkt (share-from-extension!'s) is not shared again"
  ;; share-from-extension! requires B's api.rkt in B's namespace with B current; the resolver must load it there, not
  ;; call share-from-extension! again (it did, forever: GATE part 2 found it with a throwaway pair). Names are faked
  ;; as the bundle's embedded ones, so nothing is written under rackmac/ext/.
  (define api (make-resolved-module-path '|#%embedded:rackmac/ext/zz-owner/api:|))
  (define loads '())
  (define orig (case-lambda [(r ns) (void)]
                            [(mp rel stx load?) (when load? (set! loads (cons mp loads))) api]))
  (parameterize ([embedded-prefix "#%embedded:rackmac/"])
    (define resolve (extension-resolver orig))
    (parameterize ([current-extension (make-extension "zz-owner")])
      (check-eq? (resolve api #f #f #t) api)
      (check-equal? loads (list api) "the owner's require loads it as the owner's module"))
    (parameterize ([current-extension (make-extension "zz-other")])
      (check-exn exn:needs-extension? (lambda () (resolve api #f #f #t))
                 "another extension's require goes through share-from-extension! (zz-owner is not loaded)"))))

(test-case "unload and reload one: dependents go first and come back after, at their places; a thread stops"
  (clean!) (unload-all-extensions!)
  (write! "ext/a-base.rkt" "#lang rackmac\n(define-command (elt-a) #:menu #f (void))\n"
          "(define t (thread (lambda () (let loop () (sleep 0.05) (loop)))))\n(provide t)\n")
  (write! "ext/b-dep.rkt" "#lang rackmac\n(define-command (elt-b) #:menu #f (void))\n")
  (write! "ext/c-other.rkt" "#lang rackmac\n(define-command (elt-c) #:menu #f (void))\n")
  (load-init!)
  (define (named n) (findf (lambda (e) (equal? (extension-name e) n)) (loaded-extensions)))
  (add-dependent! (named "a-base") (named "b-dep"))
  (check-equal? (map extension-name (extension-dependents (named "a-base"))) '("b-dep"))
  (define t (extension-ref "a-base" 't))
  (define gone (unload-extension/dependents! (named "a-base")))
  (check-equal? (map extension-name gone) '("a-base" "b-dep"))
  (check-false (find-command 'elt-a)) (check-false (find-command 'elt-b)) (check-not-false (find-command 'elt-c))
  (sync/timeout 1 (thread-dead-evt t))
  (check-true (thread-dead? t) "the thread it started while loading stopped with its custodian")
  (load-init!)                         ; the person's files load again
  (add-dependent! (named "a-base") (named "b-dep"))
  (define before (map extension-name (loaded-extensions)))
  (define again (reload-extension! "a-base"))
  (check-equal? (map extension-name again) '("a-base" "b-dep"))
  (check-equal? (map extension-name (loaded-extensions)) before "each back at its place in the load order")
  (check-not-false (find-command 'elt-a)) (check-not-false (find-command 'elt-b))
  (clean!) (load-init!))

(test-case "a built-in that fails is recorded and reported, and the rest load; RACKMAC_BUILTINS picks"
  (clean!) (unload-all-extensions!)
  (putenv "RACKMAC_BUILTINS" "none")
  (check-equal? (builtins-wanted) 'none)
  (check-equal? (load-builtin-extensions!) '() "none loads nothing")
  (putenv "RACKMAC_BUILTINS" "-tags")
  (check-equal? (map extension-name (load-builtin-extensions!)) (remove "tags" (builtin-extension-names)))
  (unload-all-extensions!)
  (putenv "RACKMAC_BUILTINS" "")
  (check-equal? (builtins-wanted) 'all)
  (check-equal? (failed-builtin-extensions) '())
  (unload-all-extensions!))

(test-case "a core module first required by an extension is the app's: its registrations outlive the extension"
  ;; A real first use: a core module that defines a command at its top level and that nothing in this process has
  ;; declared yet, chosen when the test runs (the feature modules move to ext/ one by one; any such module will do).
  (define private '("main.rkt" "app.rkt" "eval.rkt" "smoke.rkt" "no-front.rkt" "builtin-extensions.rkt"))
  (define candidate
    (for*/first ([p (in-list (sort (for/list ([p (in-directory (build-path root "rackmac") (lambda (d) (not (member (path->string (file-name-from-path d)) '("compiled" "ext")))))]) p) path<?))]
                 #:when (regexp-match? #rx"[.]rkt$" (path->string p))
                 #:unless (member (path->string (file-name-from-path p)) private)
                 #:unless (module-declared? (simplify-path p) #f)
                 [m (in-value (regexp-match #rx"(?m:^[(]define-command [(]([^ )]+))" (file->string p)))]
                 #:when m)
      (cons (simplify-path p) (string->symbol (cadr m)))))
  (check-not-false candidate "a core module that no one has required yet and that defines a command")
  (define file (car candidate))
  (define command (cdr candidate))
  (check-false (find-command command) "its command is not registered before its first use")
  (clean!) (unload-all-extensions!)
  ;; an internal module: a built-in's to require (rule 1), so the extension loads as one
  (write! "ext/first.rkt" (format "#lang racket/base\n(require (file ~s))\n" (path->string file)))
  (define first (load-extension! (build-path home "ext" "first.rkt") #:builtin? #t))
  (check-not-false first (format "the extension requiring ~a loaded" file))
  (check-true (module-declared? file #f) "instantiated in the app's registry, not only the extension's")
  (check-not-false (find-command command) "what it registers at its top level is in the app's registry")
  (check-equal? (hash-ref (extension-counts first) 'command 0) 0 "and is not counted as the extension's")
  (clean!) (load-init!)
  (check-false (findf (lambda (e) (equal? (extension-name e) "first")) (loaded-extensions)))
  (check-not-false (find-command command) "it stays after the extension's unload"))

(test-case "a launch-point function runs as its extension: what it adds goes when the extension unloads"
  (clean!) (unload-all-extensions!)
  (write! "ext/late/main.rkt" "#lang racket/base\n(require rackmac/api)\n"
          "(add-hook! 'launch-enable (lambda () (add-hook! 'elt-late (lambda (b) (set-box! b 'late)))))\n")
  (write! "ext/bad.rkt" "#lang racket/base\n(require rackmac/api)\n(add-hook! 'launch-enable (lambda () (error 'bad \"boom\")))\n")
  (load-init!)
  (run-hook 'launch-enable)                              ; as main does; tests otherwise run no launch point
  (define b (box #f))
  (run-hook 'elt-late b)
  (check-equal? (unbox b) 'late "the handler ran and added its hook")
  (check-not-false (findf (lambda (f) (equal? (car f) "bad")) (failed-launch-handlers))
                   "a raising handler is recorded with its extension")
  (clean!) (load-init!)                                   ; unloads late and bad
  (define b2 (box #f))
  (run-hook 'elt-late b2)
  (check-false (unbox b2) "the hook the launch handler added went with its extension"))

;; ---- 6. launch points: load order, timing, the tests' helper ----------------------------------------------------

(test-case "a launch point runs its functions in their extensions' load order, whatever order they were added in"
  ;; add-hook! keeps the newest first at equal priority; main's launch point must not (hook-names.rkt: "in load order").
  (clean!) (unload-all-extensions!)
  (define order (box '()))
  (define (note! x) (set-box! order (append (unbox order) (list x))))
  (write! "ext/lp-a/main.rkt" "#lang racket/base\n(require rackmac/api)\n"
          "(add-hook! 'launch-documents-opened (lambda (note!) (note! 'a-at-load)))\n"
          "(add-hook! 'launch-enable (lambda () (add-hook! 'launch-documents-opened (lambda (note!) (note! 'a-later)))))\n")
  (write! "ext/lp-b/main.rkt" "#lang racket/base\n(require rackmac/api)\n"
          "(add-hook! 'launch-documents-opened (lambda (note!) (note! 'b-at-load)))\n")
  (load-init!)
  (check-equal? (filter (lambda (n) (regexp-match? #rx"^lp-" n)) (map extension-name (loaded-extensions))) '("lp-a" "lp-b")
                "lp-a ranks lower")
  (run-hook 'launch-enable)                    ; lp-a adds its second function now, after lp-b's
  (run-hook 'launch-documents-opened note!)
  (check-equal? (unbox order) '(a-at-load a-later b-at-load))
  (clean!) (load-init!))

(test-case "a slow launch function is reported with its extension, as a slow hook function is"
  (clean!) (unload-all-extensions!)
  (define reports '())
  (define old (extension-reporter))
  (set-extension-reporter! (lambda (kind who item text) (set! reports (cons (list kind who item) reports))))
  (reset-report-throttle!)
  (write! "ext/lp-slow.rkt" "#lang racket/base\n(require rackmac/api)\n"
          "(add-hook! 'launch-enable (lambda () (sleep 0.05)))\n")
  (load-init!)
  (run-hook 'launch-enable)
  (set-extension-reporter! old)
  (check-not-false (member '(slow "lp-slow" "hook launch-enable") reports) (format "reports: ~s" reports))
  (clean!) (load-init!))

(test-case "run-launch-handlers-of runs one extension's functions on one launch point, as main does"
  (clean!) (unload-all-extensions!)
  (write! "ext/lp-one.rkt" "#lang racket/base\n(require rackmac/api)\n"
          "(add-hook! 'launch-enable (lambda () (add-hook! 'lp-probe (lambda (b) (set-box! b 'one)))))\n")
  (write! "ext/lp-two.rkt" "#lang racket/base\n(require rackmac/api)\n"
          "(add-hook! 'launch-enable (lambda () (add-hook! 'lp-probe (lambda (b) (set-box! b 'two)))))\n")
  (load-init!)
  (run-launch-handlers-of 'lp-one 'launch-enable)
  (define b (box #f))
  (run-hook 'lp-probe b)
  (check-equal? (unbox b) 'one "only lp-one's ran")
  (define one (findf (lambda (e) (equal? (extension-name e) "lp-one")) (loaded-extensions)))
  (check-equal? (hash-ref (extension-counts one) 'hook 0) 2 "the hook its handler added is counted as lp-one's (F6)")
  (clean!) (load-init!)
  (define b2 (box #f))
  (run-hook 'lp-probe b2)
  (check-false (unbox b2) "and went with it"))

(test-case "launch-documents-opened runs after recover and restore; the skip-start-screen is a function on it (app.rkt)"
  ;; Whichever of Safety (recover, restore) and Library (skip) moves first, the order stays recover, restore, skip.
  ;; Read from source: a test runs no launch point. The calls a move deletes drop out of the list; the rest keep order.
  (define text (file->string (build-path root "rackmac" "app.rkt")))
  (define body (substring text (cdr (car (regexp-match-positions #rx"[(]define [(]launch-documents! " text)))))
  (define steps '("(recover-on-launch!)" "(restore-session-on-launch! " "(run-launch-point! 'launch-documents-opened "
                  "(set-launch-finished!)" "(maybe-skip-start-screen!)"))
  (define found (for*/list ([s (in-list steps)]
                            [m (in-value (regexp-match-positions (regexp-quote s) body))] #:when m)
                  (cons s (caar m))))
  (check-not-false (assoc "(run-launch-point! 'launch-documents-opened " found) "the launch point is in launch-documents!")
  (check-not-false (assoc "(set-launch-finished!)" found) "launch-finished? is set right after it")
  (check-equal? (map car (sort found < #:key cdr)) (map car found) "in that order"))

(test-case "the core's own launch functions (no extension) run first, in the order they were added"
  ;; Lead fp's ruling: a cut commit adds them while the feature is still core (Safety's recover and restore will be two).
  (clean!) (unload-all-extensions!)
  (define order (box '()))
  (define (note! x) (set-box! order (append (unbox order) (list x))))
  (write! "ext/lp-early.rkt" "#lang racket/base\n(require rackmac/api)\n"
          "(add-hook! 'lp-point-probe void)\n(add-hook! 'launch-documents-opened (lambda (note!) (note! 'extension)))\n")
  (load-init!)
  (define (core-1 note!) (note! 'core-1))
  (define (core-2 note!) (note! 'core-2))
  (add-hook! 'launch-documents-opened core-1)     ; added after the extension's, and still first
  (add-hook! 'launch-documents-opened core-2)
  (run-hook 'launch-documents-opened note!)
  (remove-hook! 'launch-documents-opened core-1) (remove-hook! 'launch-documents-opened core-2)
  (check-equal? (filter (lambda (x) (memq x '(core-1 core-2 extension))) (unbox order)) '(core-1 core-2 extension))
  (clean!) (load-init!))

(test-case "after a launch point has passed, a reloaded or late-loaded extension's functions for it run (clipboard-history)"
  (clean!) (unload-all-extensions!) (load-init!)
  (forget-launch!)
  (check-false (launch-finished?) "not before main's first launch-documents-opened")
  (define (records?)   ; enabled = its text-copied hook is on, beside its launch-enable one: 2 hooks, else 1
    (define e (findf (lambda (e) (equal? (extension-name e) "clipboard-history")) (loaded-extensions)))
    (sub1 (hash-ref (extension-counts e) 'hook 0)))
  (check-equal? (records?) 0 "loaded, but no launch point has run: off")
  (run-launch-point! 'launch-enable)
  (run-launch-point! 'launch-documents-opened '())
  (set-launch-finished!)
  (check-equal? (launch-points-passed) '(launch-enable launch-documents-opened))
  (check-equal? (records?) 1 "the launch enabled it")
  (reload-extension! "clipboard-history")
  (check-equal? (records?) 1 "reloaded after launch-enable passed: enabled again")
  (check-true (launch-finished?) "a reload does not reset launch-finished?")
  (write! "ext/lp-late.rkt" "#lang racket/base\n(require rackmac/api)\n"
          "(define seen '())\n(provide seen)\n"
          "(add-hook! 'launch-enable (lambda () (set! seen (cons 'enable seen))))\n"
          "(add-hook! 'launch-before-extensions (lambda () (set! seen (cons 'before seen))))\n"
          "(add-hook! 'launch-documents-opened (lambda (files) (set! seen (cons (list 'opened files) seen))))\n")
  (load-init!)
  (check-equal? (reverse (extension-ref "lp-late" 'seen)) '(enable (opened ()))
                "a late load runs only the points that passed, in point order, with their arguments")
  (forget-launch!)
  (clean!) (load-init!))

(test-case "rule 4: what an api.rkt starts when a dependent first asks for it is its owner's (owner's custodian)"
  (clean!) (unload-all-extensions!)
  (write! "ext/zz-cust/main.rkt" "#lang racket/base\n")      ; does not import its api.rkt
  (write! "ext/zz-cust/api.rkt" "#lang racket/base\n(require rackmac/api)\n"
          "(define t (thread (lambda () (let loop () (sleep 0.05) (loop)))))\n"
          "(add-hook! 'zz-cust-thread (lambda (b) (set-box! b t)))\n")
  (load-init!)
  (define asker (make-extension "zz-asker"))
  (define cust (make-custodian))
  (set-extension-custodian! asker cust)
  (parameterize ([current-extension asker] [current-custodian cust])
    (share-from-extension! "zz-cust" (make-resolved-module-path (simplify-path (build-path home "ext" "zz-cust" "api.rkt")))))
  (define b (box #f))
  (run-hook 'zz-cust-thread b)
  (check-true (thread? (unbox b)) "api.rkt ran")
  (custodian-shutdown-all cust)
  (check-false (thread-dead? (unbox b)) "the asker going does not stop it")
  (clean!) (load-init!)
  (sync/timeout 1 (thread-dead-evt (unbox b)))
  (check-true (thread-dead? (unbox b)) "its owner going does"))

(test-case "text-tools: unloading it clears command.rkt's single recorder slot (rule 8)"
  (clean!) (unload-all-extensions!)
  (check-false (command-recorder-set?) "no recorder with nothing loaded")
  (with-builtin-extensions '(text-tools)
    (check-true (command-recorder-set?) "Record Actions installed its recorder"))
  (check-false (command-recorder-set?) "its unload took it out"))

;; ---- three extensions: A; B needs A; C needs A and B (Fable's extension model §1.3; the case Publishing is in) ----
;; Throwaway built-ins in a temporary folder the resolver takes as ext/ (eval.rkt's test-builtin-root), so rule 4
;; applies to them as to rackmac/ext/, and nothing is written under rackmac/.
(test-case "three extensions: reload B, reload A, leave B out; each needs the other's api.rkt only"
  (clean!) (unload-all-extensions!)
  (define dir (make-temporary-directory "rackmac-three~a"))
  (define (put! rel . lines)
    (define p (build-path dir rel))
    (make-directory* (path-only p))
    (display-to-file (apply string-append lines) p #:exists 'truncate))
  (put! "zz3-a/api.rkt" "#lang racket/base\n(provide token)\n(define token (gensym 'a))\n")
  (put! "zz3-a/main.rkt" "#lang racket/base\n(require rackmac/api)\n(define-command (zz3-a-cmd) #:menu #f (void))\n")
  (put! "zz3-b/api.rkt" "#lang racket/base\n(require \"../zz3-a/api.rkt\")\n(provide b-token a-seen)\n"
        "(define b-token (gensym 'b))\n(define a-seen token)\n")
  (put! "zz3-b/main.rkt" "#lang racket/base\n(require rackmac/api \"api.rkt\")\n(define-command (zz3-b-cmd) #:menu #f (void))\n")
  (put! "zz3-c/main.rkt" "#lang racket/base\n(require rackmac/api \"../zz3-a/api.rkt\" \"../zz3-b/api.rkt\")\n"
        "(provide seen)\n(define seen (list token b-token a-seen))\n(define-command (zz3-c-cmd) #:menu #f (void))\n")
  (put! "zz3-c/helper.rkt" "#lang racket/base\n")
  (define (load! n) (load-extension! (build-path dir n "main.rkt") #:name n))
  (define (named n) (findf (lambda (e) (equal? (extension-name e) n)) (loaded-extensions)))
  (define (names l) (map extension-name l))
  (define commands-before (length (all-commands)))
  (test-builtin-root dir)
  (dynamic-wind
   void
   (lambda ()
     (for-each load! '("zz3-a" "zz3-b" "zz3-c"))
     (check-equal? (names (filter (lambda (e) (member (extension-name e) '("zz3-a" "zz3-b" "zz3-c"))) (loaded-extensions)))
                   '("zz3-a" "zz3-b" "zz3-c") "all three load, in order")
     (check-equal? (sort (names (extension-dependents (named "zz3-a"))) string<?) '("zz3-b" "zz3-c") "B and C depend on A")
     (check-equal? (names (extension-dependents (named "zz3-b"))) '("zz3-c") "C depends on B")
     (define seen (extension-ref "zz3-c" 'seen))
     (check-eq? (car seen) (caddr seen) "C and B see one instance of A's api.rkt")
     ;; a module of another extension that is not its api.rkt is refused (rule 4)
     (put! "zz3-d/main.rkt" "#lang racket/base\n(require \"../zz3-c/helper.rkt\")\n")
     (check-false (load! "zz3-d") "zz3-d may not require zz3-c's helper.rkt")

     ;; reload B: B and C go and come back; A stays, and C gets the same A as before
     (check-equal? (names (reload-extension! "zz3-b")) '("zz3-b" "zz3-c"))
     (define seen-2 (extension-ref "zz3-c" 'seen))
     (check-eq? (car seen-2) (car seen) "A's api.rkt is the same instance after B reloads")
     (check-not-eq? (cadr seen-2) (cadr seen) "B's api.rkt is a new instance")
     (check-equal? (names (filter (lambda (e) (member (extension-name e) '("zz3-a" "zz3-b" "zz3-c"))) (loaded-extensions)))
                   '("zz3-a" "zz3-b" "zz3-c") "each at its old place")

     ;; reload A: all three go (C, then B, then A) and come back in load order
     (check-equal? (names (reload-extension! "zz3-a")) '("zz3-a" "zz3-b" "zz3-c"))
     (define seen-3 (extension-ref "zz3-c" 'seen))
     (check-not-eq? (car seen-3) (car seen) "A's api.rkt is a new instance after A reloads")
     (check-eq? (car seen-3) (caddr seen-3) "and B and C share it")
     (for ([c '(zz3-a-cmd zz3-b-cmd zz3-c-cmd)]) (check-not-false (find-command c) (format "~a is back" c)))

     ;; leave B out: unload all three, load A and C only; C is not loaded (it needs B), A is
     (for-each unload-extension! (reverse (filter (lambda (e) (member (extension-name e) '("zz3-a" "zz3-b" "zz3-c")))
                                                  (loaded-extensions))))
     (check-equal? (length (all-commands)) commands-before "the commands are back at their count")
     (check-not-false (load! "zz3-a"))
     (check-false (load! "zz3-c") "C needs B, which is not loaded")
     (check-not-false (named "zz3-a")) (check-false (named "zz3-c")) (check-false (find-command 'zz3-c-cmd))
     (for-each unload-extension! (filter (lambda (e) (member (extension-name e) '("zz3-a" "zz3-b" "zz3-c")))
                                         (loaded-extensions)))
     (check-equal? (length (all-commands)) commands-before "and again after the left-out run"))
   (lambda ()
     (test-builtin-root #f)
     (delete-directory/files dir #:must-exist? #f)
     (clean!) (load-init!))))

(test-case "an extension may not require a core module's for-loader or for-tests submodule: they are the app's seams"
  (clean!) (unload-all-extensions!)
  (define owner (path->string (simplify-path (build-path root "rackmac" "owner.rkt"))))
  (define hook (path->string (simplify-path (build-path root "rackmac" "hook.rkt"))))
  (write! "ext/seam-a.rkt" (format "#lang racket/base\n(require (submod (file ~s) for-loader))\n" owner))
  (write! "ext/seam-b.rkt" (format "#lang racket/base\n(require (submod (file ~s) for-tests))\n" hook))
  (write! "ext/seam-ok.rkt" (format "#lang racket/base\n(require (file ~s))\n" hook))
  (define echoed '())
  (define (echo! s) (set! echoed (cons s echoed)))
  (add-hook! 'echo echo!)
  (for ([f (in-list '("seam-a.rkt" "seam-b.rkt"))])
    (set! echoed '())
    (check-false (load-extension! (build-path home "ext" f)) f)
    (check-not-false (findf (lambda (s) (regexp-match? #rx"may not require the for-(loader|tests) submodule" s)) echoed)
                     (format "~a is refused for the seam: ~s" f echoed)))
  (remove-hook! 'echo echo!)
  (check-not-false (load-extension! (build-path home "ext" "seam-ok.rkt") #:builtin? #t)
                   "the module itself is a built-in's to require (rule 1's internal tier)")
  (unload-all-extensions!) (clean!))
