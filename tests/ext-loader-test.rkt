#lang racket/base
;; EXT-LOADER (docs/EXT-LOADER-DESIGN.md): an extension may be a folder; the built-in list writes itself (and
;; `raco make` of the app compiles every built-in); tests load built-ins through the real loader.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/file racket/list racket/path racket/port racket/runtime-path racket/gui/base
         "../rackmac/command.rkt" "../rackmac/eval.rkt" "../rackmac/owner.rkt" "../rackmac/builtin-extensions.rkt"
         (only-in (submod "../rackmac/eval.rkt" for-tests) compiled-builtin-names)
         (only-in "../tools/layers.rkt" edge-rule)
         "with-builtin-extensions.rkt")

(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))

(define home (make-temporary-file "rackmac-home~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string home)))
(define (write! rel . lines)
  (define p (build-path home rel))
  (make-directory* (path-only p))
  (display-to-file (apply string-append lines) p #:exists 'truncate))
(define (clean!) (delete-directory/files home #:must-exist? #f) (make-directory* home))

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
  (check-false (findf (lambda (e) (member (extension-name e) '("no-main" "helper.rkt"))) (loaded-extensions)))
  (clean!) (load-init!)
  (check-false (find-command 'elt-folder-cmd) "reloading without the folder takes its command away"))

(test-case "the lint: a folder's modules require each other, never another extension"
  (check-false (edge-rule "rackmac/ext/markdown-inline/main.rkt" "rackmac/ext/markdown-inline/links.rkt"))
  (check-false (edge-rule "rackmac/ext/markdown-inline/a/b.rkt" "rackmac/ext/markdown-inline/main.rkt"))
  (check-false (edge-rule "rackmac/ext/markdown-inline/main.rkt" "rackmac/api.rkt"))
  (check-false (edge-rule "rackmac/ext/markdown-inline/main.rkt" "rackmac/text-api.rkt"))
  (check-regexp-match #rx"one extension never requires another"
                      (edge-rule "rackmac/ext/markdown-inline/main.rkt" "rackmac/ext/tags.rkt"))
  (check-regexp-match #rx"one extension never requires another"
                      (edge-rule "rackmac/ext/markdown-inline/main.rkt" "rackmac/ext/markdown-styles/main.rkt"))
  (check-regexp-match #rx"one extension never requires another"
                      (edge-rule "rackmac/ext/tags.rkt" "rackmac/ext/matters.rkt") "a single file has no folder")
  (check-regexp-match #rx"may require only" (edge-rule "rackmac/ext/markdown-inline/main.rkt" "rackmac/editor.rkt"))
  (check-regexp-match #rx"nothing requires a built-in" (edge-rule "rackmac/editor.rkt" "rackmac/ext/tags.rkt")))

;; ---- 2. the built-in list writes itself ------------------------------------------------------------------------

(test-case "the list compiled into eval.rkt is what is on disk, in load order"
  (define on-disk (map car (scan-extensions (build-path root "rackmac" "ext"))))
  (check-equal? (compiled-builtin-names) on-disk)
  (check-equal? (builtin-extension-names) on-disk)
  (check-not-false (member "matters.rkt" on-disk))
  (check-not-false (member "tags.rkt" on-disk)))

(test-case "load order: essential first, then priority, then name; a folder needs main.rkt"
  (define dir (make-temporary-file "rackmac-ext~a" 'directory))
  (define (put! rel text) (make-directory* (path-only (build-path dir rel))) (display-to-file text (build-path dir rel)))
  (put! "zeta.rkt" "#lang racket/base\n")
  (put! "alpha.rkt" "#lang racket/base\n")
  (put! "early.rkt" "#lang racket/base\n(module load-order racket/base (provide priority) (define priority 10))\n")
  (put! "recovery/main.rkt"
        "#lang racket/base\n(module load-order racket/base (provide priority essential?) (define priority 500) (define essential? #t))\n")
  (put! "loose/helper.rkt" "#lang racket/base\n")
  (put! "compiled/x_rkt.zo" "")
  (check-equal? (scan-extensions dir)
                '(("recovery" "ext/recovery/main.rkt" 500 #t)
                  ("early.rkt" "ext/early.rkt" 10 #f)
                  ("alpha.rkt" "ext/alpha.rkt" 100 #f)
                  ("zeta.rkt" "ext/zeta.rkt" 100 #f)))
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

(test-case "no built-in is declared or instantiated in the app's registry before the loader runs"
  ;; compile-deps is a submodule nothing instantiates: requiring the app must not make a first instance of a
  ;; built-in, or the loader's would be the second.
  (define ns (make-base-empty-namespace))
  (namespace-attach-module (current-namespace) 'racket/gui/base ns)
  (parameterize ([current-namespace ns])
    (dynamic-require (build-path root "rackmac" "app.rkt") #f)
    (for ([e (in-list (scan-extensions (build-path root "rackmac" "ext")))])
      (check-false (module-declared? (simplify-path (build-path root "rackmac" (cadr e))) #f)
                   (format "~a is not in the app's registry" (cadr e))))))

;; ---- 4. the tests' helper --------------------------------------------------------------------------------------

(test-case "with-builtin-extensions loads through the real loader and unloads after"
  (clean!) (unload-all-extensions!)
  (with-builtin-extensions '(matters)
    (check-equal? (map extension-name (loaded-extensions)) '("matters.rkt"))
    (check-not-false (find-command 'show-matters))
    (check-equal? ((extension-ref (quote matters) (quote matter-field))) "matter"
                  "extension-ref reaches the loaded instance's exports"))
  (check-false (find-command 'show-matters) "unloaded after the body")
  (check-equal? (loaded-extensions) '())
  (check-exn #rx"asked for" (lambda () (with-builtin-extensions '(no-such-extension) (void)))))
