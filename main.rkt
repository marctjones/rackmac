#lang racket/base
;; Run with:  racket main.rkt [file ...]
;; Puts this directory on the collection path so init files can (require rackmac/api) and
;; `#lang rackmac` resolves. This is the fallback for an uninstalled checkout; the installed app
;; (`raco pkg install ./rackmac-markdown ./rackmac`, #285) needs no patch and is launched with
;; `racket -l- rackmac/app`. The checkout goes first, ahead of any installed copy.
;; RACKMAC_NO_FRONT=1 opens the window without taking keyboard focus. RACKMAC_SMOKE=1 (rackmac/smoke.rkt) runs
;; on Rally's headless host unless RALLY_HOST names one, so the smoke's window is never on screen.
(require "rackmac/no-front.rkt")
(when (and (getenv "RACKMAC_SMOKE") (not (getenv "RALLY_HOST")))
  (void (putenv "RALLY_HOST" "headless")))
(define here
  (let-values ([(base name dir?)
                (split-path (resolved-module-path-name
                             (variable-reference->resolved-module-path (#%variable-reference))))])
    base))

(current-library-collection-paths (cons here (current-library-collection-paths)))

;; Never instantiated: it makes `raco make main.rkt` compile the app too, which is otherwise reached
;; only by the dynamic-require below (a stale rackmac/compiled/app_rkt.zo ran old code).
;; The built-in extensions are loaded through runtime paths, so they are named here too, until
;; EXT-LOADER's generated built-in list replaces this. tests/main-compile-deps-test.rkt fails
;; when a rackmac/ext/*.rkt is not named.
(module compile-deps racket/base
  (require (only-in "rackmac/app.rkt")
           (only-in "rackmac/ext/capture.rkt")
           (only-in "rackmac/ext/developer.rkt")
           (only-in "rackmac/ext/explain.rkt")
           (only-in "rackmac/ext/matters.rkt")
           (only-in "rackmac/ext/move-to.rkt")
           (only-in "rackmac/ext/note-fields.rkt")
           (only-in "rackmac/ext/tags.rkt")
           (only-in "rackmac/ext/tasks.rkt")
           (only-in "rackmac/ext/time-tracking.rkt")
           (only-in "rackmac/ext/today.rkt")))

((dynamic-require (build-path here "rackmac" "app.rkt") 'main)
 (vector->list (current-command-line-arguments)))
