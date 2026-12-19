#lang racket/base
;; Run with:  racket main.rkt [file ...]
;; Puts this directory on the collection path so init files can (require rackmac/api) and
;; `#lang rackmac` resolves. This is the fallback for an uninstalled checkout; the installed app
;; (`raco pkg install ./rackmac-markdown ./rackmac`, #285) needs no patch and is launched with
;; `racket -l- rackmac/app`. The checkout goes first, ahead of any installed copy.
;; RACKMAC_NO_FRONT=1 opens the window without taking keyboard focus.
(require "rackmac/no-front.rkt")
(define here
  (let-values ([(base name dir?)
                (split-path (resolved-module-path-name
                             (variable-reference->resolved-module-path (#%variable-reference))))])
    base))

(current-library-collection-paths (cons here (current-library-collection-paths)))

;; Never instantiated: it makes `raco make main.rkt` compile the app too, which is otherwise reached
;; only by the dynamic-require below (a stale rackmac/compiled/app_rkt.zo ran old code).
(module compile-deps racket/base
  (require (only-in "rackmac/app.rkt")))

((dynamic-require (build-path here "rackmac" "app.rkt") 'main)
 (vector->list (current-command-line-arguments)))
