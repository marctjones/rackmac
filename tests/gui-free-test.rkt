#lang racket/base
;; Rackmac with racket/gui never loaded (#793: no racket/gui, no fallback). Every module of the app
;; (main.rkt, rackmac/ and its extensions) and every tool has no require chain to racket/gui/base or
;; mred; a module that gains one fails with the chain. New modules are covered without an edit here.
(require rackunit racket/file racket/path racket/runtime-path "../tools/gui-free.rkt")

(define-runtime-path root "..")

(define (rkt-files dir)
  (sort (for/list ([p (in-directory (build-path root dir)
                                    (lambda (d) (not (member (path->string (file-name-from-path d)) '("compiled")))))]
                   #:when (regexp-match? #rx"[.]rkt$" (path->string p)))
          (path->string (find-relative-path (simplify-path root) (simplify-path p))))
        string<?))

(define app-modules
  (append '("main.rkt")
          (rkt-files "rackmac")
          ;; tools/module-map.rkt needs drracket-tool-lib (check-syntax), which the app does not depend on
          (remove "tools/module-map.rkt"
                  (filter (lambda (f) (regexp-match? #rx"^tools/[^/]+[.]rkt$" f)) (rkt-files "tools")))))

(for ([m (in-list app-modules)])
  (test-case m
    (check-false (gui-chain (build-path root m)) m)))

;; The check itself finds a known chain, so an empty walk can't pass silently (only where racket/gui is
;; installed: nothing of Rackmac needs it).
(when (with-handlers ([exn:fail? (lambda (_) #f)]) (collection-file-path "base.rkt" "racket" "gui"))
  (test-case "the walk finds racket/gui through a module that requires it"
    (define dir (make-temporary-directory))
    (define f (build-path dir "reaches-gui.rkt"))
    (with-output-to-file f (lambda () (write-string "#lang racket/base\n(require racket/gui/base)\n")))
    (check-pred pair? (gui-chain f))
    (delete-directory/files dir)))
