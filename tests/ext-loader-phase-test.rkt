#lang racket/base
;; An extension whose source has no .zo compiles as it loads, and a require transformer in it (only-in,
;; prefix-in) resolves its core module at phase 1. The loader must still attach the app's instance of that module
;; (rackmac/eval.rkt's attach-target): before, the attach raised "source and destination namespace phases do not
;; match", every built-in failed to load from a checkout with stale compiled files, and the app on Rally opened a
;; Markdown file as plain text.
(require "headless-host.rkt")   ; first: no window system (Rally's headless host)
(require "isolated-home.rkt")
(require rackunit racket/file racket/runtime-path
         (only-in "../rackmac/eval.rkt" load-extension! unload-extension/dependents!))

(define-runtime-path root "..")
(current-library-collection-paths (cons (simplify-path root) (current-library-collection-paths)))

(define dir (make-temporary-file "rackmac-phase~a" 'directory))
(define (extension! name . lines)
  (define p (build-path dir (string-append name ".rkt")))
  (display-lines-to-file lines p #:exists 'truncate)
  p)

(test-case "an uncompiled extension that requires a core module through only-in and prefix-in loads"
  (define p (extension! "phase-only-in"
                        "#lang racket/base"
                        "(require (only-in rackmac/doc-style doc-style?) (prefix-in s: rackmac/doc-style))"
                        "(define ok (and doc-style? s:doc-style? #t))"))
  (check-false (directory-exists? (build-path dir "compiled")) "it compiles as it loads")
  (define e (load-extension! p #:builtin? #t))   ; doc-style is internal: a built-in's to require (rule 1)
  (check-not-false e "loaded, not failed")
  (when e (void (unload-extension/dependents! e))))

(test-case "nothing here loads racket/gui"
  (check-false (module-declared? 'racket/gui/base #f)))
