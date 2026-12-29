#lang racket/base
;; What the packaged application's program is made of (tools/package/main.rkt): it runs Rackmac from the files in the folder app beside it, which
;; has Racket's own libraries in collects. Nothing of Rackmac is in the program itself. A part is compiled against the kernel's modules by
;; their files' names, and a part in ordinary Racket may require any of Racket's libraries (rackmac #939).
(require ffi/unsafe racket/runtime-path)
(define-runtime-path app "app")
(module+ main
  (define folder (simplify-path (path->complete-path app)))
  (define (file . names) (apply build-path folder "rackmac-shell" names))
  (define program (path->complete-path (find-system-path 'run-file) (find-system-path 'orig-dir)))
  ;; Racket's libraries for TLS, where it comes with its own. Racket loads them later by their names alone, and the system then gives those that
  ;; are loaded already. libssl needs libcrypto, which the sorting puts before it.
  (for ([library (in-list (sort (directory-list (build-path folder "lib") #:build? #t) path<?))]) (ffi-lib library))
  (current-library-collection-links '(#f))
  (current-library-collection-paths (list (build-path folder "collects")))
  (use-compiled-file-check 'exists)   ; copying has changed the files' times
  (use-user-specific-search-paths #f)
  ;; a namespace of its own: in this one the names of Racket's libraries mean what is in the program
  (define fresh (make-empty-namespace))
  (namespace-attach-module (current-namespace) ''#%builtin fresh)   ; which has all that are Racket itself
  (current-namespace fresh)
  ;; what Claude Code starts to reach the Rackmac that runs (docs/CLAUDE-CODE.md): a program without a window, and no second Rackmac
  (define for-claude-code? (equal? (current-command-line-arguments) (vector (dynamic-require (file "program.rkt") 'mcp-argument))))
  ((dynamic-require (file "program.rkt") 'run-by!) program)
  (dynamic-require `(submod ,(file (if for-claude-code? "mcp.rkt" "main.rkt")) main) #f))
