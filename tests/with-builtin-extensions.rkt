#lang racket/base
;; Loading built-in extensions in a test, through the real loader (EXT-LOADER; docs/EXT-LOADER-DESIGN.md §7.3).
;;
;;   (with-builtin-extensions '(matters tags) body ...)
;;   (extension-ref 'matters 'note-title)
;;
;; The body runs with those built-ins loaded as the app loads them (eval.rkt's load-builtin-extensions!: the public
;; API only, their own namespace, their registrations recorded); they are unloaded after it, however it exits. A
;; name is the extension's: 'matters for ext/matters.rkt, 'markdown-inline for ext/markdown-inline/main.rkt.
;; `extension-ref` reads an export from the extension's own instance.
;;
;; `(run-launch-handlers-of 'safety 'launch-enable)` runs the functions one loaded extension added to a launch point,
;; as main does (tests run no launch point): an F6 test calls it before unloading, so what the handler started is
;; counted and must go with the extension.
;;
;; A test never also requires the extension's module by path: that is a second instance, whose registries,
;; parameters and structs are not the loaded one's.
(require "../rackmac/eval.rkt" "../rackmac/owner.rkt" (only-in (submod "../rackmac/hook.rkt" for-tests) run-launch-handlers-of))
(provide with-builtin-extensions call-with-builtin-extensions extension-ref run-launch-handlers-of)

(define (call-with-builtin-extensions names thunk)
  (define exts '())
  (dynamic-wind
   (lambda ()
     (set! exts (load-builtin-extensions! #:only names))
     (unless (= (length exts) (length names))
       (for-each unload-extension! exts)
       (error 'with-builtin-extensions "asked for ~a, loaded ~a (a failure is in the Activity log)"
              names (map extension-name exts))))
   thunk
   (lambda () (for-each unload-extension! (reverse exts)))))

(define-syntax-rule (with-builtin-extensions names body ...)
  (call-with-builtin-extensions names (lambda () body ...)))

;; A helper, not a test: `raco test` and tools/sweep.rkt run this empty submodule instead of the module, so
;; the helper is not instantiated on its own (without tests/isolated-home.rkt, under RACKMAC_TEST).
(module test racket/base)
