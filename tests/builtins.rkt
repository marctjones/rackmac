#lang racket/base
;; Every built-in extension, required statically (fast-path rule 6): a test that wants all of them instantiated as
;; plain modules requires this file; a test that wants them as extensions uses with-builtin-extensions.rkt (the
;; loader). Never both in one test file (tests/migration-test.rkt's rule 6 grep).
;;
;; Generated: the list is rackmac/ext/ when this file compiles (rackmac/builtin-extensions.rkt). raco make does not
;; notice a folder appear or go, so tools/move-feature.rkt deletes tests/compiled/builtins_rkt.* as it does eval's.
;; Instantiated with no extension current: what the built-ins register is the core's, never unloaded.
(require (only-in "../rackmac/builtin-extensions.rkt" require-builtin-extensions))
(require-builtin-extensions "../rackmac/ext")

;; A helper, not a test: `raco test` and tools/sweep.rkt run this empty submodule instead of the module, so
;; the helper is not instantiated on its own (without tests/isolated-home.rkt, under RACKMAC_TEST).
(module test racket/base)
