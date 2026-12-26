#lang racket/base
;; Require this before anything of Rackmac's: its folders are then in the one that RACKMAC_TEST_PERSON names, and what it asks the system to
;; open is only written down (system). As isolated.rkt says, the kernel's threads begin with what is set here, so it cannot be set later.
(require "only-on-github.rkt"
         (only-in "../../../rally/rally/platform/files.rkt" current-files-backend make-test-files-backend)
         (only-in "../../../rally/rally/platform/paths.rkt" current-paths-backend make-test-paths-backend))
(provide person system)
(define person (string->path (or (getenv "RACKMAC_TEST_PERSON") (error "RACKMAC_TEST_PERSON names no folder"))))
(void (current-paths-backend (make-test-paths-backend person)))
(define-values (stand-in system) (make-test-files-backend))
(void (current-files-backend stand-in))
