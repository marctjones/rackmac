#lang racket/base
;; Require this first in a test of the shell. Rackmac's folders, with the settings and the recovery copies, are then ones that are
;; deleted when the process ends, and Rally opens no window on the screen. First, because files.rkt asks where they are as it loads.
;; RACKMAC_TEST_PERSON: the folder to use instead, for a process that a test starts to be a run of the same person's.
(require "../../rally/tests/temp.rkt"
         (only-in "../../rally/rally-platform/rally/platform/paths.rkt" current-paths-backend make-test-paths-backend))
(provide person test-temp-dir)

(void (putenv "RALLY_HOST" "headless"))
(define person
  (let ([given (getenv "RACKMAC_TEST_PERSON")]) (if given (string->path given) (build-path test-temp-dir "person"))))
(void (current-paths-backend (make-test-paths-backend person)))
