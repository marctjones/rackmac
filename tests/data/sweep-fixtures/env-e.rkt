#lang racket/base
;; Fixture for tests/sweep-tool-test.rkt: exits 0 only when the sweep marked the run as a test (RACKMAC_TEST, so
;; platform.rkt's config-dir refuses the real home when RACKMAC_HOME is unset) and as unfocused (RACKMAC_NO_FRONT).
(exit (if (and (equal? (getenv "RACKMAC_TEST") "1") (equal? (getenv "RACKMAC_NO_FRONT") "1")) 0 1))
