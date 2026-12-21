#lang racket/base
;; Search Library where libsqlite3 has no FTS5, as Racket's own on Windows (3.36, built with FTS3 and FTS4 only;
;; #627: search found nothing there). The same checks as tests/lib-search-test.rkt, against an index made with
;; RACKMAC_LIBRARY_NO_FTS=5, which uses FTS4.
(void (putenv "RACKMAC_LIBRARY_NO_FTS" "5"))
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require racket/runtime-path rackunit
         (only-in "../rackmac/ext/library/index.rkt" open-library-index close-library-index library-index-fts?))
(define-runtime-path the-checks "lib-search-test.rkt")
(dynamic-require the-checks #f)
(test-case "an index made here uses FTS4"
  (define idx (open-library-index 'memory))
  (check-eq? (library-index-fts? idx) 'fts4)
  (close-library-index idx))
