#lang racket/base
;; racket/match for parts, without the form that needs phase-1 code, which a part does not have.
(require racket/match)
(provide (except-out (all-from-out racket/match) define-match-expander))
