#lang racket/base
;; Whether this is one of GitHub's own machines, where nobody sits at the screen. The tests in this folder open real windows and press real
;; keys, so they run there and nowhere else, whatever the system (rackmac #970).
(require racket/contract/base)
(provide (contract-out [on-github? (->* () ((-> string? (or/c #f string?))) boolean?)]))

(define (on-github? [variable getenv])
  (and (equal? (variable "GITHUB_ACTIONS") "true") (equal? (variable "RUNNER_ENVIRONMENT") "github-hosted")))

(module+ test
  (require rackunit)
  (define ((with . pairs) name) (cond [(assoc name pairs) => cdr] [else #f]))
  (check-true (on-github? (with '("GITHUB_ACTIONS" . "true") '("RUNNER_ENVIRONMENT" . "github-hosted"))))
  (check-false (on-github? (with)))
  (check-false (on-github? (with '("GITHUB_ACTIONS" . "true"))) "a runner of somebody's own is a computer that somebody uses")
  (check-false (on-github? (with '("GITHUB_ACTIONS" . "true") '("RUNNER_ENVIRONMENT" . "self-hosted")))))
