#lang rackmac/part
(require racket/string)
(define-command (as-steps ctx)
  "Puts a number before each selected line."
  (replace-selection! ctx
    (string-join (for/list ([line (in-list (string-split (selected-text ctx) "\n" #:trim? #f))] [n (in-naturals 1)])
                   (format "~a. ~a" n line))
                 "\n")))
