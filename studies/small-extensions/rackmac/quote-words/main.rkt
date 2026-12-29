#lang rackmac/part
(define-command (quote-words ctx)
  "Puts quotation marks round the selected words."
  (replace-selection! ctx (string-append "“" (selected-text ctx) "”")))
