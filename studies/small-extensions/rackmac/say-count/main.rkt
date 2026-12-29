#lang rackmac/part
(require racket/string rackmac/shell)
(define-command (say-count ctx)
  "Says how many words are selected."
  (tell-person! (format "~a words" (length (string-split (selected-text ctx)))) #:level 'info))
