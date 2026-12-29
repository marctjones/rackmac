#lang rackmac/part
(require racket/string)
(wrap-command! 'paste-text
  (lambda (next ctx document from to words)
    (next ctx document from to (string-replace words "\u00A0" " "))))
