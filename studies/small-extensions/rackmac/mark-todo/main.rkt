#lang rackmac/part
(require rackmac/editor rackmac/shell rackmac/text)
(define (marks record)
  (define words (rope->string (document-text (document-record-value record))))
  (list (decoration-set (for/list ([at (in-list (regexp-match-positions* #px"\\bTODO\\b" words))])
                          (style-range (car at) (cdr at) (text-style #:weight 'bold #:color 'danger))))))
(register! 'text-decorations 'todo marks #:scope (in-kind 'text))
