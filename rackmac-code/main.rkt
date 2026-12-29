#lang racket/base
;; The parts of a program's text that are shown in a colour (rackmac #904): (code-spans 'python text). It looks at words and quotes and knows no grammar, so
;; a text that is only half typed, or no program at all, has its spans too, and nothing here fails on it.
(require racket/contract/base "languages.rkt" "marks.rkt" "racket.rkt" "scan.rkt" "yaml.rkt")
(provide
 code-languages language-title language-files language-of-name language-of-word
 (contract-out
  ;; In order, none over another. kind: 'comment, 'string, 'constant (a number, or a value such as true), 'keyword, or 'name (of what is set or described: a key, a property).
  [code-spans (-> language/c string? (listof span/c))]))

(define span/c (list/c exact-nonnegative-integer? exact-nonnegative-integer? (or/c 'comment 'string 'constant 'keyword 'name)))
(define spans
  (hasheq 'racket racket-spans
          'python python-spans
          'json json-spans
          'yaml yaml-spans
          'shell shell-spans
          'sql sql-spans
          'html html-spans
          'css css-spans
          'javascript javascript-spans))
(define (code-spans name text) (merged ((hash-ref spans name) text)))
