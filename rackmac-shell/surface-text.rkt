#lang racket/base
;; The text of a surface that is a list of rows: what Copy puts on the clipboard, and the keys that find, copy and choose every row.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" list-view-rows list-view?)
         (only-in "../rally/rally/transfer.rkt" as-text clip set-clipboard!)
         (only-in "../rally/rally/element.rkt" element-descendants property rows-count rows-ref source-label source-row-item))
(provide (contract-out [shortcut-mod (-> symbol?)]
                       [copy-lines! (-> (listof string?) void?)]
                       [list-lines (-> list-view? (listof string?))]
                       [named-in (-> any/c string? any/c)]))

(define (shortcut-mod) (if (eq? (system-type) 'macosx) 'meta 'control))
(define (copy-lines! lines) (set-clipboard! (clip (as-text (string-join lines "\n")))))
(define (list-lines el)
  (define src (property el 'source))
  (define rows (list-view-rows el))
  (for/list ([i (in-range (rows-count rows))])
    (define label (source-label src (source-row-item (rows-ref rows i))))
    (if (string? label) label (format "~a" label))))
(define (named-in root name)
  (and root (findf (lambda (el) (equal? (property el 'name) name)) (element-descendants root))))
