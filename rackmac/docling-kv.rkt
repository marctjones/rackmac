#lang racket/base
;; A Docling key-value region or form (docs/DOCLING-MODE-DESIGN.md §11.6, #516), drawn as a list:
;; each key in bold at the margin, the values its links reach after it, one per line, indented, and the
;; cells no link reaches under "Other cells". A region with more than `collapse-above` keys starts
;; collapsed to one line that says how many keys and values it holds; a click opens or closes it.
;; Read-only: §3 has no rule for editing a graph.
;;
;; The page draws it as a replace unit (text-engine/docling-kinds.rkt 'dl-kv) over its text, open or
;; closed: keys and values, a tab between a key and its values, a line per key, so Find, Copy and Word
;; Count see every one.
(require racket/string)
(provide kv-plain-text collapse-above)

(define collapse-above 20)

;; entries: (cons key values) ...; loose: texts no link reaches.
(define (kv-plain-text entries loose)
  (define s (string-join (append (for/list ([e (in-list entries)]) (string-join (cons (car e) (cdr e)) "\t"))
                                 (if (null? loose) '() (list (string-join loose "\t"))))
                         "\n"))
  (if (string=? s "") " " s))
