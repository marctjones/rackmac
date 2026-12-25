#lang racket/base
;; As much of a text as is drawn where it is a label or a table's cell, which show no more of it than their room. Rally's library ends the
;; program when a line that is not wrapped has more than 32,767 glyphs (rally #504), so this goes when Rally has its fix (#1000). Text views
;; need no such care, and what is copied, searched and saved is the whole text.
(require racket/contract/base)
(provide (contract-out [label-text (-> string? string?)]))

(define most-letters 5000)
(define (label-text s) (if (> (string-length s) most-letters) (string-append (substring s 0 most-letters) "\u2026") s))
