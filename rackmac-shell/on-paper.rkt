#lang racket/base
;; Whether a text is being laid out for paper now (printing.rkt), and which. An element in a text, such as a table of a note, asks for the view it is in and for the look of the text
;; there; on paper it is in no window, and both are what is said here. A page is drawn at once, so there such an element has to be ready without waiting for the loop.
(require racket/contract/base (only-in "../rackmac-kernel/main.rkt" view-id?))
(provide (contract-out
          [struct for-paper ([view view-id?] [look any/c])]       ; look: the text-look of the page (look.rkt)
          [current-paper (parameter/c (or/c #f for-paper?))]))
(struct for-paper (view look))
(define current-paper (make-parameter #f))
