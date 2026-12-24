#lang racket/base
;; What parts and the window tell each other in, as data: `(require rackmac/shell)` in a part, which takes no grant. Nothing here
;; requires Rally. A kind of entry that parts add to belongs here too: one that a part declared would go with that part.
(require racket/contract/base)
(provide
 (contract-out
  [struct candidate ([key exact-nonnegative-integer?] [title string?] [detail (or/c #f string?)])]
  [struct pick-request ([title string?] [prompt string?] [problem (or/c #f string?)] [candidates (listof candidate?)] [typed? boolean?])]))

;; Something to pick. key: tells it from the others of the same request, and nothing more. detail: a few words beside it, or #f.
(struct candidate (key title detail) #:transparent)

;; What the service `picker` is asked. title: what is picked, for a heading. prompt: for the field that is typed in. problem: what was
;; wrong with the answer before, or #f. typed?: whether what is typed is an answer too, and not only a way to find a candidate.
(struct pick-request (title prompt problem candidates typed?) #:transparent)
