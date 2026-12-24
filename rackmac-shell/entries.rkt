#lang racket/base
;; What parts and the window tell each other in, as data: `(require rackmac/shell)` in a part, which takes no grant. Nothing here
;; requires Rally. A kind of entry that parts add to belongs here too: one that a part declared would go with that part.
(require racket/contract/base)
(provide
 (contract-out
  [struct candidate ([key exact-nonnegative-integer?] [title string?] [detail (or/c #f string?)])]
  [struct pick-request ([title string?] [prompt string?] [problem (or/c #f string?)] [candidates (listof candidate?)] [typed? boolean?])]
  [struct place
    ([view exact-positive-integer?] [path string?] [ranges (non-empty-listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]
     [main exact-nonnegative-integer?] [scroll any/c])]))

;; Something to pick. key: tells it from the others of the same request, and nothing more. detail: a few words beside it, or #f.
(struct candidate (key title detail) #:transparent)

;; What the service `picker` is asked. title: what is picked, for a heading. prompt: for the field that is typed in. problem: what was
;; wrong with the answer before, or #f. typed?: whether what is typed is an answer too, and not only a way to find a candidate.
(struct pick-request (title prompt problem candidates typed?) #:transparent)

;; What the service `session` is asked about: a file that is open in a view. ranges: what is selected, each from where to where;
;; main: which of them is the main one. scroll: how far down, as the view keeps it. Prefab, since the session is written as it is.
(struct place (view path ranges main scroll) #:prefab)
