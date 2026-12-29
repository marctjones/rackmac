#lang racket/base
;; What was read of a presentation (slide-reading.rkt), for whoever shows it.
(require racket/contract/base)
(provide
 (contract-out
  ;; slides: a vector of them; texts, notes: their words. missing: a slide's id -> sentences for what does not show. pictures: name -> the bytes of a picture's file.
  [struct slides-read ([width real?] [height real?] [slides vector?] [texts vector?] [notes vector?] [missing hash?] [pictures hash?])]))
(struct slides-read (width height slides texts notes missing pictures))
