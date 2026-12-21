#lang racket/base
;; The slides extension (rackmac#740, #741): Markdown decks in pandoc's and Marp's conventions, shown,
;; presented and exported as PDF, on Rally. The deck is the note's text (owner decision D5); the
;; formats are rackmac-mdslides over the slide model, rackmac-slides.
(require "commands.rkt")
(module load-order racket/base (provide priority) (define priority 45))
