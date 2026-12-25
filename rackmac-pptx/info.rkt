#lang info
;; PowerPoint's .pptx as decks of rackmac-slides (docs/SLIDES.md), in Racket alone. No Rally.
(define collection "rackmac-pptx")
(define deps '("base" "rackmac-docx" "rackmac-flow" "rackmac-sheets" "rackmac-slides" "rackmac-svg"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Reads PowerPoint (.pptx) files as decks: slides, shapes, text with its look, tables, charts, pictures and notes, and changes their words and the order of the slides")
(define pkg-authors '("marctjones"))
(define license 'MIT)
