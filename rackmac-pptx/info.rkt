#lang info
;; PowerPoint's .pptx as decks of rackmac-slides (docs/SLIDES.md), in Racket alone. No Rally.
(define collection "rackmac-pptx")
(define deps '("base" "rackmac-docx" "rackmac-flow" "rackmac-slides"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Reads PowerPoint (.pptx) files as decks: slides, shapes, text with its look, tables, pictures and notes")
(define pkg-authors '("marctjones"))
(define license 'MIT)
