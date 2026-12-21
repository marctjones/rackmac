#lang info
;; Markdown slides (rackmac#741): a format library, GUI-free. Reads pandoc and Marp decks into the slide
;; model (rackmac-slides) through rackmac-markdown's parser; tests/format-layering-test.rkt holds its row.
(define collection "rackmac-mdslides")
(define deps '("base" "rackmac-markdown" "rackmac-flow" "rackmac-slides"))
(define build-deps '("rackunit-lib" "rackcheck-lib" "scribble-lib" "racket-doc"))
(define scribblings '(("scribblings/rackmac-mdslides.scrbl" ())))
(define pkg-desc "Markdown slide decks (pandoc and Marp conventions) as Rackmac slide decks")
(define pkg-authors '("marctjones"))
(define license 'MIT)
