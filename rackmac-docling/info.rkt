#lang info
;; Docling documents (docs/DOCLING.md), in Racket alone. No Rally.
(define collection "rackmac-docling")
(define deps '("base"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Reads Docling documents (the JSON that Docling saves) into a text with its formatting, and saves a changed text back into them")
(define pkg-authors '("marctjones"))
(define license 'MIT)
