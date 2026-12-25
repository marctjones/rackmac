#lang info
;; PDF files as another program reads them (docs/PDF.md): what is said to that program, what is taken from it, and the words of a page. No Rally, and no reader of PDF.
(define collection "rackmac-pdf")
(define deps '("base"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Talks to a program that reads PDF files, kept apart: pages as pixels, their words with places, links and the outline")
(define pkg-authors '("marctjones"))
(define license 'MIT)
