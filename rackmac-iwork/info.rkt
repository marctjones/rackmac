#lang info
;; Apple's Numbers, Pages and Keynote files (docs/IWORK.md), to read, in Racket alone. No Rally.
(define collection "rackmac-iwork")
(define deps '("base" "rackmac-docx" "rackmac-sheets" "rackmac-flow" "rackmac-slides" "rackmac-pptx"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Reads Apple's Numbers, Pages and Keynote files into the models of Excel, Word and PowerPoint files")
(define pkg-authors '("marctjones"))
(define license 'MIT)
