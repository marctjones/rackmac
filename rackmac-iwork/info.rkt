#lang info
;; Apple's Numbers, Pages and Keynote files (docs/IWORK.md), to read, in Racket alone. No Rally.
(define collection "rackmac-iwork")
(define deps '("base" "rackmac-docx" "rackmac-sheets"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Reads Apple's Numbers and Pages files into the models of Excel and Word files")
(define pkg-authors '("marctjones"))
(define license 'MIT)
