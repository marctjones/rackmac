#lang info
;; RTF files (docs/RTF.md), in Racket alone. No Rally.
(define collection "rackmac-rtf")
(define deps '("base" "rackmac-docx" "rackmac-svg"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Reads RTF files into .docx documents in memory, and writes what was changed back into them")
(define pkg-authors '("marctjones"))
(define license 'MIT)
