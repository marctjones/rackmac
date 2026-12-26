#lang info
;; Old Office files (docs/OLD-OFFICE.md): each read into the format that took its place. No Rally.
(define collection "rackmac-old-office")
(define deps '("base" "rackmac-compound" "rackmac-docx" "rackmac-sheets" "rackmac-flow" "rackmac-slides" "rackmac-pptx" "rackmac-svg"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Reads Office files from before 2007 (.doc, .xls, .ppt) as the formats of today")
(define pkg-authors '("marctjones"))
(define license 'MIT)
