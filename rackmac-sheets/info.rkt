#lang info
;; Tables from files (docs/SHEETS.md): CSV and Excel's .xlsx as sheets of cells, in Racket alone. No Rally.
(define collection "rackmac-sheets")
(define deps '("base" "rackmac-docx" "rackmac-svg"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Reads CSV and .xlsx files as sheets: cells, number formats, looks, widths and merged ranges")
(define pkg-authors '("marctjones"))
(define license 'MIT)
