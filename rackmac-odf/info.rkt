#lang info
;; OpenDocument's text documents, spreadsheets and presentations (docs/OPEN-DOCUMENT.md), in Racket alone. No Rally.
(define collection "rackmac-odf")
(define deps '("base" "rackmac-docx" "rackmac-flow" "rackmac-pptx" "rackmac-sheets" "rackmac-slides" "rackmac-svg"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Reads OpenDocument files (.odt, .ods, .odp) into the models of .docx, .xlsx and .pptx files, and saves changed texts and presentations")
(define pkg-authors '("marctjones"))
(define license 'MIT)
