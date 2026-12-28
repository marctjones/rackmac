#lang info
;; What a note works out from its own words (docs/OUTLINE-FORMAT.md, sections 9, 13 and 14): formulas under tables, and views. And a note as a Word document, and back, and what other programs copy as Markdown.
(define collection "rackmac-notes")
(define deps '("base" "rackmac-docx" "rackmac-markdown" "rackmac-sheets" "rally"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Formulas and views in Markdown notes, and notes as Word documents and back")
(define pkg-authors '("marctjones"))
(define license 'MIT)
