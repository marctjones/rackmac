#lang info
;; The .docx core (docs/RICH-DOCUMENTS-DESIGN.md §2): a pure-Racket sibling package beside
;; rackmac-markdown, so other programs can use it and its tests run headless. No gui-lib.
(define collection "rackmac-docx")
(define deps '("base"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Rackmac's Word (.docx) core: package, model, revisions and compare")
(define pkg-authors '("marctjones"))
(define license 'MIT)
(define test-omit-paths '("tests/corpus"))
