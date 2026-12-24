#lang info
;; Rackmac's shipped parts (docs/REDESIGN.md §3.12). Each folder is a part, in `#lang rackmac/part`, which the kernel's loader
;; reads as data and compiles in the part's own compartment. So raco has nothing to compile here.
(define collection "rackmac-parts")
(define deps '("base"))
(define compile-omit-paths 'all)
(define test-omit-paths 'all)
(define pkg-desc "Rackmac's shipped parts: documents, undo and text")
(define pkg-authors '("marctjones"))
(define license 'MIT)
