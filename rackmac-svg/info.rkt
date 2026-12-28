#lang info
;; Reads SVG, EMF and WMF drawings and TIFF pictures into plain steps to draw (docs/SVG.md), in Racket alone. No Rally.
(define collection "rackmac-svg")
(define deps '("base" "rackmac-docx"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Reads SVG, EMF, WMF and TIFF pictures into plain drawing steps")
(define pkg-authors '("marctjones"))
(define license 'MIT)
