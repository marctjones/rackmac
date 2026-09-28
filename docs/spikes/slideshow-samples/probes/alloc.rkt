#lang slideshow
;; Spike #425 limit probe: allocates without bound. Expected: a `memory` failure.
(slide (t "never shown"))
(let loop ([acc '()]) (loop (cons (make-bytes 1000000 1) acc)))
