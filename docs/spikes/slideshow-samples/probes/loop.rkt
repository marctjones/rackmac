#lang slideshow
;; Spike #425 limit probe: never finishes loading. Expected: a `time` failure.
(slide (t "never shown"))
(let loop () (loop))
