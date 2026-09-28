#lang slideshow
;; Spike #425 probe: calls exit while loading. Expected: an `error` failure, worker still reports.
(slide (t "one"))
(exit 3)
