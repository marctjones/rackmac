#lang slideshow
;; Spike #425 limit probe: loads quickly, but drawing the slide never finishes. Expected: a `time`
;; failure from the drawing step (the drawer is the file's code and must be limited too).
;; pict's `dc` contract calls the drawer once while the slide is built (to check that it restores
;; the dc's state), so the loop starts only from the second call, which is the real rendering.
(define calls 0)
(slide (dc (lambda (dc x y)
             (set! calls (add1 calls))
             (when (> calls 1) (let loop () (loop))))
           100 100))
