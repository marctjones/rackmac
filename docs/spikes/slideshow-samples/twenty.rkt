#lang slideshow
;; Spike #425 timing sample: 20 slides of mixed content (text, items, an image, shapes).

(define (content-slide n)
  (case (modulo n 4)
    [(0) (slide #:title (format "Slide ~a: text" n)
                (para "A paragraph of ordinary prose, the kind a professional would put on a slide,"
                      "long enough to wrap over two or three lines at the default width.")
                (t "A single line under it"))]
    [(1) (slide #:title (format "Slide ~a: points" n)
                (item "First point")
                (subitem "with a detail")
                (item "Second point")
                (item "Third point"))]
    [(2) (slide #:title (format "Slide ~a: image" n)
                (bitmap "logo.png")
                (t "An image and a caption"))]
    [(3) (slide #:title (format "Slide ~a: two columns" n)
                (ht-append 60
                           (vl-append 10 (bt "Left") (item #:width 400 "one") (item #:width 400 "two"))
                           (vl-append 10 (bt "Right") (item #:width 400 "three") (item #:width 400 "four"))))]))

(for ([n (in-range 1 21)])
  (content-slide n))
