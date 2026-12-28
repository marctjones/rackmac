#lang racket/base
;; What an OpenDocument file cuts off a picture, on a slide or a sheet.
(require racket/contract/base (only-in "../rackmac-svg/picture-size.rkt" picture-points) "styles.rkt")
(provide
 (contract-out
  ;; look: of its frame's style. bs: the picture's file. What is left out at the left, top, right and bottom, each a part of the whole, or #f for nothing. The file
  ;; says it in lengths, at the size that the picture has of its own. Less than nothing is a margin round the picture, which is left out.
  [picture-crop (-> hash? bytes? (or/c #f (list/c real? real? real? real?)))]))

(define (picture-crop look bs)
  (define clip (said look 'style:graphic-properties 'fo:clip))
  (define sides (and clip (regexp-match #px"^rect\\(([^,) ]+)[, ]+([^,) ]+)[, ]+([^,) ]+)[, ]+([^,) ]+)\\)$" clip)))
  (define cuts (and sides (for/list ([s (in-list (cdr sides))]) (max 0.0 (or (points s) 0.0)))))
  (define size (and cuts (ormap (lambda (v) (> v 0.01)) cuts) (picture-points bs)))
  (cond
    [size
     (define-values (top right bottom left) (apply values cuts))
     (define-values (wide high) (values (car size) (cdr size)))
     (and (< (/ (+ left right) wide) 0.99) (< (/ (+ top bottom) high) 0.99)
          (list (/ left wide) (/ top high) (/ right wide) (/ bottom high)))]
    [else #f]))
