#lang racket/base
;; A drawing in any of the formats that are read here: SVG (reader.rkt), and Windows' .wmf and .emf (metafile.rkt).
(require racket/contract/base "drawing.rkt" "metafile.rkt" "reader.rkt" "tree.rkt")
(provide
 (contract-out
  [looks-like-drawing? (-> bytes? boolean?)]          ; from its beginning
  [drawing-ending (-> bytes? (or/c #f "svg" "emf" "wmf"))]        ; how the name of a file of it ends; #f when it is no such drawing
  [read-drawing (-> bytes? drawing?)]))               ; exn:fail:user says why it cannot be shown

(define (drawing-ending bs) (cond [(looks-like-metafile? bs) (if (regexp-match? #rx#"^\1\0\0\0" bs) "emf" "wmf")] [(looks-like-svg? bs) "svg"] [else #f]))
(define (looks-like-drawing? bs) (and (drawing-ending bs) #t))
(define (read-drawing bs) (if (looks-like-metafile? bs) (read-metafile bs) (read-svg bs)))
