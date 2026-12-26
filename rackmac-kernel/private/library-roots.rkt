#lang racket/base
;; Where Racket's own libraries are: what a part's modules may ask about, and not read, when they start (compartment.rkt).
(provide library-folders)

(define (complete p) (simplify-path (path->complete-path p)))
(define (library-folders)
  (map complete (append (filter path? (current-library-collection-paths))
                        (filter complete-path? (filter path? (current-compiled-file-roots))))))
