#lang racket/base
;; A photo as it is to be seen. A camera may write one lying down and say beside it how to turn it (Exif, tag 274). Rackmac's own drawing goes by that, and other
;; programs that show a slide do not.
(require racket/contract/base (only-in "../rackmac-kernel/window.rkt" kernels-own) "elsewhere.rkt" "picture-change.rkt" (only-in "picture-head.rkt" jpeg-turn) "picture-made.rkt")
(provide
 (contract-out
  [picture-upright (-> bytes? (or/c string? bytes?))]))      ; the same bytes, or the photo written anew the right way up; it takes its time. A string says why not

(define picture-upright
  (kernels-own
   (lambda (bytes) (if (= (jpeg-turn bytes) 1) bytes (elsewhere 'write-picture #:parallel? #f (lambda () (changed-file bytes 'jpeg no-change)))))))
