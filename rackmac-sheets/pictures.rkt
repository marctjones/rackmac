#lang racket/base
;; The pictures that lie on a sheet of an .xlsx file: their files, as they are in the package. Nothing is decoded here, and one that is only linked to is not fetched.
(require racket/contract/base racket/list racket/string "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" (only-in "../rackmac-svg/main.rkt" looks-like-drawing?))
(define picture/c (or/c bytes? string?))      ; the picture's file; or why it is not shown, in words for the person
(provide
 (contract-out
  ;; Gives a picture by the name of its part. book: the bytes of the whole workbook, with which its pictures are kept: they are asked for again after every change,
  ;; and are the same ones then.
  [picture-reader (-> bytes? office-file? (-> string? picture/c))]
  [picture-crop (-> x? (or/c #f (list/c real? real? real? real?)))]
  ;; The picture in a pic element and what it is said to show, or ""; #f when it is not in the file.
  [picture-in (-> x? hash? (-> string? picture/c) (or/c #f (cons/c picture/c string?)))]))

(define most-bytes (* 128 1024 1024))      ; of all pictures of a workbook, unpacked
(define books (make-weak-hasheq))          ; the workbook's bytes -> part -> its picture
(define (picture-reader book file)
  (define its (hash-ref! books book make-hash))
  (define (left) (- most-bytes (for/sum ([p (in-hash-values its)]) (if (bytes? p) (bytes-length p) 0))))
  (lambda (path) (hash-ref! its (part-key path) (lambda () (read-one file path (left))))))
(define (read-one file path left)
  (define found (with-handlers ([exn:fail:user? (lambda (_) 'large)]) (office-part file path left)))
  (cond [(eq? found 'large) "This picture is too large to be shown."]
        [(not found) "This picture is missing from the file."]
        [(shows? found) found]
        [else
         (define kind (cond [(regexp-match #rx"[.]([^./]+)$" path) => (lambda (m) (string-downcase (cadr m)))] [else #f]))
         (string-append "Rackmac cannot show " (if (member kind '("wmf" "emf" "wdp")) (format "pictures of the kind .~a" kind) "this kind of picture") ". It stays in the file.")]))
;; By how it begins, as its name may say something else.
(define (shows? bs) (or (regexp-match? #rx#"^(?:\211PNG|\377\330\377|GIF8|BM)" bs) (looks-like-drawing? bs)))

;; What the file cuts off a picture: at the left, the top, the right and the bottom, as parts of it, or #f for nothing.
(define (picture-crop e)
  (define said (first-named (first-named e "blipFill") "srcRect"))
  (define cuts (for/list ([side (in-list '(l t r b))]) (cut-off (and said (x-attr said side)))))
  (and (ormap positive? cuts) (< (+ (first cuts) (third cuts)) 0.99) (< (+ (second cuts) (fourth cuts)) 0.99) cuts))
;; In 1000ths of a percent, or as "12.5%". Less than nothing is a margin round the picture, which is left out.
(define (cut-off s)
  (define percent? (and s (regexp-match? #rx"%$" s)))
  (define n (and s (string->number (if percent? (substring s 0 (sub1 (string-length s))) s) 10)))
  (if (rational? n) (exact->inexact (max 0 (min 1 (/ n (if percent? 100 100000))))) 0.0))
(define (picture-in e relations read)
  (define blip (first-named (first-named e "blipFill") "blip"))
  (define r (hash-ref relations (or (and blip (x-attr blip 'r:embed)) "") #f))
  (define about (first-named (first-named e "nvPicPr") "cNvPr"))
  (and r (cons (read (cdr r)) (string-trim (or (and about (x-attr about 'descr)) "")))))
