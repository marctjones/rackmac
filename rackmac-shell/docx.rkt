#lang racket/base
;; `(require rackmac/docx)` in a part, which takes no grant: a .docx as bytes, to a text and its properties and back. Nothing here reads
;; or writes a file. What the properties are is at the top of rackmac-docx/text.rkt.
(require racket/contract/base "../rackmac-docx/main.rkt" (only-in "../rally/draw.rkt" current-picture-limit draw-image-scaled! picture? read-picture render-picture)
         (only-in "../rackmac-kernel/window.rkt" kernels-own))
(provide
 (contract-out
  ;; The text and its settings, each (list from to key value); or, in words for the person, why the file cannot be shown.
  [read-docx (-> bytes? (or/c string? (cons/c string? list?)))]
  ;; The document of these bytes, or a new one for #f, with its text changed to this one; or, in words for the person, why it cannot be.
  [write-docx (-> (or/c #f bytes?) string? list? (or/c string? bytes?))]
  ;; The picture in these bytes, drawn anew at this size with so many pixels to a logical one, so that what is kept is no larger than what
  ;; shows. #f when it is in no format that Rally reads, is damaged or has more pixels than fit in memory.
  [picture-shown (-> bytes? (>/c 0) (>/c 0) (or/c 1 2) (or/c #f picture?))]
  ;; Of the styles and lists that a file has, by its bytes (rackmac-docx/looks.rkt says what each gives).
  [style-looks (-> bytes? list?)]
  [list-look (-> bytes? string? (integer-in 0 8) list?)]
  [list-kind (-> bytes? string? (integer-in 0 8) symbol?)]
  [bullets-of (-> bytes? string?)]
  [list-labels (-> bytes? list? (listof string?))]
  [new-docx (-> bytes?)]                   ; an empty document
  ;; The second document with what is different from the first as tracked changes of this author; or, in words for the person, why it cannot be made.
  [docx-compared (-> bytes? bytes? string? (or/c string? bytes?))]
  [time-stamp (-> string?)]))

(define (new-docx) (plain-docx-bytes ""))
;; Now, as Word writes it for a comment or a change: the time where the person is, though it ends as one of Greenwich would.
(define (time-stamp)
  (define d (seconds->date (current-seconds)))
  (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
  (string->immutable-string
   (format "~a-~a-~aT~a:~a:~aZ" (date-year d) (two (date-month d)) (two (date-day d)) (two (date-hour d)) (two (date-minute d)) (two (date-second d)))))

;; The definitions of a file are read once, for as long as somebody has its bytes.
(define definitions (make-weak-hasheq))
(define (definitions-of bytes)
  (or (hash-ref definitions bytes #f)
      (let ([d (docx-definitions (open-docx bytes))]) (hash-set! definitions bytes d) d)))
(define (style-looks bytes) (docx-style-looks (definitions-of bytes)))
(define (list-look bytes id level) (docx-list-look (definitions-of bytes) id level))
(define (list-kind bytes id level) (docx-list-kind (definitions-of bytes) id level))
(define (bullets-of bytes) (docx-bullets (definitions-of bytes)))
(define (list-labels bytes items) (docx-labels (definitions-of bytes) items))
(define (write-docx bytes text settings)
  (with-handlers ([exn:fail:user? exn-message]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: a .docx was not written: ~a" (exn-message e))
                               "This change cannot be saved in the Word document. Undo it, or save the text in another format.")])
    (docx->bytes (docx-with-text (open-docx (or bytes (new-docx))) (word-text text settings)))))
(define (read-docx bytes)
  (with-handlers ([exn:fail:user? (lambda (e) (sentence (exn-message e)))]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: a .docx was not read: ~a" (exn-message e))
                               "This file cannot be read. It is damaged, or it is not a Word document.")])
    (define t (docx->text (open-docx bytes)))
    (cons (word-text-string t) (word-text-settings t))))

;; Changes that either of them has tracked count as accepted.
(define (docx-compared earlier later author)
  (with-handlers ([exn:fail:user? (lambda (e) (sentence (exn-message e)))]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: two .docx were not compared: ~a" (exn-message e))
                               "These documents cannot be compared. One of them is damaged, or it is not a Word document.")])
    (docx->bytes (compare-docx earlier later #:author author #:date (time-stamp)))))

;; Without the name of the procedure that Racket puts before a message.
(define (sentence message)
  (define s (regexp-replace #px"^[a-z][a-z>-]*: " message ""))
  (string-append (string-upcase (substring s 0 (min 1 (string-length s)))) (substring s (min 1 (string-length s))) (if (regexp-match? #rx"[.]$" s) "" ".")))

(define most-pixels 40000000)      ; four bytes each while it is read
;; As the kernel, since a large photo takes more memory for a moment than a part has.
(define picture-shown
  (kernels-own
   (lambda (bytes width height scale)
     (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a picture was not read: ~a" (exn-message e)) #f)])
       (define whole (parameterize ([current-picture-limit most-pixels]) (read-picture bytes)))
       (and whole (render-picture width height #:scale scale (lambda (g) (draw-image-scaled! g whole 0 0 width height))))))))
