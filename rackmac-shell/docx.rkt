#lang racket/base
;; `(require rackmac/docx)` in a part, which takes no grant: a .docx as bytes, to a text and its properties and back. Nothing here reads
;; or writes a file. What the properties are is at the top of rackmac-docx/text.rkt.
(require racket/contract/base "../rackmac-docx/main.rkt")
(provide
 (contract-out
  ;; The text and its settings, each (list from to key value); or, in words for the person, why the file cannot be shown.
  [read-docx (-> bytes? (or/c string? (cons/c string? list?)))]
  [plain-docx (-> string? bytes?)]))       ; a new document with these lines as its paragraphs

(define plain-docx plain-docx-bytes)
(define (read-docx bytes)
  (with-handlers ([exn:fail:user? (lambda (e) (sentence (exn-message e)))]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: a .docx was not read: ~a" (exn-message e))
                               "This file cannot be read. It is damaged, or it is not a Word document.")])
    (define t (docx->text (open-docx bytes)))
    (cons (word-text-string t) (word-text-settings t))))

;; Without the name of the procedure that Racket puts before a message.
(define (sentence message)
  (define s (regexp-replace #px"^[a-z][a-z>-]*: " message ""))
  (string-append (string-upcase (substring s 0 (min 1 (string-length s)))) (substring s (min 1 (string-length s))) (if (regexp-match? #rx"[.]$" s) "" ".")))
