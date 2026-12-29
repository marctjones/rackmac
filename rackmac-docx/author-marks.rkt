#lang racket/base
;; What the author of an Office file asks of others for the file as a whole, in the parts that Word, Excel and PowerPoint files have in common. None of it encrypts anything.
;; Word's own marks are in protection.rkt.
(require racket/contract/base racket/string "office-file.rkt" "xml.rkt")
(provide
 (contract-out
  [office-file-final? (-> office-file? boolean?)]      ; Mark as Final
  [marked-final string?] [asks-for-reading string?] [has-password string?]))      ; what the person is told

(define marked-final "Its author marked it as final.")
(define asks-for-reading "Its author recommends opening it read-only.")
(define has-password "Its author set a password for changing it.")

(define (office-file-final? f)
  (define root (office-tree f (or (relation-target (office-relations f "") "custom-properties") "docProps/custom.xml")))
  (for/or ([p (in-list (named root "property"))])
    (and (equal? (x-attr p 'name) "_MarkAsFinal") (regexp-match? #rx"^(true|1)$" (string-trim (x-text p))))))
