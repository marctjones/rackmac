#lang rackmac/part
;; What spelling has to know of a .docx document's text (rackmac #1014): the language it is in, which words are deleted, and what is not the person's to correct.
(require racket/list rackmac/text)
(provide prose)

;; Of what overlaps from..to in a document: (list from to what) each, as the `prose` entries of rackmac/spelling are. The result of a field cannot be changed here, and comes from elsewhere.
(define (prose document from to)
  (define text (document-text document))
  (for*/list ([p (in-list (property-set-in (document-properties document) from to))]
              [what (in-value (case (third p)
                                [(word-language) (if (eq? (fourth p) 'none) 'other (fourth p))]
                                [(deleted) 'gone]
                                [(word-field word-object) 'other]
                                [(link) (and (address? (rope-ref-string text (first p) (second p))) 'other)]
                                [else #f]))]
              #:when what)
    (list (first p) (second p) what)))
;; Whether the words of a link are where it goes.
(define (address? words) (regexp-match? #px"^\\S*[./@]\\S+$" words))
