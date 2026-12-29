#lang rackmac/part
;; The language that text of a .docx document is in, which says how its spelling is checked (rackmac #1014). As in Word it is no tracked change that anybody has to answer.
(require racket/list rackmac/docx rackmac/shell rackmac/text "format.rkt" "typing.rkt")
(provide add-language-commands!)

(define (add-language-commands! here)
  (add-command! here 'wordprocessor-language "Lan&guage\u2026" "Says which language the selected words are in, or the whole document when none are selected. Their spelling is checked in that."
                language! #f 70 10 #:menu #f #:arguments (list (make-argument 'language word-language-type #:prompt "Language of the text"))))

;; The ends of paragraphs have it too, so that it is also that of what is typed in an empty one.
(define (language! ctx language)
  (define document (context-value ctx))
  (define-values (from to) (let ([s (context-selection ctx)]) (if (< (first s) (second s)) (values (first s) (second s)) (values 0 (rope-length (document-text document))))))
  (define stretches (whole-stretches document from to))
  (when (null? stretches) (error "That part of the document cannot be changed here."))
  (define tag (word-language-tag language))
  (define (so? s)
    (= (- (cdr s) (car s))
       (for/sum ([p (in-list (ranges-in document (car s) (cdr s) '(word-language)))] #:when (equal? (fourth p) tag)) (- (min (cdr s) (second p)) (max (car s) (first p))))))
  (define others (filter (lambda (s) (not (so? s))) stretches))
  (unless (null? others)
    (commit-structure! ctx "Language" (text-change document '() #:set (for/list ([s (in-list others)]) (list (car s) (cdr s) 'word-language tag))))))
