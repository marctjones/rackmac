#lang racket/base
;; What the person chooses from to say which language text of a .docx document is in (rackmac #1014). docx.rkt offers it to parts.
(require racket/contract/base racket/list "../rackmac-docx/languages.rkt" "../rackmac-kernel/main.rkt"
         (only-in "../rackmac-kernel/part/text.rkt" [document? text?] document-properties property-set->list))
(provide (contract-out
          ;; tag: as in 'word-language: such as "de-CH", or 'none for text whose spelling is not to be checked
          [struct word-language ([tag (or/c 'none string?)] [name string?])]
          [word-language-type any/c]))

(struct word-language (tag name)
  #:transparent
  #:methods gen:presentable
  [(define (present-title l) (word-language-name l))
   (define (present-text l) (word-language-name l))])

(define unchecked (word-language 'none "None: Do Not Check Spelling"))
(define all (for/list ([l (in-list languages)]) (word-language (first l) (second l))))
;; Those that the document has already come first, the one with the most text before the others.
(define (languages-for document)
  (define letters
    (for/fold ([h (hash)]) ([p (in-list (property-set->list (document-properties document)))] #:when (and (eq? (third p) 'word-language) (string? (fourth p))))
      (hash-update h (fourth p) (lambda (n) (+ n (- (second p) (first p)))) 0)))
  (define its (for/list ([tag (in-list (sort (hash-keys letters) > #:key (lambda (tag) (hash-ref letters tag))))]) (word-language tag (language-name tag))))
  (define names (map word-language-name its))
  (append its (filter (lambda (l) (not (member (word-language-name l) names))) all) (list unchecked)))

(define-presentation-type word-language
  #:contract word-language? #:noun "language" #:examples (list (word-language "de-CH" "German (Switzerland)"))
  #:candidates (lambda (ctx) (let ([v (context-value ctx)]) (if (text? v) (languages-for v) '())))
  #:doc "A language that text can be in, for checking its spelling.")
