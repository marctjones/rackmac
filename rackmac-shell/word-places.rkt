#lang racket/base
;; What the person chooses from in a Word document: the headings and numbered paragraphs that a cross-reference can be to, and its defined terms. docx.rkt offers it to parts.
(require racket/contract/base racket/list racket/string
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-docx/main.rkt" defined-term-definitions defined-term-uses defined-term-words defined-terms docx-definitions docx-labels open-docx)
         (only-in "../rackmac-kernel/part/text.rkt" document-properties document-text property-set->list property-set-at rope->string [document? text?]))
(provide
 (contract-out
  [paragraph-numbers (-> any/c list?)]           ; (list at label suffix) for each paragraph that has a number or a bullet, by the place of its break, as they are now
  [definitions-of (-> bytes? any/c)]
  ;; at: the place of its break.
  [struct word-place ([at exact-nonnegative-integer?] [title string?])]
  [word-place-type any/c]
  ;; definitions, uses: places, (from . to) each.
  [struct word-term ([words string?] [definitions list?] [uses list?])]
  [word-term-type any/c]
  [terms-in (-> any/c (listof word-term?))]))      ; of a document

;; The definitions of a file are read once, for as long as somebody has its bytes.
(define definitions (make-weak-hasheq))
(define (definitions-of bytes)
  (or (hash-ref definitions bytes #f)
      (let ([d (docx-definitions (open-docx bytes))]) (hash-set! definitions bytes d) d)))

(define (paragraph-numbers document)
  (define properties (document-properties document))
  (define all (property-set->list properties))
  (define file (for/first ([p (in-list all)] #:when (eq? (third p) 'word-file)) (fourth p)))
  (define places
    (sort (for*/list ([p (in-list all)] #:when (eq? (third p) 'word-number)
                      [at (in-range (first p) (second p))]
                      #:unless (eq? (hash-ref (property-set-at properties at) 'word-break #f) 'line))
            (cons at (fourth p)))
          < #:key car))
  (if file
      (for/list ([p (in-list places)] [label (in-list (docx-labels (definitions-of file) (for/list ([p (in-list places)]) (list (second p) (third p)))))])
        (list (first p) label (fifth p)))
      '()))

(struct word-place (at title)
  #:transparent
  #:methods gen:presentable
  [(define (present-title p) (word-place-title p))
   (define (present-text p) (word-place-title p))])

;; Each paragraph that has a number, though no bullet, or is a heading, and can be changed, since a bookmark is put round it.
(define longest 90)
(define (places-in document)
  (define properties (document-properties document))
  (define text (rope->string (document-text document)))
  (define labels (for/hasheqv ([n (in-list (paragraph-numbers document))] #:when (regexp-match? #px"[[:alnum:]]" (second n)) #:unless (string=? (second n) "o")) (values (first n) (second n))))
  (for/fold ([found '()] [from 0] #:result (reverse found)) ([m (in-list (regexp-match-positions* #rx"\n" text))])
    (define at (car m))
    (define said (property-set-at properties at))
    (cond
      [(eq? (hash-ref said 'word-break #f) 'line) (values found from)]
      [else
       (define words (string-normalize-spaces (regexp-replace* #rx"[\uFFFC\f]" (substring text from at) " ")))
       (define label (hash-ref labels at #f))
       (define title (string-trim (string-append (or label "") " " (if (> (string-length words) longest) (string-append (substring words 0 longest) "\u2026") words))))
       (values (if (and (or label (hash-ref said 'word-outline #f)) (hash-ref said 'word-paragraph #f) (not (string=? words "")))
                   (cons (word-place at title) found)
                   found)
               (add1 at))])))

(define-presentation-type word-place
  #:contract word-place? #:noun "heading or numbered paragraph" #:examples (list (word-place 7 "1. Payment"))
  #:candidates (lambda (ctx) (let ([v (context-value ctx)]) (if (text? v) (places-in v) '())))
  #:doc "A heading or a numbered paragraph of the Word document in front.")

;; ---- defined terms ----------------------------------------------------------------------------------------

(struct word-term (words definitions uses)
  #:transparent
  #:methods gen:presentable
  [(define (present-title t)
     (define n (length (word-term-uses t)))
     (string-append "\u201C" (word-term-words t) "\u201D"
                    (if (> (length (word-term-definitions t)) 1) (format ", defined ~a times" (length (word-term-definitions t))) "")
                    (cond [(zero? n) ", not used"] [(= n 1) ", used once"] [else (format ", used ~a times" n)])))
   (define (present-text t) (word-term-words t))])

;; What is deleted as a tracked change defines and uses nothing.
(define (terms-in document)
  (define words (string-copy (rope->string (document-text document))))
  (for* ([p (in-list (property-set->list (document-properties document)))] #:when (eq? (third p) 'deleted) [i (in-range (first p) (second p))] #:unless (char=? (string-ref words i) #\newline))
    (string-set! words i #\u200B))
  (for/list ([t (in-list (defined-terms words))]) (word-term (defined-term-words t) (defined-term-definitions t) (defined-term-uses t))))

(define-presentation-type word-term
  #:contract word-term? #:noun "defined term" #:examples (list (word-term "Agreement" '((5 . 14)) '()))
  #:candidates (lambda (ctx) (let ([v (context-value ctx)]) (if (text? v) (sort (terms-in v) string-ci<? #:key word-term-words) '())))
  #:doc "A word or a name that the Word document in front defines.")
