#lang racket/base
;; What the person chooses from in a .docx document: the headings and numbered paragraphs that a cross-reference can be to, and its defined terms. docx.rkt offers it to parts.
(require racket/contract/base racket/list racket/string
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-docx/page-setup.rkt" page?) "late.rkt"
         (only-in "../rackmac-kernel/part/text.rkt" document-properties document-text property-set->list property-set-at rope-length rope->string [document? text?]))
(require-late "../rackmac-docx/main.rkt" docx-adds-spaces? docx-even-pages? docx-page-starts docx-pages docx-stories defined-term-definitions defined-term-uses defined-term-words defined-terms docx-definitions docx-labels docx?)
(provide
 (contract-out
  [paragraph-numbers (-> any/c list?)]           ; (list at label suffix) for each paragraph that has a number or a bullet, by the place of its break, as they are now
  ;; Keeps what a file says of its styles, lists and sections for as long as somebody has these very bytes. docx.rkt does it as it reads a file; no question reads one (#999).
  [note-file! (-> bytes? docx? void?)]
  [definitions-of (-> bytes? any/c)]             ; of bytes that were noted
  ;; What a file says of the pages of a section: the number that its first page has, or #f where they go on; its page, whether its first page has a header and footer of its own, whether even pages have, and its headers and footers (rackmac-docx/headers.rkt).
  [struct word-section ([page page?] [first-page? boolean?] [even-pages? boolean?] [stories list?] [starts-at (or/c #f exact-nonnegative-integer?)])]
  [sections-in (-> any/c (listof word-section?))]                 ; of a document. '() for one that is from no .docx file, or whose pages cannot be read
  [sections-of-file (-> bytes? (listof word-section?))]           ; of bytes that were noted
  [paragraph-space-of-file (-> bytes? (or/c 'both 'larger))]      ; what there is between two of its paragraphs: both their spaces, or the larger one
  [file-of (-> any/c (or/c #f bytes?))]                           ; the bytes that a document was read from
  [edges-of (-> any/c hash?)]                                     ; the headers and footers of a document that were edited since
  [section-at (-> any/c exact-nonnegative-integer? exact-nonnegative-integer?)]       ; which one a place is in
  ;; Its sides in twips, the short one first.
  [struct paper ([name string?] [size string?] [short exact-positive-integer?] [long exact-positive-integer?])]
  [papers (listof paper?)]
  [paper-type any/c]
  ;; at: the place of its break.
  [struct word-place ([at exact-nonnegative-integer?] [title string?])]
  [word-place-type any/c]
  ;; definitions, uses: places, (from . to) each.
  [struct word-term ([words string?] [definitions list?] [uses list?])]
  [word-term-type any/c]
  [terms-in (-> any/c (listof word-term?))]))      ; of a document

;; The definitions and sections of the files that were read. A question about a document, such as whether a command is of use, has a tenth of a second, and one that is
;; stopped would leave nothing for the next: so nothing is read here later.
(define noted (make-ephemeron-hasheq))
(define (note-file! bytes d) (hash-set! noted bytes (list (docx-definitions d) (sections-of d) (if (docx-adds-spaces? d) 'both 'larger))))
(define (noted-of bytes) (hash-ref noted bytes (lambda () (error "rackmac: this .docx file was not read with read-docx"))))
(define (definitions-of bytes) (first (noted-of bytes)))
(define (paragraph-space-of-file bytes) (third (noted-of bytes)))

(struct word-section (page first-page? even-pages? stories starts-at) #:transparent)
(define (sections-of d)
  ;; whatever is wrong with them, the document itself can be shown
  (with-handlers ([exn:fail:user? (lambda (_e) '())]
                  [exn:fail? (lambda (e) (log-warning "rackmac: the pages of a .docx were not read: ~a" (exn-message e)) '())])
    (define even? (docx-even-pages? d))
    (for/list ([page (in-list (docx-pages d))] [stories (in-list (docx-stories d))] [n (in-list (docx-page-starts d))]) (word-section page (car stories) even? (cdr stories) n))))
(define (file-of document)
  (define n (rope-length (document-text document)))
  (and (positive? n) (hash-ref (property-set-at (document-properties document) (sub1 n)) 'word-file #f)))
;; The headers and footers that were edited in the page since the file was read (word-pages.rkt).
(define (edges-of document)
  (define n (rope-length (document-text document)))
  (or (and (positive? n) (hash-ref (property-set-at (document-properties document) (sub1 n)) 'word-edges #f)) (hash)))
(define (sections-of-file bytes) (second (noted-of bytes)))
(define (sections-in document) (let ([file (file-of document)]) (if file (sections-of-file file) '())))
(define (section-at document place)
  (for/sum ([p (in-list (property-set->list (document-properties document)))] #:when (and (eq? (third p) 'word-section) (< (first p) place))) (- (min place (second p)) (first p))))

(struct paper (name size short long)
  #:transparent
  #:methods gen:presentable
  [(define (present-title p) (string-append (paper-name p) ", " (paper-size p)))
   (define (present-text p) (paper-name p))])
(define papers
  (list (paper "Letter" "8.5 \u00D7 11 in" 12240 15840) (paper "Legal" "8.5 \u00D7 14 in" 12240 20160) (paper "Tabloid" "11 \u00D7 17 in" 15840 24480)
        (paper "Executive" "7.25 \u00D7 10.5 in" 10440 15120) (paper "A4" "21 \u00D7 29.7 cm" 11906 16838) (paper "A3" "29.7 \u00D7 42 cm" 16838 23811) (paper "A5" "14.8 \u00D7 21 cm" 8391 11906)))
(define-presentation-type paper
  #:contract paper? #:noun "paper size" #:examples (list (first papers))
  #:candidates (lambda (_ctx) papers)
  #:doc "A size of paper.")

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
  #:doc "A heading or a numbered paragraph of the .docx document in front.")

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
  #:doc "A word or a name that the .docx document in front defines.")
