#lang racket/base
;; The pages of a .docx document for the view that shows them, as a paper-look (entries.rkt): paper, margins, headers and footers. docx.rkt offers it to parts.
;;
;; A view has one kind of paper for all of a text (rally #521), and a document can have a section on other paper. All of it is then shown on that of the section with the most
;; text, and the status line says so. This is worked out as the file is read, so typing never waits for it: what is typed can make another section the longest, and
;; that shows when the document is opened again.
(require racket/contract/base racket/list
         (only-in "../rackmac-docx/main.rkt" page-bottom page-height page-left page-right page-top page-width story-kind story-lines story-type story-words word-text? word-text-settings word-text-string)
         "entries.rkt" "word-places.rkt")
(provide (contract-out
          [note-pages! (-> bytes? word-text? void?)]          ; of a file that was noted (word-places.rkt), for as long as somebody has these very bytes
          [pages-in (-> any/c (or/c #f paper-look?))]))       ; of a document; #f for one that is from no .docx file, or whose pages cannot be read

(define noted (make-weak-hasheq))
(define (note-pages! bytes t) (hash-set! noted bytes (look-of t (sections-of-file bytes) (paragraph-space-of-file bytes))))
(define (pages-in document) (let ([file (file-of document)]) (and file (hash-ref noted file #f))))

(define (pixels twips) (max 0 (/ twips 15)))
(define (look-of t sections space)
  (cond
    [(null? sections) #f]
    [else
     (define which (min (longest t) (sub1 (length sections))))
     (define-values (one its) (values (first sections) (list-ref sections which)))
     (define p (word-section-page its))
     (define-values (width height) (values (pixels (page-width p)) (pixels (page-height p))))
     (define (on-first? s) (eq? (story-type s) 'first))
     (define (same? s) (and (equal? (sides s) (sides its)) (equal? (words s) (words its))))
     (and (positive? width) (positive? height)
          (paper-look width height (map pixels (list (page-top p) (page-right p) (page-bottom p) (page-left p)))
                      (usual-spacing t)
                      (or (word-section-starts-at one) 1)
                      (word-section-first-page? one) (word-section-even-pages? its)
                      (for/list ([s (in-list (append (filter on-first? (word-section-stories one)) (filter-not on-first? (word-section-stories its))))])
                        (page-edge (story-kind s) (story-type s) (story-lines s)))
                      (and (not (andmap same? sections)) (format "all shown as section ~a" (add1 which))) space))]))
(define (sides s) (let ([p (word-section-page s)]) (list (page-width p) (page-height p) (page-top p) (page-bottom p) (page-left p) (page-right p))))
(define (words s) (for/list ([o (in-list (word-section-stories s))] #:unless (eq? (story-type o) 'first)) (list (story-kind o) (story-type o) (story-words o))))

;; The section with the most text, from 0.
(define (longest t)
  (define ends (for*/list ([s (in-list (word-text-settings t))] #:when (eq? (third s) 'word-section) [at (in-range (first s) (second s))]) (add1 at)))
  (define lengths (for/list ([from (in-list (cons 0 ends))] [to (in-list (append ends (list (string-length (word-text-string t)))))]) (- to from)))
  (index-of lengths (apply max lengths)))

;; The line spacing of the text view, which a paragraph has until its own is known, as one that was just begun: the one that most of the text has. A value of "auto" is in 240ths of a line.
;; "exact" and "atLeast" are in twips, and a line of letters without more space takes about 1.2 of their size.
(define (usual-spacing t)
  (define words (word-text-string t))
  (define (at-breaks key)
    (for*/hasheqv ([s (in-list (word-text-settings t))] #:when (eq? (third s) key) [at (in-range (first s) (second s))] #:when (char=? (string-ref words at) #\newline)) (values at (fourth s))))
  (define-values (spacings sizes) (values (at-breaks 'word-line-spacing) (at-breaks 'word-size)))
  (define (lines-of said at)
    (cond [(not said) 1] [(equal? (second said) "auto") (/ (first said) 240)] [else (max 1 (/ (first said) 20 (* 6/5 (hash-ref sizes at 10))))]))
  (define counts
    (for/fold ([h (hash 1 1)]) ([m (in-list (regexp-match-positions* #rx"[^\n]*\n" words))])
      (define at (sub1 (cdr m)))
      (hash-update h (lines-of (hash-ref spacings at #f) at) (lambda (n) (+ n (- (cdr m) (car m)))) 0)))
  (max 1 (min 3 (car (argmax cdr (hash->list counts))))))
