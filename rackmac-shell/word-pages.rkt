#lang racket/base
;; The pages of a .docx document for the view that shows them, as a paper-look (entries.rkt): paper, margins, headers and footers. docx.rkt offers it to parts.
;;
;; A view has one kind of paper for all of a text (rally #521), and a document can have a section on other paper. All of it is then shown on that of the section with the most
;; text, and the status line says so. This is worked out as the file is read, so typing never waits for it: what is typed can make another section the longest, and
;; that shows when the document is opened again.
(require racket/contract/base racket/list
         (only-in "../rackmac-docx/main.rkt" page-bottom page-height page-left page-right page-top page-width story-distance story-kind story-text story-type story-words word-text? word-text-settings word-text-string)
         (only-in "../rackmac-kernel/part/text.rkt" document-properties document-text make-document property-set->list rope-length string->rope)
         (only-in racket/string string-split) "edge-height.rkt" "entries.rkt" "word-places.rkt")
(provide (contract-out
          [note-pages! (-> bytes? word-text? void?)]          ; of a file that was noted (word-places.rkt), for as long as somebody has these very bytes
          [paper-sections-in (-> any/c list?)]                 ; its paper-sections, for print; '() when they cannot be told
          [pages-in (-> any/c (or/c #f paper-look?))]))       ; of a document; #f for one that is from no .docx file, or whose pages cannot be read

(define noted (make-weak-hasheq))      ; the file's bytes -> (cons look looks), one for the view and one for each section
(define (note-pages! bytes t)
  (define sections (sections-of-file bytes))
  (define-values (spacing space) (values (usual-spacing t) (paragraph-space-of-file bytes)))
  ;; the look of all of it and that of a section can have the same ones
  (define edges (make-hash))
  (define (edge story wide) (hash-ref! edges (cons story wide) (lambda () (edge-of story wide bytes))))
  (hash-set! noted bytes (cons (look-of t sections spacing space edge) (for/list ([s (in-list sections)]) (look-with s s spacing space #f edge)))))
(define (pages-in document) (let ([file (file-of document)]) (and file (car (hash-ref noted file '(#f))))))

;; What breaks there are is asked of the document as it is now, and their paper of the file. One that goes on on the same page is part of what is before it, and one on other paper cannot.
(define (paper-sections-in document)
  (define file (file-of document))
  (define looks (if file (cdr (hash-ref noted file '(#f))) '()))
  (define breaks
    (sort (for*/list ([p (in-list (property-set->list (document-properties document)))] #:when (eq? (third p) 'word-section) [at (in-range (first p) (second p))]) (cons (add1 at) (fourth p))) < #:key car))
  (define starts (if file (map word-section-starts-at (sections-of-file file)) '()))
  (cond
    [(or (null? looks) (not (andmap values looks)) (not (= (length looks) (add1 (length breaks))))) '()]
    [else
     (define end (rope-length (document-text document)))
     (define (same-paper? a b) (and (equal? (paper-look-width a) (paper-look-width b)) (equal? (paper-look-height a) (paper-look-height b)) (equal? (paper-look-margins a) (paper-look-margins b))))
     (reverse
      (for/fold ([made (list (paper-section 0 end 'next (first starts) (first looks)))]) ([b (in-list breaks)] [look (in-list (rest looks))] [number (in-list (rest starts))])
        (define before (first made))
        (if (or (>= (car b) end) (and (eq? (cdr b) 'continuous) (same-paper? look (paper-section-look before))))
            made
            (list* (paper-section (car b) end (case (cdr b) [(even-page) 'even] [(odd-page) 'odd] [else 'next]) number look)
                   (struct-copy paper-section before [to (car b)])
                   (rest made)))))]))

(define (pixels twips) (max 0 (/ twips 15)))
(define (look-of t sections spacing space edge)
  (cond
    [(null? sections) #f]
    [else
     (define which (min (longest t) (sub1 (length sections))))
     (define its (list-ref sections which))
     (define (same? s) (and (equal? (sides s) (sides its)) (equal? (words s) (words its))))
     (look-with (first sections) its spacing space (and (not (andmap same? sections)) (format "all shown as section ~a" (add1 which))) edge)]))
;; one: the section with the first page; its: the one with the others. #f for paper of no size.
(define (look-with one its spacing space note edge)
  (define p (word-section-page its))
  (define-values (width height) (values (pixels (page-width p)) (pixels (page-height p))))
  (define (on-first? s) (eq? (story-type s) 'first))
  (and (positive? width) (positive? height)
       (paper-look width height (map pixels (list (page-top p) (page-right p) (page-bottom p) (page-left p)))
                   spacing
                   (or (word-section-starts-at one) 1)
                   (word-section-first-page? one) (word-section-even-pages? its)
                   (for/list ([s (in-list (append (filter on-first? (word-section-stories one)) (filter-not on-first? (word-section-stories its))))])
                     (edge s (max 1 (pixels (- (page-width p) (page-left p) (page-right p))))))
                   note space)))

;; A header or a footer with the file that it is from, as a document has it (rackmac-parts/wordprocessor/file.rkt), so that the numbers of its lists are found.
(define (edge-of story wide bytes)
  (define t (story-text story))
  (define words (word-text-string t))
  (define settings (word-text-settings t))
  (page-edge (story-kind story) (story-type story)
             (make-document (string->rope words) (cons (list 0 (string-length words) 'word-file bytes) (map without-guides settings)))
             (for*/list ([s (in-list settings)] #:when (eq? (third s) 'word-field)
                         [name (in-value (string-downcase (first (append (string-split (fourth s)) '("")))))]
                         [which (in-value (cond [(string=? name "page") 'page] [(member name '("numpages" "sectionpages")) 'pages] [else #f]))] #:when which)
               (list (first s) (second s) which))
             (pixels (story-distance story)) (edge-height t wide)))
;; Rally shows a person who edits where the cells are of a table without lines, also in a header, which nobody edits there (rally #628). A line that is not seen is not shown so.
(define unseen (list 1/100 "#00000000"))
(define (without-guides s)
  (define (seen l) (if (eq? l 'none) unseen l))
  (case (third s)
    [(table-lines) (list (first s) (second s) (third s) (map seen (fourth s)))]
    [(cell-top cell-end cell-bottom cell-start) (list (first s) (second s) (third s) (seen (fourth s)))]
    [else s]))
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
