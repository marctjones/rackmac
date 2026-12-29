#lang racket/base
;; The pages of a .docx document for the view that shows them, as a paper-look (entries.rkt): paper, margins, headers and footers. docx.rkt offers it to parts.
;;
;; Each section has a paper-look of its own. It is worked out as the file is read, so typing never waits for it: a command that changes sections or pages makes a new file, which is read again.
(require racket/contract/base racket/list
         (only-in "../rackmac-docx/main.rkt" page-bottom page-height page-left page-right page-top page-width story-distance story-kind story-part story-text story-type word-text? word-text-settings word-text-string)
         (only-in "../rackmac-kernel/part/text.rkt" document-properties document-text make-document property-set->list rope-length string->rope)
         (only-in racket/string string-split) "entries.rkt" "word-places.rkt")
(provide (contract-out
          [note-pages! (-> bytes? word-text? void?)]          ; of a file that was noted (word-places.rkt), for as long as somebody has these very bytes
          [paper-sections-in (-> any/c list?)]                 ; its paper-sections, for print; '() when they cannot be told
          [pages-in (-> any/c (or/c #f paper-look?))]))       ; of a document; #f for one that is from no .docx file, or whose pages cannot be read

(define noted (make-weak-hasheq))      ; the file's bytes -> (cons look looks): that of all of it, which has the sections in it, and one for each section, for print
(define (note-pages! bytes t)
  (define sections (sections-of-file bytes))
  (define-values (spacing space) (values (usual-spacing t) (paragraph-space-of-file bytes)))
  ;; sections that go on with the headers of the one before have the same ones
  (define edges (make-hash))
  (define (edge story) (hash-ref! edges story (lambda () (edge-of story bytes))))
  (define looks (for/list ([s (in-list sections)]) (look-of s spacing space edge)))
  (hash-set! noted bytes (cons (whole-look looks (breaks-of (word-text-settings t))) looks)))
;; Where each section but the first starts, and how, as the text says it: (cons at how)
(define (breaks-of settings)
  (sort (for*/list ([s (in-list settings)] #:when (eq? (third s) 'word-section) [at (in-range (first s) (second s))]) (cons (add1 at) (fourth s))) < #:key car))
;; The first section's, with those of the others that start a page, by their number from 0 (rackmac-parts/wordprocessor/page-breaks.rkt). One that goes on on the same page is part of what is
;; before it, and one on other paper cannot. #f when the first has none; when those of the others cannot be told, all of the text is on the paper of the first.
(define (whole-look looks breaks)
  (cond
    [(or (null? looks) (not (first looks))) #f]
    [(and (andmap values looks) (= (length looks) (add1 (length breaks))))
     (define-values (sections _before)
       (for/fold ([sections (hash)] [before (first looks)]) ([look (in-list (rest looks))] [b (in-list breaks)] [number (in-naturals 1)])
         (if (goes-on? (cdr b) look before) (values sections before) (values (hash-set sections number look) look))))
     (struct-copy paper-look (first looks) [sections sections])]
    [else (first looks)]))
(define (goes-on? how look before)
  (and (eq? how 'continuous) (equal? (paper-look-width look) (paper-look-width before)) (equal? (paper-look-height look) (paper-look-height before)) (equal? (paper-look-margins look) (paper-look-margins before))))
(define (pages-in document) (let ([file (file-of document)]) (and file (let ([look (car (hash-ref noted file '(#f)))]) (and look (as-edited look (edges-of document)))))))

;; A header or a footer that was edited in the page is not in the file yet. 'word-edges on the last break, which is always there, has the text of each, by the name of its part: (cons string settings). Every
;; section with that part shows it, as in Word, and typing elsewhere gives the very same documents again.
(define edited-edges (make-ephemeron-hasheq))      ; such a pair -> page-edge as it was read -> as it is
(define edited-looks (make-ephemeron-hasheq))      ; a value of 'word-edges -> look as it was read -> as it is
(define (as-edited look edits)
  (define (edge e)
    (define its (hash-ref edits (page-edge-name e) #f))
    (if its (hash-ref! (hash-ref! edited-edges its make-weak-hasheq) e (lambda () (edge-with e (car its) (cdr its)))) e))
  (define (with-edits look)
    (struct-copy paper-look look [edges (map edge (paper-look-edges look))] [sections (for/hash ([(number its) (in-hash (paper-look-sections look))]) (values number (with-edits its)))]))
  (if (hash-empty? edits) look (hash-ref! (hash-ref! edited-looks edits make-weak-hasheq) look (lambda () (with-edits look)))))
;; The places for tabs go by how wide the text is, which is another thing in each section.
(define (edge-with e words settings)
  (define (paragraphs settings) (for/hash ([s (in-list settings)] #:when (memq (third s) '(word-paragraph word-fixed)) #:unless (eq? (fourth s) 'new)) (values (fourth s) (first s))))
  (define (tabs settings) (for*/hasheqv ([s (in-list settings)] #:when (eq? (third s) 'word-tabs) [at (in-range (first s) (second s))]) (values at (fourth s))))
  (define read (property-set->list (document-properties (page-edge-text e))))
  (define-values (was here) (values (paragraphs read) (paragraphs settings)))
  (define-values (its-tabs now-tabs) (values (tabs read) (tabs settings)))
  (define at-breaks
    (for/fold ([h now-tabs]) ([(id at) (in-hash here)] #:when (hash-has-key? was id))
      (define its (hash-ref its-tabs (hash-ref was id) #f))
      (if its (hash-set h at its) (hash-remove h at))))
  (define all (append (for/list ([(at its) (in-hash at-breaks)]) (list at (add1 at) 'word-tabs its)) (filter (lambda (s) (not (eq? (third s) 'word-tabs))) settings)))
  (define file (for/first ([s (in-list read)] #:when (eq? (third s) 'word-file)) (fourth s)))
  (struct-copy page-edge e [text (edge-document words all file)] [numbers (numbers-in all)]))

;; What breaks there are is asked of the document as it is now, and their paper of the file. One that goes on on the same page is part of what is before it, and one on other paper cannot.
(define (paper-sections-in document)
  (define file (file-of document))
  (define edits (edges-of document))
  (define looks (if file (map (lambda (look) (and look (as-edited look edits))) (cdr (hash-ref noted file '(#f)))) '()))
  (define breaks (breaks-of (property-set->list (document-properties document))))
  (define starts (if file (map word-section-starts-at (sections-of-file file)) '()))
  (cond
    [(or (null? looks) (not (andmap values looks)) (not (= (length looks) (add1 (length breaks))))) '()]
    [else
     (define end (rope-length (document-text document)))
     (reverse
      (for/fold ([made (list (paper-section 0 end 'next (first starts) (first looks)))]) ([b (in-list breaks)] [look (in-list (rest looks))] [number (in-list (rest starts))])
        (define before (first made))
        (if (or (>= (car b) end) (goes-on? (cdr b) look (paper-section-look before)))
            made
            (list* (paper-section (car b) end (case (cdr b) [(even-page) 'even] [(odd-page) 'odd] [else 'next]) number look)
                   (struct-copy paper-section before [to (car b)])
                   (rest made)))))]))

(define (pixels twips) (max 0 (/ twips 15)))
;; #f for paper of no size
(define (look-of s spacing space edge)
  (define p (word-section-page s))
  (define-values (width height) (values (pixels (page-width p)) (pixels (page-height p))))
  (and (positive? width) (positive? height)
       (paper-look width height (map pixels (list (page-top p) (page-right p) (page-bottom p) (page-left p)))
                   spacing (word-section-starts-at s) (word-section-first-page? s) (word-section-even-pages? s) (map edge (word-section-stories s)) space (hash))))

;; A header or a footer with the file that it is from, as a document has it (rackmac-parts/wordprocessor/file.rkt), so that the numbers of its lists are found.
(define (edge-of story bytes)
  (define t (story-text story))
  (define words (word-text-string t))
  (define settings (word-text-settings t))
  (page-edge (story-kind story) (story-type story) (edge-document words settings bytes) (numbers-in settings) (pixels (story-distance story)) (story-part story)))
(define (edge-document words settings bytes) (make-document (string->rope words) (cons (list 0 (string-length words) 'word-file bytes) settings)))
(define (numbers-in settings)
  (for*/list ([s (in-list settings)] #:when (eq? (third s) 'word-field)
              [name (in-value (string-downcase (first (append (string-split (fourth s)) '("")))))]
              [which (in-value (cond [(string=? name "page") 'page] [(member name '("numpages" "sectionpages")) 'pages] [else #f]))] #:when which)
    (list (first s) (second s) which)))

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
