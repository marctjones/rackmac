#lang racket/base
;; Files of Pages as a text with properties: those that a .docx document has (rackmac-docx/text.rkt), as rackmac-odf/as-word.rkt makes them. A page layout has no
;; text that runs through it: there, and after the text of any other document, come the text boxes, pictures and tables of each page, from its top to its bottom.
(require racket/contract/base racket/list racket/string "../rackmac-docx/objects.rkt" "../rackmac-docx/text-builder.rkt" "../rackmac-sheets/main.rkt"
         "drawn.rkt" "looks.rkt" "main.rkt" "storage.rkt" "tables.rkt" "words.rkt")
(provide (contract-out
          [check-pages (-> bytes? any)]                                        ; quick; exn:fail:user says for the person why it cannot be opened
          [pages->text (-> bytes? (cons/c string? (listof list?)))]            ; the settings, each (list from to key value); or exn:fail:user
          [empty-pages-bytes (-> bytes?)]))

(define most-cells 200000)
(define max-columns 200)
(define max-depth 8)                 ; of texts in shapes in texts
(define object-mark (string #\uFFFC))
(define page-mark (string #\page))
(define (pixels p) (/ (round (* 400/3 (inexact->exact p))) 100))
(define (check-pages bs) (check-iwork bs 'pages))

(define (properties-of letters)
  (define (its key) (let ([p (assq key letters)]) (and p (cdr p))))
  (filter cdr
          (list (cons 'bold (its 'bold)) (cons 'italic (its 'italic)) (cons 'underline (its 'underline)) (cons 'strike (its 'strike))
                (cons 'word-font (let ([f (its 'font)]) (and f (string->immutable-string f))))
                (cons 'word-size (inexact->exact (or (its 'size) 12)))
                (cons 'word-color (its 'color)) (cons 'word-highlight (its 'highlight)) (cons 'word-caps (its 'caps)) (cons 'word-position (its 'script)))))

(define (pages->text bs)
  (define k (open-iwork bs))
  (unless (eq? 'pages (iwork-program k)) (check-pages bs))
  (define root (iwork-root k))
  (define b (make-builder))
  (define pictures (make-pictures k))
  (define cells-left (make-purse most-cells))
  (define shared (message-in root 15))
  (define customs (custom-formats k (list (named-in k root 41) (named-in k shared 7) (named-in k shared 12))))
  (define footnote-count 0)

  (define (emit! s pairs)
    (define from (builder-at b))
    (write-text! b s)
    (put-all! b from (builder-at b) pairs))
  (define (end-line! pairs) (emit! "\n" pairs))
  (define (page-break!) (emit! page-mark '((word-break . page))) (end-line! '()))
  (define (object! what detail pairs) (emit! object-mark (cons (cons 'word-object (list what (what-label what) detail)) pairs)))

  ;; ---- paragraphs
  (define (storage! number depth)
    (define label-of (make-labeller k))
    (define paragraphs (storage-paragraphs k number))
    (for/fold ([before 'line]) ([p (in-list paragraphs)])
      (define ending (paragraph-ending p))
      ;; nothing stands between the end of a paragraph and that of its page or of the text
      (unless (and (null? (paragraph-pieces p)) (or (eq? ending 'page) (eq? ending 'end))) (paragraph! p label-of depth))
      (when (eq? ending 'page) (page-break!))
      ending)
    (void))
  (define (paragraph! p label-of depth)
    (define style (paragraph-style p))
    (define parts (style-parts k style 12))
    (define (number field) (said parts (lambda (m) (number-in m field))))
    (define (points field) (or (said parts (lambda (m) (float-in m field))) 0))
    (define outline (number 27))
    (define words? (for/or ([c (in-list (paragraph-pieces p))]) (regexp-match? #px"\\S" (piece-text c))))
    (define level (and words? outline (< outline 100) (not (eqv? 1 (number 28))) (min 6 (add1 outline))))
    (define-values (label indent first-in) (label-of p))
    (define line-from (builder-at b))
    (define first-line? #t)
    (define boxes '())
    (define (end! last? around)
      (define at (builder-at b))
      (when level (put! b line-from at 'heading level))
      (define (length key n) (cons key (and (positive? n) (pixels n))))
      (define in (if label indent (points 11)))
      (define first-one (if label first-in (- (points 7) (points 11))))
      (end-line!
       (append (properties-of (paragraph-letters p))
               (filter cdr
                       (list (cons 'align (case (number 1) [(1) 'end] [(2) 'center] [(3) 'justify] [else #f]))
                             (if label (cons 'indent-start (pixels (max 0 in))) (length 'indent-start in))
                             (length 'indent-end (abs (points 19)))
                             (cons 'indent-first (and first-line? (or label (not (zero? first-one))) (pixels first-one)))
                             (cons 'space-before (and first-line? (cdr (length #f (points 21)))))
                             (cons 'space-after (and last? (cdr (length #f (points 20)))))
                             (cons 'list-level (and first-line? label (add1 (paragraph-level p))))
                             (cons 'word-label (and first-line? label))
                             (cons 'word-shading (let ([m (for/first ([m (in-list parts)] #:when (or (has? m 6) (true-in? m 5))) m)]) (and m (has? m 6) (color-of (message-in m 6)))))
                             (cons 'word-break (and (not last?) 'line))))
               around))
      (set! first-line? #f)
      (set! line-from (builder-at b)))
    (when (and (yes? parts 14) (positive? (builder-at b))) (page-break!) (set! line-from (builder-at b)))
    (for ([c (in-list (paragraph-pieces p))])
      (define pairs (append (piece-around c) (properties-of (piece-letters c))))
      (define o (piece-object c))
      (cond
        [(pair? o)
         (set! footnote-count (add1 footnote-count))
         (object! 'footnote (list (string->immutable-string (or (third o) (number->string footnote-count))) (string->immutable-string (storage-words k (second o)))) pairs)]
        [o (set! boxes (append (attached! o pairs) boxes))]
        [else
         (for ([line (in-list (string-split (piece-text c) "\u2028" #:trim? #f))] [i (in-naturals)])
           (when (positive? i) (end! #f (piece-around c)))
           (emit! line pairs))]))
    (end! #t (if (pair? (paragraph-pieces p)) (filter (lambda (a) (memq (car a) '(inserted deleted))) (piece-around (last (paragraph-pieces p)))) '()))
    (for ([box (in-list (reverse boxes))]) (drawn! box depth)))

  ;; What is attached to a letter. What has lines of its own comes after the paragraph, and is given back.
  (define (attached! n pairs)
    (define m (object k n))
    (define d (reference-in m 1))
    (define what (object-type k d))
    (define contents (reference-in (message-in m 1) 1))        ; of an attached table of contents
    (cond
      [(eqv? contents-type (object-type k contents)) (list contents)]
      [(not what) (define s (or (string-in (message-in m 1) 1) (string-in m 3) "")) (emit! (plain-words s) pairs) '()]
      [(or (memv what (list table-type group-type)) (words-of-shape d)) (list d)]
      [else (picture! d pairs) '()]))
  (define (words-of-shape n) (and (eqv? shape-type (object-type k n)) (not (string=? "" (shape-words k n))) (shape-storage k (object k n))))
  (define (picture! n pairs)
    (define about (drawn-about k n))
    (define shown (picture-of k pictures n))
    (define what (cond [(eqv? image-type (object-type k n)) 'image] [(eqv? chart-type (object-type k n)) 'chart] [(memv (object-type k n) line-types) 'shape] [else 'embedded]))
    (object! what (and shown (list (string->immutable-string (car shown)) (side about drawn-width) (side about drawn-height) (drawn-words about) (cdr shown))) pairs))
  (define (side about get) (let ([n (get about)]) (and (> n 1/2) (pixels n))))

  ;; What stands by itself, on lines of its own.
  (define (drawn! n depth)
    (define type (object-type k n))
    (cond
      [(>= depth max-depth) (void)]
      [(eqv? type contents-type)
       (for ([e (in-list (map (lambda (e) (object k e)) (references-in (object k n) 3)))] #:when (string-in e 4))
         (emit! (plain-words (string-in e 4)) '())
         (emit! (format "\t~a" (number-in e 2 "")) '())
         (end-line! '()))]
      [(eqv? type table-type) (table! n)]
      [(eqv? type group-type) (for ([c (in-list (in-order k (references-in (object k n) 2)))]) (drawn! c (add1 depth)))]
      [(words-of-shape n) => (lambda (s) (storage! s (add1 depth)))]
      [(memv type line-types) (void)]                ; a line or a shape without words, for decoration
      [type (picture! n '()) (end-line! '())]))

  ;; ---- tables
  (define (table! n)
    (define s (table->sheet k n (table-name k n) customs cells-left '()))
    (define columns (min max-columns (sheet-columns s)))
    (define usual (table-letter-size k n))
    (define rows (if (zero? columns) 0 (min (sheet-rows s) (quotient most-cells columns))))
    (for ([r (in-range rows)])
      (define merges (merges-in (sheet-merges s) r 0 r (max 0 (sub1 columns))))
      (for ([c (in-range columns)])
        (define m (for/first ([m (in-list merges)] #:when (and (<= (merge-top m) r (merge-bottom m)) (<= (merge-left m) c (merge-right m)))) m))
        (define first-one? (or (not m) (and (= r (merge-top m)) (= c (merge-left m)))))
        (define its (and first-one? (cell-at s r c)))
        (define l (look-at s r c its))
        (define letters
          (filter cdr (list (cons 'bold (look-bold? l)) (cons 'italic (look-italic? l)) (cons 'underline (look-underline? l)) (cons 'strike (look-strike? l))
                            (cons 'word-size (inexact->exact (* usual (or (look-size l) 1)))) (cons 'word-color (look-color l)))))
        (define align (cons 'align (case (or (look-align l) (and its (real? (cell-value its)) 'end)) [(center) 'center] [(end) 'end] [else #f])))
        (define lines (if its (string-split (plain-words (cell-text s r c)) "\n" #:trim? #f) '("")))
        (for ([line (in-list lines)] [left (in-range (sub1 (length lines)) -1 -1)])
          (emit! line letters)
          (end-line!
           (append letters
                   (filter cdr (list align (cons 'ends (if (zero? left) 'cell 'cell-paragraph))))
                   (if (zero? left)
                       (filter cdr (list (cons 'column-span (and m first-one? (> (merge-right m) c) (- (min (merge-right m) (sub1 columns)) c -1)))
                                         (cons 'row-span (and m first-one? (> (merge-bottom m) r) (- (min (merge-bottom m) (sub1 rows)) r -1)))
                                         (cons 'fill (look-fill l))))
                       '())))))
      (end-line! '((ends . row))))
    (when (positive? rows)
      (define (width c) (/ (round (* 100 (/ 4/3 142/100) (hash-ref (sheet-widths s) c (sheet-width s)))) 100))
      (end-line! `((ends . table) (column-widths . ,(for/list ([c (in-range columns)]) (width c)))))))

  (storage! (reference-in root 4) 0)
  ;; what stands on the pages, by page
  (define on-pages (sort (messages-in (named-in k root 3) 1) < #:key (lambda (g) (number-in g 1 0))))
  (for/fold ([page #f]) ([g (in-list on-pages)])
    (define its (in-order k (remove-duplicates (append* (for/list ([field '(2 3 4)]) (filter values (map (lambda (e) (reference-in e 1)) (messages-in g field))))))))
    (define from (builder-at b))
    (when (and page (pair? its)) (page-break!))
    (define after (builder-at b))
    (for ([n (in-list its)]) (drawn! n 0))
    (or page (> (builder-at b) after)))
  (when (zero? (builder-at b)) (end-line! '()))
  (built b))

;; A file with nothing in it.
(define (empty-pages-bytes)
  (iwork-bytes (list (cons "Index/Document.iwa" (pack-objects '((1 10000 ((4 ((1 2))))) (2 2001 ((3 "")))))))))
