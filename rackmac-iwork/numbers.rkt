#lang racket/base
;; Files of Numbers as the sheets of rackmac-sheets. Each table is one: Numbers puts several of them on a sheet, beside pictures, charts and text, and that is
;; not how a table shows here. Nothing is worked out: a formula shows what Numbers had for it.
;;
;; A table is kept in tiles of 256 rows. A row is a run of bytes, with the place of each column's cell in it. Of a cell there are twelve bytes that say what
;; it is and what follows: its value, and the numbers of its text, styles and formats in lists that the table has.
(require racket/contract/base racket/list racket/string "../rackmac-sheets/main.rkt" "looks.rkt" "main.rkt" "words.rkt")
(provide (contract-out
          [check-numbers (-> bytes? any)]                                                     ; quick; exn:fail:user says for the person why it cannot be opened
          [read-numbers (->* (bytes?) (#:most-cells exact-positive-integer?) (listof sheet?))]
          [empty-numbers-bytes (-> bytes?)]))

(define-values (last-row last-column) (values 1048576 16384))
(define max-merges 50000)
(define max-text 200000000)      ; letters of all cells together
(define max-tables 2000)
(define table-type 6000)
(define (check-numbers bs) (check-iwork bs 'numbers))

;; As for an Excel file (rackmac-sheets/xlsx.rkt): Rackmac's font is wider than theirs and its lines are higher.
(define (width->pixels p) (max 16 (min 2000 (inexact->exact (round (* 1.42 p))))))
(define (height->pixels p) (max 10 (min 1000 (inexact->exact (round (* 1.3 p))))))

;; What may still be read of cells and letters.
(struct purse (cells letters) #:mutable)

(define (read-numbers bs #:most-cells [most 2000000])
  (define k (open-iwork bs))
  (unless (eq? 'numbers (iwork-program k)) (check-numbers bs))
  (define root (iwork-root k))
  (define left (purse most max-text))
  (define shared (message-in root 8))
  (define customs (custom-formats k (list (named-in k root 9) (named-in k shared 7) (named-in k shared 12))))
  (define tables
    (for*/list ([s (in-list (references-in root 1))])
      (define m (object k s))
      (define all (drawn-in k (references-in m 2)))
      (define-values (its others) (partition (lambda (n) (eqv? table-type (object-type k n))) all))
      (list (string-in m 1 "Sheet") its (beside k others))))
  (define names (make-hash))
  (define sheets
    (for*/list ([t (in-list tables)] [n (in-list (second t))] [_ (in-range 1)] #:when (< (hash-count names) max-tables))
      (define model (named-in k (object k n) 2))
      (define its (if (null? (cdr (second t))) (first t) (string-append (first t) " \u2013 " (string-in model 8 "Table"))))
      (define name (let loop ([name its] [i 2]) (if (hash-has-key? names name) (loop (format "~a ~a" its i) (add1 i)) name)))
      (hash-set! names name #t)
      (read-table k model name customs left (append (if (true-in? (object k n) 16) '("This is a pivot table, shown with the values that it had.") '()) (third t)))))
  (define bare (for/list ([t (in-list tables)] #:when (null? (second t))) (first t)))
  (cond [(null? sheets) (raise-user-error "This file has no tables. Its pictures, charts and text are not shown by Rackmac.")]
        [(null? bare) sheets]
        [else (define more (list (format "These sheets have no tables, and are not shown: ~a." (string-join bare ", "))))
              (for/list ([s (in-list sheets)]) (struct-copy sheet s [notes (append (sheet-notes s) more)]))]))

;; What is in groups too.
(define group-type 3008)
(define (drawn-in k numbers)
  (let loop ([numbers numbers] [depth 20])
    (append* (for/list ([n (in-list numbers)]) (if (and (eqv? group-type (object-type k n)) (positive? depth)) (loop (references-in (object k n) 2) (sub1 depth)) (list n))))))
(define (beside k others)
  (define types (remove-duplicates (map (lambda (n) (object-type k n)) others)))
  (define words (string-join (filter (lambda (s) (not (string=? s ""))) (for/list ([n (in-list others)] #:when (eqv? 2011 (object-type k n))) (shape-words k n))) " / "))
  (append (if (memv 5021 types) '("The charts beside this table are not shown.") '())
          (if (string=? words "") '() (list (string-append "The text beside this table says: " (if (> (string-length words) 600) (string-append (substring words 0 600) "\u2026") words))))
          (if (null? (remv* '(5021 2011) types)) '() '("The pictures and drawings beside this table are not shown."))))

(define (custom-formats k lists) (for*/hash ([m (in-list lists)] [p (in-list (map cons (pairs (messages-in m 1) (messages-in m 2)) (pairs (messages-in m 2) (messages-in m 1))))]) (values (uuid (car p)) (cdr p))))
(define (pairs a b) (take a (min (length a) (length b))))
(define (uuid m) (cons (number-in m 1) (number-in m 2)))

;; ---- a table ----------------------------------------------------------------------------------------

;; Its lists are long and few of their entries may be asked for, so each is made when it is.
(define (entries k store field)
  (define its (named-in k store field))
  (for*/hasheqv ([m (in-list (cons its (map (lambda (n) (object k n)) (references-in its 4))))] [e (in-list (messages-in m 3))] [key (in-value (number-in e 1))] #:when key)
    (values key e)))

(define (read-table k model name customs left notes)
  (define store (message-in model 4))
  (define-values (rows columns) (values (min last-row (number-in model 6 0)) (min last-column (number-in model 7 0))))
  (define-values (head-rows head-columns foot-rows) (values (number-in model 9 0) (number-in model 10 0) (number-in model 11 0)))
  (define-syntax-rule (once name field) (define name (let ([h #f]) (lambda (key) (unless h (set! h (entries k store field))) (hash-ref h key #f)))))
  (once text-of 4)
  (once style-of 5)
  (once format-of 22)
  (once rich-of 17)
  (define said '())
  (define (note! s) (unless (member s said) (set! said (cons s said))))

  ;; ---- looks. A cell has a style and a text style of its own, or those of its part of the table.
  (define usual-size (or (cdr (or (assq 'size (letters-of (style-parts k (reference-in model 24) 11))) '(size . 10.0))) 10.0))
  (define looks (make-hash))       ; look -> number
  (define by-number (make-hasheqv (list (cons 0 plain-look))))
  (hash-set! looks plain-look 0)
  (define made (make-hash))        ; (list style text-style code) -> number
  (define (look-number style text-style code)
    (hash-ref! made (list style text-style code)
               (lambda ()
                 (define cell-parts (style-parts k style 11))
                 (define letters (letters-of (style-parts k text-style 11)))
                 (define (its key) (let ([p (assq key letters)]) (and p (cdr p))))
                 (define fill (for/first ([p (in-list cell-parts)] #:when (has? p 1)) (let ([f (message-in p 1)]) (and (has? f 1) (color-of (message-in f 1))))))
                 (define l
                   (look (parse-number-format code) (and (its 'bold) #t) (and (its 'italic) #t) (and (its 'underline) #t) (and (its 'strike) #t)
                         (let ([s (its 'size)]) (and s (not (= s usual-size)) (max 0.3 (min 5.0 (/ s usual-size)))))
                         (let ([c (its 'color)]) (and c (not (string=? c "#000000")) c)) (and fill (not (string=? fill "#ffffff")) fill)
                         (case (for/or ([p (in-list (style-parts k text-style 12))]) (number-in p 1)) [(0) 'start] [(1) 'end] [(2) 'center] [else #f])
                         (case (for/or ([p (in-list cell-parts)]) (number-in p 8)) [(0) 'top] [(1) 'center] [else 'bottom])
                         (and (for/first ([p (in-list cell-parts)] #:when (has? p 3)) (true-in? p 3)) #t) '()))
                 (hash-ref! looks l (lambda () (define n (hash-count by-number)) (hash-set! by-number n l) n)))))
  (define (default-styles r c)
    (cond [(< r head-rows) (values 19 25)] [(>= r (- rows foot-rows)) (values 21 27)] [(< c head-columns) (values 20 26)] [else (values 18 24)]))
  (define fields->numbers (for/hasheqv ([f '(18 19 20 21 24 25 26 27)]) (values f (reference-in model f))))

  ;; ---- cells
  (define (cell-of bs at end r c)
    (define flags (integer-bytes->integer bs #f #f (+ at 8) (+ at 12)))
    ;; where each thing that it has stands, in the order of the flags
    (define places (make-vector 21 #f))
    (for/fold ([i (+ at 12)]) ([b 21] #:when (bitwise-bit-set? flags b))
      (define next (+ i (case b [(0) 16] [(1 2) 8] [else 4])))
      (when (<= next end) (vector-set! places b i))
      next)
    (define (id b) (let ([i (vector-ref places b)]) (and i (integer-bytes->integer bs #f #f i (+ i 4)))))
    (define (double b) (let ([i (vector-ref places b)]) (and i (let ([x (floating-point-bytes->real bs #f i (+ i 8))]) (and (< -1e300 x 1e300) x)))))
    (define number (cond [(vector-ref places 0) => (lambda (i) (decimal bs i))] [else (double 1)]))
    (define (words s) (charge! s) (and s (not (string=? s "")) (string->immutable-string s)))
    (define (charge! s) (when s (set-purse-letters! left (- (purse-letters left) (string-length s))) (when (negative? (purse-letters left)) (raise-user-error "This file has more text than Rackmac can show."))))
    (define kind (bytes-ref bs (add1 at)))
    (define value
      (case kind
        [(2 10) number]
        [(3) (let ([e (text-of (id 3))]) (words (and e (string-in e 3))))]
        [(5) (let ([s (double 2)]) (and s (+ 36892 (/ s 86400))))]                ; seconds since 2001 began
        [(6) (if (and number (not (zero? number))) 'TRUE 'FALSE)]
        [(7) (and number (/ number 86400))]
        [(8) '|#ERROR!|]
        [(9) (let ([e (rich-of (id 4))]) (words (and e (storage-words k (reference-in (named-in k e 9) 1)))))]
        [(0) #f]
        [else (note! "Some cells are of a kind that Rackmac does not know, and are empty here.") #f]))
    (when (id 9) (note! "Cells with formulas show the values that Numbers had for them. The formulas themselves are not shown."))
    (when (or (id 7) (id 8)) (note! "Colours that depend on values (conditional highlighting) are not shown."))
    (when (id 19) (note! "Comments on cells are not shown."))
    (define f (let ([e (format-of (case kind [(2) (or (id 13) (id 14) (id 15) (id 16))] [(10) (id 14)] [(5) (id 15)] [(7) (id 16)] [else #f]))]) (and e (message-in e 6))))
    (define code
      (cond [(not (real? value)) "General"]
            [f (number-code f (hash-ref customs (uuid (message-in f 41)) #f) value)]
            [else (case kind [(5) "yyyy-mm-dd"] [(7) "[h]:mm:ss"] [else "General"])]))
    (define-values (style text-style) (default-styles r c))
    (define (own n) (let ([e (and n (style-of n))]) (and e (reference-in e 4))))
    (define its-look (look-number (or (own (id 5)) (hash-ref fields->numbers style)) (or (own (id 6)) (hash-ref fields->numbers text-style)) code))
    (and (or value (look-fill (hash-ref by-number its-look))) (cell c value its-look #f)))

  (define tiles (message-in store 3))
  (define tile-size (max 1 (number-in tiles 2 256)))
  (define cut? #f)
  (define lines
    (for*/fold ([lines (hasheqv)]) ([t (in-list (messages-in tiles 1))] [tile (in-value (named-in k t 2))] [row (in-list (messages-in tile 5))])
      (define r (+ (* tile-size (number-in t 1 0)) (number-in row 1 0)))
      (define-values (bs offsets) (values (or (bytes-in row 6) #"") (or (bytes-in row 7) #"")))
      (define times (if (true-in? row 8) 4 1))
      (when (and (not (has? row 6)) (positive? (number-in row 2 0))) (raise-user-error "This file is from a Numbers of before 2017. Rackmac cannot read it: open it in Numbers and save it again."))
      (define cells
        (if (or (>= r rows) (hash-has-key? lines r) cut?)
            '()
            (for*/list ([c (in-range (min columns (quotient (bytes-length offsets) 2)))]
                        [at (in-value (* times (integer-bytes->integer offsets #t #f (* 2 c) (* 2 (add1 c)))))]
                        #:when (and (>= at 0) (<= (+ at 12) (bytes-length bs)))
                        #:do [(set-purse-cells! left (sub1 (purse-cells left))) (when (negative? (purse-cells left)) (set! cut? #t))]
                        #:unless cut?
                        [its (in-value (cell-of bs at (bytes-length bs) r c))] #:when its)
              its)))
      (if (null? cells) lines (hash-set lines r (line r (list->vector cells))))))
  (when cut? (note! "The table is too large to be shown whole. The file has all of it."))

  ;; ---- widths, heights, and what is hidden
  (define (headers buckets) (for*/list ([b (in-list buckets)] [h (in-list (messages-in b 2))] #:when (number-in h 1)) (list (number-in h 1) (float-in h 2 0.0) (positive? (number-in h 3 0)))))
  (define about-columns (filter (lambda (h) (< (car h) columns)) (headers (list (named-in k store 2)))))
  (define about-rows (filter (lambda (h) (< (car h) rows)) (headers (map (lambda (n) (object k n)) (references-in (message-in store 1) 2)))))
  (define (sizes about in-pixels) (for/hasheqv ([h (in-list about)] #:when (> (second h) 0)) (values (first h) (in-pixels (second h)))))
  (define (hidden about) (sort (remove-duplicates (for/list ([h (in-list about)] #:when (third h)) (first h))) <))
  (define merges (merged k store model rows columns))
  (when (> (length merges) max-merges) (note! "It has more merged cells than are shown."))
  (define s
    (sheet name (for/vector ([r (in-list (sort (hash-keys lines) <))]) (hash-ref lines r)) rows columns (for/vector ([i (hash-count by-number)]) (hash-ref by-number i)) (sizes about-columns width->pixels) (sizes about-rows height->pixels)
           (width->pixels (float-in model 17 98.0)) (height->pixels (float-in model 16 20.0)) (hasheqv) (hasheqv) rows columns
           (if (true-in? model 12) (min rows head-rows) 0) (if (true-in? model 13) (min columns head-columns) 0) (vector) (vector)
           (make-merges (if (> (length merges) max-merges) (take merges max-merges) merges)) #f (append (reverse said) notes) '() (hasheqv)))
  (without-columns (without-rows s (hidden about-rows)) (hidden about-columns)))

;; Sixteen bytes: 113 bits of digits, a power of ten, and the sign.
(define (decimal bs i)
  (define-values (b14 b15) (values (bytes-ref bs (+ i 14)) (bytes-ref bs (+ i 15))))
  (define digits (for/fold ([n (bitwise-and b14 1)]) ([j (in-range 13 -1 -1)]) (+ (* 256 n) (bytes-ref bs (+ i j)))))
  (define power (- (+ (* 128 (bitwise-and b15 127)) (quotient b14 2)) #x1820))
  (and (< -400 power 300)
       (let ([n (* digits (expt 10 power) (if (> b15 127) -1 1))]) (and (< (abs n) (expt 10 300)) (if (integer? n) n (exact->inexact n))))))

;; Kept as the ranges of formulas, or in a list by files of before.
(define (merged k store model rows columns)
  (define newer
    (for*/list ([f (in-list (messages-in (message-in (message-in model 47) 2) 3))] [n (in-list (messages-in (message-in (message-in f 2) 1) 1))] #:when (eqv? 67 (number-in n 1)))
      (define tract (message-in n 40))
      (define (ends field) (let* ([m (message-in tract field)] [from (number-in m 1)]) (cons from (number-in m 2 from))))
      (define-values (c r) (values (ends 3) (ends 4)))
      (and (car c) (car r) (list (car r) (car c) (cdr r) (cdr c)))))
  (define older
    (for/list ([m (in-list (messages-in (named-in k store 13) 1))])
      (define (packed m) (let ([b (message-fields m)]) (define p (assv 1 b)) (and p (bytes? (cdr p)) (= 4 (bytes-length (cdr p))) (let ([n (integer-bytes->integer (cdr p) #f #f)]) (cons (bitwise-and n #xFFFF) (quotient n #x10000))))))
      (define-values (from size) (values (packed (message-in m 1)) (packed (message-in m 2))))
      (and from size (list (car from) (cdr from) (+ (car from) (car size) -1) (+ (cdr from) (cdr size) -1)))))
  (define taken (make-hasheqv))       ; the ranges of each row, so that no two of them lie over each other
  (for/list ([m (in-list (remove-duplicates (filter values (append newer older))))]
             #:when (and (<= (first m) (third m)) (<= (second m) (fourth m)) (< (third m) rows) (< (fourth m) columns) (not (equal? (take m 2) (drop m 2)))
                         (for/and ([o (in-list (hash-ref taken (first m) '()))]) (or (< (fourth m) (car o)) (> (second m) (cdr o))))))
    (for ([r (in-range (first m) (add1 (min (third m) (+ 2000 (first m)))))]) (hash-update! taken r (lambda (all) (cons (cons (second m) (fourth m)) all)) '()))
    (merge (first m) (second m) (third m) (fourth m))))

;; A file with one empty table.
(define (empty-numbers-bytes)
  (define (ref n) `((1 ,n)))
  (iwork-bytes
   (list (cons "Index/Document.iwa"
               (pack-objects `((1 1 ((1 ,(ref 2))))
                               (2 2 ((1 "Sheet 1") (2 ,(ref 3))))
                               (3 ,table-type ((2 ,(ref 4))))
                               (4 6001 ((1 "1") (4 ()) (6 1) (7 1) (8 "Table 1")))))))))
