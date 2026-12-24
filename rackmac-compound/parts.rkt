#lang racket/base
;; The numbers and words that a compound file is made of, and writing one.
(require racket/list)
(provide signature header-size entry-size mini-size in-header last-sector nothing u16 u32 utf-16->string write-compound)

(define signature (bytes #xD0 #xCF #x11 #xE0 #xA1 #xB1 #x1A #xE1))
(define header-size 512)
(define entry-size 128)
(define mini-size 64)
(define in-header 109)
(define last-sector #xFFFFFFFE)
(define nothing #xFFFFFFFF)

(define (u16 bs i) (integer-bytes->integer bs #f #f i (+ i 2)))
(define (u32 bs i) (integer-bytes->integer bs #f #f i (+ i 4)))
;; Half of a pair without its other half is shown as what cannot be read.
(define (utf-16->string bs [from 0] [to (bytes-length bs)])
  (define end (- to (remainder (- to from) 2)))
  (define out (open-output-string))
  (let loop ([i from])
    (when (< i end)
      (define c (u16 bs i))
      (define d (if (and (<= #xD800 c #xDBFF) (<= (+ i 4) end)) (u16 bs (+ i 2)) 0))
      (cond
        [(<= #xDC00 d #xDFFF) (write-char (integer->char (+ #x10000 (* 1024 (- c #xD800)) (- d #xDC00))) out) (loop (+ i 4))]
        [else (write-char (if (<= #xD800 c #xDFFF) #\uFFFD (integer->char c)) out) (loop (+ i 2))])))
  (get-output-string out))
(define (string->utf-16 s)
  (define out (open-output-bytes))
  (define (put! n) (write-bytes (le n 2) out))
  (for ([ch (in-string s)])
    (define c (char->integer ch))
    (cond [(< c #x10000) (put! c)]
          [else (put! (+ #xD800 (quotient (- c #x10000) 1024))) (put! (+ #xDC00 (remainder (- c #x10000) 1024)))]))
  (get-output-bytes out))
(define (le n size) (if (= size 2) (integer->integer-bytes n 2 #f #f) (integer->integer-bytes n size #f #f)))

;; ---- writing ----------------------------------------------------------------------------------------

(define sector 512)
(define cutoff 4096)
(define table-mark #xFFFFFFFD)
(define table-of-tables-mark #xFFFFFFFC)
(define (units n of) (quotient (+ n of -1) of))
(define (padded bs of) (bytes-append bs (make-bytes (- (* of (units (bytes-length bs) of)) (bytes-length bs)))))
(define (numbers l) (apply bytes-append (map (lambda (n) (le n 4)) l)))

;; An entry of the directory before it is known where its content stands.
(struct entry (name kind content [left #:mutable] [right #:mutable] [child #:mutable]) #:authentic)

(define (write-compound tree)
  (define entries '())      ; the newest first
  (define count 0)
  (define (add! e) (set! entries (cons e entries)) (begin0 count (set! count (add1 count))))
  ;; the names of a storage stand in a tree, shorter ones first, as programs look for them
  (define (add-all! items)
    (define in-order (sort items (lambda (a b) (let ([x (string-upcase (car a))] [y (string-upcase (car b))])
                                                 (or (< (string-length x) (string-length y)) (and (= (string-length x) (string-length y)) (string<? x y)))))))
    (let place ([items in-order])
      (cond
        [(null? items) nothing]
        [else
         (define-values (before others) (split-at items (quotient (length items) 2)))
         (define item (car others))
         (define e (entry (car item) (if (bytes? (cdr item)) 2 1) (if (bytes? (cdr item)) (cdr item) #"") nothing nothing nothing))
         (define id (add! e))
         (set-entry-left! e (place before))
         (set-entry-right! e (place (cdr others)))
         (unless (bytes? (cdr item)) (set-entry-child! e (add-all! (cdr item))))
         id])))
  (define root (entry "Root Entry" 5 #"" nothing nothing nothing))
  (add! root)
  (set-entry-child! root (add-all! tree))
  (define all (reverse entries))

  (define (small? e) (< 0 (bytes-length (entry-content e)) cutoff))
  (define minis (apply bytes-append (for/list ([e (in-list all)] #:when (small? e)) (padded (entry-content e) mini-size))))
  ;; Each run of units, one after another: the first of each, and the table's part for it.
  (define (chain first n) (append (range (add1 first) (+ first n)) (list last-sector)))
  (define mini-table
    (for/fold ([rows '()] [at 0] #:result (append* (reverse rows))) ([e (in-list all)] #:when (small? e))
      (define n (units (bytes-length (entry-content e)) mini-size))
      (values (cons (chain at n) rows) (+ at n))))
  (define mini-table-bytes (let ([bs (numbers mini-table)]) (bytes-append bs (make-bytes (- (* sector (units (bytes-length bs) sector)) (bytes-length bs)) 255))))

  (define directory-size (* sector (units (* entry-size (length all)) sector)))
  ;; What stands in the file in this order, and where each begins.
  (define large (for/list ([e (in-list all)] #:when (>= (bytes-length (entry-content e)) cutoff)) (cons e (bytes-length (entry-content e)))))
  (define runs (append large (list (cons 'minis (bytes-length minis)) (cons 'mini-table (bytes-length mini-table-bytes)) (cons 'directory directory-size))))
  (define-values (starts content-sectors)
    (for/fold ([starts '()] [at 0]) ([r (in-list runs)])
      (define n (units (cdr r) sector))
      (values (cons (cons (car r) (if (zero? n) last-sector at)) starts) (+ at n))))
  (define (start-of what) (cdr (assq what starts)))
  (define per (quotient sector 4))
  (define-values (tables tables-of-tables)
    (let loop ([t 1] [m 0])
      (define t* (units (+ content-sectors t m) per))
      (define m* (units (max 0 (- t* in-header)) (sub1 per)))
      (if (and (= t t*) (= m m*)) (values t m) (loop t* m*))))
  (define tables-at content-sectors)
  (define tables-of-tables-at (+ tables-at tables))
  (define table
    (append (append* (for/list ([r (in-list runs)] #:unless (zero? (cdr r))) (chain (start-of (car r)) (units (cdr r) sector))))
            (make-list tables table-mark) (make-list tables-of-tables table-of-tables-mark)))
  (define table-numbers (range tables-at (+ tables-at tables)))

  (define mini-starts      ; entry -> its first small sector
    (for/fold ([h (hasheq)] [at 0] #:result h) ([e (in-list all)] #:when (small? e))
      (values (hash-set h e at) (+ at (units (bytes-length (entry-content e)) mini-size)))))
  (define (entry-bytes e)
    (define name (let ([n (string->utf-16 (entry-name e))]) (subbytes n 0 (min 62 (bytes-length n)))))
    (define root? (eq? e root))
    (define long (if root? (bytes-length minis) (bytes-length (entry-content e))))
    (define start (cond [root? (start-of 'minis)] [(small? e) (hash-ref mini-starts e)] [(zero? long) (if (= (entry-kind e) 2) last-sector 0)] [else (start-of e)]))
    (bytes-append name (make-bytes (- 64 (bytes-length name))) (le (+ 2 (bytes-length name)) 2) (bytes (entry-kind e) 1)
                  (numbers (list (entry-left e) (entry-right e) (entry-child e))) (make-bytes 36) (numbers (list start long 0))))
  (define empty-entry (bytes-append (make-bytes 68) (numbers (list nothing nothing nothing)) (make-bytes 48)))
  (define directory (apply bytes-append (append (map entry-bytes all) (make-list (- (quotient directory-size entry-size) (length all)) empty-entry))))

  (define (filled l n) (append l (make-list (- n (length l)) nothing)))
  (define header
    (bytes-append signature (make-bytes 16) (le #x3E 2) (le 3 2) (le #xFFFE 2) (le 9 2) (le 6 2) (make-bytes 6)
                  (numbers (list 0 tables (start-of 'directory) 0 cutoff (start-of 'mini-table) (units (bytes-length mini-table-bytes) sector)
                                 (if (zero? tables-of-tables) last-sector tables-of-tables-at) tables-of-tables))
                  (numbers (filled (take table-numbers (min in-header tables)) in-header))))
  (define others (if (> tables in-header) (drop table-numbers in-header) '()))
  (define further
    (let loop ([left others] [k 0])
      (cond [(null? left) '()]
            [else
             (define n (min (sub1 per) (length left)))
             (cons (numbers (append (filled (take left n) (sub1 per)) (list (if (= (add1 k) tables-of-tables) last-sector (+ tables-of-tables-at k 1)))))
                   (loop (drop left n) (add1 k)))])))
  (apply bytes-append header
         (append (for/list ([l (in-list large)]) (padded (entry-content (car l)) sector))
                 (list (padded minis sector) mini-table-bytes directory (numbers (filled table (* per tables))))
                 further)))
