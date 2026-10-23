#lang racket/base
;; Shared by tests/table-model-test.rkt and tests/table-ops-test.rkt: small tables built the way a reader
;; builds one (lazy rows over a source text, with a toy parser that splits a row on commas and keeps each
;; cell's token), and random tables for the property tests. Pure; no GUI.
(require racket/list racket/string "../rackmac/table/model.rkt")
(provide toy-parse toy-table toy-slice-text toy-save toy-rebase! direct random-table pool)

;; A cell's extra is (token . text), the convention the delimited reader will follow: the token is how the
;; cell was written, the text is what it said, and a writer uses the token only while the text is unchanged.
(define (toy-parse text s e)
  (for/vector ([tok (in-list (regexp-split #rx"," (substring text s e)))])
    (make-cell tok #:extra (cons tok tok))))

;; A row given directly, as Docling's and Markdown's readers give them: a list of strings or cells.
(struct direct (cells))

;; rows: a list of lists of strings (each a lazy row of the source text, written with "\n" or, when
;; terminators is a list, those endings in turn) or `(direct ...)` rows. Every row has `width` cells.
(define (toy-table rows #:header-rows [h 0] #:merges [merges '()] #:width [width #f]
                   #:terminators [terms '("\n")] #:meta [meta (hasheq)])
  (define w (or width (for/fold ([m 0]) ([r (in-list rows)])
                        (max m (if (direct? r) (length (direct-cells r)) (length r))))))
  (define out (open-output-string))
  (define inits
    (for/list ([r (in-list rows)] [i (in-naturals)])
      (cond
        [(direct? r)
         (for/vector ([c (in-list (direct-cells r))]) (if (string? c) (make-cell c) c))]
        [else
         (define start (file-position out))
         (write-string (string-join r ",") out)
         (define end (file-position out))
         (define term (list-ref terms (modulo i (length terms))))
         (write-string term out)
         (list start end term)])))
  (define src (source (get-output-string out) toy-parse 'toy))
  (make-table #:rows (for/list ([i (in-list inits)])
                       (if (list? i) (lazy-row src (first i) (second i) (third i)) i))
              #:columns w #:header-rows h #:merges merges #:meta meta))

;; Writes the table the way a delimited writer will: a row that is verbatim in this format as its slice, the
;; others from their cells joined by commas, each with its own terminator ("\n" when it has none). Returns
;; (values text slice): the text, and the procedure `table-rebase!` takes for the slices it holds. (ASCII
;; only: the slices are string-port positions.)
(define (toy-save t #:tag [tag 'toy])
  (define out (open-output-string))
  (define marks
    (for/vector ([i (in-range (table-nrows t))])
      (define r (table-row t i))
      (define text (if (and (row-verbatim? t r) (eq? (source-tag (row-src r)) tag))
                       (substring (source-text (row-src r)) (row-start r) (row-end r))
                       (string-join (table-row-texts t i) ",")))
      (define term (or (row-term r) "\n"))
      (define start (file-position out))
      (write-string text out)
      (define end (file-position out))
      (write-string term out)
      (vector start end term)))
  (values (get-output-string out)
          (lambda (i) (let ([m (vector-ref marks i)]) (values (vector-ref m 0) (vector-ref m 1) (vector-ref m 2))))))

;; Saves, then tells the table what it wrote. Returns the text.
(define (toy-rebase! t)
  (define-values (text slice) (toy-save t))
  (table-rebase! t (source text toy-parse 'toy) slice)
  text)

;; The text a row's slice holds, for comparing a verbatim row with a fresh serialization.
(define (toy-slice-text r)
  (substring (source-text (row-src r)) (row-start r) (row-end r)))

(define pool '("" "a" "b" "PRIV-9" "PRIV-10" "x y" "10" "9" "Open" "Closed"))

(define (random-merges rng nrows ncols)
  (if (or (< nrows 1) (< ncols 1) (< (* nrows ncols) 2))
      '()
      (for/fold ([ms '()]) ([i (in-range (random 4 rng))])
        (define r (random nrows rng))
        (define c (random ncols rng))
        (define m (merge r c (add1 (random (min 3 (- nrows r)) rng)) (add1 (random (min 3 (- ncols c)) rng))))
        (define cand (cons m ms))
        (if (null? (merge-problems cand nrows ncols)) cand ms))))

;; A random table: 0..10 rows by 1..5 columns, most rows lazy (some with other line endings), some given
;; directly with flags, 0..2 header rows and a few merges.
(define (random-table rng)
  (define nrows (random 11 rng))
  (define ncols (add1 (random 5 rng)))
  (define rows
    (for/list ([i (in-range nrows)])
      (define texts (for/list ([c (in-range ncols)]) (list-ref pool (random (length pool) rng))))
      (if (zero? (random 5 rng))
          (direct (for/list ([s (in-list texts)])
                    (make-cell s #:column-header? (zero? (random 3 rng)) #:extra (and (zero? (random 2 rng)) (list 'raw s)))))
          texts)))
  (toy-table rows #:width ncols #:header-rows (random (add1 (min 2 nrows)) rng)
             #:terminators (list-ref '(("\n") ("\r\n") ("\n" "\r\n" "\r")) (random 3 rng))
             #:merges (random-merges rng nrows ncols)))
