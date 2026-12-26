#lang racket/base
;; What a change of a sheet (changes.rkt) is in the text of a CSV file: replacements, as few as it takes. Everything else stays as it was written: the
;; quotes, the line ends, rows that are shorter than others, and whether the last one ends in a line break.
(require racket/contract/base racket/list racket/match racket/string "changes.rkt" "csv.rkt")
(define edits/c (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))
(provide
 (contract-out
  [csv-edits (->* (string? change/c) (#:tabs? boolean?) edits/c)]      ; from, to and what goes there, in order, none touching another
  [edited (-> string? edits/c string?)]))

;; fields: a vector of where each is, with its quotes, as (cons from to). end: before the line break, next: after it.
(struct record (start end next fields))

;; The rows of a text, the ones after `last` left out.
(define (records-of text separator [last +inf.0])
  (define-values (done fields here) (values '() '() 0))
  (define (end-row! next)
    (unless (null? fields)
      (set! done (cons (record (car (lastly fields)) (cdar fields) next (list->vector (reverse fields))) done))
      (set! fields '())))
  (scan text separator
        (lambda (row _column _from _to _quoted? start end)
          (unless (= row here) (end-row! start) (set! here row))
          (and (<= row last) (begin (set! fields (cons (cons start end) fields)) #t))))
  (end-row! (string-length text))
  (list->vector (reverse done)))
(define (lastly l) (if (null? (cdr l)) (car l) (lastly (cdr l))))

(define (csv-edits text change #:tabs? [tabs? #f])
  (define separator (separator-of text #:tabs? tabs?))
  ;; A quote that never closes would take in what is put after it.
  (define whole (if (open-ended? text separator) (string-append text "\"") text))
  (define made (tidy whole (edits-of whole separator change)))
  (cond [(eq? whole text) made]
        [(null? made) '()]
        [else (difference text (edited whole made))]))
(define (open-ended? text separator)
  (define last-field #f)
  (scan text separator (lambda (_row _column _from _to quoted? start _end) (set! last-field (and quoted? start)) #t))
  (and last-field (regexp-match? #px"^\"(?:[^\"]|\"\")*$" text last-field)))

(define (edits-of text separator change)
  (match change
    [(list 'cells cells) (write-cells text separator cells)]
    [(list 'copies copies) (write-cells text separator (copied text separator copies))]
    [(list 'insert-rows at count) (insert-rows text separator at count)]
    [(list 'delete-rows ranges) (delete-rows text (records-of text separator (add1 (cdr (last ranges)))) ranges)]
    [(list 'order-rows first order _left _right) (order-rows text (records-of text separator) first order)]
    [(list 'insert-columns at count) (insert-columns text separator at count)]
    [(list 'delete-columns first last) (delete-columns text (records-of text separator) first last)]
    [(list 'move-columns first last before) (move-columns text separator first last before)]
    [(cons 'all changes)
     (difference text (for/fold ([now text]) ([c (in-list changes)]) (edited now (tidy now (edits-of now separator c)))))]))

;; ---- small things -----------------------------------------------------------------------------------

(define (count-of r) (vector-length (record-fields r)))
(define (slice text field) (substring text (car field) (cdr field)))
(define (break-of text r) (substring text (record-end r) (record-next r)))
(define (file-break text records)
  (define s (if (zero? (vector-length records)) "" (break-of text (vector-ref records 0))))
  (if (string=? s "") "\n" s))
(define (blank? r) (and (= 1 (count-of r)) (= (record-start r) (record-end r))))
(define (in-quotes? text field) (and (< (car field) (cdr field)) (char=? (string-ref text (car field)) #\")))
(define looked-at 50)     ; rows
(define (all-in-quotes? text records)
  (define fields (for*/list ([r (in-vector records 0 (min looked-at (vector-length records)))] [f (in-vector (record-fields r))] #:when (< (car f) (cdr f))) f))
  (and (pair? fields) (andmap (lambda (f) (in-quotes? text f)) fields)))
(define (columns-of records) (for/fold ([n 0]) ([r (in-vector records)]) (max n (count-of r))))
(define (separators separator n) (make-string n separator))

;; In quotes also when it has another separator than the file's, since the file's is guessed from what is in it.
(define (field-of s quotes?)
  (if (or quotes? (regexp-match? #rx"[\",;\t|\r\n]" s)) (string-append "\"" (string-replace s "\"" "\"\"") "\"") s))

(define (edited text edits)
  (define out (open-output-string))
  (write-string text out (for/fold ([at 0]) ([e (in-list edits)])
                           (write-string text out at (first e))
                           (write-string (third e) out)
                           (second e)))
  (get-output-string out))

;; One replacement, of what is between the common beginning and the common end.
(define (difference old new)
  (define-values (m n) (values (string-length old) (string-length new)))
  (define shorter (min m n))
  (define from (let to ([i 0]) (if (and (< i shorter) (char=? (string-ref old i) (string-ref new i))) (to (add1 i)) i)))
  (define same (let to ([i 0]) (if (and (< i (- shorter from)) (char=? (string-ref old (- m i 1)) (string-ref new (- n i 1)))) (to (add1 i)) i)))
  (if (= from m n) '() (list (list from (- m same) (substring new from (- n same))))))

(define most-edits 2000)      ; more are made one
;; edits: in order. Those that change nothing are left out, and those that touch are made one.
(define (tidy text edits)
  (define real (filter (lambda (e) (not (string=? (substring text (first e) (second e)) (third e)))) edits))
  (define joined
    (for/fold ([done '()] #:result (reverse done)) ([e (in-list real)])
      (match done
        [(cons (list from (== (first e)) s) before) (cons (list from (second e) (string-append s (third e))) before)]
        [_ (cons e done)])))
  (if (> (length joined) most-edits) (difference text (edited text joined)) joined))

;; ---- cells ------------------------------------------------------------------------------------------

(define (write-cells text separator cells)
  (define by-row (for/fold ([h (hasheqv)]) ([c (in-list cells)]) (hash-update h (first c) (lambda (row) (hash-set row (second c) (third c))) (hasheqv))))
  (define rows (sort (hash-keys by-row) <))
  (cond
    [(null? rows) '()]
    [else
     (define records (records-of text separator (add1 (last rows))))
     (define count (vector-length records))
     (define quotes? (all-in-quotes? text records))
     (define-values (there beyond) (partition (lambda (r) (< r count)) rows))
     (define changed
       (for*/list ([r (in-list there)] [e (in-list (row-edits text (vector-ref records r) (hash-ref by-row r) separator quotes?))]) e))
     (define new
       (if (null? beyond)
           '()
           (for/list ([r (in-inclusive-range count (last beyond))])
             (define its (hash-ref by-row r (hasheqv)))
             (define filled (filter-map (lambda (p) (and (not (string=? (cdr p) "")) (car p))) (hash->list its)))
             (if (null? filled)
                 ""
                 (string-join (for/list ([c (in-inclusive-range 0 (apply max filled))]) (let ([s (hash-ref its c "")]) (field-of s (and quotes? (not (string=? s ""))))))
                              (string separator))))))
     (append changed (if (andmap (lambda (s) (string=? s "")) new) '() (appended text records new)))]))

;; Copies of cells as what is typed in each.
(define (copied text separator copies)
  (define wanted (for/hash ([c (in-list copies)]) (values (cons (third c) (fourth c)) #t)))
  (define furthest (for/fold ([n 0]) ([c (in-list copies)]) (max n (third c))))
  (define found (make-hash))
  (scan text separator
        (lambda (row column from to quoted? _start _end)
          (define place (cons row column))
          (when (hash-has-key? wanted place) (hash-set! found place (field-text text from to quoted?)))
          (<= row furthest)))
  (for/list ([c (in-list copies)]) (list (first c) (second c) (hash-ref found (cons (third c) (fourth c)) ""))))

(define (row-edits text r its separator quotes?)
  (define count (count-of r))
  (define-values (there beyond) (partition (lambda (c) (< c count)) (sort (hash-keys its) <)))
  (define filled (filter (lambda (c) (not (string=? (hash-ref its c) ""))) beyond))
  (append
   (for/list ([c (in-list there)])
     (define field (vector-ref (record-fields r) c))
     (list (car field) (cdr field) (field-of (hash-ref its c) (or (in-quotes? text field) (and quotes? (not (string=? (hash-ref its c) "")))))))
   (if (null? filled)
       '()
       (list (list (record-end r) (record-end r)
                   (string-append* (for/list ([c (in-inclusive-range count (last filled))])
                                     (define s (hash-ref its c ""))
                                     (string-append (string separator) (field-of s (and quotes? (not (string=? s "")))))))))))) 

;; New rows after the last. An empty one at the very end needs its line break to be one.
(define (appended text records rows)
  (define n (string-length text))
  (define count (vector-length records))
  (define break (file-break text records))
  (define ended? (or (zero? count) (let ([r (vector-ref records (sub1 count))]) (< (record-end r) (record-next r)))))
  (list (list n n (string-append (if ended? "" break) (string-join rows break) (if (or ended? (string=? (last rows) "")) break "")))))

;; ---- rows -------------------------------------------------------------------------------------------

(define (insert-rows text separator at count)
  (define records (records-of text separator (add1 at)))
  (define there (vector-length records))
  (define wide (if (zero? there) 1 (max (count-of (vector-ref records (min at (sub1 there)))) (count-of (vector-ref records (max 0 (sub1 (min at there))))))))
  (define new (separators separator (sub1 wide)))
  (cond
    [(< at there)
     (define place (record-start (vector-ref records at)))
     (list (list place place (string-append* (make-list count (string-append new (file-break text records))))))]
    [else (appended text records (make-list (+ count (- at there)) new))]))

(define (delete-rows text records ranges)
  (define count (vector-length records))
  (for/list ([range (in-list ranges)] #:when (< (car range) count))
    (define-values (from to) (values (vector-ref records (car range)) (vector-ref records (min (cdr range) (sub1 count)))))
    ;; the last row had no line break, so the one that becomes the last has none
    (define unended? (and (= (record-end to) (record-next to)) (positive? (car range))))
    (list (if unended? (record-end (vector-ref records (sub1 (car range)))) (record-start from)) (record-next to) "")))

(define (order-rows text records first order)
  (define count (vector-length order))
  (define its (for/list ([i (in-vector order)] #:when (< i (vector-length records))) (vector-ref records i)))
  (cond
    [(null? its) '()]
    [else
     (define break (file-break text records))
     (define last-one (vector-ref records (sub1 (min (vector-length records) (+ first count)))))
     (define unended? (= (record-end last-one) (record-next last-one)))
     (define rows (for/list ([r (in-list its)]) (string-append (substring text (record-start r) (record-end r)) (let ([b (break-of text r)]) (if (string=? b "") break b)))))
     (define new (string-append* rows))
     (define last-break (if unended? (let ([b (break-of text (last its))]) (string-length (if (string=? b "") break b))) 0))
     (list (list (record-start (vector-ref records first)) (record-next last-one) (substring new 0 (- (string-length new) last-break))))]))

;; ---- columns ----------------------------------------------------------------------------------------

(define (insert-columns text separator at count)
  (define records (records-of text separator))
  (define columns (columns-of records))
  (define new (separators separator count))
  (for/list ([r (in-vector records)]
             #:unless (and (blank? r) (> columns 1))
             #:when (or (< at (count-of r)) (= at (count-of r) columns)))
    (define place (if (< at (count-of r)) (car (vector-ref (record-fields r) at)) (record-end r)))
    (list place place new)))

(define (delete-columns text records first last)
  (for/list ([r (in-vector records)] #:when (< first (count-of r)))
    (define (field i) (vector-ref (record-fields r) i))
    (cond [(< (add1 last) (count-of r)) (list (car (field first)) (car (field (add1 last))) "")]
          [(positive? first) (list (cdr (field (sub1 first))) (record-end r) "")]
          [else (list (record-start r) (record-end r) "")])))

(define (move-columns text separator first last before)
  (for/list ([r (in-vector (records-of text separator))] #:when (> (count-of r) (min first before)))
    (define count (count-of r))
    (define wide (max count (add1 last) before))
    (define (at i) (if (< i count) (slice text (vector-ref (record-fields r) i)) ""))
    (define now (for/list ([i (in-vector (columns-moved wide first last before))]) (at i)))
    ;; as short as it was, where only nothing is lost
    (define short (let trim ([l (reverse now)] [n wide]) (if (and (> n count) (string=? (car l) "")) (trim (cdr l) (sub1 n)) (reverse l))))
    (list (record-start r) (record-end r) (string-join short (string separator)))))
