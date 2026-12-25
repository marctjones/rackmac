#lang racket/base
;; Comma-separated text, and its relatives with a semicolon, a tab or a bar, as a sheet (docs/SHEETS.md).
;;
;; A field in quotes may have separators, line breaks and doubled quotes in it. Nothing is an error: a quote in the middle of a field is an
;; ordinary character, and one that never closes takes the rest of the text into its field.
(require racket/contract/base racket/list "sheet.rkt")
(provide
 (contract-out
  [separator-of (->* (string?) (#:tabs? boolean?) char?)]      ; guessed from the first rows; tabs?: whether the file's name says tab
  [csv->sheet (->* (string?) (#:tabs? boolean? #:name string? #:most-cells exact-positive-integer?) sheet?)]
  [sheet->csv (-> sheet? string?)]                             ; what shows, with commas
  [number-like? (-> string? boolean?)]
  [typed-in-csv (-> sheet? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)) sheet?)]      ; with other texts in these cells
  ;; Calls field! with row, column, where the field's text is from and to, whether it is in quotes, and where it all is, the quotes too, from and
  ;; to; until that gives #f.
  [scan (-> string? char? procedure? void?)]
  [field-text (-> string? exact-nonnegative-integer? exact-nonnegative-integer? boolean? string?)]))      ; given the first three of those

(define (sheet->csv s)
  (define out (open-output-string))
  (for ([r (in-range (sheet-rows s))])
    (for ([c (in-range (sheet-columns s))])
      (define text (cell-text s r c))
      (unless (zero? c) (write-char #\, out))
      (write-string (if (regexp-match? #rx"[,\"\r\n]|^ | $" text) (string-append "\"" (regexp-replace* #rx"\"" text "\"\"") "\"") text) out))
    (write-string "\r\n" out))
  (get-output-string out))

(define (scan text separator field!)
  (define n (string-length text))
  (define (ends? c) (or (char=? c separator) (char=? c #\newline) (char=? c #\return)))
  (define (plain-end i) (let to ([i i]) (if (or (= i n) (ends? (string-ref text i))) i (to (add1 i)))))
  ;; where the closing quote is, or n
  (define (quote-end i)
    (let to ([i i])
      (cond [(= i n) n]
            [(not (char=? (string-ref text i) #\")) (to (add1 i))]
            [(and (< (add1 i) n) (char=? (string-ref text (add1 i)) #\")) (to (+ i 2))]
            [else i])))
  (let next ([i 0] [row 0] [column 0])
    (unless (and (= i n) (zero? column))         ; a last line break ends the last row and begins none
      (define quoted? (and (< i n) (char=? (string-ref text i) #\")))
      (define closed (and quoted? (quote-end (add1 i))))
      (define end (if quoted? (plain-end (min n (add1 closed))) (plain-end i)))
      (define more?
        ;; what follows a closing quote belongs to the field too
        (field! row column (if quoted? (add1 i) i) (if (and quoted? (>= (add1 closed) end)) closed end) quoted? i end))
      (when (and more? (< end n))
        (define c (string-ref text end))
        (cond [(char=? c separator) (if (= (add1 end) n) (void (field! row (add1 column) n n #f n n)) (next (add1 end) row (add1 column)))]
              [else
               (define crlf? (and (char=? c #\return) (< (add1 end) n) (char=? (string-ref text (add1 end)) #\newline)))
               (next (+ end (if crlf? 2 1)) (add1 row) 0)])))))

(define (field-text text from to quoted?)
  (define raw (substring text from to))
  (string->immutable-string
   (if (and quoted? (for/or ([c (in-string raw)]) (char=? c #\"))) (regexp-replace* #rx"\"\"" raw "\"") raw)))

;; The one that gives most rows the same number of fields, more than one. Without any, what the name says.
(define looked-at 50)     ; rows
(define (separator-of text #:tabs? [tabs? #f])
  (define usual (if tabs? #\tab #\,))
  (define (score separator)
    (define counts (make-hasheqv))         ; row -> fields
    (scan text separator (lambda (row column _from _to _quoted? _start _end) (and (< row looked-at) (hash-set! counts row (add1 column)) #t)))
    (define several (filter (lambda (n) (> n 1)) (hash-values counts)))
    (if (null? several) 0 (/ (apply max (map length (group-by values several))) (hash-count counts))))
  (define scored (for/list ([s (in-list (remove-duplicates (list usual #\, #\; #\tab #\|)))]) (cons s (score s))))
  (define best (argmax cdr scored))        ; the usual one comes first, so it wins a tie
  (if (zero? (cdr best)) usual (car best)))

(define (number-like? s)
  (and (< 0 (string-length s) 40)
       (regexp-match? #px"^\\s*[-+(]?\\p{Sc}?\\s?[-+]?[0-9][0-9.,'\u00A0]*(?:[eE][-+]?[0-9]+)?\\s?(?:%|\\p{Sc})?\\)?\\s*$" s)))

(define looks (vector plain-look (struct-copy look plain-look [align 'end])))
(define (text-cell column t) (cell column (string->immutable-string t) (if (number-like? t) 1 0) #f))
(define (typed-in-csv s cells)
  (with-cells s (for/fold ([rows (hasheqv)]) ([c (in-list cells)])
                  (hash-update rows (first c) (lambda (row) (hash-set row (second c) (and (not (string=? (third c) "")) (text-cell (second c) (third c))))) (hasheqv)))))

(define measured 300)     ; rows that say how wide the columns are
(define (csv->sheet text #:tabs? [tabs? #f] #:name [name ""] #:most-cells [most 3000000])
  (define separator (separator-of text #:tabs? tabs?))
  (define widest (make-hasheqv))           ; column -> characters
  (define-values (lines cells here columns count cut?) (values '() '() 0 0 0 #f))
  (define (end-line!)
    (unless (null? cells) (set! lines (cons (line here (list->vector (reverse cells))) lines)))
    (set! cells '()))
  (define last-row 0)
  (scan text separator
        (lambda (row column from to quoted? _start _end)
          (cond
            [(= count most) (set! cut? #t) #f]
            [else
             (unless (= row here) (end-line!) (set! here row))
             (set! last-row row)
             (set! columns (max columns (add1 column)))
             (when (< from to)
               (define t (field-text text from to quoted?))
               (when (< row measured) (hash-update! widest column (lambda (n) (max n (string-length t))) 0))
               (set! count (add1 count))
               (set! cells (cons (text-cell column t) cells)))
             #t])))
  (end-line!)
  (define rows (if (string=? text "") 0 (add1 last-row)))
  (sheet name (list->vector (reverse lines)) rows columns looks
         (for/hasheqv ([(c n) (in-hash widest)]) (values c (max 56 (min 360 (+ 20 (* 8 n)))))) (hasheqv)
         100 24 (hasheqv) (hasheqv) rows columns 0 0 (vector) (vector) no-merges #f
         (if cut? (list (format "The table is too long to be shown whole: it ends at row ~a. Show as Text has all of it." (add1 last-row))) '()) '() (hasheqv) '() '() #f))
