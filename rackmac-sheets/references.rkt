#lang racket/base
;; A formula in pieces, and the places that it names. The pieces together are the formula again, letter by letter, so that one whose cells moved is
;; written as it was but for those places. Rows and columns count from 0 here.
(require racket/contract/base racket/list racket/string)
(define index/c exact-nonnegative-integer?)
(provide
 (contract-out
  [letters->column (-> string? index/c)]
  [column->letters (-> index/c string?)]
  ;; kind: 'space 'text 'error 'number 'name 'function 'bracket 'operator 'open 'close 'comma or 'other. A name before a bracket is a table's.
  [struct piece ([kind symbol?] [text string?])]
  ;; row, column: #f in one of whole columns or rows. A fixed one has the $.
  [struct corner ([row (or/c #f index/c)] [column (or/c #f index/c)] [row-fixed? boolean?] [column-fixed? boolean?])]
  ;; sheet: its name as it is written with the !, or "". last: #f for one cell.
  [struct reference ([sheet string?] [first corner?] [last (or/c #f corner?)])]
  [formula-pieces (-> string? (listof (or/c piece? reference?)))]
  [pieces->formula (-> (listof (or/c piece? reference?)) string?)]
  ;; The sheet's name, #f for the formula's own, or 'other for another file's, or for several sheets at once.
  [reference-sheet-name (-> reference? (or/c #f string? 'other))]
  [reference-shifted (-> reference? exact-integer? exact-integer? (or/c reference? #f))]      ; so many rows and columns away, #f when that is off the sheet
  [formula-shifted (-> string? exact-integer? exact-integer? string?)]
  ;; Rows ('row) or columns of a sheet moved: moved gives, for a first and a last number, the ones now, or #f when none is left. own?: whether the formula
  ;; is on that sheet.
  [formula-after (-> string? string? boolean? (or/c 'row 'column) (-> index/c index/c (or/c #f (cons/c index/c index/c))) string?)]
  [formula-renamed (-> string? string? string? string?)]      ; with another name for a sheet, wherever it stands
  [range-after (-> string? (or/c 'row 'column) (-> index/c index/c (or/c #f (cons/c index/c index/c))) (or/c #f string?))]))      ; of a ref such as "A1:B3"

(define last-row 1048576)
(define last-column 16384)

(define (letters->column s) (sub1 (for/fold ([n 0]) ([c (in-string s)]) (+ (* 26 n) (- (char->integer (char-upcase c)) 64)))))
(define (column->letters i)
  (let next ([n i] [out '()])
    (define all (cons (integer->char (+ 65 (remainder n 26))) out))
    (if (< n 26) (list->string all) (next (sub1 (quotient n 26)) all))))

(struct piece (kind text) #:transparent)
(struct corner (row column row-fixed? column-fixed?) #:transparent)
(struct reference (sheet first last) #:transparent)

;; ---- reading ----------------------------------------------------------------------------------------

(define sheet-part #px"^(?:'(?:[^']|'')+'|(?:\\p{L}|[_\\[])(?:\\p{L}|\\p{N}|[_.\\[\\]:])*)!")
(define cells #px"^([$]?)([A-Za-z]{1,3})([$]?)([1-9][0-9]{0,6})(?::([$]?)([A-Za-z]{1,3})([$]?)([1-9][0-9]{0,6}))?(?!\\p{L}|\\p{N}|[_.(!\\[])")
(define one-cell #px"^([$]?)([A-Za-z]{1,3})([$]?)([1-9][0-9]{0,6})(?!\\p{L}|\\p{N}|[_.(!\\[])")
(define whole-columns #px"^([$]?)([A-Za-z]{1,3}):([$]?)([A-Za-z]{1,3})(?!\\p{L}|\\p{N}|[_.(!\\[])")
(define whole-rows #px"^([$]?)([1-9][0-9]{0,6}):([$]?)([1-9][0-9]{0,6})(?!\\p{L}|\\p{N}|[_.(!])")
(define plain-pieces
  (list (cons 'space #px"^\\s+")
        (cons 'text #px"^\"(?:[^\"]|\"\")*\"")
        (cons 'error #px"^#(?:NULL!|DIV/0!|VALUE!|REF!|NAME[?]|NUM!|N/A|GETTING_DATA|SPILL!|CALC!)")
        (cons 'function #px"^(?:\\p{L}|[_\\\\])(?:\\p{L}|\\p{N}|[_.\\\\])*(?=[(])")
        (cons 'name #px"^(?:\\p{L}|[_\\\\])(?:\\p{L}|\\p{N}|[_.\\\\?])*")
        (cons 'number #px"^(?:[0-9]+[.]?[0-9]*|[.][0-9]+)(?:[eE][-+]?[0-9]+)?")
        (cons 'operator #px"^(?:<>|<=|>=|[-+*/^&=<>%:@])")
        (cons 'open #px"^[(]") (cons 'close #px"^[)]") (cons 'comma #px"^,")))

(define (make-corner row-fixed row column-fixed column)
  (corner (and row (sub1 (string->number row))) (and column (letters->column column)) (equal? row-fixed "$") (equal? column-fixed "$")))
(define (on-sheet? c) (and (or (not (corner-row c)) (< (corner-row c) last-row)) (or (not (corner-column c)) (< (corner-column c) last-column))))

(define (formula-pieces s)
  (define n (string-length s))
  ;; the reference at i, and where it ends
  (define (place-at i sheet)
    (define (made m first last)
      (if (and (on-sheet? first) (or (not last) (on-sheet? last))) (values (reference sheet first last) (+ i (string-length (car m)))) (values #f i)))
    (define (corner-of m k) (make-corner (list-ref m (+ k 2)) (list-ref m (+ k 3)) (list-ref m k) (list-ref m (add1 k))))
    (cond
      [(or (let ([m (regexp-match cells s i)]) (and m (list-ref m 5) m)) (regexp-match one-cell s i))
       => (lambda (m) (made m (corner-of m 1) (and (> (length m) 5) (corner-of m 5))))]
      [(regexp-match whole-columns s i)
       => (lambda (m) (made m (make-corner #f #f (second m) (third m)) (make-corner #f #f (fourth m) (fifth m))))]
      [(regexp-match whole-rows s i)
       => (lambda (m) (made m (make-corner (second m) (third m) #f #f) (make-corner (fourth m) (fifth m) #f #f)))]
      [else (values #f i)]))
  (let next ([i 0] [out '()])
    (cond
      [(>= i n) (reverse out)]
      [else
       (define sheet (cond [(regexp-match sheet-part s i) => car] [else ""]))
       (define-values (place end) (place-at (+ i (string-length sheet)) sheet))
       (cond
         [place (next end (cons place out))]
         ;; a name of another sheet's, or of another file's, which begins with a bracket too: [1]!Rate
         [(and (not (string=? sheet "")) (regexp-match #px"^(?:(?:\\p{L}|[_\\\\])(?:\\p{L}|\\p{N}|[_.\\\\?])*|#REF!)" s (+ i (string-length sheet))))
          => (lambda (m) (next (+ i (string-length sheet) (string-length (car m))) (cons (piece 'other (string-append sheet (car m))) out)))]
         [(char=? (string-ref s i) #\[)
          (define end (bracket-end s i))
          (next end (cons (piece 'bracket (substring s i end)) out))]
         [(for/or ([p (in-list plain-pieces)]) (let ([m (regexp-match (cdr p) s i)]) (and m (piece (car p) (car m)))))
          => (lambda (p) (next (+ i (string-length (piece-text p))) (cons p out)))]
         [else (next (add1 i) (cons (piece 'other (substring s i (add1 i))) out))])])))
;; Past the ] that closes the [ at i. In a column's name ' stands before a bracket that is part of it.
(define (bracket-end s i)
  (define n (string-length s))
  (let to ([i i] [depth 0])
    (cond [(>= i n) n]
          [else (case (string-ref s i)
                  [(#\') (to (+ i 2) depth)]
                  [(#\[) (to (add1 i) (add1 depth))]
                  [(#\]) (if (= depth 1) (add1 i) (to (add1 i) (sub1 depth)))]
                  [else (to (add1 i) depth)])])))

;; ---- writing ----------------------------------------------------------------------------------------

(define (corner->string c)
  (string-append (if (corner-column c) (string-append (if (corner-column-fixed? c) "$" "") (column->letters (corner-column c))) "")
                 (if (corner-row c) (string-append (if (corner-row-fixed? c) "$" "") (number->string (add1 (corner-row c)))) "")))
(define (reference->string r)
  (string-append (reference-sheet r) (corner->string (reference-first r)) (if (reference-last r) (string-append ":" (corner->string (reference-last r))) "")))
(define (pieces->formula all) (string-append* (for/list ([p (in-list all)]) (if (piece? p) (piece-text p) (reference->string p)))))

(define (reference-sheet-name r)
  (define s (reference-sheet r))
  (cond [(string=? s "") #f]
        [(regexp-match? #rx"[[:]" s) 'other]
        [(char=? (string-ref s 0) #\') (string-replace (substring s 1 (- (string-length s) 2)) "''" "'")]
        [else (substring s 0 (sub1 (string-length s)))]))

;; ---- moving -----------------------------------------------------------------------------------------

(define (reference-shifted r rows columns)
  (define (shifted c)
    (define-values (row column) (values (corner-row c) (corner-column c)))
    (struct-copy corner c [row (and row (if (corner-row-fixed? c) row (+ row rows)))] [column (and column (if (corner-column-fixed? c) column (+ column columns)))]))
  (define-values (first last) (values (shifted (reference-first r)) (and (reference-last r) (shifted (reference-last r)))))
  (define (fits? c) (and (>= (or (corner-row c) 0) 0) (>= (or (corner-column c) 0) 0) (on-sheet? c)))
  (and (fits? first) (or (not last) (fits? last)) (reference (reference-sheet r) first last)))
(define gone (piece 'error "#REF!"))
(define (formula-shifted s rows columns)
  (pieces->formula (for/list ([p (in-list (formula-pieces s))]) (if (piece? p) p (or (reference-shifted p rows columns) gone)))))

(define (reference-after r axis moved)
  (define-values (get put) (if (eq? axis 'row) (values corner-row (lambda (c v) (struct-copy corner c [row v]))) (values corner-column (lambda (c v) (struct-copy corner c [column v])))))
  (define-values (a b) (values (reference-first r) (or (reference-last r) (reference-first r))))
  (cond
    [(not (get a)) r]
    [else
     (define turned? (> (get a) (get b)))
     (define now (moved (min (get a) (get b)) (max (get a) (get b))))
     (and now
          (let-values ([(x y) (if turned? (values (cdr now) (car now)) (values (car now) (cdr now)))])
            (reference (reference-sheet r) (put a x) (and (reference-last r) (put b y)))))]))
(define (formula-after s sheet own? axis moved)
  (define all (formula-pieces s))
  (define (about? r) (let ([name (reference-sheet-name r)]) (if name (and (string? name) (string-ci=? name sheet)) own?)))
  (if (ormap (lambda (p) (and (reference? p) (about? p))) all)
      (pieces->formula (for/list ([p (in-list all)]) (if (and (reference? p) (about? p)) (or (reference-after p axis moved) gone) p)))
      s))
(define (formula-renamed s old new)
  (define (now sheet)      ; as it is written, with the !
    (define plain (let ([its (substring sheet 0 (sub1 (string-length sheet)))]) (if (string-prefix? its "'") (string-replace (substring its 1 (sub1 (string-length its))) "''" "'") its)))
    (define names (string-split plain ":" #:trim? #f))      ; two for several sheets at once
    (if (and (not (string-contains? plain "[")) (ormap (lambda (n) (string-ci=? n old)) names))
        (string-append "'" (string-replace (string-join (map (lambda (n) (if (string-ci=? n old) new n)) names) ":") "'" "''") "'!")
        sheet))
  (pieces->formula
   (for/list ([p (in-list (formula-pieces s))])
     (cond [(and (reference? p) (not (string=? (reference-sheet p) ""))) (struct-copy reference p [sheet (now (reference-sheet p))])]
           [(and (piece? p) (eq? (piece-kind p) 'other) (regexp-match sheet-part (piece-text p)))
            => (lambda (m) (struct-copy piece p [text (string-append (now (car m)) (substring (piece-text p) (string-length (car m))))]))]
           [else p]))))
(define (range-after s axis moved)
  (define all (formula-pieces s))
  (if (and (pair? all) (null? (cdr all)) (reference? (car all)))
      (let ([r (reference-after (car all) axis moved)]) (and r (reference->string r)))
      s))
