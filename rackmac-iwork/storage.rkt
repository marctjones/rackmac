#lang racket/base
;; A text of Pages, Keynote or Numbers in paragraphs, and these in pieces of one look. The file has all the letters in a row, and beside them lists that say
;; from which letter on something holds: a style, a link, a change. Letters are counted as in UTF-16.
(require racket/contract/base racket/list racket/string "../rackmac-docx/numbering.rkt" "looks.rkt" "main.rkt")
(define number/c (or/c #f exact-nonnegative-integer?))
(provide (contract-out
          [struct paragraph ([pieces (listof piece?)] [style number/c]                  ; the number of its style's object
                             [letters (listof pair?)]                                    ; how those are that have no style of their own (letters-of)
                             [list-style number/c] [level exact-nonnegative-integer?]    ; from 0
                             [start (or/c #f exact-positive-integer?)]                   ; the number that a list begins with again, #f to go on
                             [ending (or/c 'line 'page 'column 'end)])]
          ;; around: 'link, 'inserted, 'deleted, and (cons 'comment name), with their values. object: #f, the number of what is attached here, or
          ;; (list 'footnote its text's number its own mark or #f).
          [struct piece ([text string?] [letters (listof pair?)] [around (listof pair?)] [object any/c])]
          [storage-paragraphs (-> iwork? number/c (listof paragraph?))]
          ;; Numbers the paragraphs of a text one after the other: the label, #f for none, and in points where the paragraph stands and its first line from there.
          [make-labeller (-> iwork? (-> paragraph? (values (or/c #f string?) real? real?)))]))

(struct paragraph (pieces style letters list-style level start ending))
(struct piece (text letters around object))

(define max-levels 9)

(define (storage-paragraphs k number)
  (define m (object k number))
  (define text (string-append* (strings-in m 3)))
  (define size (string-length text))
  ;; where a letter is, by its number in UTF-16
  (define place
    (if (for/and ([c (in-string text)]) (< (char->integer c) 65536))
        (lambda (i) (min i size))
        (let ([places (for*/vector ([(c i) (in-indexed text)] [_ (in-range (if (< (char->integer c) 65536) 1 2))]) i)])
          (lambda (i) (if (< i (vector-length places)) (vector-ref places i) size)))))
  ;; a list of the file as a vector of (cons place value), by place
  (define (runs field value)
    (define all (for/list ([e (in-list (messages-in (message-in m field) 1))]) (cons (place (number-in e 1 0)) (value e))))
    (list->vector (sort all < #:key car)))
  (define (last-before v i)       ; the index of the last one that begins there or before, or #f
    (let loop ([low 0] [high (vector-length v)]) (if (= low high) (and (positive? low) (sub1 low)) (let ([mid (quotient (+ low high) 2)]) (if (<= (car (vector-ref v mid)) i) (loop (add1 mid) high) (loop low mid))))))
  (define (at v i) (let ([n (last-before v i)]) (and n (cdr (vector-ref v n)))))
  (define (exactly v i) (let ([n (last-before v i)]) (and n (= i (car (vector-ref v n))) (cdr (vector-ref v n)))))
  (define (named e) (reference-in e 2))
  (define (going-on v)            ; one without an object is as the one before
    (define last-one #f)
    (for/vector ([e (in-vector v)]) (when (cdr e) (set! last-one (cdr e))) (cons (car e) last-one)))
  (define styles (going-on (runs 5 named)))
  (define list-styles (going-on (runs 7 named)))
  (define levels (runs 6 (lambda (e) (min (sub1 max-levels) (number-in e 2 0)))))
  (define starts (runs 14 (lambda (e) (let ([n (number-in e 2 0)]) (and (<= 1 n 1000000) n)))))
  (define letter-styles (runs 8 named))
  (define fields (runs 11 named))
  (define attached (runs 9 named))
  (define footnotes (runs 16 named))
  (define insertions (runs 21 named))
  (define deletions (runs 22 named))
  ;; (list from to key value), of the comments and highlights
  (define comments
    (let ([newer (for*/list ([f '(25)] [e (in-list (messages-in (message-in m f) 1))])
                   (define range (message-in e 1))
                   (define from (number-in range 1 0))
                   (list (place from) (place (+ from (number-in range 2 0))) (reference-in e 2)))]
          [older (let ([v (runs 23 named)]) (for/list ([(e i) (in-indexed v)] #:when (cdr e)) (list (car e) (if (< (add1 i) (vector-length v)) (car (vector-ref v (add1 i))) size) (cdr e))))])
      (append* (for/list ([c (in-list (if (null? newer) older newer))]) (comment-pairs k c)))))

  (define cuts
    (list->vector
     (sort (remove-duplicates
            (append (list size)
                    (for*/list ([v (in-list (list letter-styles fields insertions deletions))] [e (in-vector v)]) (car e))
                    (for*/list ([v (in-list (list attached footnotes))] [e (in-vector v)] [i (in-list '(0 1))]) (min size (+ i (car e))))
                    (append* (map (lambda (c) (take c 2)) comments))))
           <)))
  (define looks (make-hash))
  (define (letters-with style own) (hash-ref! looks (cons style own) (lambda () (letters-of (append (style-parts k own 11) (style-parts k style 11))))))
  (define (piece-at from to style)
    (define object (or (let ([f (exactly footnotes from)]) (and f (let ([o (object* f)]) (list 'footnote (reference-in o 2) (string-in o 3))))) (exactly attached from)))
    (define link (let ([f (at fields from)]) (and (eqv? hyperlink-type (object-type k f)) (string-in (object* f) 2))))
    (piece (if object "" (clean (substring text from to))) (letters-with style (at letter-styles from))
           (append (if (and link (not (string=? link ""))) (list (cons 'link (string->immutable-string link))) '())
                   (let ([c (at insertions from)]) (if c (list (cons 'inserted (change-of k c))) '()))
                   (let ([c (at deletions from)]) (if c (list (cons 'deleted (change-of k c))) '()))
                   (for/list ([c (in-list comments)] #:when (and (<= (first c) from) (< from (second c)))) (cons (third c) (fourth c))))
           object))
  (define (object* n) (object k n))

  (define (paragraph-at from to ending)
    (define style (at styles from))
    (define pieces
      (let loop ([i from] [n (or (last-cut cuts from) 0)])
        (cond [(>= i to) '()]
              [else (define next (let ([c (and (< n (vector-length cuts)) (vector-ref cuts n))]) (cond [(not c) to] [(<= c i) #f] [else (min c to)])))
                    (if next (cons (piece-at i next style) (loop next (add1 n))) (loop i (add1 n)))])))
    (paragraph pieces style (letters-with style #f) (at list-styles from) (or (at levels from) 0) (exactly starts from) ending))
  (let loop ([from 0])
    (define to (or (for/first ([i (in-range from size)] #:when (memv (string-ref text i) '(#\newline #\return #\u2029 #\u4 #\u5 #\page))) i) size))
    (define ending (if (= to size) 'end (case (string-ref text to) [(#\u4 #\u5) 'page] [(#\page) 'column] [else 'line])))
    (cons (paragraph-at from to ending) (if (< to size) (loop (add1 to)) '()))))

(define hyperlink-type 2032)
(define (last-cut cuts i) (for/last ([(c n) (in-indexed cuts)] #:break (> c i)) n))
(define (clean s) (regexp-replace* #px"[\uFFFC\uFFFE\uFFFF\u0001-\u0008\u000B-\u001F]" s ""))

;; ---- changes and comments ---------------------------------------------------------------------------

(define (author-of k m field) (let ([s (string-in (named-in k m field) 1)]) (and s (string->immutable-string s))))
(define (change-of k n) (let ([m (object k n)]) (list (author-of k (named-in k m 2) 2) (time-of (message-in m 3)))))
(define (time-of m)          ; seconds since 2001 began, as other formats write a time
  (define s (float-in m 1))
  (and s (< -3e10 s 2e11)
       (let ([d (seconds->date (+ 978307200 (inexact->exact (floor s))) #f)])
         (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
         (string->immutable-string (format "~a-~a-~aT~a:~a:~aZ" (date-year d) (two (date-month d)) (two (date-day d)) (two (date-hour d)) (two (date-minute d)) (two (date-second d)))))))
;; A comment with its answers, each on the same letters; or a highlight with nothing said.
(define (comment-pairs k c)
  (define-values (from to n) (values (first c) (second c) (third c)))
  (define (words m) (let ([s (string-in m 1)]) (and s (not (string=? s "")) (string->immutable-string s))))
  (define (say m name parent) (list from to (cons 'comment name) (list (author-of k m 3) (time-of (message-in m 2)) (words m) parent #f)))
  (define m (named-in k (object k n) 1))
  (define name (number->string* n))
  (cond [(>= from to) '()]
        [(words m) (cons (say m name #f) (for/list ([r (in-list (references-in m 4))] [i (in-naturals 1)] #:when (words (object k r))) (say (object k r) (string->immutable-string (format "~a.~a" name i)) name)))]
        [else (list (list from to 'word-highlight "#ffff00"))]))
(define (number->string* n) (string->immutable-string (format "~a" n)))

;; ---- lists ------------------------------------------------------------------------------------------

(define kinds (vector "decimal" "upperRoman" "lowerRoman" "upperLetter" "lowerLetter"))
(define (make-labeller k)
  (define counts (make-vector max-levels #f))
  (define about (make-hasheqv))        ; a list style -> what it says of its levels
  (define (levels-of n)
    (hash-ref! about n
               (lambda ()
                 (define parts (let loop ([n n] [left 50]) (define m (object k n)) (if (and n (positive? left) (object-type k n)) (cons m (loop (reference-in (message-in m 1) 3) (sub1 left))) '())))
                 (define (all field get) (list->vector (or (for/or ([m (in-list parts)]) (let ([l (get m field)]) (and (pair? l) l))) '())))
                 (vector (all 11 numbers-in) (all 12 floats-in) (all 13 floats-in) (all 15 numbers-in) (all 16 strings-in) (all 25 numbers-in)))))
  (define (part v i level usual) (let ([its (vector-ref v i)]) (if (< level (vector-length its)) (vector-ref its level) usual)))
  (lambda (p)
    (define level (paragraph-level p))
    (define v (and (paragraph-list-style p) (levels-of (paragraph-list-style p))))
    (define kind (if v (part v 0 level 0) 0))
    (define (number-text level) (let ([type (part v 3 level 0)]) (or (and (< type 15) (format-number (or (vector-ref counts level) 1) (vector-ref kinds (quotient type 3)))) (number->string (or (vector-ref counts level) 1)))))
    (define label
      (case kind
        [(1) "\u2022"]
        [(2) (let ([s (part v 4 level "")]) (if (string=? s "") #f (if (for/and ([c (in-string s)]) (memv (char-general-category c) '(co cn))) "\u2022" s)))]
        [(3)
         (vector-set! counts level (cond [(paragraph-start p) => values] [(vector-ref counts level) => add1] [else 1]))
         (for ([i (in-range (add1 level) max-levels)]) (vector-set! counts i #f))
         (define its (if (eqv? 1 (part v 5 level 0)) (string-join (for/list ([i (in-range (add1 level))]) (number-text i)) ".") (number-text level)))
         (case (remainder (part v 3 level 0) 3) [(0) (string-append its ".")] [(1) (string-append "(" its ")")] [else (string-append its ")")])]
        [else #f]))
    ;; how far the text is from its label is said in the size of the letters
    (define size (let ([p (assq 'size (paragraph-letters p))]) (if p (cdr p) 12)))
    (define-values (before between) (if v (values (part v 2 level 0.0) (* size (part v 1 level 0.0))) (values 0.0 0.0)))
    (values (and label (string->immutable-string (if (> (string-length label) 60) (substring label 0 60) label)))
            (if label (+ before between) 0) (if label (- between) 0))))
