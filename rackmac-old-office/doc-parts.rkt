#lang racket/base
;; What a .doc file has beside its text, and where the text lies: the pieces, the pages of what letters and paragraphs look like, styles, lists, fonts.
(require racket/list racket/string "../rackmac-compound/numbers.rkt" "settings.rkt")
(provide (all-defined-out))

;; main: the stream WordDocument; table: 0Table or 1Table; data: Data.
(struct file (main table data))
;; text: what it says; looks: of its letters; at: its first letter's place in the text.
(struct run (text looks at) #:transparent)
;; end: the letter that ends it, and place: its place in the text. columns: of the row that it ends, or #f.
(struct paragraph (runs settings style end place mark-looks columns) #:transparent)
;; font: the number of the one that letters have where no style says any. even-pages?: whether they have headers and footers of their own. floating: place -> what floats there.
;; boxes: the number of a shape -> its paragraphs. inline: a run -> what stands for its letter of a picture.
(struct document-parts (body styles font lists overrides fonts footnotes endnotes footnote-places endnote-places comments sections even-pages? floating boxes inline))
;; to: the place after its last letter. stories: its headers and footers, those that it has itself.
(struct section (to settings stories) #:transparent)
;; name: 'w:headerReference or 'w:footerReference. on: "default", "first" or "even".
(struct story (name on paragraphs) #:transparent)
;; at: of its sign in the text. from, to: what it is about, or #f where the file says only where its sign is. date: a number of dttm, or #f.
(struct comment (at from to author initials date paragraphs) #:transparent)

;; Part n of the many that the beginning of the file says: where it is in the table and how long.
(define (part-of f n)
  (define main (file-main f))
  (define count (u16 main 152))
  (define-values (at long) (if (< n count) (values (u32 main (+ 154 (* 8 n))) (u32 main (+ 158 (* 8 n)))) (values 0 0)))
  (if (<= (+ at long) (bytes-length (file-table f))) (values at long) (values 0 0)))
;; Places in a text with so many bytes for each: (cons place where), the last of the places without any left out.
(define (read-places f n size)
  (define-values (at long) (part-of f n))
  (define count (if (zero? long) 0 (quotient (- long 4) (+ 4 size))))
  (for/list ([i (in-range (max 0 count))]) (cons (u32 (file-table f) (+ at (* 4 i))) (+ at (* 4 (add1 count)) (* size i)))))

;; ---- pieces -----------------------------------------------------------------------------------------

(define most-pieces 200000)
;; from, to: in the text. place: where it begins in the file. changes: settings for all its letters, or #f.
(struct piece (from to place wide? changes) #:transparent)
(define (read-pieces f)
  (define table (file-table f))
  (define-values (at long) (part-of f 33))
  (define end (+ at long))
  (let loop ([i at] [changes '()])
    (cond
      [(>= i end) (raise-user-error "This file is damaged.")]
      [(= (bytes-ref table i) 1)
       (define n (u16 table (+ i 1)))
       (define next (+ i 3 n))
       (when (> next end) (raise-user-error "This file is damaged."))
       (loop next (cons (subbytes table (+ i 3) next) changes))]
      [(= (bytes-ref table i) 2)
       (define its (list->vector (reverse changes)))
       (define start (+ i 5))
       (define count (quotient (- (min (u32 table (+ i 1)) (- end start)) 4) 12))
       (for/list ([k (in-range (max 0 (min most-pieces count)))]
                  #:when (< (u32 table (+ start (* 4 k))) (u32 table (+ start (* 4 (add1 k))))))
         (define from (u32 table (+ start (* 4 k))))
         (define said (+ start (* 4 (add1 count)) (* 8 k)))
         (define where (u32 table (+ said 2)))
         (define more (u16 table (+ said 6)))
         (define narrow? (bitwise-bit-set? where 30))
         (define place (let ([n (bitwise-and where #x3FFFFFFF)]) (if narrow? (quotient n 2) n)))
         (define to (u32 table (+ start (* 4 (add1 k)))))
         (when (> (+ place (* (- to from) (if narrow? 1 2))) (bytes-length (file-main f))) (raise-user-error "This file is damaged."))
         (piece from to place (not narrow?) (and (odd? more) (< (quotient more 2) (vector-length its)) (vector-ref its (quotient more 2)))))]
      [else (raise-user-error "This file is damaged.")])))
(define western "\u20AC\u0081\u201A\u0192\u201E\u2026\u2020\u2021\u02C6\u2030\u0160\u2039\u0152\u008D\u017D\u008F\u0090\u2018\u2019\u201C\u201D\u2022\u2013\u2014\u02DC\u2122\u0161\u203A\u0153\u009D\u017E\u0178")
;; A letter outside the first plane takes two places, and here too, so that places stay right: the second is a sign that is left out when it is written.
(define half #\uFFFE)
(define (piece-text f p from to)
  (define main (file-main f))
  (define (code at) (if (piece-wide? p) (u16 main (+ (piece-place p) (* 2 (- at (piece-from p))))) (bytes-ref main (+ (piece-place p) (- at (piece-from p))))))
  (define s (make-string (- to from)))
  (for ([at (in-range from to)] [i (in-naturals)])
    (define c (code at))
    (string-set! s i
      (cond [(and (not (piece-wide? p)) (<= 128 c 159)) (string-ref western (- c 128))]
            [(<= #xD800 c #xDBFF) (let ([d (if (< (add1 at) (piece-to p)) (code (add1 at)) 0)]) (if (<= #xDC00 d #xDFFF) (integer->char (+ #x10000 (* 1024 (- c #xD800)) (- d #xDC00))) #\uFFFD))]
            [(<= #xDC00 c #xDFFF) half]
            [else (integer->char c)])))
  s)

;; ---- what letters and paragraphs look like ------------------------------------------------------------

;; Runs of the file, as a vector of (vector from to what) by where they begin. n: the part that names their pages.
(define (read-runs f n read-page)
  (define-values (at long) (part-of f n))
  (define table (file-table f))
  (define count (if (zero? long) 0 (quotient (- long 4) 8)))
  (define seen (make-hasheqv))
  (define found
    (for*/list ([i (in-range (max 0 count))]
                [page (in-value (bitwise-and (u32 table (+ at (* 4 (add1 count)) (* 4 i))) #x3FFFFF))]
                #:unless (hash-ref seen page #f)
                [start (in-value (* 512 page))]
                #:when (<= (+ start 512) (bytes-length (file-main f)))
                [_ (in-value (hash-set! seen page #t))]
                [r (in-list (read-page (subbytes (file-main f) start (+ start 512))))])
      r))
  (list->vector (sort found < #:key (lambda (r) (vector-ref r 0)))))
(define (read-letter-page page)
  (define n (min 101 (bytes-ref page 511)))
  (for/list ([i (in-range n)])
    (define at (* 2 (bytes-ref page (+ (* 4 (add1 n)) i))))
    (define long (if (zero? at) 0 (bytes-ref page at)))
    (vector (u32 page (* 4 i)) (u32 page (* 4 (add1 i))) (and (> long 0) (<= (+ at 1 long) 512) (subbytes page (add1 at) (+ at 1 long))))))
;; what: (cons style settings).
(define (read-paragraph-page page)
  (define n (min 29 (bytes-ref page 511)))
  (for/list ([i (in-range n)])
    (define at (* 2 (bytes-ref page (+ (* 4 (add1 n)) (* 13 i)))))
    (define-values (from to)
      (cond [(zero? at) (values 0 0)]
            [(zero? (bytes-ref page at)) (if (< (add1 at) 511) (values (+ at 2) (+ at 2 (* 2 (bytes-ref page (add1 at))))) (values 0 0))]
            [else (values (add1 at) (+ at (* 2 (bytes-ref page at))))]))
    (vector (u32 page (* 4 i)) (u32 page (* 4 (add1 i))) (if (and (>= (- to from) 2) (<= to 512)) (cons (u16 page from) (subbytes page (+ from 2) to)) (cons 0 #f)))))
;; The run that a place of the file is in, or #f.
(define (find-run runs place)
  (let search ([low 0] [high (vector-length runs)])
    (cond
      [(>= low high) (let ([r (and (> low 0) (vector-ref runs (sub1 low)))]) (values (and r (< place (vector-ref r 1)) r) (if (< low (vector-length runs)) (vector-ref (vector-ref runs low) 0) +inf.0)))]
      [else (define middle (quotient (+ low high) 2))
            (if (<= (vector-ref (vector-ref runs middle) 0) place) (search (add1 middle) high) (search low middle))])))
;; What is said of the letter at a place, and where that ends.
(define (looks-at runs place)
  (define-values (r next) (find-run runs place))
  (define end (if r (vector-ref r 1) next))
  (values (and r (vector-ref r 2)) (if (eqv? end +inf.0) (+ place 10000000) end)))
(define (paragraph-at runs place)
  (define-values (r _next) (if place (find-run runs place) (values #f #f)))
  (if r (vector-ref r 2) (cons 0 #f)))
;; Settings that did not fit on a page.
(define (from-data f place)
  (define data (file-data f))
  (if (<= (+ place 2) (bytes-length data)) (subbytes data (+ place 2) (min (bytes-length data) (+ place 2 (u16 data place)))) #""))

;; ---- names ------------------------------------------------------------------------------------------

;; A list of names: of fonts, each with much else before it, or of people.
(define (read-names f n people?)
  (define-values (at long) (part-of f n))
  (define table (file-table f))
  (define end (+ at long))
  (cond
    [(< long 6) '()]
    [else
     (define-values (count start) (if (= (u16 table at) #xFFFF) (values (u16 table (+ at 2)) (+ at 6)) (values (u16 table at) (+ at 4))))
     (let loop ([i start] [left count])
       (cond
         [(or (zero? left) (>= (+ i 1) end)) '()]
         [people? (define next (+ i 2 (* 2 (u16 table i)))) (if (> next end) '() (cons (utf-16->string table (+ i 2) next) (loop next (sub1 left))))]
         [else
          (define next (+ i 1 (bytes-ref table i)))
          (if (> next end) '() (cons (if (> next (+ i 40)) (car (string-split (utf-16->string table (+ i 40) next) "\0" #:trim? #f)) "") (loop next (sub1 left))))]))]))

;; Names that follow one another with nothing before them, as those of who commented.
(define (read-authors f)
  (define-values (at long) (part-of f 36))
  (define table (file-table f))
  (define end (+ at long))
  (let loop ([i at])
    (define next (if (<= (+ i 2) end) (+ i 2 (* 2 (u16 table i))) +inf.0))
    (if (> next end) '() (cons (utf-16->string table (+ i 2) next) (loop next)))))
;; What each comment is about, by the number that the comment has for it: (cons from to).
(define (read-comment-ranges f)
  (define table (file-table f))
  (define-values (at long) (part-of f 37))
  (define begins (list->vector (read-places f 42 4)))
  (define ends (list->vector (map car (read-places f 43 0))))
  (for*/hasheqv ([i (in-range (if (< long 6) 0 (min (vector-length begins) (quotient (- long 6) 12))))]
                 [b (in-value (vector-ref begins i))]
                 [which (in-value (u16 table (cdr b)))]
                 #:when (< which (vector-length ends)))
    (values (u32 table (+ at 6 (* 12 i) 4)) (cons (car b) (vector-ref ends which)))))
(define (read-comment-dates f)
  (define-values (at long) (part-of f 112))
  (for/vector ([i (in-range (quotient long 18))]) (u32 (file-table f) (+ at (* 18 i)))))

;; ---- styles -----------------------------------------------------------------------------------------

;; built-in: the number that Word has for its own ones: 0 is Normal, 1 to 9 are headings. base: another's place, or #f. Both settings as in the text.
(struct style (name kind built-in base letters paragraph) #:transparent)
;; The number of the font that letters have where no style says any, or #f.
(define (read-usual-font f)
  (define-values (at long) (part-of f 1))
  (and (>= long 20) (>= (u16 (file-table f) at) 18) (u16 (file-table f) (+ at 14))))
;; By their places; #f for one that is not there.
(define (read-styles f)
  (define-values (at long) (part-of f 1))
  (define table (file-table f))
  (define end (+ at long))
  (cond
    [(< long 20) '()]
    [else
     (define head (u16 table at))
     (define count (u16 table (+ at 2)))
     (define fixed (u16 table (+ at 4)))
     (let loop ([i (+ at 2 head)] [left count])
       (cond
         [(or (zero? left) (> (+ i 2) end)) '()]
         [else
          (define size (u16 table i))
          (define next (+ i 2 size))
          (if (> next end) '() (cons (and (> size fixed) (read-style (subbytes table (+ i 2) next) fixed)) (loop next (sub1 left))))]))]))
(define (read-style bs fixed)
  (define second-word (u16 bs 2))
  (define kind (case (bitwise-and second-word 15) [(1) 'paragraph] [(2) 'letters] [else #f]))
  (define base (quotient second-word 16))
  (define long (u16 bs fixed))
  (define after (+ fixed 2 (* 2 long)))
  (define name (if (<= after (bytes-length bs)) (utf-16->string bs (+ fixed 2) after) ""))
  ;; what it says stands on even places: of paragraphs first, with its own number before it
  (define parts
    (let loop ([i (+ after 2)] [left (bitwise-and (u16 bs 4) 15)])
      (define at (+ i (remainder i 2)))
      (if (or (zero? left) (> (+ at 2) (bytes-length bs))) '()
          (let ([end (min (bytes-length bs) (+ at 2 (u16 bs at)))]) (cons (subbytes bs (+ at 2) end) (loop end (sub1 left)))))))
  (define (part i) (if (< i (length parts)) (list-ref parts i) #""))
  (define of-paragraph (let ([p (if (eq? kind 'paragraph) (part 0) #"")]) (if (> (bytes-length p) 2) (subbytes p 2) #"")))
  (and kind (style (first (string-split (string-append name ",") "," #:trim? #f)) kind (bitwise-and (u16 bs 0) 4095) (and (< base 4095) base)
                   (read-letter-settings (part (if (eq? kind 'paragraph) 1 0))) (read-paragraph-settings of-paragraph))))

;; ---- sections ---------------------------------------------------------------------------------------

(define most-sections 2000)
;; (cons to settings) of each. text: how long the text is.
(define (read-sections f text)
  (define main (file-main f))
  (define said (take-up-to (read-places f 6 12) most-sections))
  (for/list ([s (in-list said)] [next (in-list (append (if (null? said) '() (cdr said)) (list #f)))])
    (define at (u32 (file-table f) (+ (cdr s) 2)))
    (define long (if (< (+ at 2) (bytes-length main)) (u16 main at) 0))
    (cons (if next (car next) text) (read-section-settings (if (zero? long) #"" (subbytes main (+ at 2) (min (bytes-length main) (+ at 2 long))))))))
(define (take-up-to l n) (if (< (length l) n) l (take l n)))
(define (read-even-pages? f)
  (define-values (at long) (part-of f 31))
  (and (> long 0) (odd? (bytes-ref (file-table f) at))))

;; ---- lists ------------------------------------------------------------------------------------------

;; kind: a number of [MS-OSHARED]'s MSONFC. text: a list of strings and numbers, each number the level whose own stands there. suffix: 'tab, 'space or 'nothing.
(struct level (start kind text suffix paragraph letters) #:transparent)
;; The number of each list -> its levels.
(define (read-lists f)
  (define table (file-table f))
  (define-values (at long) (part-of f 73))
  (define count (if (< long 2) 0 (min (u16 table at) (quotient (- long 2) 28))))
  (define-values (lists _end)
    (for/fold ([lists (hasheqv)] [i (+ at 2 (* 28 count))]) ([k (in-range count)])       ; the levels stand after the lists, whether or not long counts them
      (define said (+ at 2 (* 28 k)))
      (define-values (levels next)
        (for/fold ([levels '()] [i i] #:result (values (reverse levels) i)) ([_ (in-range (if (odd? (bytes-ref table (+ said 26))) 1 9))])
          (define-values (l next) (read-level table i))
          (values (cons l levels) next)))
      (values (hash-set lists (u32 table said) levels) next)))
  lists)
(define (read-level table i)
  (define of-letters (bytes-ref* table (+ i 24)))
  (define of-paragraph (bytes-ref* table (+ i 25)))
  (define a (+ i 28))
  (define b (+ a of-paragraph))
  (define c (+ b of-letters))
  (define long (u16 table c))
  (define next (+ c 2 (* 2 long)))
  (when (> next (bytes-length table)) (raise-user-error "This file is damaged."))
  (define text (for/list ([k (in-range long)]) (let ([n (u16 table (+ c 2 (* 2 k)))]) (cond [(< n 9) n] [(<= #xD800 n #xDFFF) "\uFFFD"] [else (string (integer->char n))]))))
  (values (level (s32 table i) (bytes-ref table (+ i 4)) text (case (bytes-ref table (+ i 15)) [(1) 'space] [(2) 'nothing] [else 'tab])
                 (read-paragraph-settings table a b) (read-letter-settings table b c))
          next))
(define (bytes-ref* bs i) (if (< i (bytes-length bs)) (bytes-ref bs i) (raise-user-error "This file is damaged.")))
;; What paragraphs name, counted from 1: each (cons list starts), starts: level -> the number that it begins again with.
(define (read-overrides f)
  (define table (file-table f))
  (define-values (at long) (part-of f 74))
  (define count (if (< long 4) 0 (min (u32 table at) (quotient (- long 4) 16))))
  (define end (+ at long))
  (define-values (all _i)
    (for/fold ([all '()] [i (+ at 4 (* 16 count))]) ([k (in-range count)])
      (define said (+ at 4 (* 16 k)))
      ;; what follows it is only a help: where it is not as it should be, the list is taken as it is
      (define-values (starts next)
        (if (and i (<= (+ i 4) end))
            (for/fold ([starts (hasheqv)] [i (+ i 4)]) ([_ (in-range (bytes-ref table (+ said 12)))])
              (cond
                [(and i (<= (+ i 8) end))
                 (define flags (u32 table (+ i 4)))
                 (define-values (l next) (if (bitwise-bit-set? flags 5) (read-level table (+ i 8)) (values #f (+ i 8))))
                 (values (if (bitwise-bit-set? flags 4) (hash-set starts (bitwise-and flags 15) (if l (level-start l) (s32 table i))) starts) next)]
                [else (values starts #f)]))
            (values (hasheqv) #f)))
      (values (cons (cons (u32 table said) starts) all) next)))
  (reverse all))
