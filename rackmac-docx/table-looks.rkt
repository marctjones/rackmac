#lang racket/base
;; How a table looks: where it is, the lines round its cells, the margins in them, what fills them and where words stand in a high one, from what its style, the table itself, a row and a cell say, and which parts
;; of the table its style tells apart each cell is in (docs/WORD-PROCESSOR.md, section 7). It is given in Rally's own names, for the breaks of a text (text.rkt).
;;
;; A line between two cells is one, though both can say something of it. What is nearer to the cell counts: the cell itself, then the table (or its row, where that has
;; exceptions), then the style's part of a table, such as the first row, and then the style. Of two that are as near the wider one counts.
;;
;; Rally's table has one line outside and one inside, and a cell says where it differs. So those that most of the table has are said of the table, and the others of
;; the cells beside them. So it is with the margins too.
(require racket/contract/base racket/list "grid.rkt" "model.rkt" "styles.rkt" "xml.rkt")
(provide (contract-out
          ;; style: the id of its style, or #f. rows, placed-rows: as grid.rkt gives them.
          ;; of-table: what the table's break says, a list of pairs. of-cell: of the cell at a row and a column, or of a place where the row has none, what its break says.
          ;; style-of: the style of what is in that cell, as paragraph-format and run-format take it.
          ;; out-by-margin?: whether the table's edge is out by the margin of its cells, so that its words are in line with those around it.
          [table-looks (-> styles? (or/c #f string?) tbl? (listof row?) (listof (listof placed?)) exact-positive-integer? boolean?
                           (values (listof pair?) (-> exact-nonnegative-integer? exact-nonnegative-integer? (listof pair?)) (-> exact-nonnegative-integer? exact-nonnegative-integer? any/c)))]
          [heading-row? (-> row? boolean?)]
          ;; How high a row is at least, in pixels, or (list 'exactly height); #f when it says nothing.
          [row-height (-> row? (or/c #f real? list?))]))

(define (int s) (and s (string->number s 10)))
(define (on? e) (and e (not (member (x-attr e 'w:val) '("0" "false" "off")))))
(define (row-properties r) (element-in (row-kids r) 'w:trPr))
(define (heading-row? r) (let ([p (row-properties r)]) (and p (on? (x-kid p 'w:tblHeader)) #t)))

;; One that is as high as this at least is what a row without a rule is in Word too.
(define (row-height r)
  (define e (kid (row-properties r) 'w:trHeight))
  (define n (and e (int (x-attr e 'w:val))))
  (and n (> n 0) (if (equal? (x-attr e 'w:hRule) "exact") (list 'exactly (/ n 15)) (/ n 15))))

;; ---- what an element says -------------------------------------------------------------------------------

;; A line is 'none, a width in pixels, (list width "#rrggbb"), or (list width color kind) with #f or a colour, as Rally has them. One that is automatic or nearly black has the colour that the view gives to the lines of tables, as
;; such letters have that of its text, or it could not be seen on a dark page.
(define (line-in e)
  (define kind (x-attr e 'w:val))
  (cond
    [(member kind '("nil" "none")) 'none]
    [else
     (define its-kind (cond [(regexp-match? #rx"^(double|triple|doubleWave|thin|thick.)" kind) 'double] [(string=? kind "dotted") 'dotted] [(regexp-match? #rx"^d(ash|ot)" kind) 'dashed] [else 'solid]))
     ;; Word says of a double line how wide each of the two is, and what is between them is as wide; of the others here that are more than one the width of the thickest
     (define width (* (case kind [("double" "doubleWave") 3] [("triple") 5] [else (if (eq? its-kind 'double) 2 1)])
                      (/ (max 1 (or (int (x-attr e 'w:sz)) 4)) 6)))      ; from eighths of a point
     (define hex (let ([c (x-attr e 'w:color)]) (and c (regexp-match? #px"^[0-9A-Fa-f]{6}$" c) (string-append "#" (string-downcase c)))))
     (define color (and hex (for/or ([i (in-list '(1 3 5))]) (> (string->number (substring hex i (+ i 2)) 16) 48)) (string->immutable-string hex)))
     (cond [(not (eq? its-kind 'solid)) (list width color its-kind)] [color (list width color)] [else width])]))
;; Of w:tblBorders or w:tcBorders: side -> line. In a table that is read from the right the start is there, as Rally has it too.
(define side-names '((w:top . top) (w:left . start) (w:start . start) (w:bottom . bottom) (w:right . end) (w:end . end) (w:insideH . across) (w:insideV . down)))
(define (lines-in e)
  (for*/hasheq ([k (in-list (if e (x-elements e) '()))] [side (in-value (assq (x-name k) side-names))] #:when side) (values (cdr side) (line-in k))))
;; Of w:tblCellMar or w:tcMar: side -> pixels
(define (margins-in e)
  (for*/hasheq ([k (in-list (if e (x-elements e) '()))] [side (in-value (assq (x-name k) side-names))] #:when side
                [w (in-value (if (equal? (x-attr k 'w:type) "nil") 0 (int (x-attr k 'w:w))))] #:when w)
    (values (cdr side) (/ (max 0 w) 15))))
;; Of a w:shd the colour, or 'none where it says that there is none; #f without one
(define (fill-in e)
  (define k (and e (x-kid e 'w:shd)))
  (and k (let ([c (shading k)]) (if (and c (regexp-match? #px"^[0-9A-Fa-f]{6}$" c)) (string->immutable-string (string-append "#" (string-downcase c))) 'none))))
(define (kid e name) (and e (x-kid e name)))
;; Of a w:tcPr where the words stand, or #f. Word's fourth way, spread over all of the height, is as at the top here.
(define (place-in e)
  (define k (kid e 'w:vAlign))
  (and k (case (x-attr k 'w:val) [("center") 'center] [("bottom") 'bottom] [else 'top])))
(define (over under above) (for/fold ([h under]) ([(k v) (in-hash above)]) (hash-set h k v)))

;; ---- the parts of a table that a style tells apart --------------------------------------------------------

;; Which of them the table asks for, rows and columns for its bands. One that says nothing has the bands.
(define (parts-asked properties)
  (define look (kid properties 'w:tblLook))
  (define bits (or (and look (string->number (or (x-attr look 'w:val) "") 16)) 0))
  (for/list ([name (in-list '(first-row last-row first-column last-column rows columns))]
             [attribute (in-list '(w:firstRow w:lastRow w:firstColumn w:lastColumn w:noHBand w:noVBand))]
             [bit (in-list '(#x20 #x40 #x80 #x100 #x200 #x400))]
             #:when (let ([said (and look (x-attr look attribute))])
                      (define set? (if said (and (member said '("1" "true" "on")) #t) (not (zero? (bitwise-and bits bit)))))
                      (if (memq name '(rows columns)) (not set?) set?)))
    name))

;; A part with where it is: name, and its first and last row and column.
(struct region (name top bottom left right))
;; -> of a cell the regions that it is in, those that count more later
(define (regions-of asked rows columns row-band column-band)
  (define (asks? name) (and (memq name asked) #t))
  (define-values (last-row last-column) (values (sub1 rows) (sub1 columns)))
  (define-values (top left) (values (if (asks? 'first-row) 1 0) (if (asks? 'first-column) 1 0)))
  (define bottom (if (and (asks? 'last-row) (> rows 1)) (sub1 last-row) last-row))
  (define right (if (and (asks? 'last-column) (> columns 1)) (sub1 last-column) last-column))
  (define (band at first last size) (define n (quotient (- at first) size)) (define from (+ first (* n size))) (values (even? n) from (min last (+ from size -1))))
  (lambda (r c)
    (define-values (first-row? last-row? first-column? last-column?)
      (values (and (asks? 'first-row) (= r 0)) (and (asks? 'last-row) (> r 0) (= r last-row)) (and (asks? 'first-column) (= c 0)) (and (asks? 'last-column) (> c 0) (= c last-column))))
    (filter values
            (list (region "wholeTable" 0 last-row 0 last-column)
                  (and (asks? 'columns) (<= left c right)
                       (let-values ([(one? from to) (band c left right column-band)]) (region (if one? "band1Vert" "band2Vert") top bottom from to)))
                  (and (asks? 'rows) (<= top r bottom)
                       (let-values ([(one? from to) (band r top bottom row-band)]) (region (if one? "band1Horz" "band2Horz") from to left right)))
                  (and first-row? (region "firstRow" 0 0 0 last-column))
                  (and last-row? (region "lastRow" r r 0 last-column))
                  (and first-column? (region "firstCol" 0 last-row 0 0))
                  (and last-column? (region "lastCol" 0 last-row c c))
                  (and first-row? first-column? (region "nwCell" 0 0 0 0))
                  (and first-row? last-column? (region "neCell" 0 0 c c))
                  (and last-row? first-column? (region "swCell" r r 0 0))
                  (and last-row? last-column? (region "seCell" r r c c))))))

;; ---- the whole table --------------------------------------------------------------------------------------

;; A cell where it is: its first row and column, and the ones after its last.
(struct spot (cell row column row-end column-end))

(define (table-looks sts style t rows placed-rows columns out-by-margin?)
  (define count (length rows))
  (define properties (element-in (tbl-kids t) 'w:tblPr))
  (define styled (table-style-parts sts style '()))
  (define conditions (table-conditions sts style))       ; the name of a part -> what the style says of it

  ;; ---- which cell is where
  (define spots (for/vector ([_ (in-range count)]) (make-vector columns #f)))
  (define (spot-at r c) (and (< -1 r count) (< -1 c columns) (vector-ref (vector-ref spots r) c)))
  (let loop ([left placed-rows] [r 0])
    (unless (null? left)
      (for ([p (in-list (first left))] #:unless (eq? (placed-merge p) 'continue))
        (define its (spot (placed-cell p) r (placed-column p) (+ r (rows-covered p (rest left))) (+ (placed-column p) (placed-span p))))
        (for* ([i (in-range r (spot-row-end its))] [j (in-range (spot-column its) (spot-column-end its))]) (vector-set! (vector-ref spots i) j its)))
      (loop (rest left) (add1 r))))

  ;; ---- the parts of the table that each is in
  (define (band-size name) (max 1 (or (for*/last ([e (in-list styled)] [k (in-value (kid (kid e 'w:tblPr) name))] #:when k [n (in-value (int (x-attr k 'w:val)))] #:when n) n) 1)))
  (define regions-at
    (let ([of (if (hash-empty? conditions) (lambda (_r _c) '()) (regions-of (parts-asked properties) count columns (band-size 'w:tblStyleRowBandSize) (band-size 'w:tblStyleColBandSize)))])
      (lambda (r c) (filter (lambda (g) (hash-has-key? conditions (region-name g))) (of r c)))))
  (define (style-of r c)
    (define its (map region-name (regions-at r c)))
    (if (null? its) style (cons style its)))

  ;; ---- lines
  (define style-lines (for/fold ([h (hasheq)]) ([e (in-list styled)]) (over (over h (lines-in (kid (kid e 'w:tblPr) 'w:tblBorders))) (lines-in (kid (kid e 'w:tcPr) 'w:tcBorders)))))
  (define table-lines (lines-in (kid properties 'w:tblBorders)))
  (define row-lines
    (for/vector ([r (in-list rows)]) (let ([own (lines-in (kid (element-in (row-kids r) 'w:tblPrEx) 'w:tblBorders))]) (if (hash-empty? own) table-lines (over table-lines own)))))
  (define own-lines (make-hasheq))       ; a cell -> what it says itself
  (define (own-lines-of s) (hash-ref! own-lines s (lambda () (lines-in (kid (element-in (cell-kids (spot-cell s)) 'w:tcPr) 'w:tcBorders)))))
  ;; What a cell says of a side of its place (r, c): (cons how near it says it, the line), or #f. outer?: whether nothing is beside it there
  (define (said s r c side outer?)
    (define between (if (memq side '(top bottom)) 'across 'down))
    (define (its h at-edge?) (hash-ref h (if at-edge? side between) #f))
    (define (nearness n v) (and v (cons n v)))
    (or (nearness 4 (hash-ref (own-lines-of s) side #f))
        (nearness 3 (its (vector-ref row-lines r) outer?))
        (nearness 2 (for/or ([g (in-list (reverse (regions-at (spot-row s) (spot-column s))))])
                      (define edge?
                        (case side [(top) (<= r (region-top g))] [(bottom) (>= r (region-bottom g))] [(start) (<= c (region-left g))] [else (>= c (region-right g))]))
                      (its (condition-lines (hash-ref conditions (region-name g))) edge?)))
        (nearness 1 (its style-lines outer?))))
  (define (width l) (cond [(eq? l 'none) 0] [(pair? l) (first l)] [else l]))
  (define (beside r c side) (case side [(top) (values (sub1 r) c 'bottom)] [(bottom) (values (add1 r) c 'top)] [(start) (values r (sub1 c) 'end)] [else (values r (add1 c) 'start)]))
  ;; The line at a side of a place, with the cell that it comes from; #f inside a merged cell. Of two cells that say as much it is the first one's.
  (define (line-at r c side)
    (define-values (i j other) (beside r c side))
    (define-values (here there) (values (spot-at r c) (spot-at i j)))
    (define here-first? (and (memq side '(bottom end)) #t))
    (cond
      [(and here (eq? here there)) #f]
      [else
       (define a (cons here (and here (said here r c side (not there)))))
       (define b (cons there (and there (said there i j other (not here)))))
       (define-values (one two) (if here-first? (values a b) (values b a)))
       (define-values (p q) (values (cdr one) (cdr two)))
       (cond [(and p q (or (< (car p) (car q)) (and (= (car p) (car q)) (< (width (cdr p)) (width (cdr q)))))) (cons (cdr q) (car two))]
             [p (cons (cdr p) (car one))]
             [q (cons (cdr q) (car two))]
             [else (cons 'none (or (car one) (car two)))])]))
  (define sides '(top end bottom start))
  (define (outside? r c side) (case side [(top) (= r 0)] [(bottom) (= r (sub1 count))] [(start) (= c 0)] [else (= c (sub1 columns))]))
  (define all-lines      ; (list row column side) -> the line and whose it is
    (for*/hash ([r (in-range count)] [c (in-range columns)] [side (in-list sides)] [l (in-value (line-at r c side))] #:when l) (values (list r c side) l)))
  (define (usual outer? default) (most-common (for/list ([(at l) (in-hash all-lines)] #:when (eq? outer? (apply outside? at))) (car l)) default))
  ;; a table of one cell has none inside, and says how those of its next row will be
  (define its-between (let ([all (over style-lines table-lines)]) (hash-ref all 'across (lambda () (hash-ref all 'down 'none)))))
  (define-values (outside inside) (values (usual #t 'none) (usual #f its-between)))
  (define (places-at s side)
    (case side
      [(top) (for/list ([j (in-range (spot-column s) (spot-column-end s))]) (list (spot-row s) j side))]
      [(bottom) (for/list ([j (in-range (spot-column s) (spot-column-end s))]) (list (sub1 (spot-row-end s)) j side))]
      [(start) (for/list ([i (in-range (spot-row s) (spot-row-end s))]) (list i (spot-column s) side))]
      [else (for/list ([i (in-range (spot-row s) (spot-row-end s))]) (list i (sub1 (spot-column-end s)) side))]))
  (define (line-of place) (car (hash-ref all-lines place '(none . #f))))
  (define (same-along? places) (null? (rest (remove-duplicates (map line-of places)))))
  ;; What the break at a place says: the lines of its cell that are not the table's. A line between two cells is said by the one that it comes from, so that a row
  ;; that is put in beside the other does not get it. One that is not the same all along that cell is left to those beside it.
  (define (lines-of r c)
    (define s (or (spot-at r c) (spot #f r c (add1 r) (add1 c))))
    (define (says-itself? side) (and (spot-cell s) (hash-has-key? (own-lines-of s) side)))
    (define (other-cannot? place)
      (define-values (i j other) (apply beside place))
      (define its (spot-at i j))
      (not (and its (same-along? (places-at its other)))))
    (for*/list ([side (in-list sides)]
                [places (in-value (places-at s side))]
                [its (in-value (line-of (first places)))]
                #:when (and (same-along? places) (not (equal? its (if (apply outside? (first places)) outside inside)))
                            (or (says-itself? side) (for/or ([p (in-list places)]) (or (eq? (cdr (hash-ref all-lines p '(none . #f))) s) (other-cannot? p))))))
      (cons (side-key side) its)))

  ;; ---- margins and fills
  (define table-margins
    (for/fold ([h (hasheq 'top 0 'end usual-margin 'bottom 0 'start usual-margin)]) ([e (in-list (append (map (lambda (e) (kid e 'w:tblPr)) styled) (list properties)))])
      (over h (margins-in (kid e 'w:tblCellMar)))))
  (define all-spots (remove-duplicates (for*/list ([its (in-vector spots)] [s (in-vector its)] #:when s) s) eq?))
  (define all-margins
    (for/hasheq ([s (in-list all-spots)])
      (define its (over (over table-margins (margins-in (kid (element-in (row-kids (list-ref rows (spot-row s))) 'w:tblPrEx) 'w:tblCellMar)))
                        (margins-in (kid (element-in (cell-kids (spot-cell s)) 'w:tcPr) 'w:tcMar))))
      (values s (for/list ([side (in-list sides)]) (hash-ref its side)))))
  (define margins (most-common (hash-values all-margins) '(0 0 0 0)))
  (define (margins-of s) (let ([its (hash-ref all-margins s)]) (if (equal? its margins) '() (list (cons 'cell-margins its)))))
  (define table-fill
    (or (fill-in properties) (for/or ([e (in-list (reverse styled))]) (or (fill-in (kid e 'w:tcPr)) (fill-in (kid e 'w:tblPr))))))
  (define (fill-of s)
    (define its
      (or (fill-in (element-in (cell-kids (spot-cell s)) 'w:tcPr))
          (for/or ([g (in-list (reverse (regions-at (spot-row s) (spot-column s))))]) (condition-fill (hash-ref conditions (region-name g))))
          table-fill))
    (if (string? its) (list (cons 'fill its)) '()))

  ;; ---- where words stand in a cell, and the table on the page
  (define table-place (for/or ([e (in-list (reverse styled))]) (place-in (kid e 'w:tcPr))))
  (define (place-of s)
    (define its
      (or (place-in (element-in (cell-kids (spot-cell s)) 'w:tcPr))
          (for/or ([g (in-list (reverse (regions-at (spot-row s) (spot-column s))))]) (condition-place (hash-ref conditions (region-name g))))
          table-place))
    (if (memq its '(center bottom)) (list (cons 'vertical-align its)) '()))
  ;; what the table says of itself, or else the style
  (define (its-own name) (or (kid properties name) (for/or ([e (in-list (reverse styled))]) (kid (kid e 'w:tblPr) name))))
  (define align (let ([e (its-own 'w:jc)]) (case (and e (x-attr e 'w:val)) [("center") 'center] [("right" "end") 'end] [else 'start])))
  ;; Rally cuts off what is before the text (rally #663), so a table does not start further out than that (#1071)
  (define indent
    (max 0 (- (let* ([e (its-own 'w:tblInd)] [n (and e (member (x-attr e 'w:type) '(#f "dxa")) (int (x-attr e 'w:w)))]) (if n (/ n 15) 0))
              (if out-by-margin? (last margins) 0))))

  (values (append (list (cons 'table-lines (list outside inside)) (cons 'cell-margins margins))
                  (cond [(not (eq? align 'start)) (list (cons 'table-align align))] [(zero? indent) '()] [else (list (cons 'table-indent indent))]))
          (lambda (r c) (append (let ([s (spot-at r c)]) (if s (append (fill-of s) (place-of s) (margins-of s)) '())) (lines-of r c)))
          style-of))

(define usual-margin 23/3)       ; 115 twips, where neither the table nor a style says it
(define (side-key side) (case side [(top) 'cell-top] [(end) 'cell-end] [(bottom) 'cell-bottom] [else 'cell-start]))
;; The first of those that there are most of
(define (most-common l default)
  (if (null? l)
      default
      (let ([counts (for/fold ([h (hash)]) ([v (in-list l)]) (hash-update h v add1 0))])
        (define most (apply max (hash-values counts)))
        (first (sort (for/list ([(v n) (in-hash counts)] #:when (= n most)) v) string<? #:key (lambda (v) (format "~s" v)))))))

;; What a style says of one part of a table: its lines, its fill or #f, and where words stand in its cells or #f.
(struct condition (lines fill place))
(define (table-conditions sts style)
  (define its (table-style-parts sts style '()))
  (for*/fold ([h (hash)]) ([e (in-list its)] [k (in-list (x-kids-named e 'w:tblStylePr))])
    (define lines (over (lines-in (kid (kid k 'w:tblPr) 'w:tblBorders)) (lines-in (kid (kid k 'w:tcPr) 'w:tcBorders))))
    (define fill (or (fill-in (kid k 'w:tcPr)) (fill-in (kid k 'w:tblPr))))
    (define place (place-in (kid k 'w:tcPr)))
    (hash-update h (x-attr k 'w:type) (lambda (before) (condition (over (condition-lines before) lines) (or fill (condition-fill before)) (or place (condition-place before))))
                 (condition (hasheq) #f #f))))
