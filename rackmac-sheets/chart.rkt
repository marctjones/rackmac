#lang racket/base
;; The charts in Excel files, slides and Word documents (DrawingML, ECMA-376 part 1, chapter 21.2): one part of the package each, the same in all three.
;; Read are bars and columns, lines, pies and scattered points, with the values that the program kept beside them (docs/CHARTS.md). No formula is worked out,
;; and nothing outside the file is opened. rackmac-shell/chart-paint.rkt draws a chart.
(require racket/contract/base racket/list racket/string
         "../rackmac-docx/drawing-colors.rkt" "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "number-format.rkt" "scan.rkt")
(define ink/c (or/c #f string?))         ; "#rrggbb" or "#aarrggbb"
(define fill/c any/c)                    ; a colour, a gradient as fill-in gives it, 'none, or #f when the file says nothing
(define values/c (vectorof (or/c #f real?) #:flat? #t))
(provide
 (contract-out
  ;; groups: one for each kind of marks in it, such as columns with a line over them; the first drawn first. categories: words along the axis.
  ;; blanks: what a missing value is. legend: where it is, or #f. ground: behind all of it; ink, size: of the words, in points.
  [struct chart ([title (or/c #f string?)] [groups (non-empty-listof group?)] [categories (vectorof string? #:flat? #t)] [blanks (or/c 'gap 'zero 'span)]
                 [legend (or/c #f 'right 'left 'top 'bottom)] [ground fill/c] [ink ink/c] [size (>/c 0)])]
  ;; stacked: 'percent for parts of a whole. sideways?: bars that lie. gap: between two categories' bars, and overlap: of the bars in one, both in
  ;; widths of a bar. hole: of a ring, in its radius, 0 for a pie. turn: where its first slice begins, in degrees from the top.
  ;; across: the axis of the categories, or of the x values; up: that of the values. second?: whether they are at the other side.
  [struct group ([kind (or/c 'bar 'line 'pie 'scatter)] [series (listof series?)] [stacked (or/c #f 'sum 'percent)] [sideways? boolean?] [gap (>=/c 0)]
                 [overlap (real-in -1 1)] [hole (real-in 0 1)] [turn real?] [across (or/c #f axis?)] [up (or/c #f axis?)] [second? boolean?])]
  ;; xs: of scattered points, or #f. parts: point -> its own fill. line: (vector width fill dash _ _) in points, or #f. mark?: a dot at each point.
  ;; said: which words stand at a point, of 'value 'percent 'category 'series. format: of the values.
  [struct series ([name string?] [values values/c] [xs (or/c #f values/c)] [fill fill/c] [parts (hash/c exact-nonnegative-integer? any/c)] [line (or/c #f vector?)]
                  [mark? boolean?] [mark-fill fill/c] [smooth? boolean?] [said (listof symbol?)] [format number-format?])]
  ;; low, high, step: #f where the program chooses. grid: the colour of the lines across, or #f for none. log: its base, or #f.
  [struct axis ([title (or/c #f string?)] [hidden? boolean?] [labels? boolean?] [low (or/c #f real?)] [high (or/c #f real?)] [step (or/c #f (>/c 0))]
                [backwards? boolean?] [log (or/c #f (>/c 1))] [grid ink/c] [format (or/c #f number-format?)])]
  ;; Of the outermost element of a chart's part. A string says in words for the person why it is not shown. values-at: what a reference such as
  ;; Sheet1!$B$2:$B$7 holds, a list of numbers, strings and #f, for a file whose program kept no values in the chart; or #f.
  [read-chart (->* ((or/c #f x?) palette?) (#:values-at (-> string? (or/c #f list?)) #:date1904? boolean?) (or/c chart? string?))]
  ;; The chart that a graphic frame shows, given its graphicData and what the frame's part refers to; #f when it holds none.
  [chart-in-frame (->* (office-file? x? hash? palette?) (#:values-at (-> string? (or/c #f list?)) #:date1904? boolean?) (or/c #f chart? string?))]
  [chart-words (-> (or/c chart? string?) string?)]))          ; for who cannot see it: its title, its kind and its numbers

(struct chart (title groups categories blanks legend ground ink size) #:transparent)
(struct group (kind series stacked sideways? gap overlap hole turn across up second?) #:transparent)
(struct series (name values xs fill parts line mark? mark-fill smooth? said format) #:transparent)
(struct axis (title hidden? labels? low high step backwards? log grid format) #:transparent)

(define most-series 256)
(define most-points 50000)      ; of all series together
(define missing "This chart is missing from the file.")
(define damaged "This chart cannot be shown. It is damaged.")

;; ---- finding one ------------------------------------------------------------------------------------

(define (chart-in-frame f data relations p #:values-at [values-at (lambda (_) #f)] #:date1904? [date1904? #f])
  (define uri (x-attr data 'uri ""))
  (cond
    [(regexp-match? #rx"/chart$" uri)
     (define c (first-named data "chart"))
     (define r (hash-ref relations (or (and c (for/or ([a (in-list (x-attrs c))]) (and (regexp-match? #rx"(^|:)id$" (symbol->string (car a))) (cdr a)))) "") #f))
     (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a chart was not read: ~a" (exn-message e)) damaged)])      ; what is no XML raises other than what is no zip
      
       (read-chart (and r (office-tree f (cdr r))) p #:values-at values-at #:date1904? date1904?))]
    [(regexp-match? #rx"/chartex$" uri) (not-shown "of a kind that came with Office 2016")]
    [else #f]))
(define (not-shown kind) (format "This chart is ~a. Rackmac does not show it yet; it stays in the file." kind))

;; ---- small things -----------------------------------------------------------------------------------

(define (the e . names) (for/fold ([e e]) ([n (in-list names)]) (first-named e n)))
(define (val e name [usual #f]) (let ([k (first-named e name)]) (if k (x-attr k 'val usual) usual)))
(define (number e name) (let ([s (val e name)]) (and s (finite (read-number (string-trim s "%" #:left? #f))))))
(define (finite v) (and (real? v) (< -1e200 v 1e200) v))
(define (within v low high usual) (if v (max low (min high v)) usual))
;; An element that is there without a value says yes.
(define (on? e name [without #f]) (let ([k (first-named e name)]) (if k (true? (x-attr k 'val "1")) without)))
(define (index-of-point e name) (let ([n (number e name)]) (and (exact-nonnegative-integer? n) (< n most-points) n)))
(define (all-text e)       ; of its paragraphs, with a space between two
  (define (texts e) (append* (for/list ([k (in-list (x-elements e))]) (if (string=? (local-name k) "t") (list (x-text k)) (texts k)))))
  (define all (string-join (for/list ([p (in-list (named e "p"))]) (string-append* (texts p))) " "))
  (and (not (string=? (string-trim all) "")) (string-trim all)))

;; ---- data -------------------------------------------------------------------------------------------

;; What val, cat, xVal, yVal and tx hold: a vector of numbers, strings and #f, and the format of the numbers; #f and #f for nothing. A point that is not in
;; the file is missing, whatever the file says of how many there are.
(define (data-in e values-at)
  (define ref (and e (or (first-named e "numRef") (first-named e "strRef") (first-named e "multiLvlStrRef"))))
  (define kept (or (and ref (or (first-named ref "numCache") (first-named ref "strCache") (first-named ref "multiLvlStrCache")))
                   (and e (or (first-named e "numLit") (first-named e "strLit")))))
  (define code (let ([c (first-named kept "formatCode")]) (and c (x-text c))))
  (define numbers? (and kept (member (local-name kept) '("numCache" "numLit")) #t))
  (define (points-of level)
    (define found
      (for*/list ([pt (in-list (named level "pt"))] [i (in-value (read-number (x-attr pt 'idx "")))] #:when (and (exact-nonnegative-integer? i) (< i most-points)))
        (define v (let ([v (first-named pt "v")]) (if v (x-text v) "")))
        (cons i (if numbers? (read-number (string-trim v)) v))))
    (define all (make-vector (for/fold ([n 0]) ([f (in-list found)]) (max n (add1 (car f)))) #f))
    (for ([f (in-list found)]) (vector-set! all (car f) (cdr f)))
    all)
  ;; the first level is the one nearest to the axis
  (define its (and kept (points-of (or (first-named kept "lvl") kept))))
  ;; the cells come first: they may have been changed since the file was given its copy of them
  (define f (and ref (first-named ref "f")))
  (define found (and f (values-at (x-text f))))
  (cond
    [(and found (ormap values found)) (values (list->vector (if (> (length found) most-points) (take found most-points) found)) code)]
    [(and its (positive? (vector-length its))) (values its code)]
    [else (values #f code)]))
(define (numbers-of v) (for/vector #:length (vector-length v) ([x (in-vector v)]) (finite x)))
(define (format-of code) (and code (parse-number-format code)))
(define (words-of v code date1904?)
  (define its (or (format-of code) general-format))
  (for/vector #:length (vector-length v) ([x (in-vector v)])
    (cond [(real? x) (let-values ([(s _color) (format-number its x #:date1904? date1904?)]) (string-trim s))] [(string? x) x] [else ""])))

;; ---- a chart ----------------------------------------------------------------------------------------

(define kinds
  (hash "barChart" 'bar "bar3DChart" 'bar "lineChart" 'line "line3DChart" 'line "pieChart" 'pie "pie3DChart" 'pie "doughnutChart" 'pie "scatterChart" 'scatter))
(define other-kinds
  (hash "areaChart" "an area chart" "area3DChart" "an area chart" "radarChart" "a radar chart" "bubbleChart" "a bubble chart" "stockChart" "a stock chart"
        "surfaceChart" "a surface chart" "surface3DChart" "a surface chart" "ofPieChart" "a pie with a second one beside it"))

(define (read-chart root p #:values-at [values-at (lambda (_) #f)] #:date1904? [date1904? #f])
  (define its (first-named root "chart"))
  (define area (first-named its "plotArea"))
  (define parts (filter (lambda (e) (regexp-match? #rx"Chart$" (local-name e))) (if area (x-elements area) '())))
  (define other (findf (lambda (e) (not (hash-has-key? kinds (local-name e)))) parts))
  (cond
    [(not root) missing]
    [(null? parts) damaged]
    [(let ([its (remove-duplicates (map (lambda (e) (hash-ref kinds (local-name e) #f)) parts))]) (and (pair? (cdr its)) (not other) (or (memq 'pie its) (memq 'scatter its))))
     (not-shown "of kinds that Rackmac does not draw together")]
    [other (not-shown (hash-ref other-kinds (local-name other) "of a kind that Rackmac does not know"))]
    [else
     (define words (first-named root "txPr"))
     (define-values (ink size) (look-of words p))
     (define axes (axes-in area p))
     (define left most-points)
     (define categories (vector))
     ;; what a series' data needs is taken from what is left of the points that a chart may have
     (define (take-data e)
       (define-values (v code) (data-in e values-at))
       (define fits (and v (if (> (vector-length v) left) (vector-copy* v left) v)))
       (when fits (set! left (- left (vector-length fits))))
       (values fits code))
     (define count 0)
     (define groups
       (for/list ([e (in-list parts)])
         (define kind (hash-ref kinds (local-name e)))
         (define all
           (for/list ([s (in-list (named e "ser"))] #:when (< count most-series))
             (set! count (add1 count))
             (define-values (names code) (data-in (first-named s "cat") values-at))
             (when (and names (> (vector-length names) (vector-length categories))) (set! categories (words-of names code date1904?)))
             (series-in s e kind (sub1 count) p take-data)))
         (define ids (map (lambda (a) (x-attr a 'val "")) (named e "axId")))
         (define mine (filter values (map (lambda (id) (hash-ref axes id #f)) ids)))
         (define (axis-of ok?) (let ([a (findf ok? mine)]) (and a (cdr a))))
         (define values-axes (filter (lambda (a) (string=? (local-name (car a)) "valAx")) mine))
         (define across (or (axis-of (lambda (a) (not (string=? (local-name (car a)) "valAx"))))
                            (and (eq? kind 'scatter) (let ([a (or (findf flat? values-axes) (and (pair? values-axes) (car values-axes)))]) (and a (cdr a))))))
         (define up (let ([a (findf (lambda (a) (not (eq? (cdr a) across))) values-axes)]) (and a (cdr a))))
         (define up-element (let ([a (findf (lambda (a) (eq? (cdr a) up)) values-axes)]) (and a (car a))))
         (define sideways? (and (eq? kind 'bar) (equal? (val e "barDir") "bar")))
         (group kind all
                (case (val e "grouping" "standard") [("stacked") 'sum] [("percentStacked") 'percent] [else #f])
                sideways?
                (/ (within (number e "gapWidth") 0 500 150) 100) (/ (within (number e "overlap") -100 100 0) 100)
                (if (string=? (local-name e) "doughnutChart") (/ (within (number e "holeSize") 10 90 50) 100) 0)
                (within (number e "firstSliceAng") 0 360 0)
                across up
                (and up-element (member (val up-element "axPos") (if sideways? '("t") '("r"))) (> (length parts) 1) #t))))
     (define legend (first-named its "legend"))
     (define only (and (= count 1) (for/or ([g (in-list groups)]) (and (pair? (group-series g)) (series-name (car (group-series g)))))))
     (cond
       [(zero? count) "This chart has no data."]
       [else
        (chart (title-in (first-named its "title") values-at only)
               groups categories
               (case (val its "dispBlanksAs" "gap") [("zero") 'zero] [("span") 'span] [else 'gap])
               (and legend (case (val legend "legendPos" "r") [("l") 'left] [("t") 'top] [("b") 'bottom] [else 'right]))
               (fill-in (first-named root "spPr") p) ink size)])]))
(define (vector-copy* v n) (for/vector #:length n ([x (in-vector v 0 n)]) x))
(define (flat? a) (member (val (car a) "axPos") '("b" "t")))

;; The colour and the size of words, in points. What says neither has the theme's colour for text and Office's usual size.
(define (look-of e p)
  (define usual (or (the e "p" "pPr" "defRPr") (the e "p" "r" "rPr")))
  (define size (let ([s (and usual (x-attr usual 'sz))]) (and s (read-number s))))
  (define fill (and usual (fill-in usual p)))
  (values (if (string? fill) fill (hash-ref (theme-colors (palette-theme p)) (hash-ref (palette-map p) "tx1" "dk1") #f))
          (/ (within size 400 7200 1000) 100)))

;; #f for a chart without one. One without words of its own has the name of the only series.
(define (title-in e values-at only)
  (and e
       (let ([tx (first-named e "tx")])
         (or (all-text (first-named tx "rich"))
             (let-values ([(v _code) (data-in tx values-at)]) (and v (positive? (vector-length v)) (vector-ref v 0) (format "~a" (vector-ref v 0))))
             (and only (not (string=? only "")) only)))))

;; id -> (cons element axis)
(define (axes-in area p)
  (for/hash ([e (in-list (x-elements area))] #:when (regexp-match? #rx"Ax$" (local-name e)))
    (define scaling (first-named e "scaling"))
    (define lines (first-named e "majorGridlines"))
    (define ink (and lines (let ([l (line-of (the lines "spPr" "ln") p)]) (and l (vector-ref l 1)))))
    (define format (first-named e "numFmt"))
    (define log (number scaling "logBase"))
    (define step (number e "majorUnit"))
    (values (val e "axId" "")
            (cons e (axis (title-in (first-named e "title") (lambda (_) #f) #f)
                          (on? e "delete") (not (equal? (val e "tickLblPos") "none"))
                          (number scaling "min") (number scaling "max") (and step (positive? step) step)
                          (equal? (val scaling "orientation") "maxMin") (and log (> log 1) log)
                          (and lines (not (eq? ink 'none)) (if (string? ink) ink "#d9d9d9"))
                          ;; one that follows the data's own is that of the first series, which is drawn with
                          (and format (not (true? (x-attr format 'sourceLinked "0"))) (format-of (x-attr format 'formatCode #f))))))))

;; Office's colours for series that name none: the theme's six accents, then the same darker.
(define (accent i p)
  (define base (hash-ref (theme-colors (palette-theme p)) (format "accent~a" (add1 (modulo i 6))) "#808080"))
  (define part (vector-ref #(1.0 0.6 0.8 0.5) (modulo (quotient i 6) 4)))
  (define (two v) (let ([s (number->string v 16)]) (if (< v 16) (string-append "0" s) s)))
  (define c (hex->channels base))
  (string-append* "#" (for/list ([v (in-list (take c 3))]) (two (inexact->exact (round (* 255 part v)))))))

(define (series-in s parent kind place p take-data)
  (define tx (first-named s "tx"))
  (define-values (names _code) (take-data tx))
  (define own-name (let ([v (first-named tx "v")]) (and v (x-text v))))      ; written there, and not of a cell
  (define-values (ys code) (take-data (first-named s (if (eq? kind 'scatter) "yVal" "val"))))
  (define-values (xs _x-code) (if (eq? kind 'scatter) (take-data (first-named s "xVal")) (values #f #f)))
  (define its-values (if ys (numbers-of ys) (vector)))
  (define look (first-named s "spPr"))
  (define color (accent (within (number s "idx") 0 100000 place) p))
  (define fill (fill-in look p))
  (define line (let ([l (line-of (first-named look "ln") p)])
                 (and (not (and l (eq? (vector-ref l 1) 'none)))
                      (vector (or (and l (vector-ref l 0)) 2.25) (or (and l (vector-ref l 1)) color) (and l (vector-ref l 2)) #f #f))))
  ;; a pie's slices differ unless it says otherwise, and bars do when it says so
  (define varied? (on? parent "varyColors" (eq? kind 'pie)))
  (define own-parts
    (for*/hasheqv ([d (in-list (named s "dPt"))] [i (in-value (index-of-point d "idx"))] [f (in-value (fill-in (first-named d "spPr") p))] #:when (and i f)) (values i f)))
  (define parts
    (if (and varied? (not fill) (or (eq? kind 'pie) (and (eq? kind 'bar) (null? (cdr (named parent "ser"))))))
        (for/fold ([all own-parts]) ([i (in-range (vector-length its-values))]) (if (hash-has-key? all i) all (hash-set all i (accent i p))))
        own-parts))
  (define marker (first-named s "marker"))
  (define mark?
    (case kind
      [(line) (if (val marker "symbol") (not (equal? (val marker "symbol") "none")) (on? parent "marker"))]
      [(scatter) (not (equal? (val marker "symbol") "none"))]
      [else #f]))
  (define mark-fill (let ([f (fill-in (first-named marker "spPr") p)]) (cond [(string? f) f] [(and line (string? (vector-ref line 1))) (vector-ref line 1)] [else color])))
  (define said (or (first-named s "dLbls") (first-named parent "dLbls")))
  (define said-format (let ([f (first-named said "numFmt")]) (and f (not (true? (x-attr f 'sourceLinked "0"))) (x-attr f 'formatCode #f))))
  (series (let ([v (or own-name (and names (positive? (vector-length names)) (vector-ref names 0)))]) (if v (format "~a" v) (format "Series ~a" (add1 place))))
          its-values
          (and (eq? kind 'scatter)
               ;; without numbers they are counted
               (if (and xs (for/or ([x (in-vector xs)]) (real? x))) (numbers-of xs) (for/vector ([i (in-range (vector-length its-values))]) (add1 i))))
          (or fill color) parts
          (and (memq kind '(line scatter)) (not (and (eq? kind 'scatter) (equal? (val parent "scatterStyle") "marker"))) line)
          mark? mark-fill (on? s "smooth")
          (if (or (not said) (on? said "delete"))
              '()
              (for/list ([name (in-list '("showSerName" "showCatName" "showVal" "showPercent"))] [what (in-list '(series category value percent))] #:when (on? said name)) what))
          (or (format-of (or said-format code)) general-format)))

;; ---- in words ---------------------------------------------------------------------------------------

(define most-said 40)      ; values
(define (chart-words c)
  (cond
    [(string? c) c]
    [else
     (define g (car (chart-groups c)))
     (define kind (case (group-kind g) [(bar) (if (group-sideways? g) "Bar chart" "Column chart")] [(line) "Line chart"] [(pie) "Pie chart"] [else "Scatter chart"]))
     (define all (append-map group-series (chart-groups c)))
     (define (said s)
       (define n (min (vector-length (series-values s)) (max 1 (quotient most-said (length all)))))
       (define points
         (for/list ([v (in-vector (series-values s) 0 n)] [i (in-naturals)] #:when v)
           (define-values (words _color) (format-number (series-format s) v))
           (define x (cond [(series-xs s) => (lambda (xs) (and (< i (vector-length xs)) (vector-ref xs i) (general-text (vector-ref xs i) 6)))]
                           [(< i (vector-length (chart-categories c))) (vector-ref (chart-categories c) i)]
                           [else #f]))
           (if (and x (not (string=? x ""))) (string-append x " " (string-trim words)) (string-trim words))))
       (format "~a: ~a~a" (series-name s) (string-join points ", ") (if (< n (vector-length (series-values s))) ", and more" "")))
     (string-join (cons (if (chart-title c) (format "~a, ~a" (chart-title c) (string-downcase kind)) kind) (map said (take all (min 12 (length all))))) ". ")]))
