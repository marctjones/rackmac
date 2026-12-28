#lang racket/base
;; The charts in .xlsx files, slides and .docx documents (DrawingML, ECMA-376 part 1, chapter 21.2): one part of the package each, the same in all three.
;; Read are bars and columns, lines, areas, pies and scattered points, with the values that the program kept beside them (docs/CHARTS.md). No formula is worked out,
;; and nothing outside the file is opened. rackmac-shell/chart-paint.rkt draws a chart.
(require racket/contract/base racket/list racket/match racket/math racket/string
         "../rackmac-docx/drawing-colors.rkt" "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "number-format.rkt" "scan.rkt")
(define ink/c (or/c #f string?))         ; "#rrggbb" or "#aarrggbb"
(define fill/c any/c)                    ; a colour, a gradient as fill-in gives it, 'none, or #f when the file says nothing
(define place/c (or/c #f (list/c real? real? (>/c 0) (>/c 0))))
;; Of numbers and #f. What is in it is not looked at, since a chart is drawn by asking for these at each of its points: with 900 of them that took 300 ms.
(define values/c vector?)
(provide
 (contract-out
  ;; groups: one for each kind of marks in it, such as columns with a line over them; the first drawn first. categories: words along the axis.
  ;; categories: strings. blanks: what a missing value is. legend: where it is, or #f. ground: behind all of it; ink, size: of the words, in points.
  ;; edge: the line round all of it, as that of a series. wall: what is behind the plot. unlisted: the entries that the legend leaves out, by their places.
  [struct chart ([title (or/c #f string?)] [groups (non-empty-listof group?)] [categories vector?] [blanks (or/c 'gap 'zero 'span)]
                 [legend (or/c #f 'right 'left 'top 'bottom)] [ground fill/c] [ink ink/c] [size (>/c 0)]
                 [title-look (or/c #f lettering?)] [legend-look (or/c #f lettering?)] [places (or/c #f places?)] [edge (or/c #f vector?)] [wall fill/c] [unlisted (listof exact-nonnegative-integer?)])]
  ;; How words are written that differ from the chart's others. size: in points.
  [struct lettering ([ink ink/c] [size (>/c 0)] [bold? boolean?])]
  ;; Where the file puts what is in the chart, each (list left top width height) in parts of the chart, or #f. The title has only the first two. inner?: whether that
  ;; of the plot is without the words round it.
  [struct places ([title (or/c #f (list/c real? real?))] [legend place/c] [plot place/c] [inner? boolean?])]
  ;; stacked: 'percent for parts of a whole. sideways?: bars that lie. gap: between two categories' bars, and overlap: of the bars in one, both in
  ;; widths of a bar. hole: of a ring, in its radius, 0 for a pie. turn: where its first slice begins, in degrees from the top.
  ;; to-ends?: whether the first point is at the beginning of the axis and the last one at its end, and not each in the middle of its category.
  ;; across: the axis of the categories, or of the x values; up: that of the values. second?: whether they are at the other side.
  [struct group ([kind (or/c 'bar 'line 'area 'pie 'scatter)] [series (listof series?)] [stacked (or/c #f 'sum 'percent)] [sideways? boolean?] [gap (>=/c 0)]
                 [overlap (real-in -1 1)] [hole (real-in 0 1)] [turn real?] [across (or/c #f axis?)] [up (or/c #f axis?)] [second? boolean?] [to-ends? boolean?])]
  ;; xs: of scattered points, or #f. parts: point -> its own fill. line: (vector width fill dash _ _) in points, or #f. mark?: a dot at each point.
  ;; For bars, areas and slices, line is that round each, and #f where the file says nothing. apart: point -> how far its slice stands from the middle, in radii of the pie.
  ;; said: which words stand at a point, of 'value 'percent 'category 'series. format: of the values.
  [struct series ([name string?] [values values/c] [xs (or/c #f values/c)] [fill fill/c] [parts hash?] [line (or/c #f vector?)]
                  [mark? boolean?] [mark-fill fill/c] [smooth? boolean?] [said (listof symbol?)] [format number-format?] [said-look (or/c #f lettering?)]
                  [apart (hash/c exact-nonnegative-integer? (>=/c 0))] [said-how saying?] [marker marker?])]
  ;; What is drawn at each point where mark? is so: size: across, in points. edge: the line round it, as that of a series, or #f.
  [struct marker ([shape (or/c 'circle 'square 'diamond 'triangle)] [size (>/c 0)] [edge (or/c #f vector?)])]
  [usual-marker marker?]
  ;; How the words at a point are put together and where they stand. between: what is written between them. percent: how a share is written.
  ;; places: point -> where the top left of its words is, as parts of the chart, for those that the file puts somewhere itself.
  ;; side: where the words of a bar are: in it at its 'end, its 'middle or its 'base, or #f for where they usually are.
  [struct saying ([between string?] [percent number-format?] [places (hash/c exact-nonnegative-integer? (cons/c real? real?))] [side (or/c #f 'end 'middle 'base)])]
  [usual-saying saying?]
  ;; low, high, step: #f where the program chooses. grid: the colour of the lines across, or #f for none. log: its base, or #f. turn: of its words, in degrees
  ;; to the right, and every: 2 for a word at every second category; #f where the program chooses.
  ;; title-turned?: whether the title of an upright axis is read from below. line: the colour of the axis itself, or #f for none.
  [struct axis ([title (or/c #f string?)] [hidden? boolean?] [labels? boolean?] [low (or/c #f real?)] [high (or/c #f real?)] [step (or/c #f (>/c 0))]
                [backwards? boolean?] [log (or/c #f (>/c 1))] [grid ink/c] [format (or/c #f number-format?)]
                [turn (or/c #f real?)] [every (or/c #f exact-positive-integer?)] [look (or/c #f lettering?)]
                [title-look (or/c #f lettering?)] [title-turned? boolean?] [line ink/c])]
  ;; Of the outermost element of a chart's part. A string says in words for the person why it is not shown. values-at: what a reference such as
  ;; Sheet1!$B$2:$B$7 holds, a list of numbers, strings and #f, for a file whose program kept no values in the chart; or #f.
  [read-chart (->* ((or/c #f x?) palette?) (#:values-at (-> string? (or/c #f list?)) #:date1904? boolean?) (or/c chart? string?))]
  ;; The chart that a graphic frame shows, given its graphicData and what the frame's part refers to; #f when it holds none.
  [chart-in-frame (->* (office-file? x? hash? palette?) (#:values-at (-> string? (or/c #f list?)) #:date1904? boolean?) (or/c #f chart? string?))]
  ;; The same of a chart that is given as the bytes of its part, of its document's theme, and of the colours that it has of its own, each #f for none.
  [chart-of-bytes (-> bytes? (or/c #f bytes?) (or/c #f bytes?) (or/c chart? string?))]
  [chart-words (-> (or/c chart? string?) string?)]))          ; for who cannot see it: its title, its kind and its numbers

(struct chart (title groups categories blanks legend ground ink size title-look legend-look places edge wall unlisted) #:transparent)
(struct lettering (ink size bold?) #:transparent)
(struct places (title legend plot inner?) #:transparent)
(struct group (kind series stacked sideways? gap overlap hole turn across up second? to-ends?) #:transparent)
(struct series (name values xs fill parts line mark? mark-fill smooth? said format said-look apart said-how marker) #:transparent)
(struct marker (shape size edge) #:transparent)
(define usual-marker (marker 'circle 5.5 #f))
(struct saying (between percent places side) #:transparent)
(define usual-saying (saying ", " (parse-number-format "0%") (hasheqv) #f))
(struct axis (title hidden? labels? low high step backwards? log grid format turn every look title-look title-turned? line) #:transparent)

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
     (or-damaged
      (lambda ()
        (define own (and r (relation-target (office-relations f (cdr r)) "themeOverride")))
        (read-chart (and r (office-tree f (cdr r))) (own-palette p (and own (office-tree f own))) #:values-at values-at #:date1904? date1904?)))]
    [(regexp-match? #rx"/chartex$" uri) of-2016]
    [else #f]))
(define (chart-of-bytes chart theme own)
  (define (tree b) (and b (with-usual-prefixes (xdoc-root (bytes->xdoc b)))))
  (or-damaged (lambda () (read-chart (tree chart) (own-palette (palette (read-theme (tree theme)) (read-color-map #f) #f) (tree own))))))
;; What is no XML raises other than what is no zip.
(define (or-damaged read) (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a chart was not read: ~a" (exn-message e)) damaged)]) (read)))
;; A chart that was brought from another document can have the colours of that one's theme with it: a root that holds them, or #f.
(define (own-palette p root)
  (if (and root (first-named root "clrScheme")) (struct-copy palette p [theme (struct-copy theme (palette-theme p) [colors (theme-colors (read-theme root))])]) p))
(define (not-shown kind) (format "This chart is ~a. Rackmac does not show it yet; it stays in the file." kind))
(define of-2016 (not-shown "of a kind that came with Office 2016"))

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
    [(pair? found) (values (list->vector (if (> (length found) most-points) (take found most-points) found)) code)]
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
  (hash "barChart" 'bar "bar3DChart" 'bar "lineChart" 'line "line3DChart" 'line "areaChart" 'area "area3DChart" 'area "pieChart" 'pie "pie3DChart" 'pie "doughnutChart" 'pie "scatterChart" 'scatter))
(define other-kinds
  (hash "radarChart" "a radar chart" "bubbleChart" "a bubble chart" "stockChart" "a stock chart"
        "surfaceChart" "a surface chart" "surface3DChart" "a surface chart" "ofPieChart" "a pie with a second one beside it"))

(define (read-chart root p #:values-at [values-at (lambda (_) #f)] #:date1904? [date1904? #f])
  (define its (first-named root "chart"))
  (define area (first-named its "plotArea"))
  (define parts (filter (lambda (e) (regexp-match? #rx"Chart$" (local-name e))) (if area (x-elements area) '())))
  (define other (findf (lambda (e) (not (hash-has-key? kinds (local-name e)))) parts))
  (cond
    [(not root) missing]
    [(first-named root "chartData") of-2016]      ; a format of its own
    [(null? parts) damaged]
    [(let ([its (remove-duplicates (map (lambda (e) (hash-ref kinds (local-name e) #f)) parts))]) (and (pair? (cdr its)) (not other) (or (memq 'pie its) (memq 'scatter its))))
     (not-shown "of kinds that Rackmac does not draw together")]
    [other (not-shown (hash-ref other-kinds (local-name other) "of a kind that Rackmac does not know"))]
    [else
     (define words (first-named root "txPr"))
     (define-values (ink size) (look-of words p))
     (define usual (lettering ink size #f))
     (define axes (axes-in area p usual))
     (define color (series-colors root p (for/sum ([e (in-list parts)]) (length (named e "ser")))))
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
             (series-in s e kind (sub1 count) p take-data color usual)))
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
                (and up-element (member (val up-element "axPos") (if sideways? '("t") '("r"))) (> (length parts) 1) #t)
                (and (memq kind '(line area)) (equal? (val up-element "crossBetween" (if (eq? kind 'area) "midCat" "between")) "midCat")))))
     (define legend (first-named its "legend"))
     (define only (and (= count 1) (for/or ([g (in-list groups)]) (and (pair? (group-series g)) (series-name (car (group-series g)))))))
     (cond
       [(zero? count) "This chart has no data."]
       [else
        (chart (title-in (first-named its "title") values-at (or only (and (not (on? its "autoTitleDeleted")) "Chart Title")))
               groups categories
               (case (val its "dispBlanksAs" "gap") [("zero") 'zero] [("span") 'span] [else 'gap])
               (and legend (case (val legend "legendPos" "r") [("l") 'left] [("t") 'top] [("b") 'bottom] [else 'right]))
               (fill-in (first-named root "spPr") p) ink size
               (let ([t (first-named its "title")])
                 (look-in (or (first-named t "txPr") (the t "tx" "rich")) p (lettering ink (if (own-size words) (* 1.2 size) 18) #t)))
               (look-in (first-named legend "txPr") p usual)
               (let ([title (place-in (first-named its "title"))] [plot (place-in area)] [its-legend (place-in legend)])
                 (define (whole l) (and l (third l) (fourth l) (> (third l) 0) (> (fourth l) 0) l))
                 (places (and title (take title 2)) (whole its-legend) (whole plot) (equal? (val (the area "layout" "manualLayout") "layoutTarget") "inner")))
               (let ([l (line-of (the root "spPr" "ln") p)]) (and l (string? (vector-ref l 1)) (vector (or (vector-ref l 0) usual-width) (vector-ref l 1) (vector-ref l 2) (vector-ref l 3) (vector-ref l 4))))
               (fill-in (first-named area "spPr") p)
               (for*/list ([e (in-list (if legend (named legend "legendEntry") '()))] #:when (on? e "delete") [i (in-value (number e "idx"))] #:when (exact-nonnegative-integer? i)) i))])]))
;; (list left top width height), the last two #f when they are not there; #f for a place that the program chooses, or that is said as a move from there.
(define (place-in e)
  (define l (the e "layout" "manualLayout"))
  (define (part name) (within (number l name) -1 2 #f))
  (and l (equal? (val l "xMode") "edge") (equal? (val l "yMode") "edge") (part "x") (part "y")
       (let ([size (lambda (name mode from) (let ([n (part name)]) (and n (if (equal? (val l mode) "edge") (- n from) n))))])
         (list (part "x") (part "y") (size "w" "wMode" (part "x")) (size "h" "hMode" (part "y"))))))
(define (vector-copy* v n) (for/vector #:length n ([x (in-vector v 0 n)]) x))
(define (flat? a) (member (val (car a) "axPos") '("b" "t")))

;; The colour and the size of words, in points. What says neither has the theme's colour for text and Office's usual size.
(define (look-of e p)
  (define usual (or (the e "p" "pPr" "defRPr") (the e "p" "r" "rPr")))
  (define size (let ([s (and usual (x-attr usual 'sz))]) (and s (read-number s))))
  (define fill (and usual (fill-in usual p)))
  (values (if (string? fill) fill (hash-ref (theme-colors (palette-theme p)) (hash-ref (palette-map p) "tx1" "dk1") #f))
          (/ (within size 400 7200 1000) 100)))

(define (own-size e) (let ([usual (or (the e "p" "pPr" "defRPr") (the e "p" "r" "rPr"))]) (and usual (x-attr usual 'sz))))
;; Of a txPr or a rich text, whose first words count; what neither says is as in usual. #f for no element.
(define (look-in e p usual)
  (define found (filter values (list (the e "p" "r" "rPr") (the e "p" "pPr" "defRPr"))))
  (define (said name) (ormap (lambda (r) (x-attr r name)) found))
  (define size (let ([s (said 'sz)]) (and s (read-number s))))
  (define fill (ormap (lambda (r) (fill-in r p)) found))
  (lettering (if (string? fill) fill (lettering-ink usual)) (if (real? size) (/ (within size 100 7200 1000) 100) (lettering-size usual)) (let ([b (said 'b)]) (if b (true? b) (lettering-bold? usual)))))

;; #f for a chart without one. One without words of its own has the usual ones: the name of the only series, or what Office writes there.
(define (title-in e values-at usual)
  (and e
       (let ([tx (first-named e "tx")])
         (define rich (first-named tx "rich"))
         ;; one that was emptied is none
         (if rich
             (all-text rich)
             (or (let-values ([(v _code) (data-in tx values-at)]) (and v (positive? (vector-length v)) (vector-ref v 0) (format "~a" (vector-ref v 0))))
                 (and usual (not (string=? usual "")) usual))))))

;; What Office gives to lines that have no colour of their own.
(define usual-line "#868686")
(define usual-width 0.75)                 ; of a line that says no width
(define (line-ink e p) (let ([l (line-of (the e "spPr" "ln") p)]) (match (and l (vector-ref l 1)) ['none #f] [(? string? ink) ink] [_ usual-line])))

;; id -> (cons element axis)
(define (axes-in area p usual)
  (for/hash ([e (in-list (x-elements area))] #:when (regexp-match? #rx"Ax$" (local-name e)))
    (define scaling (first-named e "scaling"))
    (define lines (first-named e "majorGridlines"))
    (define title (first-named e "title"))
    (define format (first-named e "numFmt"))
    (define log (number scaling "logBase"))
    (define step (number e "majorUnit"))
    (values (val e "axId" "")
            (cons e (axis (title-in title (lambda (_) #f) "Axis Title")
                          (on? e "delete") (not (equal? (val e "tickLblPos") "none"))
                          (number scaling "min") (number scaling "max") (and step (positive? step) step)
                          (equal? (val scaling "orientation") "maxMin") (and log (> log 1) log)
                          (and lines (line-ink lines p))
                          ;; one that follows the data's own is that of the first series, which is drawn with
                          (and format (not (true? (x-attr format 'sourceLinked "0"))) (format-of (x-attr format 'formatCode #f)))
                          (turn-of (the e "txPr" "bodyPr"))
                          (let ([n (number e "tickLblSkip")]) (and (exact-positive-integer? n) n))
                          (look-in (first-named e "txPr") p usual)
                          (look-in (or (first-named title "txPr") (the title "tx" "rich")) p (struct-copy lettering usual [bold? #t]))
                          (not (eqv? 0 (turn-of (or (the title "tx" "rich" "bodyPr") (the title "txPr" "bodyPr")))))
                          (line-ink e p))))))
;; It is written in 60,000ths of a degree; what is more than a quarter turn stands for a choice left to the program.
(define (turn-of e)
  (define n (and e (read-number (x-attr e 'rot ""))))
  (and (real? n) (<= -5400000 n 5400000) (/ n 60000)))

(define darker-or-lighter 1.4)
;; place -> the colour of a series that names none, by the chart's style, from 1 to 48: every eighth one, and a chart without a style, has the theme's accents, and the
;; others have one colour from darker to lighter. How far apart those are is as LibreOffice draws them.
(define (series-colors root p count)
  (define style (or (number root "style") (number (the root "AlternateContent" "Fallback") "style")))
  (define k (if (and (exact-integer? style) (<= 1 style 48)) (modulo (sub1 style) 8) 1))
  (define (faded i n)
    (define v (- (* darker-or-lighter (/ (add1 i) (add1 n))) (/ darker-or-lighter 2)))
    (define change (x (if (< v 0) 'a:shade 'a:tint) (list (cons 'val (number->string (exact-round (* 100000 (- 1 (abs v))))))) '()))
    (color-in (x 'a:solidFill '() (list (x 'a:schemeClr (list (cons 'val (if (= k 0) "dk1" (format "accent~a" (sub1 k))))) (list change)))) p))
  (lambda (i [n count]) (or (and (not (= k 1)) (< i n) (faded i n)) (accent i p))))

;; Office's colours for series that name none: the theme's six accents, then the same darker.
(define (accent i p)
  (define base (hash-ref (theme-colors (palette-theme p)) (format "accent~a" (add1 (modulo i 6))) "#808080"))
  (define part (vector-ref #(1.0 0.6 0.8 0.5) (modulo (quotient i 6) 4)))
  (define (two v) (let ([s (number->string v 16)]) (if (< v 16) (string-append "0" s) s)))
  (define c (hex->channels base))
  (string-append* "#" (for/list ([v (in-list (take c 3))]) (two (inexact->exact (round (* 255 part v)))))))

(define (series-in s parent kind place p take-data color-of usual)
  (define tx (first-named s "tx"))
  (define-values (names _code) (take-data tx))
  (define own-name (let ([v (first-named tx "v")]) (and v (x-text v))))      ; written there, and not of a cell
  (define-values (ys code) (take-data (first-named s (if (eq? kind 'scatter) "yVal" "val"))))
  (define-values (xs _x-code) (if (eq? kind 'scatter) (take-data (first-named s "xVal")) (values #f #f)))
  (define its-values (if ys (numbers-of ys) (vector)))
  (define look (first-named s "spPr"))
  (define color (color-of (within (number s "idx") 0 100000 place)))
  (define fill (fill-in look p))
  (define own-line (line-of (first-named look "ln") p))
  (define line (let ([l own-line])
                 (and (not (and l (eq? (vector-ref l 1) 'none)))
                      (vector (or (and l (vector-ref l 0)) (if (memq kind '(line scatter)) 2.25 usual-width)) (or (and l (vector-ref l 1)) color) (and l (vector-ref l 2)) #f #f))))
  ;; a pie's slices differ unless it says otherwise, and bars do when it says so
  (define varied? (on? parent "varyColors" (eq? kind 'pie)))
  (define own-parts
    (for*/hasheqv ([d (in-list (named s "dPt"))] [i (in-value (index-of-point d "idx"))] [f (in-value (fill-in (first-named d "spPr") p))] #:when (and i f)) (values i f)))
  (define parts
    (if (and varied? (not fill) (or (eq? kind 'pie) (and (eq? kind 'bar) (null? (cdr (named parent "ser"))))))
        (for/fold ([all own-parts]) ([i (in-range (vector-length its-values))]) (if (hash-has-key? all i) all (hash-set all i (color-of i (vector-length its-values)))))
        own-parts))
  ;; slices that stand apart, all of them or some
  (define apart
    (let ([far (lambda (e) (let ([n (within (number e "explosion") 0 400 #f)]) (and n (/ n 100))))])
      (if (eq? kind 'pie)
          (for*/fold ([all (let ([n (far s)]) (if n (for/hasheqv ([i (in-range (vector-length its-values))]) (values i n)) (hasheqv)))])
                     ([d (in-list (named s "dPt"))] [i (in-value (index-of-point d "idx"))] [n (in-value (far d))] #:when (and i n))
            (hash-set all i n))
          (hasheqv))))
  (define its-marker (first-named s "marker"))
  (define symbol (val its-marker "symbol" "auto"))
  (define mark?
    (case kind
      [(line) (if (val its-marker "symbol") (not (string=? symbol "none")) (on? parent "marker"))]
      [(scatter) (not (string=? symbol "none"))]
      [else #f]))
  (define mark-edge (let ([l (line-of (first-named (first-named its-marker "spPr") "ln") p)]) (and l (string? (vector-ref l 1)) (vector (or (vector-ref l 0) usual-width) (vector-ref l 1)))))
  ;; the programs before Excel 2013 left the shape to the place among the series, and made those a little larger
  (define mark-shape
    (match symbol
      ["auto" (case place [(0) 'diamond] [(1) 'square] [(2) 'triangle] [else 'circle])]
      [(or "diamond" "square" "triangle") (string->symbol symbol)]
      [_ 'circle]))
  (define mark-size (within (number its-marker "size") 2 72 (if (string=? symbol "auto") 7 5)))
  (define mark-fill (let ([f (fill-in (first-named its-marker "spPr") p)]) (cond [(or (string? f) (and mark-edge (eq? f 'none))) f] [(and line (string? (vector-ref line 1))) (vector-ref line 1)] [else color])))
  (define said (or (first-named s "dLbls") (first-named parent "dLbls")))
  (define said-format (let ([f (first-named said "numFmt")]) (and f (not (true? (x-attr f 'sourceLinked "0"))) (x-attr f 'formatCode #f))))
  (define shown
    (if (or (not said) (on? said "delete"))
        '()
        (for/list ([name (in-list '("showSerName" "showCatName" "showVal" "showPercent"))] [what (in-list '(series category value percent))] #:when (on? said name)) what)))
  (define how
    (saying (let ([between (first-named said "separator")]) (if between (x-text between) (saying-between usual-saying)))
            ;; the format is that of the values where both are shown
            (or (and (not (memq 'value shown)) said-format (regexp-match? #rx"%" said-format) (format-of said-format)) (saying-percent usual-saying))
            (for*/hasheqv ([l (in-list (named said "dLbl"))] [i (in-value (index-of-point l "idx"))] [at (in-value (the l "layout" "manualLayout"))]
                           #:when (and i (equal? (val at "xMode") "edge") (equal? (val at "yMode") "edge")))
              (values i (cons (within (number at "x") 0 1 0) (within (number at "y") 0 1 0))))
            (case (val said "dLblPos") [("inEnd") 'end] [("ctr") 'middle] [("inBase") 'base] [else #f])))
  (series (let ([v (or own-name (and names (positive? (vector-length names)) (vector-ref names 0)))]) (if v (format "~a" v) (format "Series ~a" (add1 place))))
          its-values
          (and (eq? kind 'scatter)
               ;; without numbers they are counted
               (if (and xs (for/or ([x (in-vector xs)]) (real? x))) (numbers-of xs) (for/vector ([i (in-range (vector-length its-values))]) (add1 i))))
          (or fill color) parts
          (case kind
            [(line scatter) (and (not (and (eq? kind 'scatter) (equal? (val parent "scatterStyle") "marker"))) line)]
            [(bar area pie) (and own-line (string? (vector-ref own-line 1)) line)]
            [else #f])
          mark? mark-fill (on? s "smooth")
          shown
          (or (format-of (or said-format code)) general-format)
          (let ([t (first-named said "txPr")]) (and t (look-in t p (lettering #f (lettering-size usual) #f))))
          apart how (marker mark-shape mark-size mark-edge)))

;; ---- in words ---------------------------------------------------------------------------------------

(define most-said 40)      ; values
(define (chart-words c)
  (cond
    [(string? c) c]
    [else
     (define g (car (chart-groups c)))
     (define kind (case (group-kind g) [(bar) (if (group-sideways? g) "Bar chart" "Column chart")] [(line) "Line chart"] [(area) "Area chart"] [(pie) "Pie chart"] [else "Scatter chart"]))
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
