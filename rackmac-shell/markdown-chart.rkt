#lang racket/base
;; A chart in a note (rackmac #750): a block of code that is called chart shows as one, drawn from the table above it, so it changes as the table does.
;;
;;   ```chart
;;   kind: column
;;   title: Sales by month
;;   ```
;;
;; kind: column, bar, line, pie or scatter; column when it does not say. stacked: yes puts the series on top of each other. columns: the names of those to
;; show, with commas; all when it does not say. The first column that is shown has the words along the axis, or the x values of a scatter chart, and each
;; other one that has numbers is a series. The chart is worked out from the text alone, with the note's look; what cannot be drawn says why in its place.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/draw.rkt" draw-label! fill-rect! fit-text font gfx? stroke-rounded-rect! size)
         (only-in "../rally/rally/element.rkt" constraints-max-w define-element element-ancestors element-data element-type? event-type
                  look-properties pointer-event-button pointer-event? properties property semantics)
         (only-in "../rally/rally/editor.rkt" text-view-select! text-view?)
         (prefix-in md: "../rackmac-markdown/main.rkt") "../rackmac-markdown/tables.rkt" (only-in "../rackmac-markdown/headings.rkt" inlines->text)
         "../rackmac-sheets/chart.rkt" (only-in "../rackmac-sheets/kinds.rkt" written-number) (only-in "../rackmac-sheets/number-format.rkt" general-format parse-number-format)
         "chart-paint.rkt")
(provide (contract-out
          [chart-block? (-> any/c boolean?)]                    ; a block of a note that shows as a chart. One without its last line does not yet
          [closed-block-of? (-> md:block? string? boolean?)]    ; a block of code that is called this, with its last line
          [chart-of (-> string? (listof md:block?) md:block? (or/c chart? string?))]     ; the note's text and blocks, and the chart's; or why there is none, for the person
          [chart-settings (-> string? md:block? (listof (cons/c string? string?)))]
          [chart-kind-names (listof string?)]
          ;; For what is not a window: how large one is there, drawing it, and what it shows in words.
          [chart-extent (-> (values real? real?))]
          [draw-chart! (-> gfx? chart? (>/c 0) (>/c 0) any)]
          [chart-says (-> chart? string?)]
          [chart-in-text-type element-type?]
          [chart-in-text? (-> any/c boolean?)]
          [chart-in-text-chart (-> chart-in-text? (or/c chart? string?))]))

(define chart-kind-names '("column" "bar" "line" "pie" "scatter"))
(define (chart-block? b) (and (md:block? b) (closed-block-of? b "chart")))
(define (closed-block-of? b name)
  (and (md:code-block? b) (md:code-block-fenced? b)
       (equal? name (string-downcase (first (string-split (string-append (or (md:code-block-info b) "") " -")))))
       (= 2 (count (lambda (t) (eq? (md:token-role t) 'fence)) (md:block-tokens b)))))

;; ---- what it says -----------------------------------------------------------------------------------

(define setting-line #px"^\\s*([A-Za-z]+)\\s*:\\s*(.*?)\\s*$")
(define (line-text text l)       ; l: (list from to spaces-before)
  (substring text (car l) (cadr l)))
(define (chart-settings text b)
  (for*/list ([l (in-list (md:code-block-lines b))]
              [m (in-value (regexp-match setting-line (line-text text l)))] #:when m)
    (cons (string-downcase (second m)) (third m))))

(define most-rows 1000)
(define (chart-of text blocks b)
  (define said (chart-settings text b))
  (define (setting name) (let ([s (assoc name said)]) (and s (not (string=? (cdr s) "")) (cdr s))))
  (define kind (string-downcase (or (setting "kind") "column")))
  (define t (for/last ([other (in-list blocks)] #:break (eq? other b) #:when (md:table? other)) other))
  (cond
    [(not (member kind chart-kind-names)) (format "There is no kind of chart named \u201C~a\u201D. There are ~a." kind (string-join chart-kind-names ", " #:before-last " and "))]
    [(not t) "A chart is drawn from the table above it, and there is none."]
    [(> (length (md:table-rows t)) most-rows) (format "The table above has more than ~a rows, which is too many for a chart." most-rows)]
    [else (drawn-from (map (lambda (row) (map plain-words row)) (table-grid t)) kind (setting "title") (yes? (setting "stacked")) (setting "columns"))]))
(define (yes? s) (and s (member (string-downcase s) '("yes" "true" "on")) #t))
(define (plain-words cell) (string-trim (inlines->text (cell-words-inlines cell 0))))

(define colors '#("#4472c4" "#ed7d31" "#a5a5a5" "#ffc000" "#5b9bd5" "#70ad47" "#264478" "#9e480e" "#636363" "#997300"))
(define (color i) (vector-ref colors (modulo i (vector-length colors))))

(define (drawn-from grid kind title stacked? names)
  (define head (first grid))
  (define (column i) (map (lambda (row) (list-ref row i)) (rest grid)))
  (define wanted (and names (map string-trim (string-split names ","))))
  (define unknown (and wanted (findf (lambda (w) (not (member w head string-ci=?))) wanted)))
  (define shown (if wanted (filter values (map (lambda (w) (index-where head (lambda (h) (string-ci=? h w)))) wanted)) (range (length head))))
  (define (numbers i) (for/vector ([s (in-list (column i))]) (written-number s)))
  (define (some? v) (for/or ([n (in-vector v)]) n))
  ;; a table of one column has no words for the axis
  (define-values (along over) (if (or (null? shown) (null? (rest shown))) (values #f shown) (values (first shown) (rest shown))))
  (define all (for*/list ([i (in-list over)] [v (in-value (numbers i))] #:when (some? v)) (cons i v)))
  (define pie? (string=? kind "pie"))
  (define scatter? (string=? kind "scatter"))
  (define line? (string=? kind "line"))
  (define used (if (and pie? (pair? all)) (take all 1) all))
  (define xs (and scatter? along (numbers along)))
  (cond
    [unknown (format "The table above has no column named \u201C~a\u201D." unknown)]
    [(null? all) "The table above has no numbers to draw."]
    [(and scatter? (not (and xs (some? xs)))) "A scatter chart needs numbers in the first column of its table."]
    [else
     (define (series-of s i)
       (define per-cent? (for/and ([words (in-list (column (car s)))]) (or (string=? words "") (regexp-match? #rx"%$" words))))
       (define thousands? (for/or ([words (in-list (column (car s)))]) (regexp-match? #px"[0-9],[0-9]{3}(?![0-9])" words)))
       (define points (vector-length (cdr s)))
       (series (list-ref head (car s)) (cdr s) xs (color i)
               (if pie? (for/hasheqv ([p (in-range points)]) (values p (color p))) (hasheqv))
               (and line? (vector 2.25 (color i) #f #f #f)) scatter? (color i) #f (if pie? '(percent) '())
               (cond [per-cent? (parse-number-format "0%")] [thousands? (parse-number-format "#,##0")] [else general-format]) #f (hasheqv) usual-saying usual-marker))
     (define its (for/list ([s (in-list used)] [i (in-naturals)]) (series-of s i)))
     (define (axis-named name) (axis name #f #t #f #f #f #f #f #f #f #f #f #f #f #f "#a6a6a6"))
     (define up (struct-copy axis (axis-named #f) [grid "#d9d9d9"] [format (series-format (first its))] [line (and scatter? "#a6a6a6")]))
     (define pile? (and stacked? (not pie?) (not scatter?)))
     (chart (or title (and pie? (series-name (first its))))
            (list (group (cond [(member kind '("column" "bar")) 'bar] [else (string->symbol kind)]) its (and pile? 'sum) (string=? kind "bar")
                         0.6 (if pile? 1 0) 0 0
                         (and (not pie?) (axis-named (and scatter? (list-ref head along)))) (and (not pie?) up) #f #f))
            (if (and along (not scatter?)) (list->vector (column along)) (build-vector (length (rest grid)) (lambda (i) (number->string (add1 i)))))
            'gap (and (or pie? (pair? (rest its))) 'right) #f #f 9 #f #f #f #f #f '())]))

;; ---- the element ------------------------------------------------------------------------------------

(define-values (natural-width natural-height) (values 560 320))
(define pixels-a-point 4/3)
(define (chart-extent) (values natural-width natural-height))
(define (chart-says c) (chart-words c))
(define (draw-chart! g c w h) (paint-chart! g c 0 0 w h #:unit pixels-a-point #:ground "#ffffff"))

;; On white, in a dark window too, as the charts of the other kinds of document are.
(define (paint el g w h)
  (define c (property el 'chart))
  (cond
    [(chart? c)
     (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a chart was not drawn: ~a" (exn-message e)))])
       (draw-chart! g c w h))
     (stroke-rounded-rect! g "#d0d0d0" 1 0.5 0.5 (max 0 (- w 1)) (max 0 (- h 1)) 3)]
    [else
     (define words (font #:size 12))
     (fill-rect! g "#ffffff" 0 0 w h)
     (stroke-rounded-rect! g "#808080" 1 0.5 0.5 (max 0 (- w 1)) (max 0 (- h 1)) 3)
     (draw-label! g (fit-text c (max 0 (- w 20)) words) 10 9 words "#404040")]))

(define-element chart-in-text
  #:properties (append look-properties (properties [chart "" measure paint accessibility #:contract (or/c chart? string?)]))
  #:intrinsic (lambda (el) (size natural-width (if (chart? (property el 'chart)) natural-height 36)))
  #:layout (lambda (el c)
             (define wide (min natural-width (constraints-max-w c)))
             (size wide (if (chart? (property el 'chart)) (max 160 (* natural-height (/ wide natural-width))) 36)))
  #:paint paint
  #:hit (lambda (_el _x _y) #t)
  ;; a click puts the caret after it
  #:on-event (lambda (el e)
               (and (pointer-event? e) (eq? (event-type e) 'click) (eq? (pointer-event-button e) 'left)
                    (let ([text (findf text-view? (element-ancestors el))] [range (hash-ref (element-data el) 'text-range #f)])
                      (when (and text range) (text-view-select! text (cdr range) (cdr range)))
                      #t)))
  #:semantics (lambda (el) (semantics #:role 'image #:name (chart-words (property el 'chart)))))
(define (chart-in-text-chart el) (property el 'chart))
