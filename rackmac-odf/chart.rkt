#lang racket/base
;; A chart (part 3, chapter 11) as one of rackmac-sheets/chart.rkt. It is a document of its own in the package, with the values that it showed last in a table: the
;; first column the categories, and one for each series. Read are bars and columns, lines, areas as lines, pies, rings and scattered points.
(require racket/contract/base racket/list racket/string "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "../rackmac-sheets/main.rkt" "package.rkt" "styles.rkt")
(provide (contract-out [read-odf-chart (-> office-file? string? (or/c chart? string?))]))      ; by its folder in the package; or why it is not shown

(define most-points 50000)
(define most-series 256)
(define damaged "This chart cannot be shown. It is damaged.")
(define usual-colors '#("#004586" "#ff420e" "#ffd320" "#579d1c" "#7e0021" "#83caff" "#314004" "#aecf00" "#4b1f6f" "#ff950e" "#c5000b" "#0084d1"))

(define (read-odf-chart f folder)
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a chart was not read: ~a" (exn-message e)) damaged)])
    (define root (office-tree f (string-append folder "/content.xml")))
    (define c (element root 'office:body 'office:chart 'chart:chart))
    (define plot (element c 'chart:plot-area))
    (cond [(not c) "This chart is missing from the file."]
          [(not plot) damaged]
          [else (chart-from f root c plot)])))

(define (chart-from f root c plot)
  (define-values (st _masters) (read-styles f (element root 'office:automatic-styles) (element root 'office:font-face-decls)))
  (define (look e) (style-look st "chart" (and e (x-attr e 'chart:style-name))))
  (define (its l name) (said l 'style:chart-properties name))
  (define (kids e name) (if e (filter (lambda (k) (eq? (x-name k) name)) (x-elements e)) '()))
  (define plot-look (look plot))
  (define class (last (string-split (string-append ":" (x-attr c 'chart:class "")) ":" #:trim? #f)))
  (define all (let ([s (kids plot 'chart:series)]) (if (> (length s) most-series) (take s most-series) s)))
  (define table (table-values (element c 'table:table)))
  (define-values (headings rows) (if (null? table) (values '() '()) (values (car table) (cdr table))))
  (define (column i) (for/vector ([r (in-list rows)]) (and (< i (vector-length r)) (vector-ref r i))))
  (define (numbers i) (for/vector ([v (in-vector (column i))]) (and (real? v) v)))
  (define (heading i) (if (and (vector? headings) (< i (vector-length headings))) (words-of (vector-ref headings i)) ""))
  (define (kind-of s)
    (case (last (string-split (string-append ":" (x-attr s 'chart:class class)) ":" #:trim? #f))
      [("bar") 'bar] [("line" "filled-radar" "radar") 'line] [("area") 'area] [("circle" "ring") 'pie] [("scatter") 'scatter] [else #f]))
  (define kinds (remove-duplicates (map kind-of all)))
  (cond
    [(member class '("stock" "surface" "bubble" "gantt" "radar" "filled-radar")) (format "This chart is of a kind (~a) that Rackmac does not show yet." class)]
    [(or (null? all) (memq #f kinds)) damaged]
    [else
     ;; the x values of scattered points stand before the values, and the later series share the first one's
     (define-values (read _at _xs)
       (for/fold ([out '()] [at 1] [xs #f] #:result (values (reverse out) at xs)) ([s (in-list all)] [n (in-naturals)])
         (define own-xs? (pair? (kids s 'chart:domain)))
         (define x-at (if own-xs? at xs))
         (define y-at (if own-xs? (add1 at) at))
         (values (cons (cons (kind-of s) (series-from st s (kind-of s) n (heading y-at) (numbers y-at) (and (eq? (kind-of s) 'scatter) (if x-at (numbers x-at) (for/vector ([i (in-range (length rows))]) (add1 i)))) look its)) out)
                 (add1 y-at) x-at)))
     (define (axis-of dimension)
       (define e (findf (lambda (a) (and (equal? (x-attr a 'chart:dimension) dimension) (not (regexp-match? #rx"^secondary" (x-attr a 'chart:name ""))))) (kids plot 'chart:axis)))
       (define l (look e))
       (define (number name) (let ([v (its l name)]) (and v (regexp-match? #px"^[-+]?[0-9]{1,15}([.][0-9]{1,15})?$" v) (string->number v 10))))
       (define grid (and e (findf (lambda (g) (equal? (x-attr g 'chart:class "major") "major")) (kids e 'chart:grid))))
       (define step (number 'chart:interval-major))
       (axis (title-in (and e (element e 'chart:title))) (not e) (not (equal? (its l 'chart:display-label) "false")) (number 'chart:minimum) (number 'chart:maximum) (and step (positive? step) step)
             (equal? (its l 'chart:reverse-direction) "true") (and (equal? (its l 'chart:logarithmic) "true") 10) (and grid (or (color-of (said (look grid) 'style:graphic-properties 'svg:stroke-color)) "#b3b3b3")) #f #f #f #f #f #t
             (and (not (equal? (said l 'style:graphic-properties 'draw:stroke) "none")) (or (color-of (said l 'style:graphic-properties 'svg:stroke-color)) "#b3b3b3"))))
     (define-values (across up) (values (axis-of "x") (axis-of "y")))
     (define y-look (look (findf (lambda (a) (equal? (x-attr a 'chart:dimension) "y")) (kids plot 'chart:axis))))
     (define (part name) (let ([v (its y-look name)]) (and v (regexp-match? #px"^-?[0-9]{1,4}$" v) (/ (string->number v) 100))))
     (define groups
       (for/list ([kind (in-list (sort kinds < #:key (lambda (k) (index-of '(pie area bar line scatter) k))))])
         (group kind (for/list ([r (in-list read)] #:when (eq? (car r) kind)) (cdr r))
                (cond [(equal? (its plot-look 'chart:percentage) "true") 'percent] [(equal? (its plot-look 'chart:stacked) "true") 'sum] [else #f])
                (and (eq? kind 'bar) (equal? (its plot-look 'chart:vertical) "true")) (max 0 (min 5 (or (part 'chart:gap-width) 1))) (max -1 (min 1 (or (part 'chart:overlap) (if (equal? (its plot-look 'chart:stacked) "true") 1 0))))
                (if (string=? class "ring") 1/2 0) 0 (and (not (eq? kind 'pie)) across) (and (not (eq? kind 'pie)) up) #f (eq? kind 'area))))
     (define legend (element c 'chart:legend))
     (define text (look (element c 'chart:legend)))
     (define (behind look) (and (equal? (said look 'style:graphic-properties 'draw:fill) "solid") (color-of (said look 'style:graphic-properties 'draw:fill-color))))
     (chart (title-in (element c 'chart:title)) groups (for/vector ([v (in-vector (column 0))]) (words-of v))
            (case (its plot-look 'chart:treat-empty-cells) [("use-zero") 'zero] [("ignore") 'span] [else 'gap])
            (and legend (case (x-attr legend 'chart:legend-position "end") [("start") 'left] [("top" "top-start" "top-end") 'top] [("bottom" "bottom-start" "bottom-end") 'bottom] [else 'right]))
            (behind (look c))
            #f (max 6 (min 24 (or (points (said text 'style:text-properties 'fo:font-size)) 10))) #f #f #f #f (behind (look (element (element c 'chart:plot-area) 'chart:wall))) '())]))

(define (series-from st s kind n name numbers xs look its)
  (define l (look s))
  (define (graphic name) (said l 'style:graphic-properties name))
  (define (color-at i) (vector-ref usual-colors (modulo i (vector-length usual-colors))))
  (define color (or (color-of (graphic (if (memq kind '(line scatter)) 'svg:stroke-color 'draw:fill-color))) (color-of (graphic 'draw:fill-color)) (color-at n)))
  ;; each point says how many it stands for
  (define-values (parts _i)
    (for/fold ([parts (hasheqv)] [i 0]) ([p (in-list (x-elements s))] #:when (eq? (x-name p) 'chart:data-point) #:break (>= i (vector-length numbers)))
      (define count (max 1 (count-of (x-attr p 'chart:repeated) 1 most-points)))
      (define own (and (x-attr p 'chart:style-name) (color-of (said (look p) 'style:graphic-properties 'draw:fill-color))))
      (values (if own (for/fold ([parts parts]) ([k (in-range i (min (vector-length numbers) (+ i count)))]) (hash-set parts k own)) parts) (+ i count))))
  (define slices (if (eq? kind 'pie) (for/fold ([all parts]) ([i (in-range (vector-length numbers))]) (if (hash-has-key? all i) all (hash-set all i (color-at i)))) parts))
  (define line? (and (memq kind '(line scatter)) (not (equal? (graphic 'draw:stroke) "none"))))
  (define symbol (its l 'chart:symbol-type))
  (define labels (its l 'chart:data-label-number))
  (series name numbers xs color slices (and line? (vector (max 1 (or (points (graphic 'svg:stroke-width)) 2)) color 'solid #f #f))
          (and (memq kind '(line scatter)) (or (and symbol (not (string=? symbol "none"))) (not line?)) #t) color
          (and (its l 'chart:interpolation) (not (equal? (its l 'chart:interpolation) "none")) #t)
          (append (case labels [("value") '(value)] [("percentage") '(percent)] [("value-and-percentage") '(value percent)] [else '()]) (if (equal? (its l 'chart:data-label-text) "true") '(category) '()))
          general-format #f (hasheqv) usual-saying usual-marker))

(define (title-in e)
  (define s (and e (string-trim (string-join (for/list ([p (in-list (x-elements e))] #:when (eq? (x-name p) 'text:p)) (x-text p)) " "))))
  (and s (not (string=? s "")) s))
(define (words-of v) (cond [(string? v) v] [(real? v) (general-text v 10)] [else ""]))

;; The rows of a table, each a vector of numbers, strings and #f; the first is of the headings.
(define (table-values e)
  (define left most-points)
  (define (rows-in e)
    (append* (for/list ([k (in-list (if e (x-elements e) '()))])
               (case (x-name k) [(table:table-row) (list (row-of k))] [(table:table-header-rows table:table-rows table:table-row-group) (rows-in k)] [else '()]))))
  (define (row-of r)
    (for*/vector ([c (in-list (x-elements r))] #:when (memq (x-name c) '(table:table-cell table:covered-table-cell))
                  [_ (in-range (max 1 (count-of (x-attr c 'table:number-columns-repeated) 1 most-series)))] #:when (positive? left))
      (set! left (sub1 left))
      (define v (x-attr c 'office:value))
      (define n (and v (regexp-match? #px"^[-+]?[0-9]{1,30}([.][0-9]{1,30})?([eE][-+]?[0-9]{1,3})?$" v) (string->number v 10 'read 'decimal-as-inexact)))
      (cond [(and n (< -1e200 n 1e200)) n]
            [else (define p (element c 'text:p)) (define s (if p (x-text p) "")) (and (not (string=? s "")) (not v) (string->immutable-string s))])))
  (rows-in e))
