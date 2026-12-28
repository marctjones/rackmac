#lang racket/base
;; OpenDocument spreadsheets, .ods (part 3, chapter 9), as the sheets of rackmac-sheets. The cells are read in one pass, without a tree. A formula
;; shows what the program that wrote the file had for it; only those that ask for the day or the time are worked out again.
;;
;; A file says of a cell or a row how many times it is there, and LibreOffice fills every sheet up that way to the last row and column. What is empty is
;; therefore never written out, only counted.
(require racket/contract/base racket/list racket/string "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "../rackmac-sheets/main.rkt" "../rackmac-sheets/scan.rkt" (only-in "../rackmac-sheets/clock.rkt" as-of-now) (only-in "../rackmac-sheets/formula.rkt" column->letters spread) (only-in "../rackmac-svg/main.rkt" looks-like-drawing?)
         "chart.rkt" "crop.rkt" "data-style.rkt" "package.rkt" "styles.rkt" "words.rkt")
(provide (contract-out [read-odf-sheets (->* (bytes?) (#:most-cells exact-positive-integer?) (listof sheet?))]))      ; those that show; or exn:fail:user

(define last-row 1048576)
(define last-column 16384)
(define max-sheets 1000)
(define max-merges 50000)
(define max-text 1000000)            ; characters of one cell
(define-values (max-charts max-pictures) (values 200 200))
(define many 1000)                   ; a cell or a row that is there so often is the look of all that is left, and no cells
;; As for a .xlsx file (rackmac-sheets/xlsx.rkt): Rackmac's font is wider than theirs and its lines are higher.
(define (width->pixels p) (max 16 (min 2000 (round (* 1.42 p)))))
(define (height->pixels p) (max 10 (min 1000 (round (* 1.6 p)))))
(define usual-width 91)
(define usual-height 24)

(define (read-odf-sheets bytes #:most-cells [most 2000000])
  (define f (open-odf bytes 'sheets))
  (define bs (bytes-with-usual-prefixes (office-part f "content.xml" content-most)))
  (define-values (st _masters) (read-styles f (tree-within bs #"office:automatic-styles") (tree-within bs #"office:font-face-decls")))
  (define shown-as (sheet-views f))
  (define looks (make-look-table st))
  (define found (scan-sheets bs st looks most))
  (define all (look-table-looks looks))
  ;; the sheets as they are read, the hidden ones too, since formulas use them
  (define plain (for/vector ([d (in-list found)]) (draft->sheet d all (hash-ref shown-as (draft-name d) '(0 0 #t)))))
  (define now
    (if (ormap draft-cut found)
        plain
        (as-of-now plain #:hidden (for/vector ([d (in-list found)]) (list->vector (rows-hidden d))) #:filtered? (for/vector ([d (in-list found)]) (draft-filtered? d)) #:date1904? #f)))
  (define shown (for/list ([d (in-list found)] [s (in-vector now)] #:when (draft-shown? d)) (finished s d f st)))
  (when (null? shown) (refuse-file "it has no sheets."))
  (with-hidden-sheets shown (count (lambda (d) (not (draft-shown? d))) found)))

;; ---- looks ------------------------------------------------------------------------------------------

;; The looks of the cell styles that were asked for, by the number that a sheet has for each. The first is the usual one.
(struct look-table (st numbers all usual-size))      ; all: number -> look
(define (make-look-table st)
  (define usual (or (points (said (style-look st "table-cell" "Default") 'style:text-properties 'fo:font-size)) 10))
  (define t (look-table st (make-hash) (make-hasheqv) usual))
  (look-number t "Default")
  t)
(define (look-number t name)
  (hash-ref! (look-table-numbers t) name
             (lambda ()
               (define n (hash-count (look-table-all t)))
               (hash-set! (look-table-all t) n (look-from (look-table-st t) name (look-table-usual-size t)))
               n)))
(define (look-table-looks t) (for/vector ([n (in-range (hash-count (look-table-all t)))]) (hash-ref (look-table-all t) n)))

(define (look-from st name usual-size)
  (define l (style-look st "table-cell" name))
  (define (text name) (said l 'style:text-properties name))
  (define (box name) (said l 'style:table-cell-properties name))
  (define data-style (for/or ([e (in-list (style-chain st "table-cell" name))]) (x-attr e 'style:data-style-name)))
  (define code (if data-style (data-style-code st data-style) "General"))
  (define size (points (text 'fo:font-size)))
  (define color (color-of (text 'fo:color)))
  (define (drawn? name) (let ([v (text name)]) (and v (not (string=? v "none")))))
  (look (if (string=? code "General") general-format (parse-number-format code))
        (and (member (text 'fo:font-weight) '("bold" "600" "700" "800" "900")) #t) (and (member (text 'fo:font-style) '("italic" "oblique")) #t)
        (drawn? 'style:text-underline-style) (drawn? 'style:text-line-through-style)
        (and size (<= 1 size 409) (not (= size usual-size)) (/ size usual-size))
        ;; black is ordinary text, and takes the window's colour
        (and color (not (equal? (text 'style:use-window-font-color) "true")) (not (string=? color "#000000")) color)
        (color-of (box 'fo:background-color))
        (and (not (equal? (box 'style:text-align-source) "value-type"))
             (case (said l 'style:paragraph-properties 'fo:text-align) [("start" "left" "justify") 'start] [("center") 'center] [("end" "right") 'end] [else #f]))
        (case (box 'style:vertical-align) [("top") 'top] [("middle") 'center] [else 'bottom])
        (equal? (box 'fo:wrap-option) "wrap")
        (for*/list ([side (in-list '(left right top bottom))]
                    [b (in-value (border-of (or (box (string->symbol (format "fo:border-~a" side))) (box 'fo:border))))] #:when b)
          (border side (let ([c (third b)]) (and (not (string=? c "#000000")) c)) (kind-of (first b) (second b))))
        (let ([name (font-of st l)] [size (or size usual-size)]) (and name (<= 1 size 409) (cons name size)))))
;; The kind of Excel's nearest to a line of so many points. LibreOffice writes Excel's thin, medium and thick as 0.74, 1.76 and 2.49.
(define (kind-of width style)
  (define wide? (>= width 1.5))
  (case style
    [(double double-thin groove ridge) 'double]
    [(dotted) (if wide? 'mediumDashed 'dotted)]
    [(dashed fine-dashed) (if wide? 'mediumDashed 'dashed)]
    [(dash-dot) (if wide? 'mediumDashDot 'dashDot)]
    [(dash-dot-dot) (if wide? 'mediumDashDotDot 'dashDotDot)]
    [else (cond [(< width 0.2) 'hair] [(not wide?) 'thin] [(< width 2.2) 'medium] [else 'thick])]))
(define (seen? l) (or (look-fill l) (pair? (look-borders l))))

;; ---- the rows and columns that stay in view, and the lines between the cells ---------------------------------------------------------

(define (sheet-views f)      ; a sheet's name -> (list rows columns grid-lines?)
  (define root (with-handlers ([exn:fail? (lambda (_) #f)]) (office-tree f "settings.xml")))
  (define (items e) (if e (filter x? (x-kids e)) '()))
  (define (its e name) (findf (lambda (k) (equal? (x-attr k 'config:name) name)) (items e)))
  (define tables
    (for*/or ([set (in-list (items (element root 'office:settings)))] [views (in-value (its set "Views"))] #:when views)
      (its (element views 'config:config-item-map-entry) "Tables")))
  (define (number e name) (let ([k (its e name)]) (if k (count-of (x-text k) 0 last-row) 0)))
  (for/hash ([t (in-list (items tables))])
    (values (x-attr t 'config:name "")
            (list (if (= (number t "VerticalSplitMode") 2) (min 30 (number t "VerticalSplitPosition")) 0)
                  (if (= (number t "HorizontalSplitMode") 2) (min 100 (number t "HorizontalSplitPosition")) 0)
                  (let ([k (its t "ShowGrid")]) (not (and k (equal? (string-trim (x-text k)) "false"))))))))

;; ---- one pass over the file -------------------------------------------------------------------------

;; What a sheet is while it is read. lines: (cons row cells), the last first, with cells as sheet.rkt has them. heights: (list from to pixels). cut: the row
;; where there were too many cells, or #f. charts: (list folder row column width height), and pictures the same with a file and then the name of the frame's style. rest: where rows are hidden down to the end, or #f. filtered?: whether
;; a filter hides some.
(struct draft (name shown? [lines #:mutable] [widths #:mutable] [heights #:mutable] [row-looks #:mutable] [column-looks #:mutable] [hidden-rows #:mutable]
                    [hidden-columns #:mutable] [merges #:mutable] [charts #:mutable] [pictures #:mutable] [notes #:mutable] [cut #:mutable] [rest #:mutable] [filtered? #:mutable]))

(define (scan-sheets bs st looks most)
  (define sheets '())
  (define count 0)                   ; of all cells
  (define merge-count 0)             ; of the sheet
  (define d #f)
  (define-values (row column) (values 0 0))
  ;; of the row that is being read
  (define-values (row-times row-hidden? row-height row-default cells) (values 1 #f #f #f '()))
  (define column-defaults '())       ; (vector from to style's name or #f), the last first
  (define columns-in-order #f)       ; the same as a vector, when the first row begins
  ;; of the cell that is being read
  (define-values (cell-times covered? style value kind formula pieces characters paragraphs spans) (values 1 #f #f #f #f #f '() 0 0 #f))
  (define-values (in-cell? in-paragraph? skipped) (values #f #f 0))      ; skipped: how many elements deep in one that is not read
  (define frame #f)                  ; (list width height) of a frame in a cell or on the sheet
  (define frame-shows? #f)           ; whether something of it is shown: what comes after that is there for programs that cannot show the first

  (define (note! words) (unless (member words (draft-notes d)) (set-draft-notes! d (cons words (draft-notes d)))))
  (define (times from to name most) (max 1 (count-of (attribute bs from to name) 1 most)))
  (define (width-of name) (points (said (style-look st "table-column" name) 'style:table-column-properties 'style:column-width)))
  (define row-heights (make-hash))
  (define (height-of name)
    (hash-ref! row-heights name (lambda () (let ([h (points (said (style-look st "table-row" name) 'style:table-row-properties 'style:row-height))]) (and h (height->pixels h))))))
  (define (add-text! s)
    (when (< characters max-text)
      (set! characters (+ characters (string-length s)))
      (set! pieces (cons s pieces))))

  (define (open-sheet! from to)
    (define name (or (attribute bs from to #"table:name") "Sheet"))
    (define shown? (not (equal? (said (style-look st "table" (attribute bs from to #"table:style-name")) 'style:table-properties 'table:display) "false")))
    (set! d (draft (string->immutable-string name) shown? '() (hasheqv) '() (hasheqv) (hasheqv) '() '() '() '() '() '() #f #f #f))
    (set!-values (row column) (values 0 0))
    (set! merge-count 0)
    (set! column-defaults '())
    (set! columns-in-order #f)
    (set! sheets (cons d sheets))
    (when (> (length sheets) max-sheets) (refuse-file "it has too many sheets.")))
  (define (open-column! from to)
    (define n (min (times from to #"table:number-columns-repeated" last-column) (- last-column column)))
    (define end (+ column n))
    (define w (width-of (attribute bs from to #"table:style-name")))
    (define default (attribute bs from to #"table:default-cell-style-name"))
    (define its (and default (look-number looks default)))
    (define hidden? (member (attribute bs from to #"table:visibility") '("collapse" "filter")))
    (define pixels (and w (width->pixels w)))
    (for ([c (in-range column end)])
      (when (and pixels (not (= pixels usual-width))) (set-draft-widths! d (hash-set (draft-widths d) c pixels)))
      (when (and its (positive? its)) (set-draft-column-looks! d (hash-set (draft-column-looks d) c its)))
      (when hidden? (set-draft-hidden-columns! d (cons c (draft-hidden-columns d)))))
    (set! column-defaults (cons (vector column end default) column-defaults))
    (set! column end))
  (define (column-default c)
    (unless columns-in-order (set! columns-in-order (list->vector (reverse column-defaults))))
    (let find ([low 0] [high (vector-length columns-in-order)])
      (and (< low high)
           (let* ([middle (quotient (+ low high) 2)] [v (vector-ref columns-in-order middle)])
             (cond [(< c (vector-ref v 0)) (find low middle)] [(>= c (vector-ref v 1)) (find (add1 middle) high)] [else (vector-ref v 2)])))))

  (define (open-row! from to)
    (set! column 0)
    (set! cells '())
    (set! row-times (times from to #"table:number-rows-repeated" last-row))
    (set! row-hidden? (and (member (attribute bs from to #"table:visibility") '("collapse" "filter")) #t))
    (when (equal? (attribute bs from to #"table:visibility") "filter") (set-draft-filtered?! d #t))
    (set! row-height (height-of (attribute bs from to #"table:style-name")))
    (set! row-default (attribute bs from to #"table:default-cell-style-name")))
  (define (close-row!)
    (define content? (for/or ([c (in-list cells)]) (or (cell-value c) (cell-formula c))))
    (define n (min row-times (- last-row row)))
    (define end (+ row n))
    (cond
      [(and row-hidden? (not content?) (>= n many)) (when (= end last-row) (set-draft-rest! d row))]
      [row-hidden? (set-draft-hidden-rows! d (cons (cons row end) (draft-hidden-rows d)))])
    (when (and row-height (or content? (< n many))) (set-draft-heights! d (cons (list row end row-height) (draft-heights d))))
    (define its (and row-default (look-number looks row-default)))
    (when (and its (positive? its) (< n many)) (for ([r (in-range row end)]) (set-draft-row-looks! d (hash-set (draft-row-looks d) r its))))
    (when (and (pair? cells) (or content? (< n many)))
      (define ready (list->vector (reverse cells)))
      (for ([r (in-range row end)] #:unless (draft-cut d))
        (set! count (+ count (vector-length ready)))
        (if (> count most)
            (set-draft-cut! d r)
            (set-draft-lines! d (cons (line r ready) (draft-lines d))))))
    (set! row end))

  (define (open-cell! from to its-covered?)
    (set! in-cell? #t)
    (set! covered? its-covered?)
    (set! cell-times (times from to #"table:number-columns-repeated" last-column))
    (set! style (attribute bs from to #"table:style-name"))
    (set! kind (attribute bs from to #"office:value-type"))
    (set! formula (let ([s (attribute bs from to #"table:formula")]) (and s (string->immutable-string (plain-formula s)))))
    ;; one that fills several cells: only the first has it, and the others their values
    (when (and formula (attribute bs from to #"table:number-matrix-columns-spanned"))
      (define-values (down across) (values (times from to #"table:number-matrix-rows-spanned" last-row) (times from to #"table:number-matrix-columns-spanned" last-column)))
      (define (place r c) (string-append (column->letters c) (number->string (add1 r))))
      (set! formula (spread formula (string->immutable-string (string-append (place row column) ":" (place (+ row down -1) (+ column across -1)))))))
    (define (said-as name) (attribute bs from to name))
    (set! value
          (case kind
            [("float" "currency" "percentage") (let ([s (said-as #"office:value")]) (and s (finite (read-number s))))]
            [("date") (let ([s (said-as #"office:date-value")]) (and s (or (date-number s) (string->immutable-string s))))]
            [("time") (let ([s (said-as #"office:time-value")]) (and s (time-number s)))]
            [("boolean") (if (equal? (said-as #"office:boolean-value") "true") 'TRUE 'FALSE)]
            [("string") (said-as #"office:string-value")]
            [else #f]))
    (define-values (wide high) (if covered? (values 1 1) (values (times from to #"table:number-columns-spanned" last-column) (times from to #"table:number-rows-spanned" last-row))))
    (set! spans (and (or (> wide 1) (> high 1)) (cons high wide)))
    (set!-values (pieces characters paragraphs) (values '() 0 0)))
  (define (close-cell!)
    (define words (if (null? pieces) "" (string-append* (reverse pieces))))
    (define v
      (cond [(real? value) value]
            [(symbol? value) value]
            [(error-in words formula) => values]
            [(string? value) (and (not (string=? value "")) (string->immutable-string value))]
            [(not (string=? words "")) (string->immutable-string words)]
            [else (and formula (not kind) '?)]))      ; a formula whose value nobody wrote
    (define n (min cell-times (- last-column column)))
    (when spans
      (define m (merge row column (min (sub1 last-row) (+ row (car spans) -1)) (min (sub1 last-column) (+ column (cdr spans) -1))))
      (set! merge-count (add1 merge-count))
      (if (<= merge-count max-merges) (set-draft-merges! d (cons m (draft-merges d))) (note! "It has more merged cells than are shown.")))
    (define said-look (or style row-default))
    (define number (if (or v formula said-look) (look-number looks (or said-look (column-default column) "Default")) 0))
    (define kept?
      (cond [covered? #f]
            [(or v formula) #t]
            [else (and said-look (positive? number) (or (< n many) (begin (set-draft-row-looks! d (hash-set (draft-row-looks d) row number)) #f))
                       (seen? (hash-ref (look-table-all looks) number)))]))
    (when kept?
      (for ([c (in-range column (min (+ column n) (+ column most)))])
        (define its (if said-look number (let ([default (column-default c)]) (if default (look-number looks default) 0))))
        (set! cells (cons (cell c v its formula) cells))))
    (set! column (+ column n))
    (set! in-cell? #f))

  (define (skip!) (set! skipped 1))
  (define frame-style #f)
  (define (frame-size from to) (list (points (attribute bs from to #"svg:width")) (points (attribute bs from to #"svg:height"))))
  (define (open-frame! from to) (set! frame (frame-size from to)) (set! frame-style (attribute bs from to #"draw:style-name")) (set! frame-shows? #f))
  (define (open-image! from to)
    (define file (regexp-replace #rx"^[.]/" (or (attribute bs from to #"xlink:href") "") ""))
    (unless (or frame-shows? (string=? file "") (>= (length (draft-pictures d)) max-pictures))
      (set! frame-shows? #t)
      (set-draft-pictures! d (cons (append (list file row column) (or frame (list #f #f)) (list frame-style)) (draft-pictures d)))))
  (define (open-object! from to)
    (set! frame-shows? #t)
    (define folder (attribute bs from to #"xlink:href"))
    (when (and folder (< (length (draft-charts d)) max-charts))
      (set-draft-charts! d (cons (list* (regexp-replace #rx"^[.]?/" folder "") row column (or frame (list #f #f))) (draft-charts d)))))
  (scan-xml bs
            (lambda (name from to)
              (cond
                [(positive? skipped)
                 (set! skipped (add1 skipped))
                 (when d
                   (case name
                     [(#"frame") (open-frame! from to)]
                     [(#"image") (open-image! from to)]
                     [(#"object") (open-object! from to)]))]
                [(not d) (when (equal? name #"table") (open-sheet! from to))]
                [in-cell?
                 (case name
                   [(#"p" #"h") (unless (zero? paragraphs) (add-text! "\n")) (set! paragraphs (add1 paragraphs)) (set! in-paragraph? #t)]
                   [(#"s") (when in-paragraph? (add-text! (make-string (max 1 (count-of (attribute bs from to #"text:c") 1 1000)) #\space)))]
                   [(#"tab") (when in-paragraph? (add-text! "\t"))]
                   [(#"line-break") (when in-paragraph? (add-text! "\n"))]
                   [(#"a" #"span" #"ruby" #"ruby-base" #"sheet-name" #"date" #"time" #"title") (void)]
                   [(#"annotation") (note! "Comments on cells are not shown.") (skip!)]
                   [(#"detective") (skip!)]
                   [(#"frame") (open-frame! from to) (skip!)]
                   [(#"object") (skip!) (open-object! from to)]
                   [else (unless (member name '(#"ruby-text" #"cell-range-source")) (note! others)) (skip!)])]
                [else
                 (case name
                   [(#"table-column") (open-column! from to)]
                   [(#"table-row") (open-row! from to)]
                   [(#"table-cell") (open-cell! from to #f)]
                   [(#"covered-table-cell") (open-cell! from to #t)]
                   [(#"conditional-formats") (note! "Colours that depend on values (conditional formatting) are not shown.") (skip!)]
                   [(#"table-column-group" #"table-header-columns" #"table-columns" #"table-row-group" #"table-header-rows" #"table-rows") (void)]
                   [else (skip!)])]))
            (lambda (name _after)
              (cond
                [(positive? skipped) (set! skipped (sub1 skipped))]
                [(not d) (void)]
                [else
                 (case name
                   [(#"p" #"h") (set! in-paragraph? #f)]
                   [(#"table-cell" #"covered-table-cell") (when in-cell? (close-cell!))]
                   [(#"table-row") (close-row!)]
                   [(#"table") (set! d #f)]
                   [else (void)])]))
            (lambda (from to raw?) (when (and in-paragraph? (zero? skipped)) (add-text! (text-between bs from to raw?)))))
  (reverse sheets))
(define others "Shapes on this sheet are not shown. They stay in the file.")
(define (finite v) (and v (< -1e300 v 1e300) v))
(define (error-in words formula) (and formula (regexp-match? #px"^(?:#(?:N/A|DIV/0!|VALUE!|REF!|NAME[?]|NUM!|NULL!)|Err:[0-9]{3})$" words) (string->symbol words)))

;; ---- a sheet ----------------------------------------------------------------------------------------

(define (rows-hidden d) (append* (for/list ([h (in-list (reverse (draft-hidden-rows d)))]) (range (car h) (cdr h)))))
;; As the file has it, with the rows and columns that are hidden.
(define (draft->sheet d looks shown-as)
  (define lines (list->vector (reverse (draft-lines d))))
  (define merges (apart (draft-merges d)))
  (define rows (max (if (zero? (vector-length lines)) 0 (add1 (line-row (vector-ref lines (sub1 (vector-length lines)))))) (for/fold ([n 0]) ([m (in-list merges)]) (max n (add1 (merge-bottom m))))))
  (define columns
    (max (for/fold ([n 0]) ([l (in-vector lines)]) (define its (line-cells l)) (max n (add1 (cell-column (vector-ref its (sub1 (vector-length its)))))))
         (for/fold ([n 0]) ([m (in-list merges)]) (max n (add1 (merge-right m))))))
  (define near (+ columns 50 (length (draft-hidden-columns d))))       ; what is said of columns further on is about nothing that shows
  (define (by-column h) (for/hasheqv ([(c v) (in-hash h)] #:when (< c near)) (values c v)))
  ;; the height that most rows have is the sheet's own
  (define usual (let ([all (for/fold ([h (hasheqv)]) ([r (in-list (draft-heights d))]) (hash-update h (third r) (lambda (n) (+ n (- (second r) (first r)))) 0))])
                  (if (hash-empty? all) usual-height (car (argmax cdr (hash->list all))))))
  (define heights (for*/hasheqv ([h (in-list (draft-heights d))] #:unless (= (third h) usual) [r (in-range (first h) (second h))]) (values r (third h))))
  (make-sheet (draft-name d) lines rows columns looks #:widths (by-column (draft-widths d)) #:heights heights #:width usual-width #:height usual
           #:row-looks (draft-row-looks d) #:column-looks (by-column (draft-column-looks d)) #:most-rows (max rows (or (draft-rest d) last-row)) #:most-columns last-column
           #:frozen-rows (min (first shown-as) rows) #:frozen-columns (second shown-as) #:grid-lines? (third shown-as) #:merges (make-merges merges)))
;; What a person sees of it, with what lies on it.
(define (finished s d f st)
  (define-values (charts unknown) (charts-of d f))
  (define notes
    (append (if (draft-cut d) (list (format "The sheet is too large to be shown whole: it ends at row ~a. The file has all of it." (draft-cut d))) '())
            (reverse (draft-notes d)) unknown
            (if (for*/or ([l (in-vector (sheet-lines s))] [c (in-vector (line-cells l))]) (eq? (cell-value c) '?)) (list "The file does not say what the formulas that show ? come to. LibreOffice works them out when it opens the file.") '())))
  (with-hidden (struct-copy sheet s [charts charts] [pictures (pictures-of d f st)] [notes notes]) (rows-hidden d) (reverse (draft-hidden-columns d))))

(define most-picture-bytes (* 128 1024 1024))      ; of all pictures of a sheet
(define (pixels v usual) (inexact->exact (round (if (and v (> v 0)) (max 8 (min 4000 (* 4/3 v))) usual))))
(define (pictures-of d f st)
  (define-values (pictures _left)
    (for/fold ([pictures '()] [left most-picture-bytes]) ([p (in-list (reverse (draft-pictures d)))])
      (define-values (file row column width height style) (apply values p))
      (define bs (with-handlers ([exn:fail:user? (lambda (_) 'large)]) (office-part f file left)))
      (define picture
        (cond [(eq? bs 'large) "This picture is too large to be shown."]
              [(not bs) "This picture is missing from the file."]
              [(or (regexp-match? #rx#"^(?:\211PNG|\377\330\377|GIF8|BM)" bs) (looks-like-drawing? bs)) bs]
              [else "Rackmac cannot show this kind of picture. It stays in the file."]))
      (values (cons (placed-picture picture "" row column (pixels width 100) (pixels height 100) (and (bytes? picture) style (picture-crop (style-look st "graphic" style) picture))) pictures) (if (bytes? picture) (- left (bytes-length picture)) left))))
  (reverse pictures))
(define (charts-of d f)
  (define names (office-part-names f))
  (define-values (charts others?)
    (for/fold ([charts '()] [others? #f]) ([c (in-list (draft-charts d))])
      (define-values (folder row column width height) (apply values c))
      ;; an object of another kind, such as a formula, has no chart in it
      (define chart? (let ([b (and (member (string-append folder "/content.xml") names) (office-part f (string-append folder "/content.xml") (* 32 1024 1024)))]) (and b (regexp-match? #rx#"<chart:chart[ >]" b))))
      (if chart?
          (values (cons (placed-chart (read-odf-chart f folder) row column (pixels (and width (> width 30) width) 480) (pixels (and height (> height 30) height) 288) #f) charts) others?)
          (values charts #t))))
  (values (sort charts (lambda (a b) (or (< (placed-chart-row a) (placed-chart-row b)) (and (= (placed-chart-row a) (placed-chart-row b)) (< (placed-chart-column a) (placed-chart-column b))))))
          (if (and others? (not (member others (draft-notes d)))) (list others) '())))

;; Ranges that overlap, which only a damaged file has: the one that begins higher stays. No more than so many columns of all ranges are looked at, so that
;; very many wide ones take no minutes; those that are left then show as single cells.
(define most-merged-columns 5000000)
(define (apart all)
  (define taken (make-vector last-column -1))       ; column -> the last row that a merged range has there
  (define looked-at 0)
  (for/list ([m (in-list (sort all < #:key merge-top))]
             #:break (begin (set! looked-at (+ looked-at 1 (- (merge-right m) (merge-left m)))) (> looked-at most-merged-columns))
             #:when (for/and ([c (in-inclusive-range (merge-left m) (merge-right m))]) (< (vector-ref taken c) (merge-top m))))
    (for ([c (in-inclusive-range (merge-left m) (merge-right m))]) (vector-set! taken c (merge-bottom m)))
    m))
