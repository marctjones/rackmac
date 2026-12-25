#lang racket/base
;; Reads Excel's workbooks, .xlsx and .xlsm (ECMA-376, part 1, chapter 18), as sheets (docs/SHEETS.md). workbook.rkt has the workbook as a document.
;;
;; open-book looks at no more than the list of the sheets, and says in words for the person why a file cannot be shown. read-contents does the
;; rest, which can take seconds. Neither runs or follows anything that is in the file: no macro and no link.
(require racket/contract/base racket/list racket/string file/zip
         "../rackmac-docx/drawing-colors.rkt" "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "allowed.rkt" "calculate.rkt" "file-filter.rkt" (only-in "values.rkt" place?) "chart.rkt" "formula.rkt" "looks.rkt" "scan.rkt" "sheet.rkt")
(provide
 max-large plain-characters character-pixels
 (contract-out
  ;; path: the part's name in the package, or #f. kind: 'chart for a sheet that is one chart, or else 'sheet. shown?: whether it is not hidden.
  [struct tab ([name string?] [path (or/c #f string?)] [kind (or/c 'chart 'sheet)] [shown? boolean?])]
  [struct book-file ([file office-file?] [path string?] [relations hash?] [tabs (listof tab?)] [date1904? boolean?] [names hash?])]      ; names: as calculate.rkt has them
  [open-book (->* (bytes?) ((hash/c string? (or/c #f bytes?))) book-file?)]          ; with other bytes for some parts; or exn:fail:user
  ;; sheets: one for each tab, with rows and columns as the file counts them, hidden ones too. hidden: (cons rows columns) of each. whole?: whether all cells are there.
  [struct contents ([sheets (vectorof sheet? #:flat? #t)] [hidden (vectorof pair? #:flat? #t)] [tables (listof table?)] [whole? boolean?])]
  [read-contents (->* (book-file?) (#:most-cells exact-positive-integer?) contents?)]
  [read-tab (-> book-file? tab? exact-integer? (values sheet? pair? exact-integer?))]          ; one of them again, with at most so many cells; and how many it has
  [read-tables (-> book-file? (listof table?))]
  [all-filters (-> book-file? contents? exact-nonnegative-integer? (listof file-filter?))]      ; of a sheet by its index: its own, and those of its Excel tables
  [table-path (-> book-file? table? (or/c #f string?))]               ; of the part that has it
  [asked-of (-> book-file? contents? string? (or/c 'value 'range) place? any/c)]      ; what a formula of no cell comes to; see calculate.rkt
  [worked-out-again (-> book-file? contents? (listof (list/c exact-integer? exact-integer? exact-integer?)) (listof list?))]      ; see calculate.rkt
  [with-values (-> (vectorof sheet? #:flat? #t) (listof list?) (vectorof sheet? #:flat? #t))]  ; (list sheet row column value) for each cell with another value
  [shown-sheets (-> book-file? contents? (listof sheet?))]                                     ; those that show, without what is hidden, and with their charts
  [values-in (-> (listof sheet?) (-> string? (or/c #f list?)))]                                 ; what a reference such as Sheet1!$B$2:$B$7 holds, or #f
  [width->pixels (-> real? real?)]                                                             ; of a width in characters
  [parse-place (-> string? (or/c #f pair?))]                                                   ; "BC23" -> (cons 22 54)
  [empty-workbook-bytes (-> bytes?)]))

(struct tab (name path kind shown?) #:transparent)
(struct book-file (file path relations tabs date1904? names))
(struct contents (sheets hidden tables whole?))

;; ---- the package ------------------------------------------------------------------------------------

(define max-large (* 512 1024 1024))     ; a sheet, or the texts
(define max-characters (* 48 1024 1024)) ; of all texts, four bytes each
(define max-tabs 1000)
(define not-one "it is damaged, or it is not an Excel file.")
(define locked "This file needs a password or is in the old .xls format. Rackmac opens neither: open it in Excel and save it as .xlsx without a password.")

;; ---- the workbook -----------------------------------------------------------------------------------

(define (open-book bytes [others (hash)])
  (define p (office-file-with (open-office-file bytes #:not-one not-one #:locked locked) others))
  (define path (or (relation-target (office-relations p "") "officeDocument") "xl/workbook.xml"))
  (define root (office-tree p path))
  (unless (and root (string=? (local-name root) "workbook")) (refuse-file not-one))
  (define relations (office-relations p path))
  (define tabs
    (for/list ([e (in-list (append-map (lambda (s) (named s "sheet")) (named root "sheets")))] [_ (in-range max-tabs)])
      (define id (for/first ([a (in-list (list 'r:id 'id))] #:when (x-attr e a)) (x-attr e a)))
      (define r (hash-ref relations (or id "") #f))
      (tab (string->immutable-string (x-attr e 'name "Sheet")) (and r (cdr r)) (if (and r (string=? (car r) "chartsheet")) 'chart 'sheet)
           (not (member (x-attr e 'state "visible") '("hidden" "veryHidden"))))))
  (unless (ormap tab-shown? tabs) (refuse-file "it has no sheets."))
  (define names
    (for*/hash ([all (in-list (named root "definedNames"))] [e (in-list (named all "definedName"))])
      (define of (x-attr e 'localSheetId))
      (values (cons (string-foldcase (x-attr e 'name "")) (and of (read-number of))) (string->immutable-string (string-trim (x-text e))))))
  (book-file p path relations tabs (for/or ([e (in-list (named root "workbookPr"))]) (true? (x-attr e 'date1904))) names))

(define (read-contents b #:most-cells [most 2000000])
  (define-values (texts looks) (texts-and-looks b))
  (define-values (sheets hidden whole? _left)
    (for/fold ([sheets '()] [hidden '()] [whole? #t] [left most]) ([t (in-list (book-file-tabs b))])
      (define-values (s its used) (read-one b t texts looks left))
      (values (cons s sheets) (cons its hidden) (and whole? (<= used left)) (max 0 (- left used)))))
  (define made (contents (list->vector (reverse sheets)) (list->vector (reverse hidden)) (read-tables b) whole?))
  ;; some programs write formulas without what they give
  (define missing (for*/list ([(s i) (in-indexed (contents-sheets made))] [l (in-vector (sheet-lines s))] [c (in-vector (line-cells l))] #:when (eq? (cell-value c) '?)) (list i (line-row l) (cell-column c))))
  (if (null? missing) made (struct-copy contents made [sheets (with-values (contents-sheets made) (worked-out-again b made missing))])))
(define (texts-and-looks b)
  (define-values (p relations) (values (book-file-file b) (book-file-relations b)))
  (values (read-texts (office-part p (relation-target relations "sharedStrings") max-large))
          (read-looks (office-tree p (relation-target relations "styles")) (office-tree p (relation-target relations "theme")))))
(define (read-tab b t most)
  (define-values (texts looks) (texts-and-looks b))
  (read-one b t texts looks most))
;; The sheet, what is hidden in it, and how many cells it has: one more than most when not all were read.
(define (read-one b t texts looks most)
  (define nothing (cons (vector) (vector)))
  (cond
    [(eq? (tab-kind t) 'chart) (values (noted t looks) nothing 0)]
    [else
     (with-handlers ([exn:fail:user? (lambda (e) (values (noted t looks (regexp-replace #rx"^This file cannot be opened: " (exn-message e) "This sheet cannot be shown: ")) nothing 0))])
       (define bytes (office-part (book-file-file b) (tab-path t) max-large))
       (if bytes
           (read-sheet (tab-name t) bytes texts looks (book-file-date1904? b) most)
           (values (noted t looks "This sheet is missing from the file.") nothing 0)))]))
(define (noted t looks . words)
  (make-sheet (tab-name t) (vector) 0 0 looks #:notes words))

(define (read-tables b)
  (define p (book-file-file b))
  (for*/list ([(t i) (in-indexed (book-file-tabs b))] #:when (and (tab-path t) (eq? (tab-kind t) 'sheet))
              [r (in-hash-values (office-relations p (tab-path t)))] #:when (string=? (car r) "table")
              [e (in-value (office-tree p (cdr r)))] #:when e
              [m (in-value (regexp-match #rx"^([^:]+):?(.*)$" (x-attr e 'ref "")))] #:when m
              [a (in-value (parse-place (cadr m)))] [z (in-value (if (string=? (caddr m) "") a (parse-place (caddr m))))] #:when (and a z))
    (table (x-attr e 'displayName (x-attr e 'name "")) i (car a) (cdr a) (car z) (cdr z)
           (for*/list ([its (in-list (named e "tableColumns"))] [c (in-list (named its "tableColumn"))]) (plain-characters (x-attr c 'name "")))
           (not (member (x-attr e 'totalsRowCount "0") '("0"))))))

;; Every filter on a sheet: its own, and those of its Excel tables.
(define (all-filters b c i)
  (append (sheet-filters (vector-ref (contents-sheets c) i))
          (for*/list ([t (in-list (contents-tables c))] #:when (= (table-sheet t) i)
                      [path (in-value (table-path b t))] #:when path
                      [bs (in-value (office-part (book-file-file b) path max-large))] #:when bs
                      [f (in-value (read-filter bs (table-name t)))] #:when f)
            f)))
(define (table-path b t)
  (define its (list-ref (book-file-tabs b) (table-sheet t)))
  (for/first ([r (in-hash-values (office-relations (book-file-file b) (tab-path its)))]
              #:when (and (string=? (car r) "table") (let ([e (office-tree (book-file-file b) (cdr r))]) (and e (string=? (x-attr e 'displayName (x-attr e 'name "")) (table-name t))))))
    (cdr r)))
(define (worked-out-again b c changed)
  (calculated b c (lambda (sheets names tables hidden filtered date1904? today)
                    (recalculated #:sheets sheets #:changed changed #:names names #:tables tables #:hidden hidden #:filtered filtered #:date1904? date1904? #:today today))))
(define (asked-of b c formula as at)
  (calculated b c (lambda (sheets names tables hidden filtered date1904? today)
                    (asked #:formula formula #:as as #:at at #:sheets sheets #:names names #:tables tables #:hidden hidden #:filtered filtered #:date1904? date1904? #:today today))))
;; proc: is given all that formulas may ask of a workbook.
(define (calculated b c proc)
  (define-values (now offset) (let ([s (current-seconds)]) (values s (date-time-zone-offset (seconds->date s)))))
  (define filters (make-hasheqv))      ; asked for only by a formula that needs it
  (proc (contents-sheets c) (book-file-names b) (contents-tables c) (for/vector ([h (in-vector (contents-hidden c))]) (car h))
        (lambda (i) (hash-ref! filters i (lambda () (for/list ([f (in-list (all-filters b c i))] #:when (filter-active? f)) (cons (add1 (file-filter-top f)) (file-filter-bottom f))))))
        (book-file-date1904? b) (+ (/ (+ now offset) 86400) (if (book-file-date1904? b) 24107 25569))))
(define (with-values sheets results)
  (define by-sheet
    (for/fold ([all (hasheqv)]) ([r (in-list results)])
      (hash-update all (first r) (lambda (h) (hash-update h (second r) (lambda (its) (hash-set its (third r) (fourth r))) (hasheqv))) (hasheqv))))
  (for/vector #:length (vector-length sheets) ([s (in-vector sheets)] [i (in-naturals)])
    (define its (hash-ref by-sheet i #f))
    (if its
        (with-cells s (for/hasheqv ([(r cells) (in-hash its)])
                        (values r (for/hasheqv ([(c v) (in-hash cells)])
                                    (define old (cell-at s r c))
                                    (values c (cell c v (if old (cell-style old) 0) (and old (cell-formula old))))))))
        s)))

(define (shown-sheets b c)
  (define all
    (for/list ([t (in-list (book-file-tabs b))] [s (in-vector (contents-sheets c))] [h (in-vector (contents-hidden c))])
      (define rows (if (zero? (vector-length (car h))) s (without-rows s (vector->list (car h)))))
      (cons t (if (zero? (vector-length (cdr h))) rows (without-columns rows (vector->list (cdr h)))))))
  ;; a chart may show cells of a sheet that is hidden
  (define with (with-charts (book-file-file b) (office-tree (book-file-file b) (relation-target (book-file-relations b) "theme")) (book-file-date1904? b) (map car all) (map cdr all)))
  (for/list ([t (in-list (map car all))] [s (in-list with)] #:when (tab-shown? t))
    (if (for*/or ([l (in-vector (sheet-lines s))] [c (in-vector (line-cells l))]) (eq? (cell-value c) '?))
        (struct-copy sheet s [notes (append (sheet-notes s) (list unknown-words))])
        s)))
(define unknown-words "Rackmac cannot work out the formulas that show ?. Excel does when it opens the file.")

;; ---- charts -----------------------------------------------------------------------------------------

(define max-charts 200)      ; of a sheet

;; The sheets with the charts that lie on them. After the sheets, since a file may have a chart without the values that it shows: they are in the cells.
(define (with-charts p theme-tree date1904? tabs sheets)
  (define colors (palette (read-theme theme-tree) (read-color-map #f) #f))
  (define values-at (values-in sheets))
  (for/list ([s (in-list sheets)] [t (in-list tabs)])
    (with-handlers ([exn:fail? (lambda (e)
                                (log-warning "rackmac: the charts of a sheet were not read: ~a" (exn-message e))
                                (struct-copy sheet s [notes (append (sheet-notes s) '("Charts and pictures on this sheet cannot be shown."))]))])
      (define path (and (tab-path t) (relation-target (office-relations p (tab-path t)) "drawing")))
      (define tree (office-tree p path))
      (cond
        [(not tree) (if (eq? (tab-kind t) 'chart) (struct-copy sheet s [notes '("The chart of this sheet is missing from the file.")]) s)]
        [else
         (define relations (office-relations p path))
         (define-values (charts others?)
           (for*/fold ([charts '()] [others? #f]) ([(anchor i) (in-indexed (x-elements tree))] [all (in-value (drawn-in anchor))] [e (in-list all)])
             (define data (and (string=? (local-name e) "graphicFrame") (first-named (first-named e "graphic") "graphicData")))
             (define c (and data (< (length charts) max-charts) (chart-in-frame p data relations colors #:values-at values-at #:date1904? date1904?)))
             (if c (values (cons (place-chart s anchor c (and (null? (cdr all)) i)) charts) others?) (values charts #t))))
         (struct-copy sheet s
                      [charts (sort (reverse charts) (lambda (a b) (or (< (placed-chart-row a) (placed-chart-row b))
                                                                       (and (= (placed-chart-row a) (placed-chart-row b)) (< (placed-chart-column a) (placed-chart-column b))))))]
                      [notes (append (sheet-notes s) (if others? '("Pictures and shapes on this sheet are not shown. They stay in the file.") '()))])]))))

;; The frames and shapes that an anchor has, those in groups too. Of what is there for newer programs and again for older ones, the chart is the first.
(define (drawn-in e)
  (append* (for/list ([k (in-list (x-elements e))])
             (case (local-name k)
               [("graphicFrame" "pic" "sp" "cxnSp") (list k)]
               [("grpSp" "Choice") (drawn-in k)]
               [("AlternateContent") (let ([its (drawn-in (or (first-named k "Choice") k))]) (if (null? its) (let ([f (first-named k "Fallback")]) (if f (drawn-in f) '())) its))]
               [else '()]))))

(define (place-chart s anchor c id)
  (define (index e name) (let* ([k (and e (first-named e name))] [n (and k (read-number (string-trim (x-text k))))]) (if (exact-nonnegative-integer? n) n 0)))
  (define-values (from to) (values (first-named anchor "from") (first-named anchor "to")))
  (define (place e name hidden) (visible-index hidden (index e name)))
  (define-values (row column) (values (place from "row" (sheet-hidden-rows s)) (place from "col" (sheet-hidden-columns s))))
  ;; from its cells when it is said by them, as those have Rackmac's sizes
  (define (span first name hidden sizes usual) (for/sum ([i (in-range first (min (place to name hidden) (+ first 200)))]) (hash-ref sizes i usual)))
  (define size (first-named anchor "ext"))
  (define (said name) (let ([v (and size (emu size name))]) (and v (* 4/3 v))))
  (define (held v usual) (inexact->exact (round (if (and v (> v 40)) (min v 4000) usual))))
  (placed-chart c row column
                (held (if to (span column "col" (sheet-hidden-columns s) (sheet-widths s) (sheet-width s)) (said 'cx)) 480)
                (held (if to (span row "row" (sheet-hidden-rows s) (sheet-heights s) (sheet-height s)) (said 'cy)) 288) id))

;; What cells hold, by a reference as Sheet1!$B$2:$B$7 or 'My sheet'!$A$1; #f for one that is not such a part of a row or a column. Hidden ones are left
;; out, as Excel does.
(define max-referred 50000)
(define (values-in sheets)
  (define by-name (for/hash ([s (in-list sheets)]) (values (string-foldcase (sheet-name s)) s)))
  (lambda (reference) (cells-named by-name reference)))
(define (cells-named by-name reference)
  (define m (regexp-match #px"^(?:'((?:[^']|'')+)'|([^'!]+))!([^:!,]+)(?::([^:!,]+))?$" (string-trim reference "=" #:right? #f)))
  (define s (and m (hash-ref by-name (string-foldcase (if (cadr m) (string-replace (cadr m) "''" "'") (caddr m))) #f)))
  (define a (and s (parse-place (cadddr m))))
  (define b (and a (if (list-ref m 4) (parse-place (list-ref m 4)) a)))
  (define (away v) (membership v))
  (and b (or (= (car a) (car b)) (= (cdr a) (cdr b)))
       (let ([row-away? (away (sheet-hidden-rows s))] [column-away? (away (sheet-hidden-columns s))])
         (for*/list ([r (in-inclusive-range (min (car a) (car b)) (min (max (car a) (car b)) (+ (min (car a) (car b)) max-referred)))] #:unless (row-away? r)
                     [c (in-inclusive-range (min (cdr a) (cdr b)) (max (cdr a) (cdr b)))] #:unless (column-away? c))
           (define found (cell-at s (visible-index (sheet-hidden-rows s) r) (visible-index (sheet-hidden-columns s) c)))
           (define v (and found (cell-value found)))
           (cond [(or (real? v) (string? v)) v] [else #f])))))

;; ---- the texts --------------------------------------------------------------------------------------

;; A text is in pieces when it is formatted in more than one way. How it is read aloud, in rPh, is not part of it.
(struct piece-reader (open! close! text! taken!))
(define (make-piece-reader)
  (define pieces '())
  (define in-text? #f)
  (define aloud? #f)
  (define characters 0)
  (piece-reader
   (lambda (name) (cond [(equal? name #"t") (set! in-text? (not aloud?))] [(equal? name #"rPh") (set! aloud? #t)]))
   (lambda (name) (cond [(equal? name #"t") (set! in-text? #f)] [(equal? name #"rPh") (set! aloud? #f)]))
   (lambda (bs from to raw?)
     (when in-text?
       (define s (text-between bs from to raw?))
       (set! characters (+ characters (string-length s)))
       (when (> characters max-characters) (refuse-file "it has too much text."))
       (set! pieces (cons s pieces))))
   (lambda ()
     (begin0 (string->immutable-string (plain-characters (if (and (pair? pieces) (null? (cdr pieces))) (car pieces) (string-append* (reverse pieces)))))
             (set! pieces '())))))
;; A character that XML cannot have is written _x000D_.
(define (plain-characters s)
  (if (string-contains? s "_x")
      (regexp-replace* #px"_x([0-9A-Fa-f]{4})_" s
                       (lambda (all digits) (let ([n (string->number digits 16)]) (cond [(= n 13) ""] [(<= #xD800 n #xDFFF) all] [else (string (integer->char n))]))))
      s))

(define (read-texts bs)
  (define found '())
  (when bs
    (define pieces (make-piece-reader))
    (scan-xml bs
              (lambda (name _from _to) ((piece-reader-open! pieces) name))
              (lambda (name _after) ((piece-reader-close! pieces) name) (when (equal? name #"si") (set! found (cons ((piece-reader-taken! pieces)) found))))
              (lambda (from to raw?) ((piece-reader-text! pieces) bs from to raw?))))
  (list->vector (reverse found)))

;; ---- a sheet ----------------------------------------------------------------------------------------

(define last-row 1048576)
(define last-column 16384)
(define max-merges 50000)
(define max-column-groups 1000)      ; what a sheet says of its columns; each may be of all of them
;; Excel's measures are for Calibri at 11 points. Rackmac's font is wider and its lines are higher.
(define character-pixels 8)
(define (width->pixels w) (max 16 (min 2000 (inexact->exact (round (* character-pixels w))))))
(define (height->pixels h) (max 10 (min 1000 (round (* 8/5 h)))))

(define (read-sheet name bs texts looks date1904? most)
  ;; numbers of rows and columns are the file's here, from 0
  (define-values (lines cells row column) (values '() '() -1 -1))
  (define count 0)
  (define cut #f)                                  ; the row where the cells were too many
  (define-values (heights row-looks hidden-rows) (values (hasheqv) (hasheqv) '()))
  (define-values (widths column-looks hidden-columns) (values (hasheqv) (hasheqv) '()))
  (define-values (width height frozen-rows frozen-columns hide-rest?) (values 9.140625 15 0 0 #f))
  (define merged '())
  (define merge-count 0)
  (define column-count 0)
  (define notes '())
  (define (note! words) (unless (member words notes) (set! notes (cons words notes))))
  ;; of the cell that is being read
  (define-values (type style value formula in) (values #f 0 #f #f #f))
  (define pieces (make-piece-reader))
  (define shared (make-hash))                      ; the number of a shared formula -> (vector text row column)

  (define (end-row!)
    (unless (null? cells) (set! lines (cons (cons row (in-order cells car)) lines)))
    (set! cells '()))
  (define (number-of from to key) (let ([s (attribute bs from to key)]) (and s (read-number s))))
  (define (index-of from to key) (let ([n (number-of from to key)]) (and (exact-nonnegative-integer? n) n)))
  (define (flag? from to key) (true? (attribute bs from to key)))

  (define (open-row! from to)
    (end-row!)
    (define r (index-of from to #"r"))
    (set! row (if (and r (positive? r)) (sub1 r) (add1 row)))
    (set! column -1)
    (define h (number-of from to #"ht"))
    (when h (set! heights (hash-set heights row (height->pixels h))))
    (when (flag? from to #"customFormat") (set! row-looks (hash-set row-looks row (or (index-of from to #"s") 0))))
    (when (or (flag? from to #"hidden") (eqv? h 0)) (set! hidden-rows (cons row hidden-rows))))
  (define (open-cell! from to)
    (define r (attribute bs from to #"r"))
    (define place (and r (parse-place r)))
    (cond [place (set! column (cdr place))
                 (when (= row -1) (set! row (car place)))]
          [else (set! column (add1 column))])
    (set! type (attribute bs from to #"t"))
    (set! style (or (index-of from to #"s") 0))
    (set! value #f)
    (set! formula #f))
  (define (close-cell!)
    (define said (cell-value-of type value (lambda () ((piece-reader-taken! pieces))) texts))
    (define v (if (and formula (not said) (not value)) '? said))      ; a formula whose value nobody wrote
    (cond
      [(or (>= row last-row) (>= column last-column) (not (or v formula (seen? style)))) (void)]
      [(>= count most) (unless cut (set! cut row))]
      [else (set! count (add1 count))
            (set! cells (cons (cons column (vector v style formula)) cells))]))
  (define (seen? style)
    (define l (and (< style (vector-length looks)) (vector-ref looks style)))
    (and l (or (look-fill l) (pair? (look-borders l))) #t))
  (define (open-formula! from to)
    (set! in 'formula)
    (define kind (attribute bs from to #"t"))
    (when (member kind '("array" "dataTable")) (set! formula (spread "" (or (attribute bs from to #"ref") ""))))
    (define id (and (equal? kind "shared") (attribute bs from to #"si")))
    (define first-one (and id (hash-ref shared id #f)))
    (cond [first-one (set! formula (moved (vector-ref first-one 0) (- row (vector-ref first-one 1)) (- column (vector-ref first-one 2))))]
          [id (set! in id)]))
  (define (open-column! from to)
    (define-values (first last) (values (index-of from to #"min") (index-of from to #"max")))
    (set! column-count (add1 column-count))
    (when (and first last (<= 1 first last) (<= column-count max-column-groups))
      (define w (number-of from to #"width"))
      (define style (index-of from to #"style"))
      (define hidden? (or (flag? from to #"hidden") (eqv? w 0)))
      (for ([c (in-range (sub1 first) (min last last-column))])
        (when w (set! widths (hash-set widths c (width->pixels w))))
        (when (and style (positive? style)) (set! column-looks (hash-set column-looks c style)))
        (when hidden? (set! hidden-columns (cons c hidden-columns))))))
  (define (open-merge! from to)
    (define m (regexp-match #rx"^([^:]+):([^:]+)$" (or (attribute bs from to #"ref") "")))
    (define-values (a b) (if m (values (parse-place (cadr m)) (parse-place (caddr m))) (values #f #f)))
    (when (and a b (< (max (car a) (car b)) last-row) (< (max (cdr a) (cdr b)) last-column))
      (set! merge-count (add1 merge-count))
      (if (> merge-count max-merges)
          (note! "It has more merged cells than are shown.")
          (set! merged (cons (merge (min (car a) (car b)) (min (cdr a) (cdr b)) (max (car a) (car b)) (max (cdr a) (cdr b))) merged)))))

  (define views 0)
  (define filter-at #f)            ; where the filter begins in the bytes; those of views that somebody has kept come after it
  (define kept-views? #f)
  (define rules-at #f)             ; where what the file allows begins, both as it always was said and as newer versions say more
  (scan-xml bs
            (lambda (name from to)
              (case name
                [(#"c") (open-cell! from to)]
                [(#"v") (set! in 'value) (set! value "")]
                [(#"f") (open-formula! from to)]
                [(#"row") (open-row! from to)]
                [(#"col") (open-column! from to)]
                [(#"mergeCell") (open-merge! from to)]
                [(#"autoFilter") (unless (or filter-at kept-views?) (set! filter-at (let back ([i from]) (if (= (bytes-ref bs i) 60) i (back (sub1 i))))))]
                [(#"dataValidations") (unless rules-at (set! rules-at (let back ([i from]) (if (= (bytes-ref bs i) 60) i (back (sub1 i))))))]
                [(#"customSheetViews") (set! kept-views? #t)]
                [(#"sheetView") (set! views (add1 views))]
                [(#"pane")
                 (when (and (= views 1) (member (attribute bs from to #"state") '("frozen" "frozenSplit")))
                   (set! frozen-rows (min 30 (or (index-of from to #"ySplit") 0)))
                   (set! frozen-columns (or (index-of from to #"xSplit") 0)))]
                [(#"sheetFormatPr")
                 (set! width (or (number-of from to #"defaultColWidth") width))
                 (set! height (or (number-of from to #"defaultRowHeight") height))
                 (set! hide-rest? (flag? from to #"zeroHeight"))]
                [(#"conditionalFormatting") (note! "Colours that depend on values (conditional formatting) are not shown.")]
                [else ((piece-reader-open! pieces) name)]))
            (lambda (name _after)
              (case name
                [(#"c") (close-cell!)]
                [(#"v" #"f") (set! in #f)]
                [(#"row") (end-row!)]
                [else ((piece-reader-close! pieces) name)]))
            (lambda (from to raw?)
              (cond [(not in) ((piece-reader-text! pieces) bs from to raw?)]
                    [(eq? in 'value) (set! value (string-append (or value "") (text-between bs from to raw?)))]
                    [else
                     (define text (string->immutable-string (text-between bs from to raw?)))
                     (cond [(moved? formula) (void)]
                           [(spread? formula) (set! formula (spread (string-append (spread-text formula) text) (spread-range formula)))]
                           [else (set! formula (if formula (string-append formula text) text))
                                 (when (string? in) (hash-set! shared in (vector formula row column)))])])))
  (end-row!)

  (define made (for/vector ([l (in-list (in-order lines car))])
                 (line (car l) (for/vector ([c (in-list (cdr l))]) (define v (cdr c)) (cell (car c) (vector-ref v 0) (vector-ref v 1) (vector-ref v 2))))))
  (define merges (apart (filter (lambda (m) (or (< (merge-top m) (merge-bottom m)) (< (merge-left m) (merge-right m)))) (reverse merged))))
  (define rows
    (max (if (zero? (vector-length made)) 0 (add1 (line-row (vector-ref made (sub1 (vector-length made))))))
         (for/fold ([n 0]) ([m (in-list merges)]) (max n (add1 (merge-bottom m))))))
  (define columns
    (max (for/fold ([n 0]) ([l (in-vector made)]) (define its (line-cells l)) (max n (add1 (cell-column (vector-ref its (sub1 (vector-length its)))))))
         (for/fold ([n 0]) ([m (in-list merges)]) (max n (add1 (merge-right m))))))
  (define near (+ columns 50 (length hidden-columns)))       ; what is said of columns further on is about nothing that shows
  (define (by-column h) (for/hasheqv ([(c v) (in-hash h)] #:when (< c near)) (values c v)))
  (values
   (make-sheet name made rows columns looks #:widths (by-column widths) #:heights heights #:width (width->pixels width) #:height (height->pixels height)
          #:row-looks row-looks #:column-looks (by-column column-looks) #:most-rows (if hide-rest? rows last-row) #:most-columns last-column
          #:frozen-rows (min frozen-rows rows) #:frozen-columns frozen-columns #:merges (make-merges merges) #:date1904? date1904?
          #:notes (append (if cut (list (format "The sheet is too large to be shown whole: it ends at row ~a. The file has all of it." (add1 cut))) '()) (reverse notes))
          #:filters (let ([f (and filter-at (read-filter (subbytes bs filter-at) #f))]) (if f (list f) '()))
          #:rules (if rules-at (read-rules (subbytes bs rules-at)) '()))
   (cons (list->vector (in-order hidden-rows values)) (list->vector (in-order hidden-columns values)))
   (if cut (add1 most) count)))

;; In order of a key, each key once: the one that came first. all: the newest first, so in the usual file it is only turned round.
(define (in-order all key)
  (define turned (reverse all))
  (if (for/and ([a (in-list turned)] [b (in-list (if (null? turned) '() (cdr turned)))]) (< (key a) (key b)))
      turned
      (remove-duplicates (sort turned < #:key key) #:key key)))      ; by equal?, as with = or eqv? each is compared with each
(define (membership v) (define h (for/hasheqv ([x (in-vector v)]) (values x #t))) (lambda (x) (hash-ref h x #f)))
;; Two merged ranges never overlap in what Excel writes, and a grid relies on it. In a damaged file the one that begins in the higher row is kept, or else the one that the file names first.
(define (apart all)
  (define taken (make-vector last-column -1))       ; column -> the last row that a merged range has there
  (for/list ([m (in-list (sort all < #:key merge-top))]
             #:when (for/and ([c (in-inclusive-range (merge-left m) (merge-right m))]) (< (vector-ref taken c) (merge-top m))))
    (for ([c (in-inclusive-range (merge-left m) (merge-right m))]) (vector-set! taken c (merge-bottom m)))
    m))

;; "BC23" -> (cons 22 54), or #f
(define (parse-place s)
  (define m (regexp-match #px"^[$]?([A-Za-z]{1,3})[$]?([1-9][0-9]{0,6})$" s))
  (and m (cons (sub1 (string->number (caddr m))) (letters->column (cadr m)))))

(define (cell-value-of type value inline texts)
  (define pieces (inline))          ; always taken, or they would be the next cell's
  (cond
    [(equal? type "inlineStr") (and (not (string=? pieces "")) pieces)]
    [(or (not value) (string=? value "")) #f]
    [else
     (case type
       [("s") (define i (read-number value))
              (and (exact-nonnegative-integer? i) (< i (vector-length texts)) (let ([s (vector-ref texts i)]) (and (not (string=? s "")) s)))]
       [("str" "d") (and (not (string=? value "")) (string->immutable-string (plain-characters value)))]
       [("b") (if (true? value) 'TRUE 'FALSE)]
       [("e") (string->symbol value)]
       [else (or (read-number (string-trim value)) (and (not (string=? value "")) (string->immutable-string value)))])]))

;; ---- an empty workbook ------------------------------------------------------------------------------

(define (empty-workbook-bytes)
  (define main "http://schemas.openxmlformats.org/spreadsheetml/2006/main")
  (define office "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
  (define type "application/vnd.openxmlformats-officedocument.spreadsheetml")
  (define (relations . all)
    (format "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">~a</Relationships>"
            (string-append* (for/list ([r (in-list all)] [i (in-naturals 1)]) (format "<Relationship Id=\"rId~a\" Type=\"~a/~a\" Target=\"~a\"/>" i office (car r) (cdr r))))))
  (define out (open-output-bytes))
  (zip->output
   (for/list ([(name words)
               (in-parallel
                '("[Content_Types].xml" "_rels/.rels" "xl/workbook.xml" "xl/_rels/workbook.xml.rels" "xl/styles.xml" "xl/worksheets/sheet1.xml")
                (list
                 (format (string-append "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">"
                                        "<Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>"
                                        "<Override PartName=\"/xl/workbook.xml\" ContentType=\"~a.sheet.main+xml\"/>"
                                        "<Override PartName=\"/xl/styles.xml\" ContentType=\"~a.styles+xml\"/>"
                                        "<Override PartName=\"/xl/worksheets/sheet1.xml\" ContentType=\"~a.worksheet+xml\"/></Types>")
                         type type type)
                 (relations '("officeDocument" . "xl/workbook.xml"))
                 (format "<workbook xmlns=\"~a\" xmlns:r=\"~a\"><sheets><sheet name=\"Sheet1\" sheetId=\"1\" r:id=\"rId1\"/></sheets></workbook>" main office)
                 (relations '("worksheet" . "worksheets/sheet1.xml") '("styles" . "styles.xml"))
                 (format (string-append "<styleSheet xmlns=\"~a\"><fonts count=\"1\"><font><sz val=\"11\"/><name val=\"Calibri\"/><family val=\"2\"/></font></fonts>"
                                        "<fills count=\"2\"><fill><patternFill patternType=\"none\"/></fill><fill><patternFill patternType=\"gray125\"/></fill></fills>"
                                        "<borders count=\"1\"><border><left/><right/><top/><bottom/><diagonal/></border></borders>"
                                        "<cellStyleXfs count=\"1\"><xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\" borderId=\"0\"/></cellStyleXfs>"
                                        "<cellXfs count=\"1\"><xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\" borderId=\"0\" xfId=\"0\"/></cellXfs></styleSheet>")
                         main)
                 (format "<worksheet xmlns=\"~a\"><sheetData/></worksheet>" main)))])
     (define content (string->bytes/utf-8 (string-append "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n" words)))
     (make-zip-entry 'file name content (bytes-length content) (hash) 6))
   out #:timestamp 1577880000 #:utc-timestamps? #t)
  (get-output-bytes out))
