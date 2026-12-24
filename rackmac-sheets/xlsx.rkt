#lang racket/base
;; Excel's workbooks, .xlsx and .xlsm (ECMA-376, part 1, chapter 18), as sheets (docs/SHEETS.md). Read only.
;;
;; open-workbook looks at no more than the list of the sheets, and says in words for the person why a file cannot be shown. read-sheets does the
;; rest, which can take seconds. Neither runs or follows anything that is in the file: no macro, no formula, no link.
(require racket/contract/base racket/list racket/port racket/string file/unzip file/zip
         "../rackmac-docx/xml.rkt" "formula.rkt" "looks.rkt" "scan.rkt" "sheet.rkt")
(provide
 (contract-out
  [workbook? (-> any/c boolean?)]
  [workbook-bytes (-> workbook? bytes?)]
  [workbook-names (-> workbook? (listof string?))]       ; of the sheets that show
  [open-workbook (-> bytes? workbook?)]                  ; or exn:fail:user
  [read-sheets (->* (workbook?) (#:most-cells exact-positive-integer?) (listof sheet?))]
  [empty-workbook-bytes (-> bytes?)]))

;; tabs: of the sheets that show. Two are equal when their files are.
(struct workbook (bytes tabs date1904?) #:transparent)
;; path: the part's name in the package, or #f. kind: 'chart for a sheet that is one chart, or else 'sheet.
(struct tab (name path kind) #:transparent)
(define (workbook-names w) (map tab-name (workbook-tabs w)))

(define (refuse why) (raise-user-error (string-append "This file cannot be opened: " why)))

;; ---- the package ------------------------------------------------------------------------------------

(define max-parts 20000)
(define max-small (* 32 1024 1024))      ; a part that is read as a tree
(define max-large (* 512 1024 1024))     ; a sheet, or the texts
(define max-characters (* 48 1024 1024)) ; of all texts, four bytes each
(define max-tabs 1000)

;; Its parts by name, in one case. Nothing is unpacked yet.
(struct package (in directory names))
(define (open-package bytes)
  (when (regexp-match? #rx#"^\320\317\21\340\241\261\32\341" bytes)
    (raise-user-error "This file needs a password or is in the old .xls format. Rackmac opens neither: open it in Excel and save it as .xlsx without a password."))
  (define in (open-input-bytes bytes))
  (define directory (with-handlers ([exn:fail? (lambda (_) (refuse "it is damaged, or it is not an Excel file."))]) (read-zip-directory in)))
  (define entries (zip-directory-entries directory))
  (when (> (length entries) max-parts) (refuse "it has too many parts."))
  (define names (for/hash ([e (in-list entries)]) (values (key-of (bytes->string/utf-8 e #\?)) e)))
  (unless (= (hash-count names) (length entries)) (refuse "it has two parts of the same name, so programs would not agree on what it says."))
  (package in directory names))
(define (key-of name) (string-foldcase (string-trim name "/" #:right? #f)))

;; The bytes of a part, or #f. It is unpacked no further than most, whatever the file says of its size.
(define (part-of p name most)
  (define entry (and name (hash-ref (package-names p) (key-of name) #f)))
  (define content #f)
  (when entry
    (unzip-entry (package-in p) (package-directory p) entry
                 (lambda (_name _directory? in)
                   (define all (port->bytes (make-limited-input-port in (add1 most) #f)))
                   (when (> (bytes-length all) most) (refuse "it is too large when it is unpacked."))
                   (set! content all))))
  content)
(define (tree-of p name) (let ([b (part-of p name max-small)]) (and b (bytes->xdoc b))))

(define (local-name e) (last (string-split (symbol->string (x-name e)) ":")))
(define (named e name) (if e (filter (lambda (k) (string=? (local-name k) name)) (x-elements e)) '()))
(define (true? s) (and s (member s '("1" "true")) #t))

;; What a part refers to: id -> (cons type target). type: the last word of the address that names it, the same in both of the standard's editions.
(define (relations-of p name)
  (define-values (folder file) (split-name name))
  (define d (tree-of p (string-append folder "_rels/" file ".rels")))
  (for/hash ([e (in-list (named (and d (xdoc-root d)) "Relationship"))] #:unless (equal? (x-attr e 'TargetMode) "External"))
    (values (x-attr e 'Id "") (cons (last (string-split (string-append "/" (x-attr e 'Type "")) "/" #:trim? #f)) (resolve folder (x-attr e 'Target ""))))))
(define (split-name name)
  (define m (regexp-match #rx"^(.*/)?([^/]*)$" name))
  (values (or (cadr m) "") (caddr m)))
(define (resolve folder target)
  (define steps (string-split (if (string-prefix? target "/") target (string-append folder target)) "/"))
  (string-join (reverse (for/fold ([out '()]) ([s (in-list steps)]) (cond [(string=? s "..") (if (pair? out) (cdr out) out)] [(string=? s ".") out] [else (cons s out)]))) "/"))
(define (target-of relations type) (for/first ([(_id r) (in-hash relations)] #:when (string=? (car r) type)) (cdr r)))

;; ---- the workbook -----------------------------------------------------------------------------------

(define (open-workbook bytes)
  (define-values (_p _path root relations) (workbook-part bytes))
  (define tabs
    (for/list ([e (in-list (append-map (lambda (s) (named s "sheet")) (named root "sheets")))] [_ (in-range max-tabs)]
               #:unless (member (x-attr e 'state "visible") '("hidden" "veryHidden")))
      (define id (for/first ([a (in-list (list 'r:id 'id))] #:when (x-attr e a)) (x-attr e a)))
      (define r (hash-ref relations (or id "") #f))
      (tab (string->immutable-string (x-attr e 'name "Sheet")) (and r (cdr r)) (if (and r (string=? (car r) "chartsheet")) 'chart 'sheet))))
  (when (null? tabs) (refuse "it has no sheets."))
  (workbook (bytes->immutable-bytes bytes) tabs (for/or ([e (in-list (named root "workbookPr"))]) (true? (x-attr e 'date1904)))))
(define (workbook-part bytes)
  (define p (open-package bytes))
  (define path (or (target-of (relations-of p "") "officeDocument") "xl/workbook.xml"))
  (define d (tree-of p path))
  (define root (and d (xdoc-root d)))
  (unless (and root (string=? (local-name root) "workbook")) (refuse "it is damaged, or it is not an Excel file."))
  (values p path root (relations-of p path)))

(define (read-sheets w #:most-cells [most 2000000])
  (define-values (p _path _root relations) (workbook-part (workbook-bytes w)))
  (define texts (read-texts (part-of p (target-of relations "sharedStrings") max-large)))
  (define looks (read-looks (tree-of p (target-of relations "styles")) (tree-of p (target-of relations "theme"))))
  (for/fold ([sheets '()] [left most] #:result (reverse sheets)) ([t (in-list (workbook-tabs w))])
    (define-values (made used)
      (cond
        [(eq? (tab-kind t) 'chart) (values (noted t looks "This sheet is a chart. Rackmac does not show charts yet; it stays in the file.") 0)]
        [else
         (with-handlers ([exn:fail:user? (lambda (e) (values (noted t looks (regexp-replace #rx"^This file cannot be opened: " (exn-message e) "This sheet cannot be shown: ")) 0))])
           (define bytes (part-of p (tab-path t) max-large))
           (if bytes
               (read-sheet (tab-name t) bytes texts looks (workbook-date1904? w) left)
               (values (noted t looks "This sheet is missing from the file.") 0)))]))
    (values (cons made sheets) (- left used))))
(define (noted t looks words)
  (sheet (tab-name t) (vector) 0 0 looks (hasheqv) (hasheqv) 100 24 (hasheqv) (hasheqv) 0 0 0 0 (vector) (vector) no-merges #f (list words)))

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
       (when (> characters max-characters) (refuse "it has too much text."))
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
              (lambda (name) ((piece-reader-close! pieces) name) (when (equal? name #"si") (set! found (cons ((piece-reader-taken! pieces)) found))))
              (lambda (from to raw?) ((piece-reader-text! pieces) bs from to raw?))))
  (list->vector (reverse found)))

;; ---- a sheet ----------------------------------------------------------------------------------------

(define last-row 1048576)
(define last-column 16384)
(define max-merges 50000)
(define max-column-groups 1000)      ; what a sheet says of its columns; each may be of all of them
;; Excel's measures are for Calibri at 11 points. Rackmac's font is wider and its lines are higher.
(define (width->pixels w) (max 16 (min 2000 (round (* 8 w)))))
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
    (define v (cell-value-of type value (lambda () ((piece-reader-taken! pieces))) texts))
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
    (define id (and (equal? (attribute bs from to #"t") "shared") (attribute bs from to #"si")))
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
  (scan-xml bs
            (lambda (name from to)
              (case name
                [(#"c") (open-cell! from to)]
                [(#"v") (set! in 'value)]
                [(#"f") (open-formula! from to)]
                [(#"row") (open-row! from to)]
                [(#"col") (open-column! from to)]
                [(#"mergeCell") (open-merge! from to)]
                [(#"sheetView") (set! views (add1 views))]
                [(#"pane")
                 (when (and (= views 1) (member (attribute bs from to #"state") '("frozen" "frozenSplit")))
                   (set! frozen-rows (min 30 (or (index-of from to #"ySplit") 0)))
                   (set! frozen-columns (or (index-of from to #"xSplit") 0)))]
                [(#"sheetFormatPr")
                 (set! width (or (number-of from to #"defaultColWidth") width))
                 (set! height (or (number-of from to #"defaultRowHeight") height))
                 (set! hide-rest? (flag? from to #"zeroHeight"))]
                [(#"drawing") (note! "Charts and pictures on this sheet are not shown. They stay in the file.")]
                [(#"conditionalFormatting") (note! "Colours that depend on values (conditional formatting) are not shown.")]
                [else ((piece-reader-open! pieces) name)]))
            (lambda (name)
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
                           [else (set! formula (if formula (string-append formula text) text))
                                 (when (string? in) (hash-set! shared in (vector formula row column)))])])))
  (end-row!)

  ;; from the file's numbers to those of what shows
  (define-values (rows-away columns-away) (values (list->vector (in-order hidden-rows values)) (list->vector (in-order hidden-columns values))))
  (define-values (row-away? column-away?) (values (membership rows-away) (membership columns-away)))
  (define (shown-row r) (visible-index rows-away r))
  (define (shown-column c) (visible-index columns-away c))
  (define made
    (for*/vector ([l (in-list (in-order lines car))] #:unless (row-away? (car l))
                  [its (in-value (for/vector ([c (in-list (cdr l))] #:unless (column-away? (car c)))
                                   (define v (cdr c))
                                   (cell (shown-column (car c)) (vector-ref v 0) (vector-ref v 1) (vector-ref v 2))))]
                  #:when (positive? (vector-length its)))
      (line (shown-row (car l)) its)))
  (define shown-merges
    (for*/list ([m (in-list (reverse merged))]      ; in the file's order
                [top (in-value (shown-row (merge-top m)))] [left (in-value (shown-column (merge-left m)))]
                [bottom (in-value (sub1 (shown-row (add1 (merge-bottom m)))))] [right (in-value (sub1 (shown-column (add1 (merge-right m)))))]
                #:when (and (<= top bottom) (<= left right) (or (< top bottom) (< left right))))
      (merge top left bottom right)))
  (define rows
    (max (if (zero? (vector-length made)) 0 (add1 (line-row (vector-ref made (sub1 (vector-length made))))))
         (for/fold ([n 0]) ([m (in-list shown-merges)]) (max n (add1 (merge-bottom m))))))
  (define columns
    (max (for/fold ([n 0]) ([l (in-vector made)]) (define its (line-cells l)) (max n (add1 (cell-column (vector-ref its (sub1 (vector-length its)))))))
         (for/fold ([n 0]) ([m (in-list shown-merges)]) (max n (add1 (merge-right m))))))
  (define near (+ columns 50))       ; what is said of columns further on is about nothing that shows
  (define (by-column h) (for*/hasheqv ([(c v) (in-hash h)] #:unless (column-away? c) [shown (in-value (shown-column c))] #:when (< shown near)) (values shown v)))
  (define (by-row h) (for/hasheqv ([(r v) (in-hash h)] #:unless (row-away? r)) (values (shown-row r) v)))
  (values
   (sheet name made rows columns looks (by-column widths) (by-row heights) (width->pixels width) (height->pixels height) (by-row row-looks) (by-column column-looks)
          (if hide-rest? rows (- last-row (vector-length rows-away))) (- last-column (vector-length columns-away))
          (min frozen-rows rows) frozen-columns rows-away columns-away (make-merges (apart shown-merges)) date1904?
          (append (if cut (list (format "The sheet is too large to be shown whole: it ends at row ~a. The file has all of it." (add1 cut))) '()) (reverse notes)))
   count))

;; In order of a key, each key once: the one that came first. all: the newest first, so in the usual file it is only turned round.
(define (in-order all key)
  (define turned (reverse all))
  (if (for/and ([a (in-list turned)] [b (in-list (if (null? turned) '() (cdr turned)))]) (< (key a) (key b)))
      turned
      (remove-duplicates (sort turned < #:key key) eqv? #:key key)))      ; = would compare each with each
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
    [(not value) #f]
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
                '("[Content_Types].xml" "_rels/.rels" "xl/workbook.xml" "xl/_rels/workbook.xml.rels" "xl/worksheets/sheet1.xml")
                (list
                 (format (string-append "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">"
                                        "<Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>"
                                        "<Override PartName=\"/xl/workbook.xml\" ContentType=\"~a.sheet.main+xml\"/>"
                                        "<Override PartName=\"/xl/worksheets/sheet1.xml\" ContentType=\"~a.worksheet+xml\"/></Types>")
                         type type)
                 (relations '("officeDocument" . "xl/workbook.xml"))
                 (format "<workbook xmlns=\"~a\" xmlns:r=\"~a\"><sheets><sheet name=\"Sheet1\" sheetId=\"1\" r:id=\"rId1\"/></sheets></workbook>" main office)
                 (relations '("worksheet" . "worksheets/sheet1.xml"))
                 (format "<worksheet xmlns=\"~a\"><sheetData/></worksheet>" main)))])
     (define content (string->bytes/utf-8 (string-append "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n" words)))
     (make-zip-entry 'file name content (bytes-length content) (hash) 6))
   out #:timestamp 1577880000 #:utc-timestamps? #t)
  (get-output-bytes out))
