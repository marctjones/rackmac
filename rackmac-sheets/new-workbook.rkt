#lang racket/base
;; A new .xlsx file from sheets, wherever they were read. Rows and columns are written where their file had them, the hidden ones too.
(require racket/contract/base racket/list racket/math racket/string file/zip "formula.rkt" "number-format.rkt" "parse-formula.rkt" "references.rkt" "sheet-xml.rkt"
         "sheet.rkt" (only-in "typed-value.rkt" as-in-files))
(provide
 (contract-out
  ;; The file, and in words for the person what of the sheets is not in it; "" for nothing. exn:fail:user for more than Excel takes.
  [new-workbook (-> (non-empty-listof sheet?) (values bytes? string?))]
  [empty-workbook-bytes (-> bytes?)]
  [counted (-> exact-nonnegative-integer? string? string?)]))      ; "1 chart" and "2 charts"

(define-values (most-rows most-columns most-letters most-styles) (values 1048576 16384 32767 60000))
(define main "http://schemas.openxmlformats.org/spreadsheetml/2006/main")
(define office "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(define type "application/vnd.openxmlformats-officedocument.spreadsheetml")

(define (counted n noun) (format "~a ~a~a" n noun (if (= n 1) "" "s")))

(define (empty-workbook-bytes)
  (define-values (file _words) (new-workbook (list (make-sheet "Sheet1" (vector) 0 0 (vector plain-look) #:width 73))))
  file)

(define (new-workbook shown)
  (define sheets (for/list ([s (in-list shown)]) (or (sheet-whole s) s)))
  (for ([s (in-list sheets)])
    (when (or (> (sheet-rows s) most-rows) (> (sheet-columns s) most-columns))
      (raise-user-error (format "A sheet of a .xlsx file has ~a rows and ~a columns at most, and this table has more." most-rows most-columns))))
  (define names (sheet-names (map sheet-name sheets)))
  (define renamed (for/list ([s (in-list sheets)] [now (in-list names)] #:unless (string=? (sheet-name s) now)) (cons (sheet-name s) now)))
  (define known (for/hash ([s (in-list sheets)]) (values (string-foldcase (sheet-name s)) #t)))
  (define-values (styles style-of) (make-styles))
  (define-values (lost-formulas cut-texts) (values 0 0))

  ;; the formula as Excel has it, or #f for one that it would not read or that is about something that does not come along
  (define (formula-now f)
    (define text (as-in-files (regexp-replace* #rx"COM[.]MICROSOFT[.]" (formula->string f) "")))
    (define (there? use)
      (cond [(reference? use) (let ([name (reference-sheet-name use)]) (or (not name) (and (string? name) (hash-ref known (string-foldcase name) #f))))]
            [(string? use) (member (string-upcase use) '("TRUE" "FALSE"))]
            [else #f]))
    (and (not (formula-problem text))
         (not (regexp-match? #px"(?:ORG|COM)[.][A-Z]+[.]" text))
         (andmap there? (formula-uses (read-formula text)))
         (for/fold ([text text]) ([r (in-list renamed)]) (formula-renamed text (car r) (cdr r)))))
  (define (cell-now s row c styled)
    (define f (cell-formula c))
    (define fills (and (spread? f) (string-append (spread-range f) ":")))
    (define here (string-append (column->letters (cell-column c)) (number->string (add1 row))))
    (define inside? (and fills (not (string-prefix? fills (string-append here ":")))))      ; what another cell's formula gives
    (define text (and f (not inside?) (formula-now f)))
    (when (and f (not text) (not inside?)) (set! lost-formulas (add1 lost-formulas)))
    (define v
      (let ([v (cell-value c)])
        (cond [(and (string? v) (> (string-length v) most-letters)) (set! cut-texts (add1 cut-texts)) (substring v 0 most-letters)]
              [(and (real? v) (or (nan? (real->double-flonum v)) (infinite? (real->double-flonum v)))) '|#NUM!|]
              [(and (eq? v '?) (not text)) '|#N/A|]
              [(and (symbol? v) (not (memq v known-words))) '|#VALUE!|]
              [else v])))
    (define made (cell->xml #"" row (cell (cell-column c) v (styled (cell-style c)) text)))
    (cond [(not made) #""]
          [(and fills text) (regexp-replace #rx#"<f>" (cell-xml-bytes made) (string->bytes/utf-8 (format "<f t=\"array\" ref=\"~a\">" (spread-range f))))]
          [else (cell-xml-bytes made)]))

  (define (sheet-part s)
    (define looks (sheet-looks s))
    (define (styled i) (if (< i (vector-length looks)) (style-of (vector-ref looks i)) 0))
    (define out (open-output-bytes))
    (define (put . all) (for ([x (in-list all)]) (if (bytes? x) (write-bytes x out) (write-string x out))))
    (define-values (top left) (values (sheet-frozen-rows s) (sheet-frozen-columns s)))
    (put (format "<worksheet xmlns=\"~a\"><sheetViews><sheetView~a workbookViewId=\"0\"" main (if (sheet-grid-lines? s) "" " showGridLines=\"0\"")))
    (if (= 0 top left)
        (put "/>")
        (put (format "><pane~a~a topLeftCell=\"~a~a\" activePane=\"~a\" state=\"frozen\"/></sheetView>" (if (zero? left) "" (format " xSplit=\"~a\"" left)) (if (zero? top) "" (format " ySplit=\"~a\"" top))
                     (column->letters left) (add1 top) (cond [(zero? left) "bottomLeft"] [(zero? top) "topRight"] [else "bottomRight"]))))
    (put "</sheetViews>" (format "<sheetFormatPr defaultColWidth=\"~a\"~a defaultRowHeight=\"~a\"/>" (characters (sheet-width s)) (if (= (sheet-height s) 24) "" " customHeight=\"1\"") (points (sheet-height s))))
    (put (columns-xml s styled) "<sheetData>")
    (define cells (for/hasheqv ([l (in-vector (sheet-lines s))]) (values (line-row l) (line-cells l))))
    (define hidden (for/hasheqv ([r (in-vector (sheet-hidden-of shown sheets s sheet-hidden-rows))]) (values r #t)))
    (define-values (heights row-looks) (values (sheet-heights s) (sheet-row-looks s)))
    (for ([r (in-list (sort (hash-keys (for*/fold ([all cells]) ([h (in-list (list hidden heights row-looks))] [r (in-hash-keys h)] #:when (< r most-rows)) (hash-set all r #t))) <))])
      (define height (hash-ref heights r #f))
      (define look (styled (hash-ref row-looks r 0)))
      (put (format "<row r=\"~a\"~a~a~a>" (add1 r) (if (zero? look) "" (format " s=\"~a\" customFormat=\"1\"" look)) (if height (format " ht=\"~a\" customHeight=\"1\"" (points height)) "")
                   (if (hash-ref hidden r #f) " hidden=\"1\"" "")))
      (for ([c (in-vector (hash-ref cells r (vector)))]) (put (cell-now s r c styled)))
      (put "</row>"))
    (put "</sheetData>")
    (define merges (if (eq? (sheet-merges s) no-merges) '() (merges-in (sheet-merges s) 0 0 (sub1 most-rows) (sub1 most-columns))))
    (unless (null? merges)
      (put (format "<mergeCells count=\"~a\">" (length merges)))
      (for ([m (in-list merges)])
        (put (format "<mergeCell ref=\"~a~a:~a~a\"/>" (column->letters (merge-left m)) (add1 (merge-top m)) (column->letters (merge-right m)) (add1 (merge-bottom m)))))
      (put "</mergeCells>"))
    (put "</worksheet>")
    (get-output-bytes out))

  ;; a column in a run of the same width, look and state is said once for all of them
  (define (columns-xml s styled)
    (define-values (widths looks) (values (sheet-widths s) (sheet-column-looks s)))
    (define hidden (for/hasheqv ([c (in-vector (sheet-hidden-of shown sheets s sheet-hidden-columns))]) (values c #t)))
    (define runs
      (for/fold ([runs '()] #:result (reverse runs))
                ([c (in-list (sort (remove-duplicates (append (hash-keys widths) (hash-keys looks) (hash-keys hidden)) eqv?) <))] #:when (< c most-columns))
        (define its (list (hash-ref widths c #f) (styled (hash-ref looks c 0)) (hash-ref hidden c #f)))
        (if (and (pair? runs) (= (second (car runs)) (sub1 c)) (equal? (third (car runs)) its))
            (cons (list (first (car runs)) c its) (cdr runs))
            (cons (list c c its) runs))))
    (if (null? runs)
        ""
        (string-append "<cols>"
                       (string-append* (for/list ([run (in-list runs)])
                                         (define-values (width look hidden?) (apply values (third run)))
                                         (format "<col min=\"~a\" max=\"~a\" width=\"~a\"~a~a~a/>" (add1 (first run)) (add1 (second run)) (characters (or width (sheet-width s)))
                                                 (if (zero? look) "" (format " style=\"~a\"" look)) (if width " customWidth=\"1\"" "") (if hidden? " hidden=\"1\"" ""))))
                       "</cols>")))

  (define parts (for/list ([s (in-list sheets)]) (sheet-part s)))
  (define (relations . all)
    (format "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">~a</Relationships>"
            (string-append* (for/list ([r (in-list all)] [i (in-naturals 1)]) (format "<Relationship Id=\"rId~a\" Type=\"~a/~a\" Target=\"~a\"/>" i office (car r) (cdr r))))))
  (define (numbered text) (string-append* (for/list ([i (in-range 1 (add1 (length sheets)))]) (string-replace text "~" (number->string i)))))
  (define file
    (zipped
     (append
      (list
       (cons "[Content_Types].xml"
             (string-append "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>"
                            "<Override PartName=\"/xl/workbook.xml\" ContentType=\"" type ".sheet.main+xml\"/><Override PartName=\"/xl/styles.xml\" ContentType=\"" type ".styles+xml\"/>"
                            (numbered (string-append "<Override PartName=\"/xl/worksheets/sheet~.xml\" ContentType=\"" type ".worksheet+xml\"/>")) "</Types>"))
       (cons "_rels/.rels" (relations '("officeDocument" . "xl/workbook.xml")))
       (cons "xl/workbook.xml"
             (format "<workbook xmlns=\"~a\" xmlns:r=\"~a\">~a<sheets>~a</sheets></workbook>" main office (if (ormap sheet-date1904? sheets) "<workbookPr date1904=\"1\"/>" "")
                     (string-append* (for/list ([name (in-list names)] [i (in-naturals 1)]) (format "<sheet name=\"~a\" sheetId=\"~a\" r:id=\"rId~a\"/>" (escaped name) i i)))))
       (cons "xl/_rels/workbook.xml.rels" (apply relations (append (for/list ([i (in-range 1 (add1 (length sheets)))]) (cons "worksheet" (format "worksheets/sheet~a.xml" i))) '(("styles" . "styles.xml")))))
       (cons "xl/styles.xml" (styles)))
      (for/list ([p (in-list parts)] [i (in-naturals 1)]) (cons (format "xl/worksheets/sheet~a.xml" i) p)))))
  (define (left-out of noun)
    (define n (for/sum ([s (in-list shown)]) (length (of s))))
    (and (positive? n) (string-append (counted n noun) (if (= n 1) " is" " are") " not in it.")))
  (define missing
    (filter values
            (list (left-out sheet-charts "chart")
                  (left-out sheet-pictures "picture")
                  (and (positive? lost-formulas) (if (= lost-formulas 1)
                           "1 formula is there as its value, since it uses a name or something else that cannot be taken along."
                           (format "~a formulas are there as their values, since they use names or other things that cannot be taken along." lost-formulas)))
                  (and (positive? cut-texts) (format "~a cut off, as a cell of a .xlsx file holds ~a characters." (string-append (counted cut-texts "long text") (if (= cut-texts 1) " is" " are")) most-letters)))))
  (values file (string-join (append missing (remove-duplicates (append* (map sheet-notes shown)))) " ")))

(define known-words '(? TRUE FALSE |#NULL!| |#DIV/0!| |#VALUE!| |#REF!| |#NAME?| |#NUM!| |#N/A|))
;; The hidden ones are said by the sheet as it shows, and not by the one with everything.
(define (sheet-hidden-of shown sheets s hidden) (hidden (for/first ([one (in-list shown)] [its (in-list sheets)] #:when (eq? its s)) one)))
;; The inverse of what sheet.rkt makes of a file's measures.
(define (characters pixels) (rounded (pixels->width pixels)))
(define (points pixels) (rounded (min 409 (* 5/8 pixels))))
(define (rounded x) (let ([n (/ (round (* 100 (inexact->exact x))) 100)]) (if (integer? n) n (exact->inexact n))))

;; Names that Excel takes: of 31 characters at most, without some of them, and each once whatever its capitals.
(define (sheet-names wanted)
  (define taken (make-hash))
  (for/list ([name (in-list wanted)] [i (in-naturals 1)])
    (define plain (string-trim (regexp-replace* #px"[][:*?/\\\\]|\\p{Cc}" name " ") #px"['\\s]+"))
    (define (with end) (string-append (substring plain 0 (min (string-length plain) (- 31 (string-length end)))) end))
    (define its
      (if (string=? plain "")
          (for/first ([k (in-naturals i)] #:unless (hash-ref taken (format "sheet~a" k) #f)) (format "Sheet~a" k))
          (for/first ([k (in-naturals 1)] #:unless (hash-ref taken (string-foldcase (with (if (= k 1) "" (format " ~a" k)))) #f)) (with (if (= k 1) "" (format " ~a" k))))))
    (hash-set! taken (string-foldcase its) #t)
    its))

;; ---- looks ------------------------------------------------------------------------------------------

;; styles: gives the part with every look that style-of was asked for. style-of: a look -> its number there.
(define (make-styles)
  (define (numbering)     ; an item -> its place among those that were asked for, and all of them in order
    (define-values (places all) (values (make-hash) '()))
    (values (lambda (x) (hash-ref! places x (lambda () (set! all (cons x all)) (hash-count places)))) (lambda () (reverse all))))
  (define-values (font fonts) (numbering))
  (define-values (fill fills) (numbering))
  (define-values (edges all-edges) (numbering))
  (define-values (code codes) (numbering))
  (define-values (xf xfs) (numbering))
  (define known (make-hasheq))
  (define (style-of l)
    (hash-ref! known l
               (lambda ()
                 (define color (lambda (c) (if c (format "<color rgb=\"FF~a\"/>" (string-upcase (substring c 1))) "")))
                 (define (on name yes?) (if yes? (format "<~a/>" name) ""))
                 (define its-font
                   (font (string-append "<font>" (on "b" (look-bold? l)) (on "i" (look-italic? l)) (on "strike" (look-strike? l)) (on "u" (look-underline? l))
                                        (format "<sz val=\"~a\"/>" (if (look-size l) (rounded (/ (round (* 22 (inexact->exact (look-size l)))) 2)) 11)) (color (look-color l))
                                        (if (look-font l) (format "<name val=\"~a\"/></font>" (escaped (car (look-font l)))) "<name val=\"Calibri\"/><family val=\"2\"/></font>"))))
                 (define its-fill (if (look-fill l) (fill (format "<fill><patternFill patternType=\"solid\"><fgColor rgb=\"FF~a\"/><bgColor indexed=\"64\"/></patternFill></fill>" (string-upcase (substring (look-fill l) 1)))) 0))
                 (define its-border
                   (edges (string-append "<border>"
                                          (string-append* (for/list ([side (in-list '(left right top bottom))])
                                                            (define there (findf (lambda (b) (eq? (border-side b) side)) (look-borders l)))
                                                            (if there (format "<~a style=\"~a\">~a</~a>" side (border-kind there) (if (border-color there) (color (border-color there)) "<color auto=\"1\"/>") side) (format "<~a/>" side))))
                                          "<diagonal/></border>")))
                 (define its-code (number-format-code (look-format l)))
                 (define alignment
                   (string-append (case (look-align l) [(start) " horizontal=\"left\""] [(center) " horizontal=\"center\""] [(end) " horizontal=\"right\""] [else ""])
                                  (case (look-vertical l) [(top) " vertical=\"top\""] [(center) " vertical=\"center\""] [else ""]) (if (look-wrap? l) " wrapText=\"1\"" "")))
                 (define n
                   (xf (string-append (format "<xf numFmtId=\"~a\" fontId=\"~a\" fillId=\"~a\" borderId=\"~a\" xfId=\"0\" applyNumberFormat=\"1\" applyFont=\"1\" applyFill=\"1\" applyBorder=\"1\""
                                              (or (built-in-number its-code) (+ 164 (code its-code))) its-font its-fill its-border)
                                      (if (string=? alignment "") "/>" (format " applyAlignment=\"1\"><alignment~a/></xf>" alignment)))))
                 (if (< n most-styles) n 0))))
  (void (fill "<fill><patternFill patternType=\"none\"/></fill>") (fill "<fill><patternFill patternType=\"gray125\"/></fill>") (style-of plain-look))
  (define (section name all) (format "<~a count=\"~a\">~a</~a>" name (length all) (string-append* all) name))
  (define (styles)
    (string-append (format "<styleSheet xmlns=\"~a\">" main)
                   (if (null? (codes)) "" (section "numFmts" (for/list ([c (in-list (codes))] [i (in-naturals 164)]) (format "<numFmt numFmtId=\"~a\" formatCode=\"~a\"/>" i (escaped c)))))
                   (section "fonts" (fonts)) (section "fills" (fills)) (section "borders" (all-edges))
                   (section "cellStyleXfs" '("<xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\" borderId=\"0\"/>"))
                   (section "cellXfs" (let ([all (xfs)]) (if (> (length all) most-styles) (take all most-styles) all))) "</styleSheet>"))
  (values styles style-of))

(define (zipped parts)
  (define out (open-output-bytes))
  (zip->output
   (for/list ([p (in-list parts)])
     (define content (bytes-append #"<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n" (if (string? (cdr p)) (string->bytes/utf-8 (cdr p)) (cdr p))))
     (make-zip-entry 'file (car p) (open-input-bytes content) (bytes-length content) (hash) 6))
   out #:timestamp 1577880000 #:utc-timestamps? #t)
  (get-output-bytes out))
