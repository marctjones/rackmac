#lang racket/base
;; A new .docx from a document of the flowing-text model (rackmac-flow), such as a note (rackmac #613). It uses Word's own styles, lists and tables, so that a person who gets it can
;; work on in it. This is for a new file only: it reads none, and puts nothing back into one.
;;
;; Of a block's attributes it reads: 'list, which list an item is in, and 'start, its first number; and 'indent, how many levels a block is inside of a list.
(require racket/contract/base racket/list racket/match racket/string
         (only-in "../rackmac-flow/main.rkt" flow-doc? flow-doc-blocks heading-level inlines-plain node-attrs)
         (prefix-in f: "../rackmac-flow/main.rkt")
         (only-in "made-of.rkt" word-package) (only-in "model.rkt" run-kids) (only-in "package.rkt" package->bytes) (only-in "pictures.rkt" kind-of-picture picture-run) "xml.rkt")
(define picture/c (list/c bytes? (cons/c exact-positive-integer? exact-positive-integer?)))      ; a file of PNG, JPEG, GIF or BMP, and its pixels across and down
(provide (contract-out
          ;; picture-of: is given an image, an atom of the kind 'image, or a code block, and gives a picture to show for it, or #f. An image without one is there by its words.
          ;; paper: how wide and how high, in points.
          [flow->docx-bytes (->* (flow-doc?) (#:picture (-> any/c (or/c #f picture/c)) #:paper (cons/c (>/c 0) (>/c 0))) bytes?)]))

(define (twips points) (number->string (inexact->exact (round (* 20 points)))))
(define (item name value) (x name (list (cons 'w:val value)) '()))
(define (flag name) (x name '() '()))
(define margin 1440)          ; an inch
(define step 360)             ; how far each level of a list goes in

;; ---- styles -----------------------------------------------------------------------------------------

(define (paragraph-style id name ppr rpr #:next [next #f] #:priority [priority #f])
  (x 'w:style (list '(w:type . "paragraph") (cons 'w:styleId id))
     (append (list (item 'w:name name) (item 'w:basedOn "Normal")) (if next (list (item 'w:next next)) '())
             (if priority (list (item 'w:uiPriority priority)) '()) (list (flag 'w:qFormat))
             (list (x 'w:pPr '() ppr) (x 'w:rPr '() rpr)))))
(define (letters name) (x 'w:rFonts (list (cons 'w:ascii name) (cons 'w:hAnsi name) (cons 'w:eastAsia name) (cons 'w:cs name)) '()))
(define (halves n) (list (item 'w:sz (number->string n)) (item 'w:szCs (number->string n))))
(define (spacing before after) (x 'w:spacing (list (cons 'w:before (number->string before)) (cons 'w:after (number->string after))) '()))
(define grey (x 'w:shd '((w:val . "clear") (w:color . "auto") (w:fill . "F2F2F2")) '()))
(define (border name) (x name '((w:val . "single") (w:sz . "4") (w:space . "0") (w:color . "808080")) '()))

(define styles
  (x 'w:styles (list (cons 'xmlns:w main-space))
     (append
      (list (x 'w:docDefaults '()
               (list (x 'w:rPrDefault '() (list (x 'w:rPr '() (cons (letters "Calibri") (halves 22)))))
                     (x 'w:pPrDefault '() (list (x 'w:pPr '() (list (x 'w:spacing '((w:after . "160") (w:line . "259") (w:lineRule . "auto")) '())))))))
            (x 'w:style '((w:type . "paragraph") (w:default . "1") (w:styleId . "Normal")) (list (item 'w:name "Normal") (flag 'w:qFormat)))
            (x 'w:style '((w:type . "character") (w:default . "1") (w:styleId . "DefaultParagraphFont")) (list (item 'w:name "Default Paragraph Font") (item 'w:uiPriority "1") (flag 'w:semiHidden)))
            (x 'w:style '((w:type . "table") (w:default . "1") (w:styleId . "TableNormal"))
               (list (item 'w:name "Normal Table") (item 'w:uiPriority "99") (flag 'w:semiHidden)
                     (x 'w:tblPr '()
                        (list (x 'w:tblInd '((w:w . "0") (w:type . "dxa")) '())
                              (x 'w:tblCellMar '() (for/list ([side '(w:top w:left w:bottom w:right)] [wide '("0" "108" "0" "108")]) (x side (list (cons 'w:w wide) '(w:type . "dxa")) '()))))))))
      ;; Word says next to a heading what follows it, and keeps it on the page of that.
      (for/list ([size '(32 26 24 22 22 22)] [before '(240 160 160 120 120 120)] [n (in-naturals 1)])
        (paragraph-style (format "Heading~a" n) (format "heading ~a" n) #:next "Normal" #:priority "9"
                         (list (flag 'w:keepNext) (flag 'w:keepLines) (spacing before 80) (item 'w:outlineLvl (number->string (sub1 n))))
                         (append (list (flag 'w:b) (flag 'w:bCs)) (halves size))))
      (list (paragraph-style "ListParagraph" "List Paragraph" #:priority "34" (list (x 'w:spacing '((w:after . "80")) '())) '())
            (paragraph-style "Quote" "Quote" #:priority "29"
                             (list (x 'w:pBdr '() (list (x 'w:left '((w:val . "single") (w:sz . "18") (w:space . "10") (w:color . "BFBFBF")) '()))) (x 'w:ind '((w:left . "360")) '()))
                             (list (item 'w:color "404040")))
            (paragraph-style "Code" "Code"
                             (list grey (x 'w:spacing '((w:line . "240") (w:lineRule . "auto")) '()))
                             (append (list (letters "Consolas") (flag 'w:noProof)) (halves 19)))
            (x 'w:style '((w:type . "character") (w:styleId . "Hyperlink"))
               (list (item 'w:name "Hyperlink") (item 'w:basedOn "DefaultParagraphFont") (item 'w:uiPriority "99")
                     (x 'w:rPr '() (list (item 'w:color "0563C1") (item 'w:u "single")))))
            (x 'w:style '((w:type . "table") (w:styleId . "TableGrid"))
               (list (item 'w:name "Table Grid") (item 'w:basedOn "TableNormal") (item 'w:uiPriority "39")
                     (x 'w:pPr '() (list (x 'w:spacing '((w:after . "0") (w:line . "240") (w:lineRule . "auto")) '())))
                     (x 'w:tblPr '() (list (x 'w:tblBorders '() (map border '(w:top w:left w:bottom w:right w:insideH w:insideV)))))))))))

;; ---- lists ------------------------------------------------------------------------------------------

;; The bullets, numbers, and the boxes of tasks that are left and that are done. Each numbered list is another w:num, or its numbers would go on from the list before it.
(define looks '(bullet ordered open done))
(define (abstract-list look id)
  (x 'w:abstractNum (list (cons 'w:abstractNumId (number->string id)))
     (cons (item 'w:multiLevelType "hybridMultilevel")
           (for/list ([level (in-range 9)])
             (define box (case look [(bullet) (list-ref '("\u2022" "\u25E6" "\u25AA") (remainder level 3))] [(open) "\u2610"] [(done) "\u2612"] [else #f]))
             (x 'w:lvl (list (cons 'w:ilvl (number->string level)))
                (append (list (item 'w:start "1")
                              (item 'w:numFmt (if box "bullet" (list-ref '("decimal" "lowerLetter" "lowerRoman") (remainder level 3))))
                              (item 'w:lvlText (or box (format "%~a." (add1 level))))
                              (item 'w:lvlJc "left")
                              (x 'w:pPr '() (list (x 'w:ind (list (cons 'w:left (number->string (* step (add1 level)))) (cons 'w:hanging (number->string step))) '()))))
                        (case look
                          [(open done) (list (x 'w:rPr '() (list (x 'w:rFonts '((w:ascii . "MS Gothic") (w:hAnsi . "MS Gothic") (w:eastAsia . "MS Gothic") (w:hint . "eastAsia")) '()))))]
                          [else '()])))))))
;; starts: of each numbered list, the first number, in order. The number of a list in the file is 1 to 4 for the four looks, and then one for each of these.
(define (numbering starts)
  (define (its-number id look . more) (x 'w:num (list (cons 'w:numId (number->string id))) (cons (item 'w:abstractNumId (number->string look)) more)))
  (x 'w:numbering (list (cons 'xmlns:w main-space))
     (append (for/list ([look (in-list looks)] [id (in-naturals)]) (abstract-list look id))
             (for/list ([_look (in-list looks)] [id (in-naturals)]) (its-number (add1 id) id))
             (for/list ([its (in-list starts)] [id (in-naturals (add1 (length looks)))])
               (its-number id 1 (x 'w:lvlOverride (list (cons 'w:ilvl (number->string (car its)))) (list (item 'w:startOverride (number->string (cdr its))))))))))

;; ---- the document -----------------------------------------------------------------------------------

;; What an XML file cannot hold is left out.
(define (allowed s) (regexp-replace* #px"[^\t\n\r\u20-\uD7FF\uE000-\uFFFD\U10000-\U10FFFF]" s ""))
(define (text-kids s)
  (append* (add-between (for/list ([line (in-list (regexp-split #rx"\r\n|\r|\n" (allowed s)))])
                          (add-between (for/list ([part (in-list (string-split line "\t" #:trim? #f))]) (x 'w:t '((xml:space . "preserve")) (list part))) (flag 'w:tab)))
                        (list (flag 'w:br)))))

(define (flow->docx-bytes doc #:picture [picture-of (lambda (_) #f)] #:paper [paper '(612 . 792)])
  (define relations (list (list "rId2" "numbering" "numbering.xml" #f) (list "rId1" "styles" "styles.xml" #f)))      ; the last first
  (define media '())                                       ; the same
  (define (relate! type target outside?)
    (define its (findf (lambda (r) (equal? (cdr r) (list type target outside?))) relations))
    (cond [its (first its)]
          [else (define id (format "rId~a" (add1 (length relations))))
                (set! relations (cons (list id type target outside?) relations))
                id]))
  (define starts '())                                      ; (cons level first-number) of each numbered list, the last first
  (define numbers (make-hash))                             ; which list -> its number in the file
  (define (number-of i)
    (match-define (f:item _ attrs _ kind level task _) i)
    (cond
      [task (if (eq? task 'done) 4 3)]
      [(eq? kind 'bullet) 1]
      [else (hash-ref! numbers (hash-ref attrs 'list #f)
                       (lambda () (set! starts (cons (cons (min level 8) (hash-ref attrs 'start 1)) starts)) (+ (length looks) (length starts))))]))
  (define room (- (* 20 (car paper)) (* 2 margin)))        ; between the margins, in twips
  (define (drawing its about)
    (match-define (list bytes pixels) its)
    (define-values (end _type) (kind-of-picture bytes))
    (define name (or (for/first ([m (in-list media)] #:when (equal? (cdr m) bytes)) (car m))
                     (let ([name (format "media/image~a.~a" (add1 (length media)) end)]) (set! media (cons (cons name bytes) media)) name)))
    (x 'w:r '() (run-kids (picture-run (relate! "image" name #f) pixels #:most-wide room #:most-high (- (* 20 (cdr paper)) (* 3 margin)) #:about (allowed about)))))

  (define (run-x text marks #:link? [link? #f] #:bold? [bold? #f])
    (define (when-marked mark . them) (if (hash-ref marks mark #f) them '()))
    (define look
      (append (if link? (list (item 'w:rStyle "Hyperlink")) '())
              (when-marked 'code (letters "Consolas"))
              (if bold? (list (flag 'w:b) (flag 'w:bCs)) (when-marked 'bold (flag 'w:b) (flag 'w:bCs)))
              (when-marked 'italic (flag 'w:i) (flag 'w:iCs))
              (when-marked 'strike (flag 'w:strike))
              (when-marked 'code grey)))
    (x 'w:r '() (append (if (null? look) '() (list (x 'w:rPr '() look))) (text-kids text))))
  (define (inlines-x content #:bold? [bold? #f])
    (for/list ([i (in-list content)])
      (define marks (f:inline-marks i))
      ;; only where it leads somewhere for whoever gets the file: a note or a file beside this one is not there
      (define target (let ([link (hash-ref marks 'link #f)]) (and link (regexp-match? #px"^(?i:https?://|mailto:)[^\\s]+$" link) link)))
      (define picture (and (f:atom? i) (eq? (f:atom-kind i) 'image) (picture-of i)))
      (define its
        (cond [picture (drawing picture (f:atom-text i))]
              [(f:atom? i) (run-x (f:atom-text i) marks #:link? target #:bold? bold?)]
              [else (run-x (f:run-text i) marks #:link? target #:bold? bold?)]))
      (if target (x 'w:hyperlink (list (cons 'r:id (relate! "hyperlink" target #t)) '(w:history . "1")) (list its)) its)))

  (define (paragraph style ppr kids)
    (define look (append (if style (list (item 'w:pStyle style)) '()) ppr))
    (x 'w:p '() (append (if (null? look) '() (list (x 'w:pPr '() look))) kids)))
  (define (indented b [more 0])
    (define far (+ more (* step (hash-ref (node-attrs b) 'indent 0))))
    (if (positive? far) (list (x 'w:ind (list (cons 'w:left (number->string far))) '())) '()))
  (define (block-x b quoted?)
    (define plain (and quoted? "Quote"))
    (match b
      [(f:para _ _ role content)
       (define level (heading-level role))
       (list (paragraph (if level (format "Heading~a" level) plain) (indented b (if (and quoted? (positive? (hash-ref (node-attrs b) 'indent 0))) step 0)) (inlines-x content)))]
      [(f:item _ _ role _ level _ content)
       (define its-heading (heading-level role))
       (list (paragraph (if its-heading (format "Heading~a" its-heading) "ListParagraph")
                        (list (x 'w:numPr '() (list (item 'w:ilvl (number->string (min level 8))) (item 'w:numId (number->string (number-of b))))))
                        (inlines-x content)))]
      [(f:code _ _ _ content)
       (define picture (picture-of b))
       (list (if picture
                 (paragraph plain (indented b) (list (drawing picture "")))
                 (paragraph "Code" (indented b) (list (run-x (inlines-plain content) (hasheq))))))]
      [(f:blockquote _ _ children) (blocks-x children #t)]
      [(f:image _ _ _ alt title)
       (define picture (picture-of b))
       (define words (if (string=? alt "") title alt))
       (list (paragraph plain (indented b) (list (if picture (drawing picture words) (run-x (if (string=? words "") "Picture" words) (hasheq 'italic #t))))))]
      [(? f:table?) (list (table-x b))]
      [(? f:page-break?) (list (paragraph #f '() (list (x 'w:r '() (list (x 'w:br '((w:type . "page")) '()))))))]
      [(f:island _ _ 'thematic-break _ _)
       (list (paragraph #f (list (x 'w:pBdr '() (list (x 'w:bottom '((w:val . "single") (w:sz . "6") (w:space . "1") (w:color . "808080")) '())))) '()))]
      [(f:island _ _ _ summary payload) (list (paragraph "Code" (indented b) (list (run-x (if (string? payload) payload summary) (hasheq)))))]
      [_ '()]))
  ;; Word takes two tables with nothing between them for one, and wants a paragraph after the last one.
  (define (blocks-x blocks quoted?)
    (let next ([left blocks])
      (cond [(null? left) '()]
            [else (append (block-x (first left) quoted?)
                          (if (and (f:table? (first left)) (or (null? (rest left)) (f:table? (second left)))) (list (paragraph #f '() '())) '())
                          (next (rest left)))])))

  (define (table-x t)
    (define rows (f:table-rows t))
    (define alignments (hash-ref (node-attrs t) 'alignments '()))
    (define heads (hash-ref (node-attrs t) 'header-rows 0))
    (define columns (apply max 1 (for/list ([r (in-list rows)]) (for/sum ([c (in-list (f:row-cells r))]) (f:cell-colspan c)))))
    ;; about as wide as what is in them, and never wider together than the page
    (define wanted
      (for/list ([n (in-range columns)])
        (for/fold ([most 700]) ([r (in-list rows)] #:when (< n (length (f:row-cells r))))
          (max most (min 4500 (+ 300 (* 115 (string-length (cell-words (list-ref (f:row-cells r) n))))))))))
    (define by (min 1 (/ room (apply + wanted))))
    (define widths (map (lambda (w) (inexact->exact (floor (* by w)))) wanted))
    (define (cell-x c n head?)
      (define wide (apply + (take (drop widths (min n columns)) (min (f:cell-colspan c) (- columns (min n columns))))))
      (define side (and (< n (length alignments)) (case (list-ref alignments n) [(center) "center"] [(right) "right"] [else #f])))
      (define kids
        (append* (for/list ([b (in-list (f:cell-children c))])
                   (if (f:para? b)
                       (list (paragraph #f (if side (list (item 'w:jc side)) '()) (inlines-x (f:para-content b) #:bold? head?)))
                       (blocks-x (list b) #f)))))
      (x 'w:tc '() (cons (x 'w:tcPr '() (append (list (x 'w:tcW (list (cons 'w:w (number->string wide)) '(w:type . "dxa")) '()))
                                                (if (> (f:cell-colspan c) 1) (list (item 'w:gridSpan (number->string (f:cell-colspan c)))) '())))
                         (if (null? kids) (list (paragraph #f '() '())) kids))))
    (x 'w:tbl '()
       (list* (x 'w:tblPr '() (list (item 'w:tblStyle "TableGrid") (x 'w:tblW (list (cons 'w:w (number->string (apply + widths))) '(w:type . "dxa")) '())
                                    (x 'w:tblLook '((w:val . "0420") (w:firstRow . "1") (w:lastRow . "0") (w:firstColumn . "0") (w:lastColumn . "0") (w:noHBand . "0") (w:noVBand . "1")) '())))
              (x 'w:tblGrid '() (map (lambda (w) (x 'w:gridCol (list (cons 'w:w (number->string w))) '())) widths))
              (for/list ([r (in-list rows)] [n (in-naturals)])
                (define head? (< n heads))
                (x 'w:tr '()
                   (cons (x 'w:trPr '() (cons (flag 'w:cantSplit) (if head? (list (flag 'w:tblHeader)) '())))
                         (for/fold ([cells '()] [at 0] #:result (reverse cells)) ([c (in-list (f:row-cells r))])
                           (values (cons (cell-x c at head?) cells) (+ at (f:cell-colspan c))))))))))

  (define body (blocks-x (flow-doc-blocks doc) #f))
  (define around (number->string margin))
  (define section
    (x 'w:sectPr '() (list (x 'w:pgSz (list (cons 'w:w (twips (car paper))) (cons 'w:h (twips (cdr paper)))) '())
                           (x 'w:pgMar (list (cons 'w:top around) (cons 'w:right around) (cons 'w:bottom around) (cons 'w:left around) '(w:header . "720") '(w:footer . "720") '(w:gutter . "0")) '()))))
  (package->bytes
   (word-package (x 'w:document (list (cons 'xmlns:w main-space) (cons 'xmlns:r "http://schemas.openxmlformats.org/officeDocument/2006/relationships"))
                    (list (x 'w:body '() (append (if (null? body) (list (paragraph #f '() '())) body) (list section)))))
                 (list (list "styles" styles) (list "numbering" (numbering (reverse starts))))
                 relations media #f #f)))

(define (cell-words c)
  (string-append* (add-between (for/list ([b (in-list (f:cell-children c))]) (if (f:text-block? b) (inlines-plain (f:text-block-content b)) "")) " ")))
