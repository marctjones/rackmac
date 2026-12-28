#lang racket/base
;; A PowerPoint table as a flow table. What its style, its rows and its cells say of how it looks is worked out for each cell.
;;
;; The table's attrs: 'widths of its columns; a row's: 'height, the least it has; a cell's: 'column, where it begins, 'fill, 'lines (vector left top
;; right bottom), each #f or as line-of gives it, 'insets (list left top right bottom), 'anchor, 'text-turn, how far its words are turned clockwise, 90 or 270, or #f, and for changing it 'place, 'words and 'looks as a shape on a slide has them (main.rkt).
(require racket/contract/base racket/list "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "../rackmac-flow/main.rkt" "../rackmac-docx/drawing-colors.rkt" (only-in "body.rkt" body-words) "text.rkt")
(provide
 (contract-out
  ;; styles: the root of tableStyles.xml. count!: is told of each cell, and gives #f when there are too many.
  [read-table (-> x? #:styles (or/c #f x?) #:looks looks? #:palette palette? #:next! (-> exact-nonnegative-integer?) #:links hash?
                  #:number (or/c #f exact-integer?) #:count! (-> any/c) #:place-of (-> x? any/c) table?)]))

(define most-columns 1000)
(define (read-table e #:styles styles #:looks l #:palette p #:next! next! #:links links #:number number #:count! count! #:place-of place-of)
  (define said (first-named e "tblPr"))
  (define (on? name) (and said (true? (x-attr said name))))
  (define widths (for/list ([c (in-list (named (first-named e "tblGrid") "gridCol"))] [_ (in-range most-columns)]) (max 1.0 (or (emu c 'w) 1.0))))
  (define columns (length widths))
  (define lines (named e "tr"))
  (define rows (length lines))
  (define style (style-of said styles))
  ;; the parts of the style that hold for a cell, the strongest last, each (cons element region), with the region as (list top left bottom right)
  (define (parts r c)
    (define-values (last-r last-c) (values (sub1 rows) (sub1 columns)))
    (define-values (body-r body-c) (values (if (on? 'firstRow) (sub1 r) r) (if (on? 'firstCol) (sub1 c) c)))
    (define (part name when? region) (let ([k (and when? (first-named style name))]) (if k (list (cons k region)) '())))
    (append (part "wholeTbl" #t (list 0 0 last-r last-c))
            (part (if (even? body-r) "band1H" "band2H") (and (on? 'bandRow) (>= body-r 0)) (list r 0 r last-c))
            (part (if (even? body-c) "band1V" "band2V") (and (on? 'bandCol) (>= body-c 0)) (list 0 c last-r c))
            (part "lastCol" (and (on? 'lastCol) (= c last-c)) (list 0 c last-r c))
            (part "firstCol" (and (on? 'firstCol) (= c 0)) (list 0 c last-r c))
            (part "lastRow" (and (on? 'lastRow) (= r last-r)) (list r 0 r last-c))
            (part "firstRow" (and (on? 'firstRow) (= r 0)) (list r 0 r last-c))))
  (table (next!) (hasheq 'widths widths)
         (for/list ([tr (in-list lines)] [r (in-naturals)])
           (row (next!) (hasheq 'height (max 0.0 (or (emu tr 'h) 0.0)))
                (for/list ([tc (in-list (named tr "tc"))] [c (in-range columns)]
                           #:unless (or (true? (x-attr tc 'hMerge)) (true? (x-attr tc 'vMerge)))
                           #:when (count!))
                  (define (span key most) (let ([n (number-in tc key)]) (if (exact-positive-integer? n) (min n (max 1 most)) 1)))
                  (define-values (wide high) (values (span 'gridSpan (- columns c)) (span 'rowSpan (- rows r))))
                  (define its (parts r c))
                  (define own (first-named tc "tcPr"))
                  (define-values (bottom right) (values (+ r high -1) (+ c wide -1)))
                  (define its-looks (looks-with l (styled-marks its p)))
                  (cell (next!)
                        (hasheq 'column c 'text-turn (sideways (and own (x-attr own 'vert))) 'place (place-of tc) 'words (body-words (first-named tc "txBody")) 'looks (body-looks (first-named tc "txBody") its-looks p links)
                                'fill (or (fill-in own p) (for/or ([k (in-list (reverse its))]) (styled-fill (first-named (car k) "tcStyle") p)))
                                'lines (for/vector ([side (in-list '(left top right bottom))] [name (in-list '("lnL" "lnT" "lnR" "lnB"))])
                                         (drawn (or (line-of (first-named own name) p)
                                                    (for/or ([k (in-list (reverse its))]) (styled-line (car k) (cdr k) side r c bottom right p)))))
                                'insets (for/list ([key (in-list '(marL marT marR marB))] [usual (in-list '(7.2 3.6 7.2 3.6))]) (max 0.0 (or (and own (emu own key)) usual)))
                                'anchor (case (and own (x-attr own 'anchor)) [("ctr") 'middle] [("b") 'bottom] [else 'top]))
                        wide high
                        (body-blocks (first-named tc "txBody") its-looks p next! links number)))))))
(define (drawn line) (and line (not (memq (vector-ref line 1) '(#f none))) line))

(define (styled-fill e p)
  (define fill (first-named e "fill"))
  (if fill (fill-in fill p) (let ([ref (first-named e "fillRef")]) (and ref (themed-fill ref p)))))
(define (styled-line part region side r c bottom right p)
  (define-values (top0 left0 bottom0 right0) (apply values region))
  (define name
    (case side
      [(left) (if (= c left0) "left" "insideV")] [(right) (if (>= right right0) "right" "insideV")]
      [(top) (if (= r top0) "top" "insideH")] [else (if (>= bottom bottom0) "bottom" "insideH")]))
  (define e (first-named (first-named (first-named part "tcStyle") "tcBdr") name))
  (and e (or (line-of (first-named e "ln") p) (themed-line (first-named e "lnRef") p))))
(define (styled-marks parts p)
  (for/fold ([m (hasheq)]) ([k (in-list parts)])
    (define e (first-named (car k) "tcTxStyle"))
    (define color (and e (or (color-in e p) (color-in (first-named e "fontRef") p))))
    (define bold (and e (x-attr e 'b)))
    (define italic (and e (x-attr e 'i)))
    (define (also m key v) (if v (hash-set m key (if (true? v) 'yes 'no)) m))
    (also (also (if color (hash-set m 'color color) m) 'bold bold) 'italic italic)))

;; ---- styles -----------------------------------------------------------------------------------------

(define (style-of said styles)
  (define id (let ([e (first-named said "tableStyleId")]) (and e (x-text e))))
  (and id
       (or (for/first ([s (in-list (named styles "tblStyle"))] #:when (string-ci=? (x-attr s 'styleId "") id)) s)
           (let ([color (hash-ref medium-2 (string-upcase id) #f)]) (and color (medium-style color)))
           (and (string-ci=? id "{5940675A-B579-460E-94D1-54222C63F5DA}") grid-style))))

;; PowerPoint knows its own styles by number, and other programs that write files name them without saying how they look. These are the usual one,
;; Medium Style 2, in its seven colours, and the plain grid.
(define medium-2
  (hash "{073A0DAA-6AF3-43AB-8588-CEC1D06C72B9}" "dk1" "{5C22544A-7EE6-4342-B048-85BDC9FD1C3A}" "accent1" "{21E4AEA4-8DFA-4A89-87EB-49C32662AFE0}" "accent2"
        "{F5AB1C69-6EDB-4FF4-983F-18BD219EF322}" "accent3" "{00A15C55-8517-42AA-B614-E9B94910E393}" "accent4"
        "{7DF18680-E054-41AD-8BC1-D1AEF772440D}" "accent5" "{93296810-A885-4BE3-A3E7-6D5BEEA58F35}" "accent6"))
(define (e name attrs . kids) (x name attrs kids))
(define (themed name . changes) (x 'solidFill '() (list (x 'schemeClr (list (cons 'val name)) changes))))
(define (borders color . sides)
  (x 'tcBdr '() (for/list ([s (in-list sides)]) (e (car s) '() (e 'ln (list (cons 'w (cdr s))) (themed color))))))
(define (medium-style color)
  (define (part name bold? ink fill . lines)
    (e name '() (x 'tcTxStyle (if bold? '((b . "on")) '()) (list (x 'schemeClr (list (cons 'val ink)) '())))
       (x 'tcStyle '() (append lines (list (e 'fill '() fill))))))
  (define (tint v) (themed color (e 'tint (list (cons 'val v)))))
  (define strong (themed color))
  (e 'tblStyle '()
     (part 'wholeTbl #f "dk1" (tint "20000") (borders "lt1" '(left . "12700") '(right . "12700") '(top . "12700") '(bottom . "12700") '(insideH . "12700") '(insideV . "12700")))
     (e 'band1H '() (e 'tcStyle '() (e 'fill '() (tint "40000"))))
     (e 'band1V '() (e 'tcStyle '() (e 'fill '() (tint "40000"))))
     (part 'lastCol #t "lt1" strong) (part 'firstCol #t "lt1" strong)
     (part 'lastRow #t "lt1" strong (borders "lt1" '(top . "38100"))) (part 'firstRow #t "lt1" strong (borders "lt1" '(bottom . "38100")))))
(define grid-style
  (e 'tblStyle '() (e 'wholeTbl '() (e 'tcStyle '() (borders "tx1" '(left . "12700") '(right . "12700") '(top . "12700") '(bottom . "12700") '(insideH . "12700") '(insideV . "12700"))))))
