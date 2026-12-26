#lang racket/base
;; The rows and columns of a table on a slide: a new one beside a cell's, and the cell's own taken out. As in edit.rkt, a change makes another
;; presentation of one and raises exn:fail:user, in words for the person, when it cannot be done.
;;
;; Every row has a cell for every column, also where cells are merged: the first of them says over how many it goes, and the others that they are covered. So
;; what is done to rows is done to columns too, with the table turned over.
(require racket/contract/base racket/list
         "../rackmac-docx/xml.rkt" (only-in "../rackmac-docx/drawing-colors.rkt" number-in) "../rackmac-docx/office-file.rkt" "body.rkt" "change.rkt" "file.rkt")
(define table-change/c (or/c 'row-above 'row-below 'column-left 'column-right 'delete-row 'delete-column))
(provide
 (contract-out
  [table-change/c flat-contract?]
  ;; slide, and which cell. All the rows or columns that a merged cell goes over count as its own.
  [with-table-change (-> presentation? string? (and/c (listof exact-nonnegative-integer?) (lambda (place) (> (length place) inside))) table-change/c presentation?)]))

(define inside 5)            ; from the frame to a cell: graphic, graphicData, tbl, tr, tc

(define (with-table-change p slide place change)
  (void (place-of p slide))
  (define-values (frame its) (split-at-right place inside))
  (in-turn-within p slide
                  (lambda (f)
                    (define slide-width (and (null? (cdr frame)) (number-in (first-named (root-of f (presentation-name f)) "sldSz") 'cx)))
                    ((slide-tree-changed slide (lambda (_root tree) (tree-with-element tree frame (lambda (e) (frame-changed e its change slide-width))))) f))))

(define (frame-changed frame place change slide-width)
  (define table (first-named (first-named (first-named frame "graphic") "graphicData") "tbl"))
  (define rows (named table "tr"))
  (define columns (named (first-named table "tblGrid") "gridCol"))
  (define cells (map (lambda (r) (named r "tc")) rows))
  (define row (and table (< (fourth place) (length (x-elements table))) (index-of rows (list-ref (x-elements table) (fourth place)) eq?)))
  (define its-kids (if row (x-elements (list-ref rows row)) '()))
  (define column (and row (< (fifth place) (length its-kids)) (index-of (list-ref cells row) (list-ref its-kids (fifth place)) eq?)))
  (cond
    [(not column) #f]
    [(not (andmap (lambda (r) (= (length r) (length columns))) cells)) (raise-user-error "The cells of this table are not one for every column, so its rows and columns cannot be changed here.")]
    [(memq change '(row-above row-below delete-row))
     (define-values (new-rows new-cells) (lines-changed rows cells by-rows row column (case change [(row-above) 'before] [(row-below) 'after] [else 'delete])))
     (grown (with-table frame table columns new-rows new-cells) 'cy (- (total new-rows 'h) (total rows 'h)))]
    [else
     (define-values (new-columns turned) (lines-changed columns (turned-over cells) by-columns column row (case change [(column-left) 'before] [(column-right) 'after] [else 'delete])))
     (define more (- (total new-columns 'w) (total columns 'w)))
     (define right (+ (or (number-in (first-named (first-named frame "xfrm") "off") 'x) 0) (total new-columns 'w)))
     ;; one that would not fit on the slide leaves the table as wide as it was, and the others make room
     (define fits? (or (<= more 0) (not slide-width) (<= right slide-width)))
     (define by (if fits? 1 (/ (total columns 'w) (total new-columns 'w))))
     (define sized (if fits? new-columns (map (lambda (c) (x-set-attr c 'w (whole (* by (or (number-in c 'w) 0))))) new-columns)))
     (grown (with-table frame table sized rows (turned-over turned)) 'cx (if fits? more 0))]))
(define (whole v) (number->string (inexact->exact (round v))))
(define (total lines key) (for/sum ([l (in-list lines)]) (or (number-in l key) 0)))
(define (turned-over cells) (if (null? cells) '() (apply map list cells)))

(define (with-table frame table columns rows cells)
  (define its (for/list ([r (in-list rows)] [cs (in-list cells)]) (struct-copy x r [kids (append cs (filter (lambda (k) (not (is? k "tc"))) (x-kids r)))])))
  (define-values (before after) (splitf-at (x-kids table) (lambda (k) (not (is? k "tr")))))
  (define grid (first-named table "tblGrid"))
  (define new-grid (struct-copy x grid [kids (append columns (filter (lambda (k) (not (is? k "gridCol"))) (x-kids grid)))]))
  (define new (struct-copy x table [kids (append (swap before grid new-grid) its (filter (lambda (k) (not (is? k "tr"))) after))]))
  (let in ([e frame] [names '("graphic" "graphicData" "tbl")])
    (define k (first-named e (car names)))
    (struct-copy x e [kids (swap (x-kids e) k (if (null? (cdr names)) new (in k (cdr names))))])))
(define (is? k name) (and (x? k) (string=? (local-name k) name)))
(define (grown frame key by)
  (define xfrm (first-named frame "xfrm"))
  (define ext (first-named xfrm "ext"))
  (define now (and ext (number-in ext key)))
  (if now
      (struct-copy x frame [kids (swap (x-kids frame) xfrm (struct-copy x xfrm [kids (swap (x-kids xfrm) ext (x-set-attr ext key (whole (max 0 (+ now by)))))]))])
      frame))

;; ---- lines, which are rows or columns ---------------------------------------------------------------

;; How a cell says over how many lines it goes, and that it is covered by one of a line before.
(struct way (span covered))
(define by-rows (way 'rowSpan 'vMerge))
(define by-columns (way 'gridSpan 'hMerge))
(define (span-of w c) (max 1 (or (number-in c (way-span w)) 1)))
(define (with-span w c n) (if (= n 1) (x-remove-attr c (way-span w)) (x-set-attr c (way-span w) (number->string n))))
(define (covered? w c) (true? (x-attr c (way-covered w))))

;; lines: the elements with their sizes; cells: of each line. -> both after the change
(define (lines-changed lines cells w at across what)
  (define end (min (length lines) (+ at (span-of w (list-ref (list-ref cells at) across)))))
  (case what
    [(before) (with-line lines cells w at at)]
    [(after) (with-line lines cells w end (sub1 end))]
    [else
     (when (= (- end at) (length lines)) (raise-user-error (format "This is the table\u2019s only ~a. Delete the table instead." (if (eq? w by-rows) "row" "column"))))
     (without-lines lines cells w at end)]))
;; The place of the cell that covers the one in this line, in the same place across.
(define (first-of w cells i j) (if (and (positive? i) (covered? w (cell cells i j))) (first-of w cells (sub1 i) j) i))
(define (cell cells i j) (list-ref (list-ref cells i) j))
(define (with-cell cells i j c) (list-set cells i (list-set (list-ref cells i) j c)))
(define (without-ids e) (struct-copy x e [kids (filter (lambda (k) (not (is? k "extLst"))) (x-kids e))]))

;; A new line there, that looks like this one.
(define (with-line lines cells w at like)
  (define-values (new grown)
    (for/fold ([new '()] [cells cells] #:result (values (reverse new) cells)) ([j (in-range (length (car cells)))])
      (define next (and (< at (length lines)) (cell cells at j)))
      (cond
        ;; in the middle of a merged one, which then goes over the new line too
        [(and next (covered? w next))
         (define i (first-of w cells at j))
         (define c (cell cells i j))
         (values (cons (emptied next) new) (if (> (span-of w c) 1) (with-cell cells i j (with-span w c (add1 (span-of w c)))) cells))]
        [else
         (define c (emptied (cell cells like j)))
         (values (cons (struct-copy x c [attrs (filter (lambda (a) (not (memq (car a) '(rowSpan gridSpan hMerge vMerge id)))) (x-attrs c))]) new) cells)])))
  (define (put all it) (append (take all at) (list it) (drop all at)))
  (values (put lines (without-ids (list-ref lines like))) (put grown new)))
;; The cell without its words, but as they looked.
(define (emptied c)
  (define body (first-named c "txBody"))
  (define plain (if body (struct-copy x c [kids (swap (x-kids c) body (without-elements (wordless body) (lambda (k) (member (local-name k) '("hlinkClick" "hlinkMouseOver")))))]) c))
  (without-ids plain))

;; One paragraph is left, and what is typed there looks as its first letters did.
(define (wordless body)
  (define look (for*/first ([e (in-list (named body "p"))] [r (in-list (x-elements e))] #:when (first-named r "rPr")) (first-named r "rPr")))
  (define left (body-with-words body ""))
  (define e (first-named left "p"))
  (if (and look e (not (first-named e "endParaRPr")))
      (struct-copy x left [kids (swap (x-kids left) e (struct-copy x e [kids (append (x-kids e) (list (x (beside look "endParaRPr") (x-attrs look) (x-kids look))))]))])
      left))

(define (without-lines lines cells w from to)
  (define kept
    (for*/fold ([all cells]) ([j (in-range (length (car cells)))])
      (define above (first-of w cells from j))
      (define shorter
        (if (< above from)
            (let ([c (cell cells above j)]) (with-cell all above j (with-span w c (max 1 (- (span-of w c) (max 0 (- (min to (+ above (span-of w c))) from)))))))
            all))
      ;; a merged one that began here and goes on after it begins there
      (define next (and (< to (length lines)) (first-of w cells to j)))
      (if (and next (<= from next) (< next to))
          (let ([c (cell cells next j)]) (with-cell shorter to j (with-span w c (max 1 (- (+ next (span-of w c)) to)))))
          shorter)))
  (define (left all) (append (take all from) (drop all to)))
  (values (left lines) (left kept)))
