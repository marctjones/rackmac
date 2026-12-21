#lang racket/base
;; Layout for the PDF renderer (design §4.3, mdlib-layout #401): a document becomes a flow of
;; boxes, one per block that prints, each made of rows -- the units a page may break between.
;; A paragraph's or heading's rows are its line boxes, a code block's are its source lines (a
;; line wrapped at the measure stays one row, so pagination never splits it), a table's are
;; its rows. Margins come from depth and kind: block quotes indent and carry a bar, list items
;; hang their marker in the indent, headings take space before and after, code blocks a
;; padded background. Inline content is shaped by measuring runs with `get-text-extent` on the
;; `dc<%>` passed in -- the only thing asked of it, so layout is pure over it and a test can
;; pass any object with that method -- breaking at spaces and soft breaks, always at hard
;; breaks, and inside a word only when the word alone is wider than the line. The tree, the
;; decoded values and the code lines' virtual indents are read; markup tokens never are.
;;
;; Fonts come from the caller, as `(font-for base bold? italic?)` with `base` one of 'body,
;; 'code and 'heading-1 .. 'heading-6 (the app maps its own faces and sizes; pdf.rkt has a
;; default). Image sizes too: `(image-size dest)` gives (width . height) in points or #f, and an
;; image without a size prints its description in italics. The library reads no files.
;;
;; Coordinates are points. A box's `x` and `width` are measured from the measure's left edge;
;; its rows' items are relative to the box's left edge and the row's top. Raw HTML (inline and
;; blocks), reference definitions and front matter do not print.
(require racket/class racket/list racket/string "ast.rkt" "inlines.rkt")
(provide layout-document
         (struct-out layout-style) default-layout-style
         (struct-out lbox) (struct-out lrow) (struct-out glyph) (struct-out picture)
         (struct-out rule) (struct-out checkbox) (struct-out quote-bar))

;; --- the flow ---------------------------------------------------------------------------------

;; kind: 'paragraph 'heading 'code 'rule 'table. node: the block it came from. decorations:
;; quote-bars (x from the measure's left edge) for the quotes it sits in.
(struct lbox (kind node x width space-before space-after rows decorations) #:transparent)
;; items: glyphs, pictures, rules and checkboxes, relative to the box's left edge and the row's
;; top; x may be negative for a list marker, which hangs in the indent.
(struct lrow (height items) #:transparent)
;; One measured run of text: y is its top within the row (baselines align), ascent its
;; distance from top to baseline, roles what styles it ('link 'strike 'code 'tag 'date
;; 'keyword 'marker), node-start the source offset of the inline node it came from.
(struct glyph (x y width ascent text font roles node-start) #:transparent)
(struct picture (x y width height dest) #:transparent)
;; A line from (x0, y0) to (x1, y1); kind: 'hr or 'grid (a table's lines).
(struct rule (x0 y0 x1 y1 kind) #:transparent)
;; A task item's marker: state 'open 'in-progress 'done or 'cancelled, a square of `size`.
(struct checkbox (x y size state) #:transparent)
(struct quote-bar (x) #:transparent)

;; Spacing, in points.
(struct layout-style (paragraph-after heading-before heading-after tight-item-after
                      quote-indent quote-bar list-indent marker-gap code-padding code-after
                      cell-padding rule-height)
  #:transparent)
(define default-layout-style (layout-style 6 12 4 2 18 6 22 6 6 8 4 12))

;; --- measuring --------------------------------------------------------------------------------

;; Widths and metrics per (font, string), cached for one layout: words repeat.
(define (make-measurer dc)
  (define cache (make-hash))
  (lambda (s font)
    (define k (cons font s))
    (or (hash-ref cache k #f)
        ;; combine? #t: kerning and ligatures, as pdf.rkt draws
        (let-values ([(w h d a) (send dc get-text-extent s font #t)])
          (define m (vector (exact->inexact w) (exact->inexact h) (exact->inexact d)))
          (hash-set! cache k m)
          m))))

;; --- inline content -> atoms ----------------------------------------------------------------
;; An atom is a piece of text in one font (no spaces in it), a picture, 'space or 'hard.

(struct piece (text font roles node-start) #:transparent)
(struct pic (width height dest node-start) #:transparent)

(define (inline-atoms xs base font-for image-size #:bold? [bold0? #f])
  (define out '())
  (define (emit! a) (set! out (cons a out)))
  (define (text! s font roles start)
    ;; words at whitespace; a run of whitespace is one space
    (let loop ([i 0] [from 0] [in-space? #f])
      (cond
        [(= i (string-length s))
         (unless (= from i) (emit! (piece (substring s from i) font roles start)))]
        [(memv (string-ref s i) '(#\space #\tab #\newline #\return))
         (unless (= from i) (emit! (piece (substring s from i) font roles start)))
         (unless in-space? (emit! 'space))
         (loop (add1 i) (add1 i) #t)]
        [else (loop (add1 i) from #f)])))
  (define (walk xs bold? italic? roles)
    (define (font) (font-for base bold? italic?))
    (for ([x (in-list xs)])
      (define start (inline-start x))
      (cond
        [(text? x) (text! (text-value x) (font) roles start)]
        [(soft-break? x) (emit! 'space)]
        [(hard-break? x) (emit! 'hard)]
        [(emph? x) (walk (emph-children x) bold? #t roles)]
        [(strong? x) (walk (strong-children x) #t italic? roles)]
        [(strike? x) (walk (strike-children x) bold? italic? (cons 'strike roles))]
        [(code-span? x) (text! (code-span-value x) (font-for 'code #f #f) (cons 'code roles) start)]
        [(link? x) (walk (link-children x) bold? italic? (cons 'link roles))]
        [(image? x)
         (define size (image-size (image-dest x)))
         (if (and size (> (car size) 0) (> (cdr size) 0))
             (emit! (pic (exact->inexact (car size)) (exact->inexact (cdr size)) (image-dest x) start))
             (walk (image-children x) bold? #t roles))]
        [(wiki-link? x)
         (text! (or (wiki-link-alias x)
                    (if (wiki-link-heading x) (string-append (wiki-link-target x) "#" (wiki-link-heading x)) (wiki-link-target x)))
                (font) (cons 'link roles) start)]
        [(tag? x) (text! (string-append "#" (tag-name x)) (font) (cons 'tag roles) start)]
        [(date-ref? x)
         (text! (if (date-ref-keyword x) (string-append (date-ref-keyword x) " " (date-ref-date x)) (date-ref-date x))
                (font) (cons 'date roles) start)]
        [(state-keyword? x) (text! (state-keyword-keyword x) (font-for base #t italic?) (cons 'keyword roles) start)]
        [else (void)]))) ; raw HTML does not print
  (walk xs bold0? #f '())
  (reverse out))

;; Atoms -> words: (listof (listof piece-or-pic)), with 'hard kept as a separator, spaces
;; dropped (a word boundary is where they were).
(define (atoms->words atoms)
  (let loop ([as atoms] [cur '()] [acc '()])
    (define (flush acc) (if (null? cur) acc (cons (reverse cur) acc)))
    (cond
      [(null? as) (reverse (flush acc))]
      [(eq? (car as) 'space) (loop (cdr as) '() (flush acc))]
      [(eq? (car as) 'hard) (loop (cdr as) '() (cons 'hard (flush acc)))]
      [else (loop (cdr as) (cons (car as) cur) acc)])))

;; --- line breaking ----------------------------------------------------------------------------

;; A placed item before vertical alignment: x, width, ascent, descent and what to draw.
(struct placed (x width ascent descent thing) #:transparent)

;; Lines of `words` (from atoms->words) within `width`. Returns a list of lines, each a list of
;; placed items (x from the line's start). A word wider than the line is cut between characters.
(define (break-lines words width measure blank-font)
  (define (metrics p)
    (cond
      [(piece? p) (define m (measure (piece-text p) (piece-font p)))
                  (values (vector-ref m 0) (- (vector-ref m 1) (vector-ref m 2)) (vector-ref m 2))]
      [else (define-values (w h) (fit-picture p width)) (values w h 0.0)]))
  (define (space-width p) (if (piece? p) (vector-ref (measure " " (piece-font p)) 0) 0.0))
  (define lines '()) (define cur '()) (define x 0.0)
  (define (end-line!) (set! lines (cons (reverse cur) lines)) (set! cur '()) (set! x 0.0))
  (define (put! p w a d) (set! cur (cons (placed x w a d (if (pic? p) (struct-copy pic p [width w] [height a]) p)) cur))
                         (set! x (+ x w)))
  (define (word-width w) (for/sum ([p (in-list w)]) (let-values ([(pw a d) (metrics p)]) pw)))
  (define (place-word! w)
    (define ww (word-width w))
    (cond
      [(and (pair? cur) (<= (+ x (space-width (placed-thing (car cur))) ww) width))
       (set! x (+ x (space-width (placed-thing (car cur)))))
       (for ([p (in-list w)]) (let-values ([(pw a d) (metrics p)]) (put! p pw a d)))]
      [(<= ww width)
       (when (pair? cur) (end-line!))
       (for ([p (in-list w)]) (let-values ([(pw a d) (metrics p)]) (put! p pw a d)))]
      [else
       ;; too wide for any line: start a line and cut the pieces where they run out
       (when (pair? cur) (end-line!))
       (for ([p (in-list w)])
         (cond
           [(pic? p) (when (and (pair? cur) (> (+ x width) width)) (end-line!))
                     (let-values ([(pw a d) (metrics p)]) (when (> (+ x pw) width) (end-line!)) (put! p pw a d))]
           [else
            (let cut ([s (piece-text p)])
              (unless (string=? s "")
                (define n (fitting-prefix s (piece-font p) (- width x) measure))
                (cond
                  [(and (= n 0) (pair? cur)) (end-line!) (cut s)]
                  [else
                   (define k (max n 1)) ; a single character always goes somewhere
                   (define part (struct-copy piece p [text (substring s 0 k)]))
                   (let-values ([(pw a d) (metrics part)]) (put! part pw a d))
                   (when (< k (string-length s)) (end-line!) (cut (substring s k)))])))]))]))
  (for ([w (in-list words)])
    (if (eq? w 'hard) (end-line!) (place-word! w)))
  (end-line!)
  (reverse lines))

;; The longest prefix of `s` (in characters) that fits in `avail`.
(define (fitting-prefix s font avail measure)
  (let loop ([lo 0] [hi (string-length s)])
    (if (>= lo hi)
        lo
        (let ([mid (quotient (+ lo hi 1) 2)])
          (if (<= (vector-ref (measure (substring s 0 mid) font) 0) avail) (loop mid hi) (loop lo (sub1 mid)))))))

;; A picture scaled to fit the line's width.
(define (fit-picture p width)
  (if (<= (pic-width p) width)
      (values (pic-width p) (pic-height p))
      (values width (* (pic-height p) (/ width (pic-width p))))))

;; Lines -> rows: baselines aligned on the tallest ascent; `align` shifts each line within
;; `width` (0 left, 1/2 center, 1 right); `blank-font` sizes an empty line.
(define (lines->rows lines measure blank-font #:width [width 0] #:align [align 0] #:dx [dx 0.0])
  (define blank (measure "X" blank-font))
  (for/list ([line (in-list lines)])
    (cond
      [(null? line) (lrow (vector-ref blank 1) '())]
      [else
       (define asc (apply max (map placed-ascent line)))
       (define desc (apply max (map placed-descent line)))
       (define line-w (let ([l (last line)]) (+ (placed-x l) (placed-width l))))
       (define shift (+ dx (* align (max 0.0 (- width line-w)))))
       (lrow (+ asc desc)
             (for/list ([p (in-list line)])
               (define t (placed-thing p))
               (if (pic? t)
                   (picture (+ shift (placed-x p)) (- asc (placed-ascent p)) (placed-width p) (placed-ascent p) (pic-dest t))
                   (glyph (+ shift (placed-x p)) (- asc (placed-ascent p)) (placed-width p) (placed-ascent p)
                          (piece-text t) (piece-font t) (piece-roles t) (piece-node-start t)))))])))

;; --- blocks -----------------------------------------------------------------------------------

(define (layout-document doc dc #:width measure-width #:fonts font-for
                         #:image-size [image-size (lambda (dest) #f)]
                         #:style [st default-layout-style])
  (define measure (make-measurer dc))
  (define source (document-text doc))
  (define body-font (font-for 'body #f #f))
  (define code-font (font-for 'code #f #f))
  (define boxes '())
  (define (emit! b) (set! boxes (cons b boxes)))

  (define (inline-rows xs base width #:bold? [bold? #f])
    (define words (atoms->words (inline-atoms xs base font-for image-size #:bold? bold?)))
    (lines->rows (break-lines words width measure (font-for base bold? #f)) measure (font-for base bold? #f)))

  ;; `x`/`width`: the region; `bars`: quote bars so far; `marker`: a pending list marker (a
  ;; procedure from the first row's height to items) for the first box made here; `tight?`:
  ;; inside a tight list item. Returns whether a box was made (and so the marker placed).
  (define (blocks! bs x width bars marker tight?)
    (for/fold ([marker marker] [made? #f] #:result made?) ([b (in-list bs)])
      (define m (block! b x width bars marker tight?))
      (values (if m #f marker) (or made? m))))

  (define (with-marker rows marker)
    (if (and marker (pair? rows))
        (cons (struct-copy lrow (car rows) [items (append (marker (car rows)) (lrow-items (car rows)))]) (cdr rows))
        rows))

  (define (block! b x width bars marker tight?)
    (define after (if tight? (layout-style-tight-item-after st) (layout-style-paragraph-after st)))
    (cond
      [(paragraph? b)
       (define rows (inline-rows (cell-inlines (paragraph-inlines b)) 'body width))
       (emit! (lbox 'paragraph b x width 0 after (with-marker rows marker) bars))
       #t]
      [(heading? b)
       (define base (vector-ref #(#f heading-1 heading-2 heading-3 heading-4 heading-5 heading-6) (heading-level b)))
       (define rows (inline-rows (cell-inlines (heading-inlines b)) base width))
       (emit! (lbox 'heading b x width (layout-style-heading-before st) (layout-style-heading-after st)
                    (with-marker (if (null? rows) (list (lrow (vector-ref (measure "X" (font-for base #f #f)) 1) '())) rows) marker)
                    bars))
       #t]
      [(code-block? b)
       (define pad (layout-style-code-padding st))
       (define inner (max 1.0 (- width (* 2 pad))))
       (define rows
         (for/list ([l (in-list (let ([ls (code-block-lines b)]) (if (null? ls) (list #f) ls)))])
           (define text (if l (expand-tabs (string-append (make-string (third l) #\space)
                                                          (substring source (first l) (second l))))
                            ""))
           (define visual (wrap-chars text code-font inner measure))
           (define m (measure "X" code-font))
           (define lh (vector-ref m 1)) (define asc (- lh (vector-ref m 2)))
           (lrow (* lh (length visual))
                 (for/list ([v (in-list visual)] [k (in-naturals)] #:unless (string=? v ""))
                   (glyph pad (* k lh) (vector-ref (measure v code-font) 0) asc v code-font '(code) (block-start b))))))
       (emit! (lbox 'code b x width pad (max after (layout-style-code-after st)) (with-marker rows marker) bars))
       #t]
      [(thematic-break? b)
       (define h (layout-style-rule-height st))
       (emit! (lbox 'rule b x width 0 after
                    (with-marker (list (lrow h (list (rule 0.0 (/ h 2) width (/ h 2) 'hr)))) marker) bars))
       #t]
      [(block-quote? b)
       (define indent (layout-style-quote-indent st))
       (define bars* (append bars (list (quote-bar (+ x (layout-style-quote-bar st))))))
       (blocks! (block-quote-children b) (+ x indent) (max 1.0 (- width indent)) bars* marker #f)]
      [(list-block? b)
       (define labels
         (for/list ([k (in-range (length (list-block-children b)))])
           (if (list-block-ordered? b)
               (format "~a~a" (+ (or (list-block-start-number b) 1) k) (list-block-delimiter b))
               (vector-ref #("•" "◦" "▪") (modulo (list-depth-of b) 3)))))
       ;; the indent holds the widest marker (`123456789.` is wider than the usual indent)
       (define indent
         (min width (max (layout-style-list-indent st)
                         (+ (layout-style-marker-gap st)
                            (apply max 0.0 (for/list ([l (in-list labels)]) (vector-ref (measure l body-font) 0)))))))
       (define outer marker) ; an enclosing item's marker, when this list opens that item
       (for ([item (in-list (list-block-children b))] [label (in-list labels)] [k (in-naturals)])
         (define (own-marker row)
           (define task (list-item-task item))
           (cond
             [task
              (define m (measure "X" body-font))
              (define size (* 0.75 (- (vector-ref m 1) (vector-ref m 2))))
              (list (checkbox (- (+ size (layout-style-marker-gap st))) (max 0.0 (- (row-baseline row) size)) size task))]
             [else
              (define m (measure label body-font))
              (define asc (- (vector-ref m 1) (vector-ref m 2)))
              (list (glyph (- (+ (vector-ref m 0) (layout-style-marker-gap st))) (max 0.0 (- (row-baseline row) asc))
                           (vector-ref m 0) asc label body-font '(marker) (block-start item)))]))
         ;; the first item's row also carries the enclosing item's marker, one indent out
         (define marker
           (if (and outer (= k 0))
               (lambda (row) (append (map (lambda (it) (shift-item it (- indent) 0.0)) (outer row)) (own-marker row)))
               own-marker))
         (define cx (+ x indent)) (define cw (max 1.0 (- width indent)))
         (define used? (blocks! (list-item-children item) cx cw bars marker (list-block-tight? b)))
         (unless used? ; an empty item still shows its marker
           (define m (measure "X" body-font))
           (emit! (lbox 'paragraph item cx cw 0 (if (list-block-tight? b) (layout-style-tight-item-after st)
                                                     (layout-style-paragraph-after st))
                        (with-marker (list (lrow (vector-ref m 1) '())) marker) bars))))
       (pair? (list-block-children b))]
      [(table? b)
       (emit! (table-box b x width bars marker))
       #t]
      [else #f])) ; HTML blocks, reference definitions, front matter

  ;; The baseline of a row: the largest top-to-baseline distance among its glyphs.
  (define (row-baseline row)
    (define gs (filter glyph? (lrow-items row)))
    (if (null? gs)
        (- (vector-ref (measure "X" body-font) 1) (vector-ref (measure "X" body-font) 2))
        (apply max (map (lambda (g) (+ (glyph-y g) (glyph-ascent g))) gs))))

  ;; Columns as wide as their widest cell's single line, scaled down together when the table
  ;; would be wider than the measure; cells wrap within their column.
  (define (table-box b x width bars marker)
    (define pad (layout-style-cell-padding st))
    (define rows (cons (table-head b) (table-rows b)))
    (define ncols (length (table-alignments b)))
    (define (cell-atoms c head?) (inline-atoms (cell-inlines (table-cell-inlines c)) 'body font-for image-size #:bold? head?))
    (define (natural c head?)
      (define line (car (break-lines (atoms->words (filter (lambda (a) (not (eq? a 'hard))) (cell-atoms c head?)))
                                     +inf.0 measure body-font)))
      (+ (* 2 pad) (if (null? line) 0.0 (let ([l (last line)]) (+ (placed-x l) (placed-width l))))))
    (define naturals
      (for/list ([i (in-range ncols)])
        (for/fold ([m (* 2 pad)]) ([r (in-list rows)] [ri (in-naturals)])
          (if (< i (length r)) (max m (natural (list-ref r i) (= ri 0))) m))))
    (define total (apply + naturals))
    (define widths (if (<= total width) naturals (map (lambda (w) (* w (/ width total))) naturals)))
    (define xs (for/fold ([acc '(0.0)] #:result (reverse acc)) ([w (in-list widths)]) (cons (+ (car acc) w) acc)))
    (define table-w (last xs))
    (define lrows
      (for/list ([r (in-list rows)] [ri (in-naturals)])
        (define cells
          (for/list ([c (in-list r)] [i (in-naturals)] #:when (< i ncols))
            (define inner (max 1.0 (- (list-ref widths i) (* 2 pad))))
            (define align (case (list-ref (table-alignments b) i) [(center) 1/2] [(right) 1] [else 0]))
            (lines->rows (break-lines (atoms->words (cell-atoms c (= ri 0))) inner measure body-font)
                         measure body-font #:width inner #:align align)))
        (define h (+ (* 2 pad) (apply max 0.0 (for/list ([cr (in-list cells)]) (for/sum ([row (in-list cr)]) (lrow-height row))))))
        (define items
          (append
           (for*/list ([(cr i) (in-indexed cells)]
                       [row+y (in-list (for/fold ([acc '()] [y pad] #:result (reverse acc)) ([row (in-list cr)])
                                         (values (cons (cons row y) acc) (+ y (lrow-height row)))))]
                       [it (in-list (lrow-items (car row+y)))])
             (shift-item it (+ (list-ref xs i) pad) (cdr row+y)))
           (list (rule 0.0 0.0 table-w 0.0 'grid))
           (if (= ri (sub1 (length rows))) (list (rule 0.0 h table-w h 'grid)) '())
           (for/list ([cx (in-list xs)]) (rule cx 0.0 cx h 'grid))))
        (lrow h items)))
    (lbox 'table b x width 0 (layout-style-paragraph-after st) (with-marker lrows marker) bars))

  (define list-depths (make-hasheq))
  (define (list-depth-of b) (hash-ref list-depths b 0))
  ;; nesting depth of every list, for the bullet shape
  (let walk ([bs (document-children doc)] [d 0])
    (for ([b (in-list bs)])
      (cond [(list-block? b) (hash-set! list-depths b d)
                             (for ([i (in-list (list-block-children b))]) (walk (list-item-children i) (add1 d)))]
            [(block-quote? b) (walk (block-quote-children b) d)])))

  (blocks! (document-children doc) 0.0 (exact->inexact measure-width) '() #f #f)
  (reverse boxes))

(define (in-indexed xs) (in-parallel (in-list xs) (in-naturals)))

(define (shift-item it dx dy)
  (cond
    [(glyph? it) (struct-copy glyph it [x (+ dx (glyph-x it))] [y (+ dy (glyph-y it))])]
    [(picture? it) (struct-copy picture it [x (+ dx (picture-x it))] [y (+ dy (picture-y it))])]
    [(rule? it) (struct-copy rule it [x0 (+ dx (rule-x0 it))] [x1 (+ dx (rule-x1 it))] [y0 (+ dy (rule-y0 it))] [y1 (+ dy (rule-y1 it))])]
    [(checkbox? it) (struct-copy checkbox it [x (+ dx (checkbox-x it))] [y (+ dy (checkbox-y it))])]
    [else it]))

;; Tabs to the next multiple of four columns (a dc draws a tab as nothing useful).
(define (expand-tabs s)
  (if (not (for/or ([c (in-string s)]) (eqv? c #\tab)))
      s
      (let ([out (open-output-string)])
        (for/fold ([col 0]) ([c (in-string s)])
          (cond [(eqv? c #\tab) (define n (- 4 (modulo col 4))) (write-string (make-string n #\space) out) (+ col n)]
                [else (write-char c out) (add1 col)]))
        (get-output-string out))))

;; A code line cut into visual lines no wider than `width` (at least one character each).
(define (wrap-chars s font width measure)
  (if (or (string=? s "") (<= (vector-ref (measure s font) 0) width))
      (list s)
      (let loop ([s s] [acc '()])
        (if (string=? s "")
            (reverse acc)
            (let ([n (max 1 (fitting-prefix s font width measure))])
              (loop (substring s n) (cons (substring s 0 n) acc)))))))
