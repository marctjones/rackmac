#lang racket/base
;; The drawings of a .docx document as plain data, for whoever draws them: DrawingML's shapes, groups and canvases (ECMA-376, part 1, 20.1 and
;; Microsoft's wordprocessingShape), and VML, which Word wrote before 2010 and still writes for older programs (ECMA-376, part 4, 19). Nothing is drawn or
;; worked out about outlines here. What a file has wrong is taken for what is not there.
(require racket/contract/base racket/list racket/promise racket/string racket/vector
         "drawing-colors.rkt" "model.rkt" (only-in "office-file.rkt" first-named local-name true?) "package.rkt" "shape-names.rkt" "xml.rkt")
(define form/c (or/c (list/c 'named string? (or/c #f x?)) (list/c 'own x?) (list/c 'steps list?)))
(provide
 (contract-out
  ;; Lengths are in points. floats?: whether it has a place of its own on the page, and does not stand in its line. shapes: from the back to the front.
  [struct drawing ([width real?] [height real?] [floats? boolean?] [shapes (listof (or/c shape? shape-group?))])]
  ;; Where it is, before it is turned clockwise by so many degrees and mirrored. In a group these are lengths of the group's own.
  [struct spot ([x real?] [y real?] [w real?] [h real?] [degrees real?] [flip-h? boolean?] [flip-v? boolean?])]
  ;; form: the name of one of DrawingML's shapes and the avLst that moves its corners, a custGeom, or steps as rackmac-slides/outline.rkt has them, in parts of the box.
  ;; fill: as fill-in gives one, but for a picture, or #f. line: (vector width colour dash head? tail?) or #f. body: its words, or #f. picture: #f or (list bytes crop).
  [struct shape ([spot spot?] [form form/c] [fill any/c] [line (or/c #f vector?)] [body (or/c #f body?)] [picture (or/c #f (list/c bytes? (or/c #f list?)))])]
  ;; words: its text and that one's settings, as rackmac-docx/text.rkt has them. insets: left, top, right, bottom. turn: how far its words are turned in it. fits?: whether they are as large as the box has room for.
  [struct body ([words (cons/c string? list?)] [insets (list/c real? real? real? real?)] [anchor (or/c 'top 'middle 'bottom)] [turn (or/c 0 90 270)] [fits? boolean?])]
  ;; room: the corner and the size that its shapes are measured in, (list x y w h).
  [struct shape-group ([spot spot?] [room (list/c real? real? real? real?)] [shapes list?])]
  ;; What gives the drawing of a w:drawing, w:pict, w:object or mc:AlternateContent of this document; #f when nothing in it can be drawn. words-of: the text and the
  ;; settings of blocks of the document.
  [drawings-of (-> docx? (-> list? (cons/c string? list?)) (-> x? (or/c #f drawing?)))]
  ;; A drawing as lists, vectors, strings, bytes, numbers and symbols that cannot change, as a property of a text has to be; and back.
  [drawing->data (-> drawing? any/c)]
  [data->drawing (-> any/c drawing?)]))

(struct drawing (width height floats? shapes) #:transparent)
(struct spot (x y w h degrees flip-h? flip-v?) #:transparent)
(struct shape (spot form fill line body picture) #:transparent)
(struct body (words insets anchor turn fits?) #:transparent)
(struct shape-group (spot room shapes) #:transparent)

(define most-shapes 5000)        ; of one drawing
(define deepest 30)              ; groups in groups, and drawings in the words of drawings
(define depth (make-parameter 0))

(define (drawings-of d text-of)
  (define relations (for/hash ([r (in-list (part-rels (docx-pkg d) (docx-main d)))] #:when (and (rel-target r) (not (equal? (rel-mode r) "External"))))
                      (values (rel-id r) (cons (or (rel-type r) "") (resolve-target (docx-main d) (rel-target r))))))
  ;; worked out for the first drawing, as most documents have none
  (define colors
    (delay
      (let* ([theme (for/first ([r (in-hash-values relations)] #:when (string-suffix? (car r) "/theme")) (cdr r))] [bytes (and theme (package-ref (docx-pkg d) theme))])
        (palette (read-theme (and bytes (xdoc-root (bytes->xdoc bytes)))) (read-color-map #f) #f))))
  ;; one copy of a picture, however often it is shown
  (define pictures (make-hash))
  (define (bytes-of id)
    (define r (hash-ref relations (or id "") #f))
    (and r (hash-ref! pictures (cdr r) (lambda () (let ([b (package-ref (docx-pkg d) (cdr r))]) (and b (bytes->immutable-bytes b)))))))
  (define (words-of content)
    (and (< (depth) deepest)
         (parameterize ([depth (add1 (depth))])
           (define blocks (filter (lambda (b) (or (para? b) (tbl? b))) (read-story-blocks (opened (x-kids content)) "box:")))
           (and (pair? blocks) (text-of blocks)))))
  (lambda (e)
    (define left most-shapes)
    (define (counted e read) (set! left (sub1 left)) (if (negative? left) '() (read e)))
    (define its
      (let look ([e e])
        (case (local-name e)
          [("AlternateContent") (for*/or ([k (in-list (x-elements e))] #:when (member (local-name k) '("Choice" "Fallback")) [k (in-list (x-elements k))]) (look k))]
          [("drawing") (read-drawingml e (force colors) bytes-of words-of counted)]
          [("pict" "object") (read-vml e bytes-of words-of counted)]
          [else #f])))
    (and its (pair? (drawing-shapes its)) its)))

(define makers
  (hasheq 'struct:drawing drawing 'struct:spot spot 'struct:shape shape 'struct:body body 'struct:shape-group shape-group 'struct:x x))
(define (drawing->data v)
  (cond [(pair? v) (cons (drawing->data (car v)) (drawing->data (cdr v)))]
        [(string? v) (string->immutable-string v)]
        [(bytes? v) (bytes->immutable-bytes v)]
        [(or (vector? v) (struct? v)) (vector->immutable-vector (vector-map drawing->data (if (vector? v) v (struct->vector v))))]
        [(hash? v) (for/hash ([(k v) (in-hash v)]) (values (drawing->data k) (drawing->data v)))]
        [else v]))
(define (data->drawing v)
  (cond [(pair? v) (cons (data->drawing (car v)) (data->drawing (cdr v)))]
        [(vector? v)
         (define maker (and (positive? (vector-length v)) (hash-ref makers (vector-ref v 0) #f)))
         (define all (map data->drawing (vector->list v)))
         (if maker (apply maker (cdr all)) (list->vector all))]
        [else v]))

;; What stands in content controls is text like any other here.
(define (opened kids)
  (append* (for/list ([k (in-list kids)]) (if (and (x? k) (eq? (x-name k) 'w:sdt)) (let ([c (x-kid k 'w:sdtContent)]) (if c (opened (x-kids c)) '())) (list k)))))
(define (child e . names) (for/fold ([e e]) ([n (in-list names)]) (first-named e n)))

;; ---- DrawingML --------------------------------------------------------------------------------------

(define (read-drawingml e p bytes-of words-of counted)
  (define frame (for/first ([k (in-list (x-elements e))] #:when (member (local-name k) '("inline" "anchor"))) k))
  (define size (child frame "extent"))
  (define data (child frame "graphic" "graphicData"))
  (define-values (w h) (values (or (emu size 'cx) 0) (or (emu size 'cy) 0)))
  (define (spot-in xfrm)
    (define-values (off ext) (values (child xfrm "off") (child xfrm "ext")))
    (spot (or (emu off 'x) 0) (or (emu off 'y) 0) (max 0 (or (emu ext 'cx) 0)) (max 0 (or (emu ext 'cy) 0))
          (/ (or (number-in xfrm 'rot) 0) 60000.0) (true? (and xfrm (x-attr xfrm 'flipH))) (true? (and xfrm (x-attr xfrm 'flipV)))))
  (define (all-of e) (append-map (lambda (k) (counted k read-one)) (x-elements e)))
  (define (read-one e)
    (case (local-name e)
      [("wsp") (list (read-shape e))]
      [("wgp" "grpSp")
       (define xfrm (child e "grpSpPr" "xfrm"))
       (define its (spot-in xfrm))
       (define-values (off ext) (values (child xfrm "chOff") (child xfrm "chExt")))
       (list (shape-group its (list (or (emu off 'x) 0) (or (emu off 'y) 0) (or (emu ext 'cx) (spot-w its)) (or (emu ext 'cy) (spot-h its))) (all-of e)))]
      [("wpc") (list (shape-group (spot 0 0 w h 0 #f #f) (list 0 0 w h) (all-of e)))]
      [("pic")
       (define fill (child e "blipFill"))
       (define bytes (bytes-of (let ([b (child fill "blip")]) (and b (x-attr b 'r:embed)))))
       (define look (fill-in e p))
       (if bytes
           (list (shape (spot-in (child e "spPr" "xfrm")) '(named "rect" #f) #f (plain-line (child e "spPr" "ln") #f) #f (list bytes (and (pair? look) (eq? (car look) 'picture) (third look)))))
           '())]
      [else '()]))
  (define (plain-line own ref)
    (define lines (filter values (list (line-of own p) (themed-line ref p))))
    (define (part i) (for/or ([l (in-list lines)]) (vector-ref l i)))
    (define color (plain-color (part 1)))
    (and color (vector (max 0.25 (or (part 0) 0.75)) color (or (part 2) 'solid) (and (part 3) #t) (and (part 4) #t))))
  (define (read-shape e)
    (define look (child e "spPr"))
    (define style (child e "style"))
    (define form (or (child look "custGeom") (child look "prstGeom")))
    (define fill (or (fill-in look p) (themed-fill (child style "fillRef") p)))
    (define content (child e "txbx" "txbxContent"))
    (define words (and content (words-of content)))
    (define room (child e "bodyPr"))
    (define (inset key usual) (or (emu room key) usual))
    (shape (spot-in (child look "xfrm"))
           (cond [(not form) '(named "rect" #f)] [(string=? (local-name form) "custGeom") (list 'own form)] [else (list 'named (x-attr form 'prst "rect") (child form "avLst"))])
           (and (or (string? fill) (and (pair? fill) (memq (car fill) '(linear radial)))) fill)
           (plain-line (child look "ln") (child style "lnRef"))
           (and words (body words (list (inset 'lIns 7.2) (inset 'tIns 3.6) (inset 'rIns 7.2) (inset 'bIns 3.6))
                            (case (and room (x-attr room 'anchor)) [("ctr") 'middle] [("b") 'bottom] [else 'top])
                            (case (and room (x-attr room 'vert)) [("vert" "eaVert") 90] [("vert270") 270] [else 0]) #f))
           #f))
  ;; what is alone fills the drawing, wherever it says that it is
  (define (placed s)
    (define its (if (shape? s) (shape-spot s) (shape-group-spot s)))
    (define at (struct-copy spot its [x (/ (- w (spot-w its)) 2)] [y (/ (- h (spot-h its)) 2)]))
    (if (shape? s) (struct-copy shape s [spot at]) (struct-copy shape-group s [spot at])))
  (and data (drawing w h (string=? (local-name frame) "anchor") (map placed (all-of data)))))
(define (plain-color fill)
  (cond [(string? fill) fill] [(not (pair? fill)) #f] [(eq? (car fill) 'linear) (cdar (third fill))] [(eq? (car fill) 'radial) (cdar (second fill))] [else #f]))

;; ---- VML --------------------------------------------------------------------------------------------

(define (style-of e)
  (for*/hash ([one (in-list (string-split (or (x-attr e 'style) "") ";"))] [m (in-value (regexp-match #px"^\\s*([A-Za-z-]+)\\s*:\\s*(.*?)\\s*$" one))] #:when m)
    (values (string-downcase (second m)) (third m))))
;; alone: what a number without a unit is, in points; of a group's own lengths, 1.
(define (vml-length s alone)
  (define m (and s (regexp-match #px"^\\s*([-+]?[0-9]{0,9}(?:[.][0-9]{1,9})?)\\s*([a-z]*)\\s*$" s)))
  (define n (and m (string->number (string-trim (second m) "+" #:right? #f) 10)))
  (and n (* n (case (third m) [("") alone] [("pt") 1] [("in") 72] [("cm") (/ 72 2.54)] [("mm") (/ 72 25.4)] [("pc") 12] [("px") 3/4] [("emu") 1/12700] [else alone]))))
(define (vml-pair s usual)
  (define ns (and s (map (lambda (n) (vml-length n 1)) (string-split s "," #:trim? #f))))
  (if (and ns (= (length ns) 2)) (map (lambda (n u) (or n u)) ns usual) usual))
(define (yes? s usual) (cond [(not s) usual] [else (and (member (string-downcase s) '("t" "true" "1" "on")) #t)]))
;; Such as "#ff0000", "#f00", "red" and "#ff0000 [1234]"; #f for one of the system's and for one that is worked out from another.
(define (vml-color s)
  (define its (and s (string-downcase (first (append (string-split s) '(""))))))
  (cond [(not its) #f]
        [(regexp-match? #px"^#[0-9a-f]{6}$" its) its]
        [(regexp-match #px"^#([0-9a-f])([0-9a-f])([0-9a-f])$" its) => (lambda (m) (string-append "#" (string-append* (for/list ([c (in-list (rest m))]) (string-append c c)))))]
        [(member its '("window" "windowtext" "")) (if (equal? its "window") "#ffffff" (and (equal? its "windowtext") "#000000"))]
        [(regexp-match? #px"^[a-z]+$" its) (color-in (x 'a:solidFill '() (list (x 'a:prstClr (list (cons 'val its)) '()))) (palette (read-theme #f) (read-color-map #f) #f))]
        [else #f]))
(define (vml-degrees s)
  (define m (and s (regexp-match #px"^\\s*(-?[0-9]{1,9}(?:[.][0-9]{1,9})?)(fd)?" s)))
  (if m (let ([n (string->number (second m) 10)]) (if (third m) (/ n 65536.0) n)) 0))

(define (read-vml e bytes-of words-of counted)
  (define types (for/hash ([t (in-list (all-below e "shapetype"))]) (values (string-append "#" (or (x-attr t 'id) "")) t)))
  (define tops (filter (lambda (k) (member (local-name k) vml-shapes)) (x-elements e)))
  (define its (if (null? tops) #f (first tops)))
  (cond
    [(not its) #f]
    [else
     (define made (counted its (lambda (k) (read-one k #f types bytes-of words-of counted))))
     (define at (and (pair? made) (let ([s (first made)]) (if (shape? s) (shape-spot s) (shape-group-spot s)))))
     (define style (style-of its))
     (and at
          (let ([home (struct-copy spot at [x 0] [y 0])] [s (first made)])
            (drawing (spot-w at) (spot-h at) (equal? (hash-ref style "position" #f) "absolute")
                     (list (if (shape? s) (struct-copy shape s [spot home]) (struct-copy shape-group s [spot home]))))))]))
(define vml-shapes '("shape" "rect" "roundrect" "oval" "line" "polyline" "group" "image"))
(define (all-below e name) (append (if (string=? (local-name e) name) (list e) '()) (append-map (lambda (k) (all-below k name)) (x-elements e))))

(define (read-one e in-group? types bytes-of words-of counted)
  (define style (style-of e))
  (define alone (if in-group? 1 3/4))
  (define (long . names) (or (for/or ([n (in-list names)]) (vml-length (hash-ref style n #f) alone)) 0))
  (define flip (hash-ref style "flip" ""))
  (define-values (flip-h? flip-v?) (values (regexp-match? #rx"x" flip) (regexp-match? #rx"y" flip)))
  (define boxed (spot (long "left" "margin-left") (long "top" "margin-top") (max 0 (long "width")) (max 0 (long "height")) (vml-degrees (hash-ref style "rotation" #f)) flip-h? flip-v?))
  (define kind (local-name e))
  (cond
    [(equal? (hash-ref style "visibility" #f) "hidden") '()]
    [(not (member kind vml-shapes)) '()]
    [(string=? kind "group")
     (define at (vml-pair (x-attr e 'coordorigin) '(0 0)))
     (define size (vml-pair (x-attr e 'coordsize) '(1000 1000)))
     (list (shape-group boxed (append at size) (append-map (lambda (k) (counted k (lambda (k) (read-one k #t types bytes-of words-of counted)))) (x-elements e))))]
    [else
     (define type (or (x-attr e 'type) ""))
     (define definition (hash-ref types type #f))
     (define number (let ([m (regexp-match #px"_t([0-9]{1,4})$" type)]) (and m (string->number (second m)))))
     (define (said key) (or (x-attr e key) (and definition (x-attr definition key))))
     (define picture (let* ([data (child e "imagedata")] [bytes (and data (bytes-of (x-attr data 'r:id)))]) (and bytes (list bytes #f))))
     (define frame? (or (eqv? number 75) picture (string=? kind "image")))      ; the kind of shape that a picture is in has no look of its own
     (define art (let ([t (child e "textpath")]) (and t (x-attr t 'string))))
     (define-values (ends form)
       (case kind
         [("line")
          (define-values (from to) (values (points-of (or (x-attr e 'from) "0,0") alone) (points-of (or (x-attr e 'to) "10,10") alone)))
          (define-values (a b) (values (if (pair? from) (first from) '(0 . 0)) (if (pair? to) (first to) '(0 . 0))))
          (values (spot (min (car a) (car b)) (min (cdr a) (cdr b)) (abs (- (car a) (car b))) (abs (- (cdr a) (cdr b))) (spot-degrees boxed)
                        (not (eq? flip-h? (< (car b) (car a)))) (not (eq? flip-v? (< (cdr b) (cdr a)))))
                  '(named "line" #f))]
         [("polyline")
          (define points (points-of (or (x-attr e 'points) "") alone))
          (define-values (xs ys) (values (cons 0 (map car points)) (cons 0 (map cdr points))))
          (define-values (left top) (if (null? points) (values 0 0) (values (apply min (rest xs)) (apply min (rest ys)))))
          (define-values (w h) (values (- (apply max left xs) left) (- (apply max top ys) top)))
          (values (spot left top w h 0 #f #f)
                  (list 'steps (for/list ([p (in-list points)] [i (in-naturals)])
                                 (list (if (zero? i) 'move 'line) (if (zero? w) 0 (/ (- (car p) left) w)) (if (zero? h) 0 (/ (- (cdr p) top) h))))))]
         [("oval") (values boxed '(named "ellipse" #f))]
         [("roundrect") (values boxed '(named "roundRect" #f))]
         [("shape") (values boxed (cond [(and number (office-shape-name number)) => (lambda (n) (list 'named n #f))] [(drawn-steps (said 'path) (vml-pair (said 'coordsize) '(1000 1000)))] [else '(named "rect" #f)]))]
         [else (values boxed '(named "rect" #f))]))
     (define open? (member kind '("line" "polyline")))
     (define filled (child e "fill"))
     (define stroke (child e "stroke"))
     (define fill
       (and (not frame?) (not open?) (not art) (yes? (said 'filled) #t) (yes? (and filled (x-attr filled 'on)) #t)
            (let ([one (or (vml-color (said 'fillcolor)) "#ffffff")] [two (and filled (regexp-match? #rx"^gradient" (or (x-attr filled 'type) "")) (vml-color (or (x-attr filled 'color2) "white")))])
              (if two (list 'linear 90 (list (cons 0 one) (cons 1 two))) one))))
     (define line
       (and (not art) (yes? (said 'stroked) (not frame?)) (yes? (and stroke (x-attr stroke 'on)) #t)
            (vector (max 0.25 (or (vml-length (or (x-attr e 'strokeweight) (and stroke (x-attr stroke 'weight))) 3/4) 0.75))
                    (or (vml-color (or (x-attr e 'strokecolor) (and stroke (x-attr stroke 'color)))) "#000000")
                    (case (and stroke (x-attr stroke 'dashstyle))
                      [("dash") 'dash] [("shortdash") 'sysDash] [("dot" "1 1") 'dot] [("shortdot") 'sysDot] [("longdash") 'lgDash] [("dashdot" "shortdashdot") 'dashDot]
                      [("longdashdot") 'lgDashDot] [("longdashdotdot" "shortdashdotdot") 'lgDashDotDot] [else 'solid])
                    (arrow? stroke 'startarrow) (arrow? stroke 'endarrow))))
     (define box (child e "textbox"))
     (define content (child box "txbxContent"))
     (define words (and content (words-of content)))
     (define flow (if box (style-of box) (hash)))
     (define insets (let ([given (string-split (or (and box (x-attr box 'inset)) "") "," #:trim? #f)])
                      (for/list ([usual (in-list '(7.2 3.6 7.2 3.6))] [i (in-naturals)]) (or (and (< i (length given)) (vml-length (list-ref given i) 3/4)) usual))))
     (list (shape ends form fill line
                  (cond
                    [words (body words insets
                                 (case (hash-ref style "v-text-anchor" #f) [("middle" "middle-center") 'middle] [("bottom" "bottom-center") 'bottom] [else 'top])
                                 (cond [(not (regexp-match? #rx"^vertical" (hash-ref flow "layout-flow" ""))) 0] [(equal? (hash-ref flow "mso-layout-flow-alt" #f) "bottom-to-top") 270] [else 90]) #f)]
                    [art (body (art-words art (style-of (child e "textpath")) (or (vml-color (x-attr e 'fillcolor)) "#808080")) '(0 0 0 0) 'middle 0 #t)]
                    [else #f])
                  picture))]))
(define (arrow? stroke key) (let ([v (and stroke (x-attr stroke key))]) (and v (not (string=? v "none")))))
(define (points-of s alone)
  (let loop ([ns (map (lambda (n) (or (vml-length n alone) 0)) (string-split s #px"[, ]+"))])
    (if (or (null? ns) (null? (rest ns))) '() (cons (cons (first ns) (second ns)) (loop (cddr ns))))))
;; Word art, as words in one colour that fill its box.
(define (art-words s style color)
  (define words (string-append (regexp-replace* #px"[[:cntrl:]]+" s " ") "\n"))
  (define end (string-length words))
  (cons words
        (append (let ([f (hash-ref style "font-family" #f)]) (if f (list (list 0 end 'word-font (string-trim f "\""))) '()))
                     (list (list 0 end 'word-color color)) (list (list (sub1 end) end 'align 'center)))))

;; A path of its own (19.1.2.19, the commands that Word writes for freehand shapes), in parts of the box; #f for one with formulas, or with commands
;; that are not known here.
(define most-steps 100000)
(define (drawn-steps path size)
  (define tokens (and path (<= (string-length path) (* 10 most-steps)) (not (regexp-match? #rx"[@#]" path)) (regexp-match* #px"[a-z]+|-?[0-9]+|," path)))
  (define-values (w h) (values (max 1 (first size)) (max 1 (second size))))
  ;; a number that is left out between two commas is 0
  (define (numbers ts)
    (let loop ([ts ts] [comma? #t] [out '()])
      (cond [(or (null? ts) (regexp-match? #rx"^[a-z]" (first ts))) (values (reverse (if (and comma? (pair? out)) (cons 0 out) out)) ts)]
            [(string=? (first ts) ",") (loop (rest ts) #t (if comma? (cons 0 out) out))]
            [else (loop (rest ts) #f (cons (string->number (first ts)) out))])))
  (define (pairs ns) (if (or (null? ns) (null? (rest ns))) '() (cons (cons (first ns) (second ns)) (pairs (cddr ns)))))
  (define (step name ps) (cons name (append* (for/list ([p (in-list ps)]) (list (/ (car p) w) (/ (cdr p) h))))))
  (define (threes ps) (if (< (length ps) 3) '() (cons (take ps 3) (threes (drop ps 3)))))
  (and tokens (pair? tokens)
       (let loop ([ts tokens] [at '(0 . 0)] [out '()])
         (cond
           [(null? ts) (and (pair? out) (list 'steps (reverse out)))]
           [else
            (define-values (ns others) (numbers (rest ts)))
            (define ps (pairs ns))
            (define (from p) (cons (+ (car at) (car p)) (+ (cdr at) (cdr p))))
            (define (go steps end) (loop others end (append (reverse steps) out)))
            (case (string->symbol (first ts))
              [(m) (if (pair? ps) (go (list (step 'move (take ps 1))) (first ps)) #f)]
              [(t) (if (pair? ps) (go (list (step 'move (list (from (first ps))))) (from (first ps))) #f)]
              [(l) (if (pair? ps) (go (map (lambda (p) (step 'line (list p))) ps) (last ps)) #f)]
              [(r) (define-values (its end) (for/fold ([its '()] [now at] #:result (values (reverse its) now)) ([p (in-list ps)])
                                              (define to (cons (+ (car now) (car p)) (+ (cdr now) (cdr p)))) (values (cons to its) to)))
                   (go (map (lambda (p) (step 'line (list p))) its) end)]
              [(c) (define its (threes ps)) (if (pair? its) (go (map (lambda (three) (step 'curve three)) its) (last (last its))) #f)]
              [(v) (define-values (its end) (for/fold ([its '()] [now at] #:result (values (reverse its) now)) ([three (in-list (threes ps))])
                                              (define to (map (lambda (p) (cons (+ (car now) (car p)) (+ (cdr now) (cdr p)))) three)) (values (cons to its) (last to))))
                   (go (map (lambda (three) (step 'curve three)) its) end)]
              [(x xe) (go '((close)) at)]
              [(e nf ns) (go '() at)]
              [else #f])]))))
