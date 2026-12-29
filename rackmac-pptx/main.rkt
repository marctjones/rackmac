#lang racket/base
;; PowerPoint's decks, .pptx (ECMA-376, part 1, chapter 19), as decks of rackmac-slides (docs/SLIDES.md). What changes a file is in edit.rkt.
;;
;; open-presentation looks at no more than the list of the slides, and says in words for the person why a file cannot be shown. read-presentation does
;; the rest, which can take seconds. Neither runs or follows anything that is in the file: no macro, no link.
;;
;; Every place, size and colour is worked out from the slide, its layout, its master and the theme, so whoever draws a deck needs none of those. The
;; deck's meta has 'pictures, a hash from what an image frame holds to the picture's bytes. A slide's attrs: 'background, a fill; 'under, the frames
;; that come from its layout and master and are drawn first; 'number; 'hidden?. A frame's:
;;
;;   'outline      its steps, from the top left of the box, turned as the shape is, or '()
;;   'fill         a colour, (list 'linear degrees stops), (list 'radial stops middle), (list 'picture name crop how), '(ground) for what the slide itself has there, or #f. crop: parts left out at the
;;                 left, top, right and bottom, or #f. how: as drawing-colors.rkt has it, but 'tile is (list x y width height align) in points; and it may be left out
;;   'turn         (list degrees flip-h? flip-v?) of a picture, or of one that fills a shape. The outline has it already
;;   'line         (vector width colour dash head? tail?) or #f
;;   'text-box     where its words go, (list x y w h) from the top left of the box
;;   'text-turn    how far they are then turned round the middle of that, clockwise in degrees; not there for words that stand level
;;   'anchor       'top 'middle 'bottom      'wrap?   whether a line that is too long goes on below
;;   'columns      (cons count gap), of the words, where they are in more than one
;;   'fit          (vector size spacing fits?): parts that PowerPoint made the text smaller by, and whether it saw to it that the text fits, 'grows where the box does for it
;;   'crop         of a picture              'how     as of a fill      'alt     words for it
;;   'instead      words for what cannot be shown, in its place
;;   'chart        of a frame that is one: a chart of rackmac-sheets/chart.rkt
;;   'link         where a click on it leads: link-target of text.rkt; from the readers of other formats (list 'slide number) for a slide, counted from 1
;;   'place        of what is on the slide itself: where it is (body.rkt). 'words: of a shape or a table's cell that a person can type in, the letters as the
;;                 file has them; 'looks: how they look (text.rkt). 'picture?: whether it is a picture that can be replaced
;;   'hint         for a placeholder that nobody filled in: what to say there while the slide is edited
;;
;; For changing it a slide has 'things, what stands on it, each (cons place id): its place among the elements there and its id in the file, or #f; 'movables, what can be moved on it, in the order they are drawn; 'part, its part's name, and 'notes-words, the letters of its notes.
(require racket/contract/base racket/list racket/math racket/promise racket/string file/zip
         "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "../rackmac-flow/main.rkt" "../rackmac-slides/main.rkt"
         "../rackmac-docx/drawing-colors.rkt"  (only-in "../rackmac-sheets/chart.rkt" chart-in-frame chart-words) (only-in "../rackmac-svg/main.rkt" looks-like-drawing?) "../rackmac-svg/picture-size.rkt" "../rackmac-slides/placing.rkt" "body.rkt" "file.rkt" "geometry.rkt" "table.rkt" "text.rkt")
(provide
 paragraph-look? paragraph-look-from paragraph-look-to paragraph-look-align paragraph-look-bullet paragraph-look-level paragraph-look-margin paragraph-look-indent
 paragraph-look-stretches paragraph-look-end                               ; text.rkt
 presentation? presentation-asks presentation-bytes presentation-signed? presentation-count open-presentation    ; file.rkt
 (contract-out
  ;; Something on a slide that can be moved. box: in points, before it is turned. resize?: whether it can be made another size; ratio?: whether it then keeps
  ;; its form. degrees, flip-h? and flip-v?: as the file or its layout has them.
  [thing-id (-> x? (or/c #f string?))]                    ; of an element on a slide, or #f
  [struct movable ([place (listof exact-nonnegative-integer?)] [box rect?] [degrees real?] [flip-h? boolean?] [flip-v? boolean?] [resize? boolean?] [ratio? boolean?])]
  [read-presentation (-> presentation? slides-view?)]                     ; its losses say what is not shown, each with its slide's id
  ;; Of the words of a shape or a cell on that slide, or #f where there are none that can be typed in.
  [presentation-movable (-> presentation? string? (listof exact-nonnegative-integer?) (or/c #f movable?))]
  ;; The frame of a thing on that slide, as in the deck but for its pictures, or #f.
  [presentation-frame (-> presentation? string? (listof exact-nonnegative-integer?) (or/c #f frame?))]
  [presentation-looks (-> presentation? string? (listof exact-nonnegative-integer?) (or/c #f (listof paragraph-look?)))]
  [empty-presentation-bytes (-> bytes?)]
  [pptx-slides-lens slides-lens?]))

(struct movable (place box degrees flip-h? flip-v? resize? ratio?) #:transparent)

(define most-frames 100000)
(define most-cells 200000)
(define most-picture (* 64 1024 1024))        ; bytes, as they are in the file
(define most-pictures (* 512 1024 1024))      ; of all together

;; ---- the deck ---------------------------------------------------------------------------------------

;; What reading a file goes by. frames, cells and room: how many are left; pictures: name -> bytes, or a sentence that says why there are none.
(struct reading (file defaults styles [frames #:mutable] [cells #:mutable] [room #:mutable] pictures masters layouts))
;; A master or a layout, or a slide's own part.
(struct sheet (path root relations))
;; ground: the theme's own part, which names the pictures that its fills are, or #f.
(struct master (sheet theme map ground))
(struct layout (sheet master))

(define (sheet-of r path)
  (define root (office-tree (reading-file r) path))
  (unless root (refuse-file "a part of it is missing."))
  (sheet path root (office-relations (reading-file r) path #:links? #t)))
(define (master-of r path)
  (hash-ref! (reading-masters r) path
             (lambda ()
               (define s (sheet-of r path))
               (define t (relation-target (sheet-relations s) "theme"))
               (define its (and t (office-tree (reading-file r) t)))
               (master s (read-theme its) (read-color-map (first-named (sheet-root s) "clrMap")) (and its (sheet t its (office-relations (reading-file r) t)))))))
(define (layout-of r path)
  (hash-ref! (reading-layouts r) path
             (lambda ()
               (define s (sheet-of r path))
               (define m (relation-target (sheet-relations s) "slideMaster"))
               (unless m (refuse-file "a part of it is missing."))
               (layout s (master-of r m)))))

(define (reading-of f root relations room)
  (reading f (first-named root "defaultTextStyle") (office-tree f (relation-target relations "tableStyles")) most-frames most-cells room (make-hash) (make-hash) (make-hash)))

(define (presentation-movable p path place)
  (define-values (f root relations _paths) (presentation-parts p))
  (define-values (s _losses) (read-slide (reading-of f root relations 0) path 1 960.0 540.0))
  (findf (lambda (m) (equal? (movable-place m) place)) (hash-ref (slide-attrs s) 'movables '())))
(define (presentation-frame p path place)
  (define-values (f root relations _paths) (presentation-parts p))
  (define-values (s _losses) (read-slide (reading-of f root relations 0) path 1 960.0 540.0))
  (findf (lambda (f) (equal? (hash-ref (frame-attrs f) 'place #f) place)) (slide-frames s)))
(define (presentation-looks p path place)
  (define-values (f root relations _paths) (presentation-parts p))
  ;; without room for pictures, which nobody asks for here
  (define-values (s _losses) (read-slide (reading-of f root relations 0) path 1 960.0 540.0))
  (define (its attrs) (and (equal? (hash-ref attrs 'place #f) place) (hash-ref attrs 'looks #f)))
  (for/or ([f (in-list (slide-frames s))])
    (or (its (frame-attrs f))
        (and (eq? (frame-kind f) 'table)
             (for*/or ([r (in-list (table-rows (first (flow-doc-blocks (frame-content f)))))] [c (in-list (row-cells r))]) (its (cell-attrs c)))))))

(define (read-presentation p)
  (define-values (f root relations paths) (presentation-parts p))
  (define size (first-named root "sldSz"))
  (define (extent key usual) (let ([v (and size (emu size key))]) (if (and v (<= 10 v 20000)) v usual)))
  (define r (reading-of f root relations most-pictures))
  (define-values (slides losses)
    (for/fold ([slides '()] [losses '()] #:result (values (reverse slides) (append* (reverse losses)))) ([path (in-list paths)] [id (in-naturals 1)])
      (define-values (made lost)
        (with-handlers ([exn:fail? (lambda (e)
                                     (define why (if (exn:fail:user? e) (regexp-replace #rx"^This file cannot be opened: " (exn-message e) "This slide cannot be shown: ") "This slide cannot be shown. It is damaged."))
                                     (unless (exn:fail:user? e) (log-warning "rackmac-pptx: slide ~a: ~a" id (exn-message e)))
                                     (values (slide id 'blank '() empty-flow-doc (hasheq 'number id)) (list (cons 'slide why))))])
          (read-slide r path id (extent 'cx 960.0) (extent 'cy 540.0))))
      (values (cons made slides)
              (cons (for/list ([l (in-list (remove-duplicates lost))]) (flow-loss id (car l) (cdr l))) losses))))
  (slides-view (make-deck slides #:size (cons (extent 'cx 960.0) (extent 'cy 540.0))
                          #:meta (hasheq 'pictures (for/hash ([(name v) (in-hash (reading-pictures r))] #:when (bytes? v)) (values name v))))
               losses))

(define (read-slide r path id width height)
  (define own (sheet-of r path))
  (define its-layout (let ([l (relation-target (sheet-relations own) "slideLayout")]) (if l (layout-of r l) (refuse-file "its layout is missing."))))
  (define m (layout-master its-layout))
  (define (over s map) (let ([e (first-named (first-named (sheet-root s) "clrMapOvr") "overrideClrMapping")]) (if e (read-color-map e) map)))
  (define map (over own (over (layout-sheet its-layout) (master-map m))))
  (define p (palette (master-theme m) map #f))
  (define losses '())
  (define (lose! what words) (set! losses (cons (cons what words) losses)))
  (define count 0)
  (define (next!) (set! count (add1 count)) count)
  (define places (element-places (tree-of own)))
  (define (frames-of s kind) (read-frames r s kind its-layout p id next! lose! (if (eq? kind 'slide) places (hasheq))))
  (define (shows-master? s) (not (member (x-attr (sheet-root s) 'showMasterSp "1") '("0" "false"))))
  (define under
    (append (if (and (shows-master? own) (shows-master? (layout-sheet its-layout))) (frames-of (master-sheet m) 'master) '())
            (if (shows-master? own) (frames-of (layout-sheet its-layout) 'layout) '())))
  (define frames (frames-of own 'slide))
  (define background
    (for/or ([s (in-list (list own (layout-sheet its-layout) (master-sheet m)))])
      (define bg (first-named (first-named (sheet-root s) "cSld") "bg"))
      (define fill
        (and bg (or (fill-in (first-named bg "bgPr") p) (themed-fill (first-named bg "bgRef") p))))
      (settled r s (master-ground m) fill lose!)))
  (define-values (notes notes-words)
    (let ([n (relation-target (sheet-relations own) "notesSlide")]) (if n (read-notes r n p) (values empty-flow-doc ""))))
  (values (slide id 'blank frames notes
                 (hasheq 'background (or background "#ffffff") 'under under 'number id 'movables (movables-of own its-layout places) 'things (things-of (tree-of own)) 'part path 'notes-words notes-words 'hidden? (and (member (x-attr (sheet-root own) 'show "1") '("0" "false")) #t)))
          (reverse losses)))

;; A fill as whoever draws needs it: a picture by its name.
(define (settled r s ground fill lose!)
  (cond
    [(or (not fill) (symbol? fill)) #f]
    [(and (pair? fill) (eq? (car fill) 'picture))
     (define how (fourth fill))
     (define from (if (hash-ref how 'ground? #f) ground s))
     (define name (and from (picture-named r from (second fill))))
     (define bytes (and name (hash-ref (reading-pictures r) name)))
     (cond [(bytes? bytes) (list 'picture name (third fill) (sized-tile (hash-remove how 'ground?) bytes))]
           [else (lose! 'picture "A picture that fills a shape or the background is not shown.") #f])]
    [else fill]))

;; A run of colours goes as its shape is mirrored and turned, unless the file says otherwise.
(define (turned-fill fill where)
  (cond
    [(and (pair? fill) (eq? (car fill) 'linear) (fourth fill))
     (define mirrored (let* ([a (second fill)] [a (if (place-flip-h? where) (- 180 a) a)]) (if (place-flip-v? where) (- a) a)))
     (define a (+ mirrored (place-degrees where)))
     (list 'linear (exact->inexact (- a (* 360 (floor (/ a 360))))) (third fill))]
    [(and (pair? fill) (eq? (car fill) 'linear)) (take fill 3)]
    [(and (pair? fill) (eq? (car fill) 'radial))
     (define middle (third fill))
     (list 'radial (second fill) (cons (if (place-flip-h? where) (- 1 (car middle)) (car middle)) (if (place-flip-v? where) (- 1 (cdr middle)) (cdr middle))))]
    [else fill]))
;; A tile with its size in points, for one that the file gives as a part of the picture's own size.
(define (sized-tile how bytes)
  (define tile (hash-ref how 'tile #f))
  (define size (and tile (picture-points bytes)))
  (cond [size (hash-set how 'tile (list (first tile) (second tile) (* (third tile) (car size)) (* (fourth tile) (cdr size)) (fifth tile)))]
        [else (hash-remove how 'tile)]))

(define (read-notes r path p)
  (define root (with-handlers ([exn:fail? (lambda (_) #f)]) (office-tree (reading-file r) path)))
  (define next! (counter))
  (define shapes
    (filter (lambda (sp) (let ([ph (placeholder sp)]) (and ph (string=? (car ph) "body")))) (named (first-named (first-named root "cSld") "spTree") "sp")))
  (define blocks (append-map (lambda (sp) (body-blocks (first-named sp "txBody") plain-looks p next! (hash) #f)) shapes))
  (define empty? (andmap (lambda (b) (null? (text-block-content b))) blocks))
  (values (if empty? empty-flow-doc (make-flow-doc blocks))
          (if (pair? shapes) (body-words (first-named (car shapes) "txBody")) "")))
(define (counter) (let ([n 0]) (lambda () (set! n (add1 n)) n)))

;; ---- pictures ---------------------------------------------------------------------------------------

;; The name under which the picture of a relation is kept, or #f when there is none in the file. It is read once.
(define (picture-named r s id)
  (define relation (hash-ref (sheet-relations s) id #f))
  (define name (and relation (string=? (car relation) "image") (cdr relation)))
  (when (and name (not (hash-has-key? (reading-pictures r) name)))
    (hash-set! (reading-pictures r) name
               (with-handlers ([exn:fail? (lambda (_) "A picture is too large, or damaged, and is not shown.")])
                 (define bytes (office-part (reading-file r) name (min most-picture (reading-room r))))
                 (cond
                   [(not bytes) "A picture is missing from the file."]
                   [(or (regexp-match? #rx#"^(\211PNG|\377\330\377|GIF8|BM)" bytes) (looks-like-drawing? bytes))
                    (set-reading-room! r (- (reading-room r) (bytes-length bytes)))
                    (bytes->immutable-bytes bytes)]
                   [else (format "A picture in a format that Rackmac does not show (~a) is left out." (or (kind-of name) "unknown"))]))))
  name)
(define (kind-of name) (let ([m (regexp-match #rx"[.]([A-Za-z0-9]+)$" name)]) (and m (string-upcase (cadr m)))))

;; ---- shapes -----------------------------------------------------------------------------------------

;; The type and the number of a placeholder, or #f for a shape that is none.
(define (placeholder e)
  (define own (for/first ([k (in-list (x-elements e))] #:when (regexp-match? #rx"^nv" (local-name k))) k))
  (define ph (first-named (first-named own "nvPr") "ph"))
  (and ph (cons (x-attr ph 'type "obj") (x-attr ph 'idx "0"))))
(define (family type)
  (case type [("title" "ctrTitle" "vertTitle") 'title] [("subTitle" "body" "obj" "vertBody" "vertObj" "tbl" "chart" "dgm" "media" "clipArt" "pic") 'body] [else (string->symbol type)]))
(define (tree-of s) (first-named (first-named (sheet-root s) "cSld") "spTree"))
(define (placeholders s) (filter placeholder (if (tree-of s) (x-elements (tree-of s)) '())))

;; The shapes of the layout and the master that a slide's placeholder takes after, the nearest first.
(define (models e kind its-layout)
  (define ph (placeholder e))
  (define (like type) (lambda (o) (eq? (family (car (placeholder o))) (family type))))
  (cond
    [(or (not ph) (eq? kind 'master)) '()]
    [else
     (define in-layout
       (and (eq? kind 'slide)
            (let ([all (placeholders (layout-sheet its-layout))])
              (or (and (not (string=? (cdr ph) "0")) (findf (lambda (o) (equal? (cdr (placeholder o)) (cdr ph))) all))
                  (findf (lambda (o) (equal? (car (placeholder o)) (car ph))) all)
                  (findf (like (car ph)) all)))))
     (define type (car (if in-layout (placeholder in-layout) ph)))
     (filter values (list in-layout (findf (like type) (placeholders (master-sheet (layout-master its-layout))))))]))

(define (place-in xfrm)
  (define-values (off ext) (values (first-named xfrm "off") (first-named xfrm "ext")))
  (and off ext
       (place (or (emu off 'x) 0.0) (or (emu off 'y) 0.0) (max 0.0 (or (emu ext 'cx) 0.0)) (max 0.0 (or (emu ext 'cy) 0.0))
              (let ([d (/ (or (number-in xfrm 'rot) 0) 60000.0)]) (- d (* 360 (floor (/ d 360)))))
              (true? (x-attr xfrm 'flipH)) (true? (x-attr xfrm 'flipV)))))
;; That of a shape, a picture, a frame or a group, or else of what it takes after.
(define (place-of e shapes)
  (or (place-in (or (first-named (or (first-named e "spPr") (first-named e "grpSpPr")) "xfrm") (first-named e "xfrm")))
      (for/or ([k (in-list shapes)]) (place-in (first-named (first-named k "spPr") "xfrm")))))
(define (own-of e) (for/first ([k (in-list (x-elements e))] #:when (regexp-match? #rx"^nv" (local-name k))) k))
(define (name-of e) (first-named (own-of e) "cNvPr"))
(define (thing-id e) (let ([n (name-of e)]) (and n (x-attr n 'id))))
(define (things-of tree)
  (for/list ([e (in-list (if tree (x-elements tree) '()))] [i (in-naturals)] #:unless (member (local-name e) '("nvGrpSpPr" "grpSpPr" "extLst")))
    (cons i (thing-id e))))
(define (hidden? e) (let ([n (name-of e)]) (and n (true? (x-attr n 'hidden)))))

;; What stands on the slide itself: a group is one. A diagram's drawing would have to be made anew for another size, and a turned frame has its
;; corners elsewhere.
(define (movables-of own its-layout places)
  (define tree (tree-of own))
  (for*/list ([e (in-list (if tree (x-elements tree) '()))]
              [place (in-value (hash-ref places e #f))] #:when place #:unless (hidden? e)
              [its (in-value (place-of e (models e 'slide its-layout)))] #:when its
              [locks (in-value (for*/or ([c (in-list (x-elements (or (own-of e) e)))] [k (in-list (x-elements c))]) (and (regexp-match? #rx"Locks$" (local-name k)) k)))]
              [locked? (in-value (lambda (key) (and locks (true? (x-attr locks key)) #t)))]
              #:unless (or (locked? 'noMove) (locked? 'noSelect)))
    (define data (first-named (first-named e "graphic") "graphicData"))
    (movable place (rect (place-x its) (place-y its) (place-w its) (place-h its)) (place-degrees its) (and (place-flip-h? its) #t) (and (place-flip-v? its) #t)
             (not (or (locked? 'noResize) (< 1 (place-degrees its) 359) (and data (regexp-match? #rx"/diagram$" (x-attr data 'uri ""))))) (locked? 'noChangeAspect))))

;; What a group does to the places in it: they are scaled into its box, then mirrored and turned with it.
(define (within xfrm outer)
  (define its (and xfrm (place-in xfrm)))
  (define-values (from size) (values (first-named xfrm "chOff") (first-named xfrm "chExt")))
  (cond
    [(not (and its from size)) outer]
    [else
     (define-values (cx cy cw ch) (values (or (emu from 'x) 0.0) (or (emu from 'y) 0.0) (or (emu size 'cx) 0.0) (or (emu size 'cy) 0.0)))
     (compose1 outer (in-group its cx cy cw ch))]))

;; The words of a diagram's data as a txBody: a line for each point of its tree, with a bullet, deeper ones further in. #f when there are none.
(define (diagram-words model)
  (define points (for/hash ([pt (in-list (named (first-named model "ptLst") "pt"))]) (values (x-attr pt 'modelId "") pt)))
  (define under                         ; a point's id -> those of the points under it, in their order
    (for/fold ([all (hash)] #:result (for/hash ([(k v) (in-hash all)]) (values k (map cdr (sort v < #:key car)))))
              ([c (in-list (named (first-named model "cxnLst") "cxn"))] #:when (string=? (x-attr c 'type "parOf") "parOf"))
      (hash-update all (x-attr c 'srcId "") (lambda (l) (cons (cons (or (number-in c 'srcOrd) 0) (x-attr c 'destId "")) l)) '())))
  ;; what the words lie on is not drawn, so they have the text's usual colour
  (define (plain e)
    (struct-copy x e [kids (for/list ([k (in-list (x-kids e))])
                             (cond [(not (x? k)) k]
                                   [(member (local-name k) '("rPr" "endParaRPr")) (struct-copy x k [kids (filter (lambda (f) (not (and (x? f) (regexp-match? #rx"Fill$" (local-name f))))) (x-kids k))])]
                                   [else (plain k)]))]))
  (define (lined e0 depth)
    (define e (plain e0))
    (define said (x 'a:pPr (list (cons 'lvl (number->string depth)) (cons 'marL (number->string (* 228600 (add1 depth)))) '(indent . "-228600")) (list (x 'a:buChar '((char . "\u2022")) '()))))
    (struct-copy x e [kids (cons said (filter (lambda (k) (not (and (x? k) (string=? (local-name k) "pPr")))) (x-kids e)))]))
  (define-values (lines _seen)
    (let walk ([id (for/first ([(id pt) (in-hash points)] #:when (equal? (x-attr pt 'type) "doc")) id)] [depth -1] [lines '()] [seen (hash)])
      (define pt (and id (not (hash-ref seen id #f)) (hash-ref points id #f)))
      (cond
        [(not pt) (values lines seen)]
        [else
         (define own (if (< depth 0) '() (for/list ([e (in-list (named (first-named pt "t") "p"))] #:unless (string=? (x-text e) "")) (lined e (min depth 8)))))
         (for/fold ([lines (append (reverse own) lines)] [seen (hash-set seen id #t)]) ([k (in-list (hash-ref under id '()))]) (walk k (add1 depth) lines seen))])))
  (and (pair? lines) (x 'a:txBody '() (reverse lines))))

;; Of what a newer program wrote in two ways, the one for programs that do not know the first; it is often a picture.
(define (shapes-in tree)
  (append-map (lambda (e)
                (if (string=? (local-name e) "AlternateContent")
                    (let* ([fallback (first-named e "Fallback")] [its (if fallback (shapes-in fallback) '())])
                      (if (null? its) (let ([c (first-named e "Choice")]) (if c (shapes-in c) '())) its))
                    (list e)))
              (if tree (x-elements tree) '())))

;; The frames of a slide, or of a layout or a master, whose placeholders show only on a slide.
;; shapes, to-slide: those of a part, such as a diagram's drawing, that stand elsewhere on the slide.
(define (read-frames r s kind its-layout p number next! lose! places [shapes (shapes-in (tree-of s))] [to-slide values])
  (define m (layout-master its-layout))
  (define styles (first-named (sheet-root (master-sheet m)) "txStyles"))
  (define base (looks-over plain-looks (reading-defaults r) p))

  (define (looks-for e shapes style)
    (define ph (placeholder e))
    (define type (and ph (family (car (if (pair? shapes) (placeholder (car shapes)) ph)))))
    (define of-master
      (cond [(not ph) base]
            [(memq type '(title body))
             ;; the usual look of the presentation is that of other text, not of these
             (define its (first-named styles (if (eq? type 'title) "titleStyle" "bodyStyle")))
             (looks-over (if its plain-looks base) its p)]
            [else (looks-over base (first-named styles "otherStyle") p)]))
    (define from-models
      (for/fold ([l of-master]) ([shape (in-list (reverse shapes))]) (looks-over l (first-named (first-named shape "txBody") "lstStyle") p)))
    (define ref (first-named style "fontRef"))
    (define color (color-in ref p))
    (define styled (if color (looks-with from-models (hasheq 'color color)) from-models))
    (looks-over styled (first-named (first-named e "txBody") "lstStyle") p))

  ;; e: what it is on the slide, or #f for a part of something else
  (define (frame-at e kind where content attrs)
    (define own (and e (hash-ref places e #f)))
    (define link (and e (link-target (name-of e) (sheet-relations s))))
    (frame (next!) kind (rect (place-x where) (place-y where) (place-w where) (place-h where)) content (let ([all (if own (hash-set attrs 'place own) attrs)]) (if link (hash-set all 'link link) all))))
  (define (instead e where words [attrs (hasheq)]) (frame-at e 'shape where empty-flow-doc (hash-set attrs 'instead words)))
  (define (alt-of e) (let ([n (name-of e)]) (or (and n (x-attr n 'descr)) "")))

  ;; the look of its box: outline, fill and line. group: the fill of the group it is in
  (define (box-look e shapes where group usual)
    (define-values (w h) (values (place-w where) (place-h where)))
    (define all (cons e shapes))
    (define (first-of get) (for/or ([k (in-list all)]) (get (first-named k "spPr"))))
    (define style (first-named e "style"))
    (define form (first-of (lambda (k) (or (first-named k "custGeom") (first-named k "prstGeom")))))
    (define o
      (cond [(not form) (and usual (preset-outline usual w h (hash)))]
            [(string=? (local-name form) "custGeom") (custom-outline form w h)]
            [else (preset-outline (x-attr form 'prst "rect") w h (adjustments (first-named form "avLst")))]))
    (when (and o (not (outline-known? o))) (lose! 'shape "Some shapes are shown as plain boxes."))
    ;; what a shape says itself goes before its style, and that before what it takes after
    (define of-style (themed-fill (first-named style "fillRef") p))
    (define said (or (fill-in (first-named e "spPr") p) (and (not (eq? of-style 'none)) of-style) (first-of (lambda (k) (fill-in k p)))))
    (define fill (cond [(true? (x-attr e 'useBgFill)) '(ground)] [(eq? said 'group) group] [else (turned-fill (settled r s (master-ground m) said lose!) where)]))
    (define (line-in k) (line-of (first-named (first-named k "spPr") "ln") p))
    (define lines (filter values (list* (line-in e) (themed-line (first-named style "lnRef") p) (map line-in shapes))))
    (define (line-part i) (for/or ([l (in-list lines)]) (vector-ref l i)))
    (define ink (let ([f (line-part 1)]) (cond [(string? f) f] [(pair? f) (case (car f) [(linear) (cdar (third f))] [(radial) (cdar (second f))] [else #f])] [else #f])))
    (values o
            (hash-set* (turn-of where) 'outline (if o (turned-steps (outline-steps o) w h (place-degrees where) (place-flip-h? where) (place-flip-v? where)) '())
                    'fill (and o (not (outline-open? o)) fill)
                    'line (and ink (vector (max 0.25 (or (line-part 0) 0.75)) ink (or (line-part 2) 'solid) (line-part 3) (line-part 4))))))

  (define (turn-of where)
    (if (or (< 0.01 (place-degrees where) 359.99) (place-flip-h? where) (place-flip-v? where))
        (hasheq 'turn (list (place-degrees where) (and (place-flip-h? where) #t) (and (place-flip-v? where) #t)))
        (hasheq)))

  (define (read-shape e to-slide group)
    (define shapes (models e kind its-layout))
    (define its (place-of e shapes))
    (cond
      [(not its) '()]
      [else
       (define where (to-slide its))
       (define-values (o look) (box-look e shapes where group "rect"))
       (define style (first-named e "style"))
       (define body (first-named e "txBody"))
       (define its-looks (looks-for e shapes style))
       (define blocks (if body (body-blocks body its-looks p (counter) (sheet-relations s) (and (eq? kind 'slide) number)) '()))
       (define words? (for/or ([b (in-list blocks)]) (pair? (text-block-content b))))
       (define properties (filter values (for/list ([k (in-list (cons e shapes))]) (first-named (first-named k "txBody") "bodyPr"))))
       (define (said key) (for/or ([k (in-list properties)]) (x-attr k key)))
       (define columns (let ([n (for/or ([k (in-list properties)]) (number-in k 'numCol))]) (and n (<= 2 n 16) (exact-round n))))
       (define (inset key usual) (or (for/or ([k (in-list properties)]) (emu k key)) usual))
       (define fit (for*/or ([k (in-list properties)] [name (in-list '("normAutofit" "spAutoFit" "noAutofit"))]) (first-named k name)))
       (define (reduced key usual) (let ([v (and fit (string=? (local-name fit) "normAutofit") (number-in fit key))]) (if v (max 0.0 (min 1.0 (/ v 100000.0))) usual)))
       (define-values (left top right bottom) (values (inset 'lIns 7.2) (inset 'tIns 3.6) (inset 'rIns 7.2) (inset 'bIns 3.6)))
       (define-values (w h) (values (place-w where) (place-h where)))
       ;; a diagram's drawing says of itself where the words of a shape are
       (define said-place (place-in (first-named e "txXfrm")))
       (define-values (tx ty tw th)
         (if said-place
             (let ([sx (if (positive? (place-w its)) (/ w (place-w its)) 1.0)] [sy (if (positive? (place-h its)) (/ h (place-h its)) 1.0)])
               (values (* sx (- (place-x said-place) (place-x its))) (* sy (- (place-y said-place) (place-y its))) (* sx (place-w said-place)) (* sy (place-h said-place))))
             (apply values (outline-text o))))
       (define of-shape (if said-place (place-degrees said-place) (+ (place-degrees where) (if (place-flip-v? where) 180 0))))
       (define of-words (or (sideways (said 'vert)) 0))
       (define-values (box turn)
         (turned-room w h (list (+ tx left) (+ ty top) (max 1.0 (- tw left right)) (max 1.0 (- th top bottom))) (if said-place 0 of-shape) of-shape of-words))
       (define ph (placeholder e))
       (define own-place (hash-ref places e #f))
       (define typed? (and own-place (string=? (local-name e) "sp")))
       (define to-change
         (if typed?
             (hasheq 'words (body-words body) 'looks (body-looks body its-looks p (sheet-relations s))
                     'hint (and (not words?) ph (cond [(member (car ph) '("title" "ctrTitle")) "Click to add a title"] [(member (car ph) '("body" "obj" "subTitle")) "Click to add text"] [else #f])))
             (hasheq)))
       (cond
         [(and (not words?) (not typed?) (not (hash-ref look 'fill)) (not (hash-ref look 'line))) '()]
         [else
          (list (frame-at e (cond [(not ph) 'shape] [(string=? (car ph) "subTitle") 'subtitle] [else (case (family (car ph)) [(title) 'title] [(body) 'body] [else 'shape])])
                          where (if words? (make-flow-doc blocks) empty-flow-doc)
                          (hash-set* (for/fold ([all (let ([all (if turn (hash-set look 'text-turn turn) look)]) (if columns (hash-set all 'columns (cons columns (max 0.0 (inset 'spcCol 0.0)))) all))]) ([(k v) (in-hash to-change)]) (hash-set all k v)) 'text-box box 'wrap? (not (equal? (said 'wrap) "none"))
                                               'anchor (case (said 'anchor) [("ctr" "just" "dist") 'middle] [("b") 'bottom] [else 'top])
                                               'fit (vector (max 0.1 (reduced 'fontScale 1.0)) (reduced 'lnSpcReduction 0.0)
                                                            (and fit (case (local-name fit) [("noAutofit") #f] [("spAutoFit") 'grows] [else #t]))))))])]))

  (define (read-picture e to-slide)
    ;; a film or a sound has a picture too, which shows until it plays
    (define film? (for/or ([k (in-list (let ([n (first-named (own-of e) "nvPr")]) (if n (x-elements n) '())))]) (regexp-match? #rx"File$|^audioCd$" (local-name k))))
    (define marks (if (and (not film?) (hash-ref places e #f)) (hasheq 'picture? #t) (hasheq)))
    (define shapes (models e kind its-layout))
    (define its (place-of e shapes))
    (define fill (fill-in e p))
    (cond
      [(not its) '()]
      [else
       (define where (to-slide its))
       (define name (and (pair? fill) (eq? (car fill) 'picture) (picture-named r s (second fill))))
       (define bytes (if name (hash-ref (reading-pictures r) name) "A picture that is not in the file is left out."))
       (define-values (_o look) (box-look e shapes where #f "rect"))
       (cond
         [(string? bytes) (lose! 'picture bytes) (list (instead e where (if (string=? (alt-of e) "") "Picture" (alt-of e)) marks))]
         [else
          (list (frame-at e 'image where name (for/fold ([all (hash-set* look 'crop (third fill) 'how (sized-tile (fourth fill) bytes) 'alt (alt-of e))]) ([(k v) (in-hash marks)]) (hash-set all k v))))])]))

  (define (read-graphic e to-slide)
    (define its (place-of e (models e kind its-layout)))
    (define data (first-named (first-named e "graphic") "graphicData"))
    (define its-table (first-named data "tbl"))
    (cond
      [(not its) '()]
      [else
       (define where (to-slide its))
       (define uri (or (and data (x-attr data 'uri)) ""))
       (cond
         [its-table
          (define l (looks-over base (first-named styles "otherStyle") p))
          (define t (read-table its-table #:styles (reading-styles r) #:looks l #:palette p #:next! (counter) #:links (sheet-relations s) #:number number #:count! cell! #:place-of (lambda (tc) (hash-ref places tc #f))))
          (list (frame-at e 'table where (make-flow-doc (list t)) (hasheq)))]
         [(regexp-match? #rx"/diagram$" uri)
          (define-values (drawn model) (drawing-of e data))
          (define inner (and drawn (sheet-of r drawn)))
          (define shapes (if inner (shapes-in (first-named (sheet-root inner) "spTree")) '()))
          (define body (diagram-words model))
          (cond [(ormap (lambda (k) (member (local-name k) '("sp" "pic" "grpSp" "cxnSp"))) shapes)
                 (read-frames r inner kind its-layout p number next! lose! places shapes (compose1 to-slide (moved (place-x its) (place-y its))))]
                [body
                 (lose! 'diagram "A diagram (SmartArt) is shown as a list of its words. The file has no drawing of it.")
                 (define blocks (body-blocks body base p (counter) (sheet-relations s) number))
                 (list (frame-at e 'shape where (make-flow-doc blocks)
                                 (hasheq 'text-box (list 0.0 0.0 (max 1.0 (place-w where)) (max 1.0 (place-h where))) 'wrap? #t 'anchor 'middle 'fit (vector 1.0 0.0 #t))))]
                [else (lose! 'diagram "A diagram (SmartArt) is not shown.") (list (instead e where "Diagram"))])]
         [(regexp-match? #rx"/ole$" uri)
          (define picture (let find ([k data]) (cond [(not k) #f] [(string=? (local-name k) "pic") k] [else (for/or ([d (in-list (shapes-in k))]) (find d))])))
          (define name (and (not picture) (picture-of-object (first-named data "oleObj"))))
          (cond [picture (read-picture picture to-slide)]
                [(and name (bytes? (hash-ref (reading-pictures r) name)))
                 (list (frame-at e 'image where name (hasheq 'outline (outline-steps (preset-outline "rect" (place-w where) (place-h where) (hash))) 'crop #f 'how (hasheq) 'alt (alt-of e))))]
                [else (lose! 'object (if name (hash-ref (reading-pictures r) name) "An object from another program is not shown.")) (list (instead e where "Object"))])]
         [(regexp-match? #rx"/chart" uri)
          (define c (or (chart-in-frame (reading-file r) data (sheet-relations s) p) "This chart is not shown."))
          (when (string? c) (lose! 'chart c))
          (list (frame-at e 'shape where empty-flow-doc (if (string? c) (hasheq 'instead c) (hasheq 'chart c 'alt (chart-words c)))))]
         [else (lose! 'object "An object that Rackmac does not know is not shown.") (list (instead e where "Object"))])]))
  ;; PowerPoint 2007 keeps the picture of an object beside the slide, in a drawing of the older kind (VML), which names it as the object does. -> as picture-named
  (define old-drawing
    (delay (let* ([part (relation-target (sheet-relations s) "vmlDrawing")] [root (and part (with-handlers ([exn:fail? (lambda (_) #f)]) (office-tree (reading-file r) part)))])
             (and root (sheet part root (office-relations (reading-file r) part))))))
  (define (picture-of-object object)
    (define id (and object (x-attr object 'spid)))
    (define drawing (and id (force old-drawing)))
    (define shape
      (and drawing (let find ([e (sheet-root drawing)])
                     (for/or ([k (in-list (x-elements e))]) (cond [(equal? (x-attr k 'id) id) k] [(string=? (local-name k) "group") (find k)] [else #f])))))
    (define its (first-named shape "imagedata"))
    (and its (picture-named r drawing (x-attr its 'o:relid ""))))
  ;; PowerPoint keeps a diagram as it drew it last, in a part that the diagram's data names. -> that part's name, or #f, and the data
  (define (drawing-of e data)
    (define ids (first-named data "relIds"))
    (define part (hash-ref (sheet-relations s) (or (and ids (x-attr ids 'r:dm)) "") #f))
    (define model (and part (office-tree (reading-file r) (cdr part))))
    (define id (for*/or ([ext (in-list (named (first-named model "extLst") "ext"))]) (let ([d (first-named ext "dataModelExt")]) (and d (x-attr d 'relId)))))
    (define target (hash-ref (sheet-relations s) (or id "") #f))
    (values (and target (string=? (car target) "diagramDrawing") (cdr target)) model))
  (define ((moved dx dy) p) (struct-copy place p [x (+ dx (place-x p))] [y (+ dy (place-y p))]))
  (define (cell!) (set-reading-cells! r (sub1 (reading-cells r))) (or (>= (reading-cells r) 0) (begin (lose! 'size "A table is too large to be shown whole.") #f)))

  (define (read-all shapes to-slide group)
    (append*
     (for/list ([e (in-list shapes)] #:unless (hidden? e))
       (set-reading-frames! r (sub1 (reading-frames r)))
       (cond
         [(negative? (reading-frames r)) (lose! 'size "There is too much on this slide to be shown whole.") '()]
         [(and (not (eq? kind 'slide)) (placeholder e)) '()]
         [else
          (case (local-name e)
            [("sp" "cxnSp") (read-shape e to-slide group)]
            [("pic") (read-picture e to-slide)]
            [("graphicFrame") (read-graphic e to-slide)]
            [("grpSp")
             (define look (first-named e "grpSpPr"))
             (define fill (fill-in look p))
             (read-all (shapes-in e) (within (first-named look "xfrm") to-slide) (if (or (not fill) (eq? fill 'group)) group (settled r s (master-ground m) fill lose!)))]
            [else '()])]))))
  (read-all shapes to-slide #f))

(define pptx-slides-lens (make-slides-lens #:name 'pptx #:get read-presentation))

;; ---- an empty presentation --------------------------------------------------------------------------

(define (empty-presentation-bytes)
  (define out (open-output-bytes))
  (define office "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
  (zip->output
   (for/list ([part (in-list
                     (list
                      (cons "[Content_Types].xml"
                            (string-append "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">"
                                           "<Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>"
                                           "<Override PartName=\"/ppt/presentation.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.presentationml.presentation.main+xml\"/></Types>"))
                      (cons "_rels/.rels"
                            (format "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" Type=\"~a/officeDocument\" Target=\"ppt/presentation.xml\"/></Relationships>" office))
                      (cons "ppt/presentation.xml"
                            "<p:presentation xmlns:p=\"http://schemas.openxmlformats.org/presentationml/2006/main\"><p:sldSz cx=\"12192000\" cy=\"6858000\"/><p:notesSz cx=\"6858000\" cy=\"9144000\"/></p:presentation>")))])
     (define content (string->bytes/utf-8 (string-append "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n" (cdr part))))
     (make-zip-entry 'file (car part) content (bytes-length content) (hash) 6))
   out #:timestamp 1577880000 #:utc-timestamps? #t)
  (get-output-bytes out))
