#lang racket/base
;; OpenDocument presentations, .odp, as decks of rackmac-slides, whose frames look as rackmac-pptx/main.rkt says, so what shows a .pptx file shows them.
;; Every place, size and colour is worked out from the slide, its styles and its master page. Nothing in the file is run or followed.
(require (only-in net/uri-codec uri-decode) racket/contract/base racket/list racket/string "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "../rackmac-flow/main.rkt" "../rackmac-slides/main.rkt" (only-in "../rackmac-pptx/main.rkt" movable movable-box) (only-in "../rackmac-pptx/text.rkt" paragraph-look) "slide-places.rkt" "slide-text.rkt"
         (only-in "../rackmac-sheets/chart.rkt" chart-words) (only-in "../rackmac-svg/main.rkt" looks-like-drawing?) (only-in "../rackmac-svg/picture-size.rkt" picture-points) (only-in "../rackmac-slides/placing.rkt" turned-room) (only-in "as-word.rkt" tab-stops) "chart.rkt" "crop.rkt" "lists.rkt" "package.rkt" "shapes.rkt" "styles.rkt")
;; Its losses say what is not shown, each with its slide's id; or exn:fail:user. content: the outermost element of its content.xml, where that is another than in the file. only: reads the slide
;; of that name alone (slide-places.rkt).
(provide (contract-out [read-odf-slides (->* (bytes?) (#:content (or/c #f x?) #:only (or/c #f string?)) slides-view?)]))

(define most-frames 100000)
(define most-cells 200000)
(define most-columns 1000)
(define largest-picture (* 64 1024 1024))
(define most-picture-bytes (* 512 1024 1024))        ; of all together
(define most-characters 20000000)
(define most-steps 2000000)                          ; of all outlines together

;; Letters: how a paragraph's or a span's style looks, that as marks, and the places in spans in it, by the span's style. dark?: what is behind them.
(struct place (look dark? marks spans))
;; What a shape's text begins with. levels: #f, or a function from a level (from 0) to how text of that level looks.
(struct setting (look levels lists dark? places))

(define (read-odf-slides bytes #:content [content #f] #:only [only #f])
  (define f (open-odf bytes 'slides))
  (define root (or content (office-tree f "content.xml" content-most)))
  (define body (element root 'office:body 'office:presentation))
  (unless body (refuse-file "it has no slides."))
  (define-values (own-styles master-styles) (read-styles f (element root 'office:automatic-styles) (element root 'office:font-face-decls)))
  (define common (styles-root own-styles))
  (define masters (for/hash ([e (in-list (elements-of (element common 'office:master-styles) 'style:master-page))]) (values (x-attr e 'style:name "") e)))
  (define pages (elements-of body 'draw:page))
  (define page-count (number->string (length pages)))
  (define numbers          ; a slide's name -> its number; LibreOffice says page3, or Slide 3, of one without a name
    (for*/fold ([h (hash)]) ([(p i) (in-parallel pages (in-naturals 1))] [name (in-list (let ([name (x-attr p 'draw:name)]) (if name (list name) (list (format "page~a" i) (format "Slide ~a" i)))))])
      (if (hash-has-key? h name) h (hash-set h name i))))
  ;; Where a link goes, as rackmac-pptx/main.rkt has it, or #f for nowhere.
  (define (target-of href)
    (define to (place-of href))
    (define name (and (string-prefix? to "#") (substring to 1)))
    (cond [(string=? to "") #f]
          [(not name) to]
          [(or (hash-ref numbers name #f) (hash-ref numbers (uri-decode name) #f)) => (lambda (n) (list 'slide n))]
          [else #f]))
  ;; What a click on a shape does in a show, when that is to go somewhere.
  (define (click-of e)
    (define its
      (for/or ([k (in-list (elements-of (element e 'office:event-listeners) 'presentation:event-listener))])
        (and (regexp-match? #rx"(?:^|:)click$" (x-attr k 'script:event-name "")) k)))
    (and its (case (x-attr its 'presentation:action)
               [("next-page") 'next] [("previous-page") 'previous] [("first-page") 'first] [("last-page") 'last]
               [("show") (target-of (x-attr its 'xlink:href ""))]
               [else #f])))
  (define (leading frames target)          ; what is in a group may lead elsewhere itself
    (if target (for/list ([f (in-list frames)]) (if (hash-ref (frame-attrs f) 'link #f) f (struct-copy frame f [attrs (hash-set (frame-attrs f) 'link target)]))) frames))
  (define-values (width height) (page-size common (and (pair? pages) (hash-ref masters (x-attr (car pages) 'draw:master-page-name "") #f))))

  ;; ---- what is left of the room for a file, and what is read once

  (define frames-left most-frames)
  (define cells-left most-cells)
  (define steps-left most-steps)
  (define characters-left most-characters)
  (define picture-room most-picture-bytes)
  (define places (hasheq))                ; of what is on the slide that is being read
  (define (place-of-element e) (hash-ref places e #f))
  (define pictures (make-hash))           ; name -> bytes, or a sentence that says why there are none
  (define charts (make-hash))
  (define settings (make-hash))
  (define unders (make-hash))
  (define master-parts (make-hash))
  (define losses '())                     ; of the slide that is being read
  (define (lose! what words) (set! losses (cons (cons what words) losses)))
  (define count 0)
  (define (next!) (set! count (add1 count)) count)

  ;; The name of a picture that can be shown, or #f after saying why there is none.
  (define (picture-named href)
    (define name (string->immutable-string (regexp-replace #rx"^[.]/" (or href "") "")))
    (define its
      (hash-ref! pictures name
                 (lambda ()
                   (with-handlers ([exn:fail? (lambda (_) "A picture is too large, or damaged, and is not shown.")])
                     (define bs (and (not (string=? name "")) (office-part f name (min largest-picture picture-room))))
                     (cond [(not bs) "A picture is missing from the file."]
                           [(or (regexp-match? #rx#"^(\211PNG|\377\330\377|GIF8|BM)" bs) (looks-like-drawing? bs)) (set! picture-room (- picture-room (bytes-length bs))) (bytes->immutable-bytes bs)]
                           [else (define kind (regexp-match #rx"[.]([A-Za-z0-9]+)$" name))
                                 (format "A picture in a format that Rackmac does not show (~a) is left out." (if kind (string-upcase (cadr kind)) "unknown"))])))))
    (cond [(bytes? its) name] [else (lose! 'picture its) #f]))

  ;; ---- fills and lines

  ;; What a look says that it is filled with, as rackmac-pptx/main.rkt has fills. usual: what one that says nothing has.
  (define (fill-of st look [properties 'style:graphic-properties] [usual #f])
    (define (its name) (said look properties name))
    (define color (color-of (its 'draw:fill-color)))
    (define opacity (or (part-of-one (its 'draw:opacity)) 1.0))
    (define fading (let ([name (its 'draw:opacity-name)]) (and name (style-named st 'draw:opacity name))))
    (case (or (its 'draw:fill) usual)
      [("solid")
       (define ends (and fading (list (or (part-of-one (x-attr fading 'draw:start)) 1.0) (or (part-of-one (x-attr fading 'draw:end)) 1.0))))
       (cond [(not color) #f]
             [ends (gradient fading (list (cons 0.0 (faded color (first ends))) (cons 1.0 (faded color (second ends)))))]
             [else (faded color opacity)])]
      [("gradient")
       (define g (style-named st 'draw:gradient (or (its 'draw:fill-gradient-name) "")))
       (define stops
         (for*/list ([s (in-list (elements-of g 'loext:gradient-stop))] [at (in-value (string->number (x-attr s 'svg:offset "") 10))] [c (in-value (color-of (x-attr s 'loext:color-value)))]
                     #:when (and c (real? at)))
           (cons (max 0.0 (min 1.0 (exact->inexact at))) (faded c opacity))))
       (define (end color strength) (let ([c (color-of (x-attr g color))]) (and c (faded (darker c (or (part-of-one (x-attr g strength)) 1.0)) opacity))))
       (cond [(not g) color]
             [(and (pair? stops) (pair? (cdr stops))) (gradient g (thinner (sort stops < #:key car) fading))]
             [else (define-values (from to) (values (end 'draw:start-color 'draw:start-intensity) (end 'draw:end-color 'draw:end-intensity)))
                   (and from to (gradient g (thinner (list (cons 0.0 from) (cons 1.0 to)) fading)))])]
      [("bitmap")
       (define e (style-named st 'draw:fill-image (or (its 'draw:fill-image-name) "")))
       (define name (and e (picture-named (x-attr e 'xlink:href))))
       (define size (and name (not (member (its 'style:repeat) '("stretch" "no-repeat"))) (picture-points (hash-ref pictures name))))
       (define seen (if (< opacity 1.0) (hasheq 'opacity opacity) (hasheq)))
       (define (side key own) (let ([n (points (its key))]) (if (and n (positive? n)) n own)))
       (cond [(not name) #f]
             [size (define at (case (its 'draw:fill-image-ref-point) [("top-left") "tl"] [("top") "t"] [("top-right") "tr"] [("left") "l"] [("right") "r"] [("bottom-left") "bl"] [("bottom") "b"] [("bottom-right") "br"] [else "ctr"]))
                   (list 'picture name #f (hash-set seen 'tile (list 0.0 0.0 (side 'draw:fill-image-width (car size)) (side 'draw:fill-image-height (cdr size)) at)))]
             [else (list 'picture name #f seen)])]
      [("hatch") (lose! 'fill "Hatching is not shown.") (and (equal? (its 'draw:fill-hatch-solid) "true") color (faded color opacity))]
      [else #f]))

  ;; frame?: a text box or a picture, which has neither fill nor line unless it says so
  (define (line-of st look frame?)
    (define (its name) (said look 'style:graphic-properties name))
    (define kind (or (its 'draw:stroke) (if frame? "none" "solid")))
    (define color (or (color-of (its 'svg:stroke-color)) "#000000"))
    (define wide (max 0.5 (or (points (its 'svg:stroke-width)) 0.0)))
    (define (arrow? name) (let ([v (its name)]) (and v (not (string=? v "")))))
    (and (not (string=? kind "none"))
         (vector wide (faded color (or (part-of-one (its 'svg:stroke-opacity)) 1.0))
                 (if (string=? kind "dash") (dash-of (style-named st 'draw:stroke-dash (or (its 'draw:stroke-dash) "")) wide) 'solid)
                 (arrow? 'draw:marker-start) (arrow? 'draw:marker-end))))

  ;; ---- text

  (define (place-with st look dark?) (place look dark? (marks-of st look dark?) (make-hash)))
  (define (place-in-span st outer name)
    (hash-ref! (place-spans outer) name (lambda () (place-with st (look-over st (place-look outer) "text" name) (place-dark? outer)))))

  ;; What the text of a shape begins with. ground: the colour behind it, or #f.
  (define (setting-of st family name text-style ground)
    (define dark? (and ground (dark-color? ground)))
    (hash-ref! settings (list st family name text-style dark?)
               (lambda ()
                 (define chain (style-chain st family name))
                 (define (worded look) (if text-style (look-over st look "paragraph" text-style) look))
                 ;; the text of an outline has a style for each level, and what the shape says of its own goes over all of them
                 (define-values (own outline)
                   (let-values ([(own from) (splitf-at chain (lambda (e) (not (regexp-match? #rx"-outline1$" (x-attr e 'style:name "")))))])
                     (values own (and (pair? from) (regexp-replace #rx"1$" (x-attr (car from) 'style:name "") "")))))
                 (define look (worded (style-look st family name)))
                 (define (level-look level)
                   (define named (format "~a~a" outline (add1 level)))
                   (if (or (zero? level) (null? (style-chain st family named)))
                       look
                       (worded (for/fold ([look (style-look st family named)]) ([e (in-list (reverse own))]) (look-with look e)))))
                 (setting look (and outline level-look)
                          (levels-of (for/or ([e (in-list chain)]) (element e 'style:graphic-properties 'text:list-style)))
                          dark? (make-hash)))))
  (define list-levels (make-hash))
  (define (levels-named st name) (hash-ref! list-levels (cons st name) (lambda () (levels-of (style-named st 'text:list-style name)))))

  ;; The paragraphs in these elements. fields: a hash from the name of a field's element to what it shows here. next-block!: gives a number for each.
  (define (text-blocks st elements its fields [next-block! (counter)])
    (define counts (new-counts))
    (define kinds (make-vector max-levels #f))      ; of each level, what the last paragraph was numbered as
    (define (forget! from) (for ([i (in-range from max-levels)]) (vector-set! counts i #f) (vector-set! kinds i #f)))

    ;; levels, level: of the list that it is in, or #f; labelled?: whether it begins an item; start: the number that the item is given
    (define (paragraph e levels level labelled? start)
      (define at (or level 0))
      (define style (x-attr e 'text:style-name))
      (define letters
        (hash-ref! (setting-places its) (cons (and (setting-levels its) at) style)
                   (lambda ()
                     (define base (if (setting-levels its) ((setting-levels its) at) (setting-look its)))
                     (place-with st (if style (look-over st base "paragraph" style) base) (setting-dark? its)))))
      (define look (place-look letters))
      (define (say name) (said look 'style:paragraph-properties name))
      (define content (normalize-inlines (joined-runs (inlines st (x-kids e) letters fields))))
      ;; an empty one is as high as the last letters that were in it
      (define spans (if (null? content) (filter values (map (lambda (k) (x-attr k 'text:style-name)) (elements-of e 'text:span))) '()))
      (define first-marks (cond [(pair? content) (inline-marks (car content))] [(pair? spans) (place-marks (place-in-span st letters (last spans)))] [else (place-marks letters)]))
      (define sign (and levels (vector-ref levels at)))
      (define kind (and sign labelled? (pair? content) (if (eq? (x-name sign) 'text:list-level-style-number) (map (lambda (key) (x-attr sign key)) number-keys) 'bullet)))
      (define label
        (cond [(pair? kind)
               (unless (equal? kind (vector-ref kinds at)) (vector-set! counts at #f))
               (count-item! counts levels at start)
               (forget! (add1 at))
               (vector-set! kinds at kind)
               (label-of counts levels at)]
              [(null? content) ""]
              [else (when labelled? (forget! at)) (if kind (label-of counts levels at) "")]))
      (unless levels (when (pair? content) (forget! 0)))
      (define in (level-indents sign))
      (define (length name) (or (points (say name)) 0.0))
      (define line (say 'fo:line-height))
      (define margin (max 0.0 (+ (length 'fo:margin-left) (if sign (car in) 0.0))))
      (para (next-block!)
            (hasheq 'tabs (for/list ([t (in-list (if style (tab-stops st style) '()))])       ; from the margin on
                            (cons (+ margin (/ (first t) 20)) (case (second t) [("center") 'center] [("right" "decimal") 'right] [else 'left])))
                    'align (case (say 'fo:text-align) [("center") 'center] [("end" "right") 'right] [("justify") 'justify] [else 'left])
                    'margin margin
                    'indent (+ (length 'fo:text-indent) (if (and sign labelled?) (cdr in) 0.0))
                    'line (cond [(part-of-one line) => (lambda (n) (cons 'part (max 0.1 (min 20.0 n))))]
                                [(points line) => (lambda (n) (if (positive? n) (cons 'points (min 1000.0 n)) '(part . 1.0)))]
                                [else '(part . 1.0)])
                    'before (cons 'points (max 0.0 (length 'fo:margin-top))) 'after (cons 'points (max 0.0 (length 'fo:margin-bottom)))
                    'level at 'rtl? (equal? (say 'style:writing-mode) "rl-tb") 'size (hash-ref first-marks 'size)
                    'bullet (and (not (string=? label "")) (bullet-of sign label (pair? kind) first-marks)))
            'body content))

    (define (list-blocks e style level)
      (define name (or (x-attr e 'text:style-name) style))
      (for/list ([i (in-list (x-elements e))] #:when (memq (x-name i) '(text:list-item text:list-header)))
        (define item-style (or (x-attr i 'text:style-override) name))
        (define levels (if item-style (levels-named st item-style) (setting-lists its)))
        (for/fold ([made '()] [first? (eq? (x-name i) 'text:list-item)] #:result (reverse made)) ([k (in-list (x-elements i))])
          (case (x-name k)
            [(text:p text:h) (values (cons (paragraph k levels level first? (x-attr i 'text:start-value)) made) #f)]
            [(text:list) (values (cons (list-blocks k name (min (sub1 max-levels) (add1 level))) made) first?)]
            [else (values made first?)]))))
    (flatten
     (for/list ([e (in-list elements)])
       (case (x-name e)
         [(text:p text:h) (paragraph e #f #f #f #f)]
         [(text:list) (list-blocks e #f 0)]
         [else '()]))))

  (define (inlines st kids letters fields)
    (define space? #t)                    ; whether a space that comes now is one too many
    (define (say s marks)
      (cond [(string=? s "") '()]
            [else (set! characters-left (- characters-left (string-length s)))
                  (cond [(negative? characters-left) (lose! 'size "There is too much on this slide to be shown whole.") '()]
                        [else (list (run s marks))])]))
    (define (words s its more)
      (define t (regexp-replace* #px"[ \t\r\n\f\v]+" s " "))
      (define shown (if (and space? (string-prefix? t " ")) (substring t 1) t))
      (unless (string=? t "") (set! space? (string-suffix? t " ")))
      (say (as-said (place-look its) (string-replace shown "\u0000" "")) (with-more its more)))
    (define (with-more its more) (if more (hash-set (hash-set (place-marks its) 'link more) 'underline #t) (place-marks its)))
    (let all ([kids kids] [its letters] [link #f])
      (append*
       (for/list ([k (in-list kids)])
         (cond
           [(string? k) (words k its link)]
           [(not (x? k)) '()]
           [else
            (case (x-name k)
              [(text:span) (let ([name (x-attr k 'text:style-name)]) (all (x-kids k) (if name (place-in-span st its name) its) link))]
              [(text:s) (set! space? #f) (say (make-string (count-of (x-attr k 'text:c) 1 1000) #\space) (with-more its link))]
              [(text:tab) (set! space? #f) (say "\t" (with-more its link))]
              [(text:line-break) (set! space? #t) (list (atom 'break #f "\n" (place-marks its)))]
              [(text:a) (all (x-kids k) its (or (target-of (x-attr k 'xlink:href "")) link))]
              [(office:annotation text:note text:bookmark text:soft-page-break) '()]
              [(text:ruby) (let ([base (element k 'text:ruby-base)]) (if base (all (x-kids base) its link) '()))]
              [else
               (define shown (hash-ref fields (x-name k) #f))
               (if shown (begin (set! space? #f) (say (plain-words shown) (with-more its link))) (all (x-kids k) its link))])])))))

  ;; ---- shapes

  ;; The frames of these elements. st: the styles that they name. master?: of a master page, whose own placeholders do not show.
  ;; ground: what is behind them, a colour or #f. fields: as for text-blocks.
  (define (frames-of elements st ground fields #:master? [master? #f])
    (append*
     (for/list ([e (in-list elements)])
       (set! frames-left (sub1 frames-left))
       (cond
         [(negative? frames-left) (lose! 'size "There is too much on this slide to be shown whole.") '()]
         [(or (and (equal? (x-attr e 'presentation:placeholder) "true") (not (and (place-of-element e) (to-fill-in? e)))) (member (x-attr e 'draw:display) '("none" "printer"))) '()]
         [(and master? (member (x-attr e 'presentation:class) '("title" "subtitle" "outline" "notes" "page" "handout"))) '()]
         [else
          (define made
            (case (x-name e)
              [(draw:g draw:a) (frames-of (x-elements e) st ground fields #:master? master?)]
              [(draw:frame) (read-frame e st ground fields)]
              [(draw:custom-shape draw:rect draw:circle draw:ellipse draw:line draw:connector draw:measure draw:polyline draw:polygon draw:regular-polygon draw:path draw:caption)
               (read-shape e st ground fields)]
              [(dr3d:scene) (lose! 'object "A drawing in three dimensions is not shown.") (instead-of e "3-D drawing")]
              [(draw:control) (lose! 'object "A field or a button of a form is not shown.") '()]
              [else '()]))
          (leading (with-place made e) (if (eq? (x-name e) 'draw:a) (target-of (x-attr e 'xlink:href "")) (click-of e)))]))))

  ;; The last frame of a thing has its words, and is what a person clicks on.
  (define (with-place made e)
    (define place (place-of-element e))
    (if (and place (pair? made) (not (memq (x-name e) '(draw:g draw:a))))
        (append (drop-right made 1) (list (let ([f (last made)]) (struct-copy frame f [attrs (hash-set (frame-attrs f) 'place place)]))))
        made))
  ;; Where something is: (values matrix width height), with the matrix from its own top left to the slide's.
  (define (place-in e)
    (define (its name) (or (points (x-attr e name)) 0.0))
    (define-values (x y) (values (its 'svg:x) (its 'svg:y)))
    (define moved (transform-of (x-attr e 'draw:transform)))
    (define-values (ox oy) (moved-point moved x y))
    (values (append (take moved 4) (list ox oy)) (max 0.0 (its 'svg:width)) (max 0.0 (its 'svg:height))))
  ;; How far it is turned, clockwise in degrees.
  (define (turn-of m) (let ([d (* 57.29577951308232 (atan (second m) (first m)))]) (if (< (abs d) 0.5) 0 (/ (round (* 1000 (if (negative? d) (+ d 360) d))) 1000))))
  (define (box-of m w h)
    (define-values (cx cy) (moved-point m (/ w 2) (/ h 2)))
    (rect (- cx (/ w 2)) (- cy (/ h 2)) w h))
  ;; An outline in a shape's own place, from the top left of its box.
  (define (placed steps m w h)
    (define b (box-of m w h))
    (set! steps-left (- steps-left (length steps)))
    (cond [(negative? steps-left) (lose! 'size "There is too much on this slide to be shown whole.") '()]
          [else (moved-steps steps (append (take m 4) (list (- (fifth m) (rect-x b)) (- (sixth m) (rect-y b)))))]))
  (define (instead-of e words)
    (define-values (m w h) (place-in e))
    (list (frame (next!) 'shape (box-of m w h) empty-flow-doc (hasheq 'instead words))))
  (define (about e) (let ([d (or (element e 'svg:title) (element e 'svg:desc))]) (and d (string->immutable-string (x-text d)))))
  (define (style-of e)
    (cond [(x-attr e 'presentation:style-name) => (lambda (name) (values "presentation" name))]
          [else (values "graphic" (x-attr e 'draw:style-name))]))
  (define (some h . all) (let on ([h h] [all all]) (if (null? all) h (on (if (cadr all) (hash-set h (car all) (cadr all)) h) (cddr all)))))

  ;; What is said of the words of a shape, and the words. area: where they go in a shape that is not turned, as (list x y w h).
  (define (text-in e elements st look m w h area ground fill fields #:frame? frame?)
    (define-values (family name) (style-of e))
    (define behind (or (fill-color fill) ground))
    (define blocks (text-blocks st elements (setting-of st family name (x-attr e 'draw:text-style-name) behind) fields))
    (define (its key) (said look 'style:graphic-properties key))
    (define (inset side) (max 0.0 (or (points (its side)) (points (its 'fo:padding)) 0.0)))
    ;; what the shape adds goes against the clock
    (define (upright mode) (and (member mode '("tb-rl" "tb-lr" "bt-lr")) mode))
    (define said-turn (let* ([own (element e 'draw:enhanced-geometry)] [n (and own (string->number (x-attr own 'draw:text-rotate-angle "0") 10))]) (if (rational? n) n 0)))
    (define of-words (modulo (+ (* -90 (inexact->exact (round (/ said-turn 90)))) (case (for*/or ([group '(style:graphic-properties style:paragraph-properties)] [name '(loext:writing-mode style:writing-mode)]) (upright (said look group name))) [("tb-rl" "tb-lr") 90] [("bt-lr") 270] [else 0])) 360))
    (define words? (for/or ([b (in-list blocks)]) (pair? (text-block-content b))))
    (define editing (if (and (place-of-element e) (holder-in e)) (to-type (holder-in e) blocks) (hasheq)))
    (define-values (x y wide high) (apply values area))
    (define-values (left top right bottom) (values (inset 'fo:padding-left) (inset 'fo:padding-top) (inset 'fo:padding-right) (inset 'fo:padding-bottom)))
    (define (scale key) (or (part-of-one (its (string->symbol (string-append "draw:" key)))) (part-of-one (its (string->symbol (string-append "loext:" key))))))
    (define fits? (or (equal? (its 'style:shrink-to-fit) "true") (equal? (its 'draw:fit-to-size) "shrink-to-fit")))
    (define smaller (and fits? (scale "fit-to-size-font-scale")))
    (define closer (and fits? (scale "fit-to-size-spacing")))
    ;; the text stands in the shape as one block, as wide as it is; of a single paragraph that is how it is aligned
    (define shown
      (case (and words? (null? (cdr blocks)) (its 'draw:textarea-horizontal-align))
        [("center") (aligned blocks 'center)]
        [("right") (aligned blocks 'right)]
        [else blocks]))
    (define-values (text-box turn) (turned-room w h (list (+ x left) (+ y top) (max 1.0 (- wide left right)) (max 1.0 (- high top bottom))) (turn-of m) (turn-of m) of-words))
    (values
     (if words? shown '())
     (hash-set* (both editing (if turn (hasheq 'text-turn turn) (hasheq))) 'text-box text-box
             'anchor (case (its 'draw:textarea-vertical-align) [("middle") 'middle] [("bottom") 'bottom] [else 'top])
             'wrap? (if frame? (not (equal? (its 'draw:auto-grow-width) "true")) (not (equal? (its 'fo:wrap-option) "no-wrap")))
             'fit (vector (max 0.1 (min 1.0 (or smaller 1.0))) (max 0.0 (min 0.9 (- 1.0 (or closer 1.0)))) fits?))))
  (define (both a b) (for/fold ([a a]) ([(k v) (in-hash b)]) (hash-set a k v)))

  (define (read-shape e st ground fields)
    (define-values (family name) (style-of e))
    (define look (style-look st family name))
    (define-values (m w h pieces area) (outline-of e))
    (define fill (fill-of st look 'style:graphic-properties "solid"))
    (define line (line-of st look #f))
    (define-values (blocks words) (text-in e (x-elements e) st look m w h area ground (and (ormap piece-filled? pieces) fill) fields #:frame? #f))
    (define all (if (null? pieces) (list (piece '() #f #f)) pieces))
    (define b (box-of m w h))
    (for/list ([p (in-list all)] [left (in-range (sub1 (length all)) -1 -1)])
      (define its (hasheq 'outline (placed (piece-steps p) m w h) 'fill (and (piece-filled? p) fill) 'line (and (piece-lined? p) line)))
      ;; the words stand on all of it
      (if (zero? left)
          (frame (next!) 'shape b (if (null? blocks) empty-flow-doc (make-flow-doc blocks)) (some (both its words) 'alt (about e)))
          (frame (next!) 'shape b empty-flow-doc its))))

  ;; -> matrix, width, height, its pieces, and where its words go
  (define (outline-of e)
    (define (its name) (or (points (x-attr e name)) 0.0))
    (define (whole m w h steps #:filled? [filled? #t] #:area [area (list 0.0 0.0 w h)]) (values m w h (list (piece steps filled? #t)) area))
    (define (between x1 y1 x2 y2 steps)        ; steps: from the slide's top left
      (define moved (transform-of (x-attr e 'draw:transform)))
      (define-values (x y) (values (min x1 x2) (min y1 y2)))
      (define-values (ox oy) (moved-point moved x y))
      (whole (append (take moved 4) (list ox oy)) (abs (- x2 x1)) (abs (- y2 y1)) (moved-steps steps (list 1.0 0.0 0.0 1.0 (- x) (- y))) #:filled? #f))
    (define-values (m w h) (place-in e))
    (define view (x-attr e 'svg:viewBox))
    (case (x-name e)
      [(draw:line draw:connector draw:measure)
       (define-values (x1 y1 x2 y2) (values (its 'svg:x1) (its 'svg:y1) (its 'svg:x2) (its 'svg:y2)))
       (define straight (list (list 'move x1 y1) (list 'line x2 y2)))
       ;; the way of a connector is in hundredths of a millimetre; it holds when it leads to its end
       (define way
         (let ([d (and (eq? (x-name e) 'draw:connector) (x-attr e 'svg:d))])
           (define steps (if d (path-steps d) '()))
           (and (pair? steps) (pair? (cdr steps)) (not (equal? (last steps) '(close)))
                (let ([k 0.028346456692913385] [from (first steps)])
                  (define there (moved-steps steps (list k 0.0 0.0 k (- x1 (* k (second from))) (- y1 (* k (third from))))))
                  (define-values (ex ey) (apply values (take-right (last there) 2)))
                  (and (< (abs (- ex x2)) 2) (< (abs (- ey y2)) 2) there)))))
       (between x1 y1 x2 y2 (or way straight))]
      [(draw:custom-shape)
       (define g (element e 'draw:enhanced-geometry))
       (define-values (pieces area) (if g (custom-shape g w h) (values '() (list 0.0 0.0 w h))))
       (cond [(pair? pieces) (values m w h pieces area)]
             [else (when g (lose! 'shape "Some shapes are shown as plain boxes.")) (whole m w h (rounded-steps w h 0.0))])]
      [(draw:rect draw:caption) (whole m w h (rounded-steps w h (max 0.0 (or (points (x-attr e 'draw:corner-radius)) (points (x-attr e 'svg:rx)) 0.0))))]
      [(draw:circle draw:ellipse)
       (define-values (rx ry) (values (or (points (x-attr e 'svg:rx)) (points (x-attr e 'svg:r)) (/ w 2)) (or (points (x-attr e 'svg:ry)) (points (x-attr e 'svg:r)) (/ h 2))))
       (define-values (wide high) (values (* 2.0 (max 0.0 rx)) (* 2.0 (max 0.0 ry))))
       (define middle? (and (x-attr e 'svg:cx) (x-attr e 'svg:cy)))
       (define-values (ox oy) (if middle? (moved-point (transform-of (x-attr e 'draw:transform)) (- (its 'svg:cx) rx) (- (its 'svg:cy) ry)) (values (fifth m) (sixth m))))
       (define kind (case (x-attr e 'draw:kind) [("section") 'section] [("cut") 'cut] [("arc") 'arc] [else 'full]))
       (define (angle name) (let ([n (string->number (regexp-replace #rx"deg$" (x-attr e name "0") "") 10)]) (if (rational? n) n 0)))
       (whole (append (take m 4) (list ox oy)) wide high
              (ellipse-steps wide high #:from (angle 'draw:start-angle) #:to (angle 'draw:end-angle) #:kind kind) #:filled? (not (eq? kind 'arc))
              #:area (list (* 0.1465 wide) (* 0.1465 high) (* 0.707 wide) (* 0.707 high)))]
      [(draw:polyline draw:polygon)
       (define closed? (eq? (x-name e) 'draw:polygon))
       (whole m w h (fitted-steps (points-steps (x-attr e 'draw:points "") closed?) view w h) #:filled? closed?)]
      [(draw:path)
       (define steps (fitted-steps (path-steps (x-attr e 'svg:d "")) view w h))
       (whole m w h steps #:filled? (and (memq 'close (map car steps)) #t))]
      [(draw:regular-polygon)
       (define corners (max 3 (count-of (x-attr e 'draw:corners) 3 1000)))
       (define sharp (and (equal? (x-attr e 'draw:concave) "true") (- 1.0 (max 0.0 (min 1.0 (or (part-of-one (x-attr e 'draw:sharpness)) 0.0))))))
       (define n (if sharp (* 2 corners) corners))
       (define steps
         (for/list ([i (in-range n)])
           (define a (* 6.283185307179586 (/ i n)))
           (define r (if (and sharp (odd? i)) sharp 1.0))
           (list (if (zero? i) 'move 'line) (* w 0.5 (+ 1 (* r (sin a)))) (* h 0.5 (- 1 (* r (cos a)))))))
       (whole m w h (append steps '((close))))]))

  (define (read-frame e st ground fields)
    (define-values (family name) (style-of e))
    (define look (style-look st family name))
    (define-values (m w h) (place-in e))
    (define b (box-of m w h))
    (define box-steps (placed (rounded-steps w h 0.0) m w h))
    (define fill (fill-of st look))
    (define line (line-of st look #t))
    (define kids (x-elements e))
    (define (one what) (findf (lambda (k) (eq? (x-name k) what)) kids))
    (define images (pixels-first (filter (lambda (k) (eq? (x-name k) 'draw:image)) kids)))
    ;; the first of its pictures that can be shown; what is said of the others is of no use then
    (define (picture)
      (define before losses)
      (define name (for/or ([i (in-list images)]) (picture-named (x-attr i 'xlink:href))))
      (when name (set! losses before))
      (cond
        [name
         (define crop (picture-crop look (hash-ref pictures name)))
         (list (frame (next!) 'image b name (some (hasheq 'outline box-steps 'fill #f 'line line) 'crop crop 'turn (and (not (zero? (turn-of m))) (list (turn-of m) #f #f)) 'alt (about e))))]
        [else (list (frame (next!) 'shape b empty-flow-doc (hasheq 'instead "Picture")))]))
    (define (object o)
      (define folder (regexp-replace #rx"^[.]/" (x-attr o 'xlink:href "") ""))
      (define its (hash-ref! charts folder (lambda () (and (chart-in? f folder) (read-odf-chart f folder)))))
      (cond [(string? its) (lose! 'chart its) (list (frame (next!) 'shape b empty-flow-doc (hasheq 'instead its)))]
            [its (list (frame (next!) 'shape b empty-flow-doc (hasheq 'chart its 'alt (chart-words its))))]
            [(pair? images) (picture)]
            [else (lose! 'object "An object from another program is not shown.") (list (frame (next!) 'shape b empty-flow-doc (hasheq 'instead "Object")))]))
    (cond
      [(one 'draw:text-box)
       => (lambda (box)
            (define-values (blocks words) (text-in e (x-elements box) st look m w h (list 0.0 0.0 w h) ground fill fields #:frame? #t))
            (define kind (case (x-attr e 'presentation:class) [("title") 'title] [("subtitle") 'subtitle] [("outline") 'body] [else 'shape]))
            (if (and (null? blocks) (not fill) (not line) (not (place-of-element e)))
                '()
                (list (frame (next!) kind b (if (null? blocks) empty-flow-doc (make-flow-doc blocks))
                             (some (both (hasheq 'outline box-steps 'fill fill 'line line) words) 'alt (about e)
                                   'hint (and (null? blocks) (case kind [(title) "Click to add a title"] [(subtitle body) "Click to add text"] [else #f])))))))]
      [(one 'table:table) => (lambda (t) (read-table t st b ground fields (about e)))]
      [(or (one 'draw:object) (one 'draw:object-ole)) => object]
      [(or (one 'draw:plugin) (one 'draw:applet) (one 'draw:floating-frame))
       (lose! 'object "A film, a sound or another program's part cannot be played here.")
       (if (pair? images) (picture) (list (frame (next!) 'shape b empty-flow-doc (hasheq 'instead "Film or sound"))))]
      [(pair? images) (picture)]
      [else '()]))

  ;; ---- tables

  (define (read-table t st b ground fields alt)
    ;; its columns or rows, each as often as it is repeated; those without a cell take of the room for cells too
    (define (repeated what groups times most)
      (define-values (found left)
        (let all ([e t] [found '()] [left (min most (max 0 cells-left))])
          (for/fold ([found found] [left left]) ([k (in-list (x-elements e))] #:break (zero? left))
            (cond [(eq? (x-name k) what)
                   (define n (min left (max 1 (count-of (x-attr k times) 1 most-columns))))
                   (values (append (make-list n k) found) (- left n))]
                  [(memq (x-name k) groups) (all k found left)]
                  [else (values found left)]))))
      (when (and (zero? left) (< cells-left most)) (lose! 'size "A table is too large to be shown whole."))
      (set! cells-left (- cells-left (length found)))
      (reverse found))
    (define columns (repeated 'table:table-column '(table:table-columns table:table-header-columns table:table-column-group) 'table:number-columns-repeated most-columns))
    (define rows (repeated 'table:table-row '(table:table-rows table:table-header-rows table:table-row-group) 'table:number-rows-repeated most-cells))
    (define wide (length columns))
    (define-values (n-rows last-row last-column) (values (length rows) (sub1 (length rows)) (sub1 wide)))
    (define widths
      (for/list ([c (in-list columns)] [_ (in-range wide)])
        (max 1.0 (or (points (said (style-look st "table-column" (x-attr c 'table:style-name)) 'style:table-column-properties 'style:column-width)) (/ (rect-w b) (max 1 wide))))))
    (define column-styles (for/vector ([c (in-list columns)] [_ (in-range wide)]) (x-attr c 'table:default-cell-style-name)))
    ;; what the design of the table says of a cell: styles, the strongest last
    (define design (for/first ([d (in-list (elements-of (element common 'office:styles) 'table:table-template))]
                               #:when (equal? (or (x-attr d 'table:name) (x-attr d 'text:style-name)) (x-attr t 'table:template-name ""))) d))
    (define (use? key) (equal? (x-attr t key) "true"))
    (define (designed r c)
      (define (part when? . names)
        (define s (and when? design (for/or ([n (in-list names)]) (element design n))))
        (if s (list (or (x-attr s 'table:style-name) (x-attr s 'text:style-name) "")) '()))
      (append (part #t 'table:body)
              (part (use? 'table:use-banding-rows-styles) (if (even? r) 'table:even-rows 'table:odd-rows))
              (part (use? 'table:use-banding-columns-styles) (if (even? c) 'table:even-columns 'table:odd-columns))
              (part (and (use? 'table:use-last-column-styles) (= c last-column)) 'table:last-column)
              (part (and (use? 'table:use-first-column-styles) (= c 0)) 'table:first-column)
              (part (and (use? 'table:use-last-row-styles) (= r last-row)) 'table:last-row)
              (part (and (use? 'table:use-first-row-styles) (= r 0)) 'table:first-row)))
    (define cell-settings (make-hash))
    (define (cell-setting names)
      (hash-ref! cell-settings names
                 (lambda ()
                   (define look (for/fold ([look (style-look st "graphic" #f)]) ([n (in-list names)]) (look-over st look "table-cell" n)))
                   ;; the defaults of shapes say nothing of a cell's fill
                   (define own (for/fold ([look (hasheq)]) ([n (in-list names)]) (look-over st look "table-cell" n)))
                   (define fill (or (fill-of st own) (and (not (equal? (said own 'style:graphic-properties 'draw:fill) "none")) (color-of (said own 'style:table-cell-properties 'fo:background-color)))))
                   (define behind (or (fill-color fill) ground))
                   (list own fill (setting look #f (levels-of #f) (and behind (dark-color? behind)) (make-hash))))))
    (define (cell-of e r c)
      (define names (append (designed r c) (filter values (list (or (x-attr e 'table:style-name) (x-attr (list-ref-row r) 'table:default-cell-style-name) (vector-ref column-styles c))))))
      (define-values (own fill its) (apply values (cell-setting names)))
      (define (graphic key) (said own 'style:graphic-properties key))
      (define (any key) (or (graphic key) (said own 'style:table-cell-properties key) (said own 'style:paragraph-properties key)))
      (define (edge side)
        (define l (border-of (or (any (string->symbol (format "fo:border-~a" side))) (any 'fo:border))))
        (and l (vector (first l) (third l) (case (second l) [(dotted) 'sysDot] [(dashed fine-dashed) 'dash] [(dash-dot) 'dashDot] [else 'solid]) #f #f)))
      (define (inset side usual) (max 0.0 (or (points (any (string->symbol (format "fo:padding-~a" side)))) (points (any 'fo:padding)) usual)))
      (define blocks (text-blocks st (x-elements e) its fields next!))
      (define place (place-of-element e))
      (cell (next!)
            (hash-set* (if place (hash-set (to-type e blocks) 'place place) (hasheq)) 'column c 'text-turn (case (or (any 'loext:writing-mode) (any 'style:writing-mode)) [("tb-rl" "tb-lr") 90] [("bt-lr") 270] [else #f]) 'fill fill 'lines (vector (edge 'left) (edge 'top) (edge 'right) (edge 'bottom))
                    'insets (list (inset 'left 7.2) (inset 'top 3.6) (inset 'right 7.2) (inset 'bottom 3.6))
                    'anchor (case (or (graphic 'draw:textarea-vertical-align) (any 'style:vertical-align)) [("middle") 'middle] [("bottom") 'bottom] [else 'top]))
            (max 1 (count-of (x-attr e 'table:number-columns-spanned) 1 (max 1 (- wide c)))) (max 1 (count-of (x-attr e 'table:number-rows-spanned) 1 (max 1 (- n-rows r))))
            blocks))
    (define row-vector (list->vector rows))
    (define (list-ref-row r) (vector-ref row-vector r))
    (define made
      (for/list ([e (in-list rows)] [r (in-naturals)] #:break (negative? cells-left))
        (define its-height (let ([look (style-look st "table-row" (x-attr e 'table:style-name))])
                             (or (points (said look 'style:table-row-properties 'style:row-height)) (points (said look 'style:table-row-properties 'style:min-row-height)) 0.0)))
        (define cells
          (for/fold ([made '()] [c 0] #:result (reverse made)) ([k (in-list (x-elements e))] #:break (or (>= c wide) (negative? cells-left)))
            (define times (max 1 (count-of (x-attr k 'table:number-columns-repeated) 1 most-columns)))
            (case (x-name k)
              [(table:covered-table-cell) (values made (+ c times))]
              [(table:table-cell)
               (for/fold ([made made] [c c]) ([_ (in-range times)] #:break (>= c wide))
                 (set! cells-left (sub1 cells-left))
                 (if (negative? cells-left) (values made c) (values (cons (cell-of k r c) made) (add1 c))))]
              [else (values made c)])))
        (row (next!) (hasheq 'height (max 0.0 its-height)) cells)))
    (when (negative? cells-left) (lose! 'size "A table is too large to be shown whole."))
    (if (or (null? made) (zero? wide))
        '()
        (list (frame (next!) 'table b (make-flow-doc (list (table (next!) (hasheq 'widths widths) made))) (some (hasheq) 'alt alt)))))

  ;; What can be moved: not what is glued to others or has a part outside its box. One that is turned has its corners elsewhere, so it stays as large as it is.
  (define (movable-of e place)
    (define (all-there? . names) (andmap (lambda (n) (points (x-attr e n))) names))
    (define (whole m w h resize?) (movable place (box-of m w h) (turn-of m) #f #f (and resize? (zero? (turn-of m)) (not (x-attr e 'draw:transform))) #f))
    (case (x-name e)
      [(draw:frame draw:custom-shape draw:rect draw:ellipse draw:circle draw:polyline draw:polygon draw:regular-polygon draw:path)
       (cond [(or (not (all-there? 'svg:width)) (x-attr e 'svg:cx)) #f]
             [else (define-values (m w h) (place-in e))
                   (whole m w h (and (all-there? 'svg:height) (not (element e 'table:table))))])]
      [(draw:line)
       (cond [(or (x-attr e 'draw:transform) (not (all-there? 'svg:x1 'svg:y1 'svg:x2 'svg:y2))) #f]
             [else (define-values (x1 y1 x2 y2) (apply values (map (lambda (n) (points (x-attr e n))) '(svg:x1 svg:y1 svg:x2 svg:y2))))
                   (movable place (rect (min x1 x2) (min y1 y2) (abs (- x2 x1)) (abs (- y2 y1))) 0 #f #f #t #f)])]
      [(draw:g)
       (define inside (map (lambda (k) (movable-of k '())) (filter (lambda (k) (hash-ref places k #f)) (x-elements e))))
       (cond [(or (null? inside) (not (andmap values inside))) #f]
             [else (define boxes (map movable-box inside))
                   (define-values (left top) (values (apply min (map rect-x boxes)) (apply min (map rect-y boxes))))
                   (define (far start size) (apply max (map (lambda (b) (+ (start b) (size b))) boxes)))
                   (movable place (rect left top (- (far rect-x rect-w) left) (- (far rect-y rect-h) top)) 0 #f #f #f #f)])]
      [else #f]))

  ;; ---- slides

  (define (page-look st e) (style-look st "drawing-page" (and e (x-attr e 'draw:style-name))))
  (define (page-says look name) (said look 'style:drawing-page-properties name))
  (define declared        ; (cons element's-name name) -> its words
    (for/hash ([e (in-list (x-elements body))] #:when (memq (x-name e) '(presentation:footer-decl presentation:header-decl presentation:date-time-decl)))
      (values (cons (x-name e) (x-attr e 'presentation:name "")) e)))

  (define (read-slide page id key)
    (set! places (element-places page))
    (define master-name (x-attr page 'draw:master-page-name ""))
    (define master (hash-ref masters master-name #f))
    (define-values (its masters-own) (values (page-look own-styles page) (page-look master-styles master)))
    (define background
      (or (fill-of own-styles its 'style:drawing-page-properties)
          (and (not (equal? (page-says its 'presentation:background-visible) "false")) (fill-of master-styles masters-own 'style:drawing-page-properties))
          "#ffffff"))
    (define ground (or (fill-color background) "#ffffff"))
    (define (declaration what key)
      (define e (hash-ref declared (cons what (x-attr page key "")) #f))
      (cond [(not e) ""]
            [(and (equal? (x-attr e 'presentation:source) "current-date") (string=? (x-text e) "")) (lose! 'date "The day's date, which LibreOffice writes on this slide, is not shown.") ""]
            [else (x-text e)]))
    (define fields (hasheq 'text:page-number (number->string id) 'text:page-count page-count))
    (define (shows? what) (equal? (page-says its what) "true"))
    ;; what a slide says itself whether it shows, the rest, and whether that has a slide's number in it
    (define-values (moving still by-number?)
      (apply values
             (hash-ref! master-parts master-name
                        (lambda ()
                          (define-values (moving still)
                            (partition (lambda (e) (member (x-attr e 'presentation:class) '("date-time" "footer" "header" "page-number"))) (if master (x-elements master) '())))
                          (list moving still (ormap numbered? still))))))
    (define behind
      (if (equal? (page-says its 'presentation:background-objects-visible) "false")
          '()
          ;; the same on each slide, unless there is a slide's number in it
          (let ([kept (hash-ref! unders (list master-name ground (and by-number? id))
                                 (lambda ()
                                   (define before losses)
                                   (set! losses '())
                                   (define made (frames-of still master-styles ground fields #:master? #t))
                                   (begin0 (cons made losses) (set! losses before))))])
            (set! losses (append (cdr kept) losses))
            (car kept))))
    (define asked-for
      (append*
       (for/list ([e (in-list moving)])
         (define-values (display words)
           (case (x-attr e 'presentation:class)
             [("page-number") (values 'presentation:display-page-number (lambda () fields))]
             [("footer") (values 'presentation:display-footer (lambda () (hash-set fields 'presentation:footer (declaration 'presentation:footer-decl 'presentation:use-footer-name))))]
             [("header") (values 'presentation:display-header (lambda () (hash-set fields 'presentation:header (declaration 'presentation:header-decl 'presentation:use-header-name))))]
             [else (values 'presentation:display-date-time
                           (lambda () (hash-set fields 'presentation:date-time (declaration 'presentation:date-time-decl 'presentation:use-date-time-name))))]))
         (if (shows? display) (frames-of (list e) master-styles ground (words)) '()))))
    ;; slides with nothing of their own here have one list together
    (define under
      (cond [(null? asked-for) behind]
            [else (set! steps-left (- steps-left (length behind)))
                  (if (negative? steps-left) (begin (lose! 'size "There is too much on this slide to be shown whole.") asked-for) (append behind asked-for))]))
    (define frames (frames-of (x-elements page) own-styles ground fields))
    (define notes (notes-of page fields))
    (slide id 'blank frames (if (null? notes) empty-flow-doc (make-flow-doc notes))
           (hasheq 'background background 'under under 'number id 'part key 'things (things-on page)
                   'movables (for*/list ([e (in-list (x-elements page))] [place (in-value (hash-ref places e #f))] #:when place [m (in-value (movable-of e place))] #:when m) m)
                   'hidden? (equal? (page-says its 'presentation:visibility) "hidden")
                   'notes-words (let ([its (notes-frame page)]) (if (and its (holder-in its)) (holder-words (holder-in its)) "")))))

  (define (notes-of page fields)
    (define blocks
      (append* (for/list ([e (in-list (elements-of (element page 'presentation:notes) 'draw:frame))]
                          #:when (and (equal? (x-attr e 'presentation:class) "notes") (not (equal? (x-attr e 'presentation:placeholder) "true"))))
                 (define-values (family name) (style-of e))
                 (text-blocks own-styles (let ([box (element e 'draw:text-box)]) (if box (x-elements box) '())) (setting-of own-styles family name #f #f) fields))))
    (if (ormap (lambda (b) (pair? (text-block-content b))) blocks) (for/list ([b (in-list blocks)] [i (in-naturals 1)]) (struct-copy para b [id i])) '()))

  (define-values (slides lost)
    (for/fold ([slides '()] [lost '()] #:result (values (reverse slides) (append* (reverse lost)))) ([page (in-list pages)] [key (in-list (page-keys pages))] [id (in-naturals 1)] #:when (or (not only) (string=? only key)))
      (set! losses '())
      (set! count 0)
      (define made
        (with-handlers ([exn:fail? (lambda (e)
                                     (log-warning "rackmac-odf: slide ~a: ~a" id (exn-message e))
                                     (set! losses (list (cons 'slide "This slide cannot be shown. It is damaged.")))
                                     (slide id 'blank '() empty-flow-doc (hasheq 'number id)))])
          (read-slide page id key)))
      (values (cons made slides) (cons (for/list ([l (in-list (remove-duplicates (reverse losses)))]) (flow-loss id (car l) (cdr l))) lost))))
  (slides-view (make-deck slides #:size (cons width height)
                          #:meta (hasheq 'pictures (for/hash ([(name v) (in-hash pictures)] #:when (bytes? v)) (values name v))))
               lost))

;; ---- small things -----------------------------------------------------------------------------------

;; What a person can type in: the letters as the file has them, and how they look, of what was read of the same paragraphs.
(define (to-type holder blocks)
  (define lines (holder-lines holder))
  (define looks
    (for/fold ([all '()] [start 0] #:result (reverse all)) ([line (in-list lines)] [b (in-list blocks)])
      (define end (+ start (string-length line)))
      (define attrs (para-attrs b))
      ;; a number of the slide shows here, and the words that stand for it in the file
      (define same? (= (string-length (block-words b)) (string-length line)))
      (define stretches
        (for/fold ([found '()] [at start] #:result (reverse found)) ([i (in-list (if same? (text-block-content b) '()))])
          (define to (+ at (string-length (if (run? i) (run-text i) (atom-text i)))))
          (values (if (run? i) (cons (list at to (typed-marks (run-marks i))) found) found) to)))
      (define bullet (hash-ref attrs 'bullet #f))
      (define last-marks (if (pair? stretches) (hash-remove (hash-remove (third (last stretches)) 'link) 'slide-link) (hasheq 'size (hash-ref attrs 'size 18.0))))
      (values (cons (paragraph-look start end (hash-ref attrs 'align) (and bullet (if (regexp-match? #px"[[:alnum:]]" (vector-ref bullet 0)) 'number 'bullet)) (min 8 (hash-ref attrs 'level 0))
                                    (hash-ref attrs 'margin 0.0) (hash-ref attrs 'indent 0.0) stretches last-marks)
                    all)
              (add1 end))))
  (hasheq 'words (string->immutable-string (string-join lines "\n")) 'looks looks))
;; A link to another slide is no address that a person can change.
(define (typed-marks marks) (let ([to (hash-ref marks 'link #f)]) (if (and to (not (string? to))) (hash-set (hash-remove marks 'link) 'slide-link to) marks)))
(define (elements-of e name) (if e (filter (lambda (k) (eq? (x-name k) name)) (x-elements e)) '()))
(define (counter) (let ([n 0]) (lambda () (set! n (add1 n)) n)))
(define (aligned blocks how) (for/list ([b (in-list blocks)]) (if (eq? (hash-ref (para-attrs b) 'align) 'left) (struct-copy para b [attrs (hash-set (para-attrs b) 'align how)]) b)))
;; Runs next to each other that look alike, as one, each letter copied once.
(define (joined-runs all)
  (cond
    [(null? all) '()]
    [(run? (car all))
     (define marks (run-marks (car all)))
     (define-values (alike more) (splitf-at all (lambda (i) (and (run? i) (equal? (run-marks i) marks)))))
     (cons (if (null? (cdr alike)) (car alike) (run (string->immutable-string (string-append* (map run-text alike))) marks)) (joined-runs more))]
    [else (cons (car all) (joined-runs (cdr all)))]))
(define (block-words b) (string-append* (for/list ([i (in-list (text-block-content b))]) (if (run? i) (run-text i) (atom-text i)))))
(define (numbered? e) (or (eq? (x-name e) 'text:page-number) (ormap numbered? (x-elements e))))
(define (plain-words s) (string->immutable-string (string-replace s "\u0000" "")))
(define number-keys '(style:num-format style:num-prefix style:num-suffix text:start-value loext:num-list-format))

(define (page-size common master)
  (define name (and master (x-attr master 'style:page-layout-name)))
  (define its
    (for/first ([l (in-list (elements-of (element common 'office:automatic-styles) 'style:page-layout))] #:when (equal? (x-attr l 'style:name) name))
      (element l 'style:page-layout-properties)))
  (define (extent key usual) (let ([v (and its (points (x-attr its key)))]) (if (and v (<= 10 v 20000)) v usual)))
  (values (extent 'fo:page-width 793.7007874015748) (extent 'fo:page-height 446.4566929133858)))       ; 28 cm by 15.75, LibreOffice's own

(define (chart-in? f folder)
  (define bs (and (member (string-append folder "/content.xml") (office-part-names f)) (office-part f (string-append folder "/content.xml") (* 32 1024 1024))))
  (and bs (regexp-match? #px#"<(?:[^:<>\\s]+:)?chart[\\s>]" bs)))

;; ---- colours

(define (rgb c) (define n (string->number (substring c (- (string-length c) 6)) 16)) (list (quotient n 65536) (remainder (quotient n 256) 256) (remainder n 256)))
(define (two n) (let ([s (number->string (max 0 (min 255 (inexact->exact (round n)))) 16)]) (if (= (string-length s) 1) (string-append "0" s) s)))
(define (faded c part) (if (>= part 1.0) c (string->immutable-string (string-append "#" (two (* 255 part)) (substring c 1)))))
(define (darker c part) (if (= part 1.0) c (string->immutable-string (string-append* "#" (map (lambda (v) (two (* part v))) (rgb c))))))
;; LibreOffice writes letters without a colour of their own white where it is as dark as this.
(define (dark-color? c) (<= (apply + (map * '(0.299 0.587 0.114) (rgb c))) 62))
;; One colour for a fill; #f where there is none, or it is a picture or can be seen through.
(define (fill-color fill)
  (define (solid c) (and (= (string-length c) 7) c))
  (cond [(string? fill) (solid fill)]
        [(pair? fill) (case (car fill) [(linear) (solid (cdar (third fill)))] [(radial) (solid (cdar (second fill)))] [else #f])]
        [else #f]))

;; A gradient of this kind and direction. stops: (cons part colour), from the edge in where it is one that goes round.
;; These stops, seen through as much as a gradient of transparency says that goes the same way; #f for none.
(define (thinner stops fading)
  (define (end name) (or (part-of-one (and fading (x-attr fading name))) 1.0))
  (define-values (from to) (values (end 'draw:start) (end 'draw:end)))
  (if fading (for/list ([s (in-list stops)]) (cons (car s) (if (= 7 (string-length (cdr s))) (faded (cdr s) (+ from (* (car s) (- to from)))) (cdr s)))) stops))
(define (gradient g stops)
  (define border (max 0.0 (min 0.99 (or (part-of-one (x-attr g 'draw:border)) 0.0))))
  (define (squeezed all) (if (zero? border) all (cons (cons 0.0 (cdar all)) (for/list ([s (in-list all)]) (cons (+ border (* (- 1.0 border) (car s))) (cdr s))))))
  (define its (squeezed stops))
  (define said (regexp-match #px"^(-?[0-9]{1,6}(?:[.][0-9]{1,6})?)(deg)?$" (x-attr g 'draw:angle "0")))
  ;; against the clock from top to bottom, in tenths of a degree where no unit is said
  (define turn (if said (/ (string->number (cadr said) 10) (if (caddr said) 1 10)) 0))
  (define degrees (let ([d (- 90 turn)]) (exact->inexact (- d (* 360 (floor (/ d 360)))))))
  (define (inward all) (for/list ([s (in-list (reverse all))]) (cons (- 1.0 (car s)) (cdr s))))
  (case (x-attr g 'draw:style "linear")
    [("linear") (list 'linear degrees its)]
    [("axial") (list 'linear degrees (append (for/list ([s (in-list its)]) (cons (/ (car s) 2) (cdr s))) (for/list ([s (in-list (cdr (inward its)))]) (cons (+ 0.5 (/ (car s) 2)) (cdr s)))))]
    [else (list 'radial (inward its))]))

(define (dash-of e wide)
  (define (its name) (let ([v (and e (x-attr e name))]) (cond [(points v) => (lambda (n) (/ n wide))] [else (or (part-of-one v) 1.0)])))
  (define (dots name) (count-of (and e (x-attr e name)) 0 100))
  (define-values (first-kind second-kind) (values (dots 'draw:dots1) (dots 'draw:dots2)))
  (define-values (a b) (values (its 'draw:dots1-length) (its 'draw:dots2-length)))
  (cond [(and (positive? first-kind) (positive? second-kind) (not (= a b))) 'dashDot]
        [else (define long (if (positive? first-kind) a b))
              (cond [(<= long 1.5) (if (>= (its 'draw:distance) 2) 'dot 'sysDot)] [(<= long 3.5) 'sysDash] [(<= long 6) 'dash] [else 'lgDash])]))

;; ---- letters

(define (marks-of st look dark?)
  (define (its name) (said look 'style:text-properties name))
  (define (line? . names) (for/or ([n (in-list names)]) (let ([v (its n)]) (and v (not (member v '("none" "")))))))
  (define color (if (equal? (its 'style:use-window-font-color) "true") #f (color-of (its 'fo:color))))
  (define raised (its 'style:text-position))
  (define height (and raised (part-of-one (car (string-split (string-append raised " 0%"))))))
  (define script (cond [(not raised) #f] [(regexp-match? #rx"^super" raised) 'up] [(regexp-match? #rx"^sub" raised) 'down] [(not height) #f] [(positive? height) 'up] [(negative? height) 'down] [else #f]))
  (define weight (its 'fo:font-weight))
  (for/fold ([m (hasheq 'size (max 1.0 (min 4000.0 (or (points (its 'fo:font-size)) 18.0))) 'color (or color (if dark? "#ffffff" "#000000")))])
            ([(k v) (in-hash (hasheq 'font (font-of st look) 'bold (and weight (member weight '("bold" "600" "700" "800" "900")) #t)
                                     'italic (and (member (its 'fo:font-style) '("italic" "oblique")) #t)
                                     'underline (line? 'style:text-underline-style) 'strike (line? 'style:text-line-through-style 'style:text-line-through-type)
                                     'script script 'highlight (color-of (its 'fo:background-color))))])
    (if v (hash-set m k v) m)))
(define (as-said look s)
  (define (its name) (said look 'style:text-properties name))
  (string->immutable-string
   (cond [(or (equal? (its 'fo:text-transform) "uppercase") (equal? (its 'fo:font-variant) "small-caps")) (string-upcase s)]
         [(equal? (its 'fo:text-transform) "lowercase") (string-downcase s)]
         [else s])))

;; (vector text font colour part-of-the-text's-size)
(define (bullet-of sign label number? marks)
  (define t (element sign 'style:text-properties))
  (define (its name) (and t (x-attr t name)))
  (define font (and (not number?) (its 'fo:font-family)))
  (define color (and (not (equal? (its 'style:use-window-font-color) "true")) (color-of (its 'fo:color))))
  (vector label
          ;; a font of signs is only on a computer that has LibreOffice, and the signs are in others too
          (cond [number? (hash-ref marks 'font #f)] [(and font (not (regexp-match? #rx"(?i:symbol|wingdings|webdings)" font))) (regexp-replace* #rx"^'|'$" font "")] [else #f])
          (or color (hash-ref marks 'color))
          (max 0.25 (min 4.0 (or (part-of-one (its 'fo:font-size)) 1.0)))))

;; ---- pictures
