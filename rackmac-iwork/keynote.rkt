#lang racket/base
;; Files of Keynote as decks of rackmac-slides, with the looks that rackmac-pptx/main.rkt describes. A slide has its own things in the order that they are
;; drawn; those of its layout, which Keynote calls a template slide, lie under them. A layout's places for text are only hints, and are not shown.
;; A slide that is damaged is an empty one with a sentence, and what is not shown of any slide is among the deck's losses.
(require racket/contract/base racket/list racket/string (rename-in "../rackmac-flow/main.rkt" [cell flow-cell]) "../rackmac-pptx/geometry.rkt" "../rackmac-slides/placing.rkt"
         (only-in "../rackmac-sheets/main.rkt" cell-at cell-text cell-value look-align look-at look-bold? look-color look-fill look-italic? look-size look-strike? look-underline? look-vertical
                  merge-bottom merge-left merge-right merge-top merges-in sheet-columns sheet-height sheet-heights sheet-merges sheet-notes sheet-rows sheet-width sheet-widths)
         (rename-in "../rackmac-slides/main.rkt" [rect box])
         "drawn.rkt" "looks.rkt" "main.rkt" "shapes.rkt" "storage.rkt" "tables.rkt" "words.rkt")
(provide (contract-out
          [check-keynote (-> bytes? any)]                  ; quick; exn:fail:user says for the person why it cannot be opened
          [read-keynote (-> bytes? slides-view?)]          ; its losses say what is not shown, each with its slide's id; or exn:fail:user
          [empty-keynote-bytes (-> bytes?)]))

(define most-slides 5000)
(define most-frames 100000)
(define most-letters 10000000)              ; of all the texts that are shown, one that shows twice twice; a paragraph counts as fifty
(define most-cells 200000)
(define max-columns 200)
(define max-rows 1000)
(define max-depth 20)                       ; of groups in groups
(define-values (slide-type number-type mask-type joining-type) (values 5 2043 3006 3009))      ; joining: a line between two things
(define-values (number-place title-place body-place object-place) (values 1 2 3 4))         ; kinds of a placeholder

(define (check-keynote bs) (check-iwork bs 'keynote))

;; What reading a file goes by. places: the number of a slide's object, or of its node -> the slide's number, counted from 1. frames, letters: how many are left. used: number of a picture -> its bytes, of those that are shown.
(struct reading (k pictures used customs cells places [frames #:mutable] [letters #:mutable]))

(define (read-keynote bs)
  (define k (open-iwork bs))
  (unless (eq? 'keynote (iwork-program k)) (check-keynote bs))
  (define root (iwork-root k))
  (define shared (message-in root 3))
  (define show (named-in k root 2))
  (define (extent field usual) (let ([v (float-in (message-in show 4) field usual)]) (if (<= 10 v 20000) v usual)))
  (define-values (width height) (values (extent 1 1024.0) (extent 2 768.0)))
  (define nodes (slide-nodes k (message-in show 3)))
  (define r (reading k (make-pictures k) (make-hash) (custom-formats k (list (named-in k root 4) (named-in k shared 7) (named-in k shared 12))) (make-purse most-cells) (places-of k nodes) most-frames most-letters))
  (define-values (slides losses _shown)
    (for/fold ([slides '()] [losses '()] [number 1]) ([node (in-list nodes)] [id (in-range 1 (add1 most-slides))])
      (define hidden? (true-in? (object k node) 4))
      (define-values (made lost)
        (with-handlers ([exn:fail? (lambda (e)
                                     (define words (if (exn:fail:user? e) (exn-message e) "This slide cannot be shown. It is damaged."))
                                     (values (slide id 'blank '() empty-flow-doc (hasheq 'number number 'hidden? hidden?)) (list (cons 'slide words))))])
          (read-slide r (reference-in (object k node) 2) id number hidden? width height)))
      (values (cons made slides) (append (reverse (for/list ([l (in-list (remove-duplicates lost))]) (flow-loss id (car l) (cdr l)))) losses) (if hidden? number (add1 number)))))
  (slides-view (make-deck (reverse slides) #:size (cons width height) #:meta (hasheq 'pictures (for/hash ([(n v) (in-hash (reading-used r))]) (values n v)))) (reverse losses)))

;; Where a link goes, as rackmac-pptx/main.rkt has it, or #f. Keynote writes one inside the presentation as an address that is only a question; one that names a slide in
;; a way that is not known leads nowhere here.
(define (target-of r address)
  (define inside (and address (regexp-match #rx"^[?]slide=(.*)$" address)))
  (cond [(or (not address) (string=? address "")) #f]
        [(not inside) (string->immutable-string address)]
        [else (case (second inside)
                [("next" "+1") 'next] [("previous" "-1") 'previous] [("first") 'first] [("last") 'last]
                [else (let ([place (hash-ref (reading-places r) (string->number (second inside) 10) #f)]) (and place (list 'slide place)))])]))
(define (places-of k nodes)
  (for*/hash ([(node i) (in-parallel nodes (in-naturals 1))] [n (in-list (list node (reference-in (object k node) 2)))] #:when n) (values n i)))

;; In order. Files of before have a tree, where a slide can have others under it.
(define (slide-nodes k tree)
  (define seen (make-hasheqv))
  (define (walk numbers)
    (append* (for/list ([n (in-list numbers)] #:unless (hash-ref seen n #f) #:when (object-type k n))
               (hash-set! seen n #t)
               (define below (walk (references-in (object k n) 1)))
               (if (reference-in (object k n) 2) (cons n below) below))))
  (define flat (walk (references-in tree 2)))
  (if (null? flat) (walk (filter values (list (reference-in tree 1)))) flat))

(define (read-slide r number id shown-number hidden? width height)
  (define k (reading-k r))
  (define s (object k number))
  (unless (eqv? slide-type (object-type k number)) (raise-user-error "This slide cannot be shown. It is missing from the file."))
  (define layout (object k (reference-in s 17)))
  (define losses '())
  (define (lose! what words) (set! losses (cons (cons what words) losses)))
  (define count 0)
  (define (next!) (set! count (add1 count)) count)
  (define (frames-of m own?) (read-frames r (things-on m) own? shown-number next! lose!))
  (define under (frames-of layout #f))
  (define frames (frames-of s #t))
  (define behind (for/or ([m (in-list (list s layout))]) (background-of k (reference-in m 1))))
  (when (pair? (references-in s 2)) (lose! 'animation "What moves or appears step by step on this slide is all there from the start."))
  (values (slide id 'blank frames (read-notes r (named-in k s 27)) 
                 (hasheq 'background (or (and behind (shown-fill r (fill-of behind width height) lose!)) "#ffffff") 'under under 'number shown-number 'hidden? hidden?))
          (reverse losses)))

;; What is drawn, the lowest first. Of its places for text those that are not among them are switched off.
(define (things-on m)
  (define ordered (references-in m 42))
  (if (pair? ordered) ordered (remove-duplicates (append (filter values (for/list ([f '(5 6 30 20)]) (reference-in m f))) (references-in m 7)))))

(define (background-of k style)
  (let loop ([n style] [left 50])
    (define m (object k n))
    (cond [(or (not n) (zero? left)) #f] [(has? (message-in m 11) 1) (message-in (message-in m 11) 1)] [else (loop (reference-in (message-in m 1) 3) (sub1 left))])))

;; A picture is kept when something shows it.
(define (shown-fill r fill lose!)
  (define number (and (pair? fill) (eq? 'picture (car fill)) (second fill)))
  (define picture ((reading-pictures r) number))
  (cond [(not (and (pair? fill) (eq? 'picture (car fill)))) fill]
        [picture (hash-set! (reading-used r) number (cdr picture)) (take fill 3)]
        [else
         (lose! 'picture (if (data-name (reading-k r) number) "A picture that fills a shape or the background is not shown." "A picture of Keynote's own is not in the file. A colour like it is shown."))
         (fourth fill)]))

(define (read-notes r note)
  (define words (storage-words (reading-k r) (reference-in note 1)))
  (charge! r words)
  (if (string=? words "") empty-flow-doc
      (make-flow-doc (for/list ([line (in-list (string-split words "\n" #:trim? #f))] [i (in-naturals 1)]) (para i (hasheq) 'body (if (string=? line "") '() (list (run line no-marks))))))))
(define (charge! r s)
  (set-reading-letters! r (- (reading-letters r) (string-length s) 50))
  (when (negative? (reading-letters r)) (raise-user-error "This file has more text than can be shown here.")))

;; ---- what is on a slide -----------------------------------------------------------------------------

(define drawn-lines "Lines that look drawn by hand, and picture frames, are shown as plain lines.")
(define (read-frames r numbers own? shown-number next! lose!)
  (define k (reading-k r))
  (define (frame-at kind d content attrs)
    (define link (target-of r (drawn-link d)))
    (frame (next!) kind (box (drawn-x d) (drawn-y d) (drawn-width d) (drawn-height d)) content (if link (hash-set attrs 'link link) attrs)))
  (define (instead d words) (list (frame-at 'shape d empty-flow-doc (hasheq 'instead words))))
  (define (degrees-of d) (let ([a (- (drawn-angle d))]) (- a (* 360 (floor (/ a 360))))))
  (define (place-of d) (place (drawn-x d) (drawn-y d) (drawn-width d) (drawn-height d) (degrees-of d) (odd? (drawn-flips d)) (odd? (quotient (drawn-flips d) 2))))
  (define (put d p)
    (struct-copy drawn d [x (place-x p)] [y (place-y p)] [width (place-w p)] [height (place-h p)] [angle (- (place-degrees p))] [flips (+ (if (place-flip-h? p) 1 0) (if (place-flip-v? p) 2 0))]))
  ;; What stands in something that is drawn goes with it, turned and mirrored. d: that, from the slide's top left.
  (define (inside d) (in-group (place-of d) 0 0 (drawn-width d) (drawn-height d)))
  ;; to-slide: from a place in the group that it is in to one on the slide
  (define (read-one n to-slide depth)
    (define type (object-type k n))
    (define about (drawn-about k n))
    (define d (put about (to-slide (place-of about))))
    (set-reading-frames! r (sub1 (reading-frames r)))
    (when own? (for ([words (in-list (names-of k n))]) (lose! 'caption (format "The title or caption \u201C~a\u201D is not shown." (if (> (string-length words) 200) (string-append (substring words 0 200) "\u2026") words)))))
    (cond
      [(negative? (reading-frames r)) (lose! 'size "There is too much on this slide to be shown whole.") '()]
      [(eqv? type placeholder-type)
       (define m (object k n))
       (define place (number-in m 2))
       (if own? (read-shape (message-in m 1) d (cond [(eqv? place title-place) 'title] [(memv place (list body-place object-place)) 'body] [else 'shape])) '())]
      [(eqv? type shape-type) (read-shape (object k n) d 'shape)]
      [(memv type line-types) (read-shape (if (eqv? type joining-type) (message-in (object k n) 1) (object k n)) d #f)]
      [(memv type (list image-type movie-type)) (read-picture n d (eqv? type movie-type))]
      [(eqv? type table-type) (read-table n d)]
      [(eqv? type chart-type) (lose! 'chart "A chart is not shown.") (instead d "Chart")]
      [(eqv? type group-type)
       (if (< depth max-depth)
           (append* (for/list ([c (in-list (references-in (object k n) 2))]) (read-one c (inside d) (add1 depth))))
           (begin (lose! 'object "Groups in groups are not all shown.") '()))]
      [else (lose! 'object "An object that Rackmac does not know is not shown.") (if type (instead d "Object") '())]))

  ;; m: of a shape with text; kind: #f for a line or a shape without any, whose message is the shape's itself.
  (define (read-shape m d kind)
    (define its (if kind (message-in m 1) m))
    (define style (shape-style-of k (reference-in its 2)))
    (define-values (w h) (values (drawn-width d) (drawn-height d)))
    (define-values (o exact?) (path-outline (message-in its 3) w h))
    (define fill (and (not (outline-open? o)) (shown-fill r (style-fill style w h) lose!)))
    (define line (style-line style its))
    (define blocks (if kind (read-blocks r (shape-storage k m) shown-number lose!) '()))
    (define words? (for/or ([b (in-list blocks)]) (pair? (text-block-content b))))
    (when (and (or fill line) (not exact?)) (lose! 'shape "Some shapes are shown as simpler ones."))
    (when (and line (not (style-plain-line? style))) (lose! 'line drawn-lines))
    (when (and words? (for/or ([t (in-list (shape-style-text style))]) (> (let ([c (message-in t 4)]) (max (number-in (message-in c 1) 1 1) (length (messages-in (message-in c 2) 2)))) 1))) (lose! 'columns "Text in columns is shown as one."))
    (when (and line (not (eq? (vector-ref line 3) (vector-ref line 4)))) (lose! 'arrow "The arrow of a line may be at its other end."))
    (define-values (room turn) (turned-room w h (text-room style o) (degrees-of d) (degrees-of d) 0))
    (if (or words? fill line)
        (list (frame-at (or kind 'shape) d (if words? (make-flow-doc blocks) empty-flow-doc)
                        (hasheq 'text-turn turn 'outline (turned-steps (outline-steps o) w h (degrees-of d) (odd? (drawn-flips d)) (odd? (quotient (drawn-flips d) 2)))
                                'fill fill 'line line 'text-box room 'anchor (text-anchor style) 'wrap? #t 'fit (vector 1.0 0.0 #t) 'alt (or (drawn-words d) ""))))
        '()))

  (define (read-picture n d film?)
    (define m (object k n))
    (define shown (picture-of k (reading-pictures r) n))
    (when film? (lose! 'film "A film or a sound is shown as a still picture."))
    (cond
      [(not shown) (unless film? (lose! 'picture "A picture in a format that Rackmac does not show is left out.")) (instead d (or (drawn-words d) (if film? "Film" "Picture")))]
      [else
       (define name (list 'object n))       ; what fills a shape goes by the number of the picture itself
       (hash-set! (reading-used r) name (cdr shown))
       (define mask (and (not film?) (reference-in m 5)))
       (define cut (and mask (eqv? mask-type (object-type k mask)) (cut-by mask d)))
       (define seen (if cut (car cut) d))
       (define-values (w h) (values (drawn-width seen) (drawn-height seen)))
       (when cut
         (define-values (outline _exact?) (path-outline (message-in (object k mask) 2) w h))
         (unless (box-like? outline) (lose! 'mask "Pictures that are cut to a shape are shown as rectangles.")))
       (define-values (line plain?) (media-line k (reference-in m (if film? 19 3))))
       (when (and line (not plain?)) (lose! 'line drawn-lines))
       (define its (place-of seen))
       (define turn (list (place-degrees its) (place-flip-h? its) (place-flip-v? its)))
       (list (frame-at 'image seen name (hasheq 'turn (and (not (equal? turn '(0.0 #f #f))) turn) 'outline (apply turned-steps (box-steps w h) w h turn) 'fill #f 'line line 'crop (and cut (cdr cut)) 'alt (or (drawn-words d) ""))))]))
  ;; Where the part that is seen of a picture stands, and what is left out at each side.
  (define (cut-by mask d)
    (define m (drawn-about k mask))
    (define-values (w h) (values (drawn-width d) (drawn-height d)))
    (define (part x whole) (max 0.0 (min 0.99 (/ x whole))))
    (and (> w 0) (> h 0) (> (drawn-width m) 0) (> (drawn-height m) 0)
         (let ([crop (list (part (drawn-x m) w) (part (drawn-y m) h) (part (- w (drawn-x m) (drawn-width m)) w) (part (- h (drawn-y m) (drawn-height m)) h))])
           (cons (put d ((inside d) (place-of m)))
                 (and (ormap (lambda (c) (> c 0.0005)) crop) crop)))))

  (define (read-table n d)
    (define s (table->sheet k n (table-name k n) (reading-customs r) (reading-cells r) '()))
    (define columns (min max-columns (sheet-columns s)))
    (define rows (min max-rows (if (zero? columns) 0 (sheet-rows s))))
    (define size (table-letter-size k n))
    (when (or (> (sheet-columns s) columns) (> (sheet-rows s) (max 1 rows))) (lose! 'size "A table is too large to be shown whole."))
    (for ([note (in-list (sheet-notes s))]) (lose! 'table (string-replace note "Numbers" "Keynote")))
    (lose! 'table-lines "The lines of a table are shown thin and grey.")
    (cond
      [(or (zero? rows) (zero? columns)) '()]
      [else
       (define its (flow-table s rows columns size d (lambda (words) (charge! r words))))
       (list (frame-at 'table d (make-flow-doc (list its)) (hasheq)))]))

  (append* (for/list ([n (in-list numbers)]) (read-one n values 0))))

(define (box-steps w h) (list '(move 0 0) (list 'line w 0) (list 'line w h) (list 'line 0 h) '(close)))
(define (box-like? o)
  (define-values (_x _y w h) (apply values (outline-text o)))
  (define (edge? n far) (or (< (abs n) 0.5) (< (abs (- n far)) 0.5)))
  (for/and ([s (in-list (outline-steps o))]) (case (car s) [(move line) (and (edge? (second s) w) (edge? (third s) h))] [(close) #t] [else #f])))

;; ---- text -------------------------------------------------------------------------------------------

(define (marks-of letters link)
  (define (its key) (let ([p (assq key letters)]) (and p (cdr p))))
  (for/fold ([m (hasheq 'size (exact->inexact (or (its 'size) 18.0)) 'color (or (its 'color) "#000000"))])
            ([p (in-list (list (cons 'font (its 'font)) (cons 'bold (its 'bold)) (cons 'italic (its 'italic)) (cons 'underline (its 'underline)) (cons 'strike (its 'strike))
                               (cons 'highlight (its 'highlight)) (cons 'script (case (its 'script) [(super) 'up] [(sub) 'down] [else #f])) (cons 'link link)))]
             #:when (cdr p))
    (hash-set m (car p) (cdr p))))

(define (read-blocks r storage shown-number lose!)
  (define k (reading-k r))
  (define label-of (make-labeller k))
  (for/list ([p (in-list (if storage (storage-paragraphs k storage) '()))] [id (in-naturals 1)])
    (define parts (style-parts k (paragraph-style p) 12))
    (define (points field) (or (said parts (lambda (m) (float-in m field))) 0.0))
    (define-values (label indent first-in) (label-of p))
    (define content
      (normalize-inlines
       (append*
        (for/list ([c (in-list (paragraph-pieces p))])
          (define link (target-of r (cdr (or (assq 'link (piece-around c)) '(link . #f)))))
          (define marks (marks-of (piece-letters c) link))
          (define o (piece-object c))
          (when (ormap (lambda (a) (pair? (car a))) (piece-around c)) (lose! 'comment "Comments are not shown."))
          (define text
            (cond [(not o) (piece-text c)]
                  [(and (exact-integer? o) (eqv? number-type (object-type k o))) (number->string shown-number)]
                  [else (lose! 'inline "Pictures and formulas between the words are not shown.") ""]))
          (charge! r text)
          (define shown (if (eq? 'all (cdr (or (assq 'caps (piece-letters c)) '(caps . #f)))) (string-upcase text) text))
          (add-between* (for/list ([line (in-list (string-split shown "\u2028" #:trim? #f))]) (and (not (string=? line "")) (run line marks))) (atom 'break #f "\n" marks))))))
    (define usual (marks-of (if (pair? (paragraph-pieces p)) (piece-letters (first (paragraph-pieces p))) (paragraph-letters p)) #f))
    (define margin (max 0.0 (exact->inexact (if label indent (points 11)))))
    (para id
          (hasheq 'align (case (said parts (lambda (m) (number-in m 1))) [(1) 'right] [(2) 'center] [(3) 'justify] [else 'left])
                  'margin margin 'indent (exact->inexact (if label first-in (- (points 7) margin)))
                  'line (line-spacing (for/first ([m (in-list parts)] #:when (has? m 13)) (message-in m 13)))
                  'before (cons 'points (max 0.0 (points 21))) 'after (cons 'points (max 0.0 (points 20)))
                  'level (paragraph-level p) 'rtl? (eqv? 1 (said parts (lambda (m) (number-in m 38)))) 'size (hash-ref usual 'size)
                  'bullet (and label (pair? content) (vector label (hash-ref usual 'font #f) (hash-ref usual 'color) 1.0)))
          'body content)))
(define (add-between* parts between) (filter values (add-between parts between)))
(define (line-spacing m)
  (define amount (if m (float-in m 2 1.0) 1.0))
  (cond [(not (< 0 amount 10000)) '(part . 1.0)]
        [else (case (if m (number-in m 1 0) 0) [(0) (cons 'part (min 10.0 amount))] [(2) (cons 'points amount)] [else '(part . 1.0)])]))

;; ---- tables -----------------------------------------------------------------------------------------

(define thin (vector 0.5 "#a0a0a0" 'solid #f #f))
;; d: where the table stands, which says how wide and how high all of it is.
(define (flow-table s rows columns size d charge!)
  (define ids 0)
  (define (next!) (set! ids (add1 ids)) ids)
  (define (parts count own usual whole)        ; lengths in the sheet's pixels, made to fill the place
    (define all (for/list ([i (in-range count)]) (hash-ref own i usual)))
    (define sum (apply + all))
    (for/list ([a (in-list all)]) (exact->inexact (* a (/ (max 1.0 whole) sum)))))
  (define heights (parts rows (sheet-heights s) (sheet-height s) (drawn-height d)))
  (table (next!) (hasheq 'widths (parts columns (sheet-widths s) (sheet-width s) (drawn-width d)))
         (for/list ([r (in-range rows)] [height (in-list heights)])
           (define merges (merges-in (sheet-merges s) r 0 r (sub1 columns)))
           (row (next!) (hasheq 'height height)
                (for*/list ([c (in-range columns)]
                            [m (in-value (for/first ([m (in-list merges)] #:when (and (<= (merge-top m) r (merge-bottom m)) (<= (merge-left m) c (merge-right m)))) m))]
                            #:when (or (not m) (and (= r (merge-top m)) (= c (merge-left m)))))
                  (define its (cell-at s r c))
                  (define l (look-at s r c its))
                  (define words (if its (plain-words (cell-text s r c)) ""))
                  (charge! words)
                  (define marks
                    (marks-of (list (cons 'size (* size (or (look-size l) 1))) (cons 'color (look-color l)) (cons 'bold (look-bold? l)) (cons 'italic (look-italic? l))
                                    (cons 'underline (look-underline? l)) (cons 'strike (look-strike? l))) #f))
                  (define align (case (look-align l) [(center) 'center] [(end) 'right] [(start) 'left] [else (if (and its (real? (cell-value its))) 'right 'left)]))
                  (flow-cell (next!)
                             (hasheq 'column c 'fill (look-fill l) 'lines (vector thin thin thin thin) 'insets '(4.0 4.0 4.0 4.0)
                                     'anchor (case (look-vertical l) [(top) 'top] [(center) 'middle] [else 'bottom]))
                             (if m (- (min (merge-right m) (sub1 columns)) c -1) 1) (if m (- (min (merge-bottom m) (sub1 rows)) r -1) 1)
                             (for/list ([line (in-list (string-split words "\n" #:trim? #f))])
                               (para (next!) (hasheq 'align align 'size (hash-ref marks 'size)) 'body (if (string=? line "") '() (list (run line marks)))))))))))

;; A presentation with no slides.
(define (empty-keynote-bytes)
  (iwork-bytes (list (cons "Index/Document.iwa" (pack-objects '((1 1 ((2 ((1 2))) (3 ()))) (2 2 ((3 ()) (4 ((1 1024.0) (2 768.0)))))))))))
