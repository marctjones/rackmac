#lang racket/base
;; The text of a shape or a table's cell on a slide, laid out and drawn. All lengths are points of the slide; the looks are in the paragraphs' attrs
;; and the pieces' marks (rackmac-pptx/text.rkt).
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/draw.rkt" draw-text-layout-line! fill-rect! font gfx? lay-out-text layout-line-baseline layout-line-from layout-line-height layout-line-to
                  layout-line-top layout-line-width layout-line-x rect-h rect-w rect-x rect-y styled-run text-layout-lines text-layout-rtl?
                  text-layout-selection text-layout-text text-layout-width)
         (only-in "../rackmac-elements/office-fonts.rkt" office-font)
         (prefix-in flow: (only-in "../rackmac-flow/main.rkt" atom? atom-kind para? run? run-text inline-marks node-attrs text-block? text-block-content)))
(provide
 (contract-out
  [struct set-text ([lines list?] [height real?]) #:omit-constructor]
  ;; room: the width that lines have, or #f where they go on and on; size: how many times as large as it says; less: part of the line spacing left out.
  [set-blocks (->* (list? #:room (or/c #f real?)) (#:size real? #:less real?) set-text?)]
  ;; Its lines in this many columns, each this high and the next beginning this far to the right of the last one. The last column has all that is left.
  [in-columns (-> set-text? exact-positive-integer? #:high real? #:step real? set-text?)]
  [set-text-width (-> set-text? real?)]             ; of its longest line, with what it is moved in by
  ;; x, y: the top left of its room; wide: the room's width. find: #f, or what gives the places in a text to mark, each (cons from to).
  ;; For Rally's font: the one of this name, or what stands in for it (rackmac-elements/office-fonts.rkt), and its kind.
  [families (-> (or/c #f string?) list?)]
  [draw-set-text! (->* (gfx? set-text? real? real? real?) (#:find (or/c #f (-> string? list?))) void?)]))

;; ---- fonts ------------------------------------------------------------------------------------------

(define (families name)
  (define plain (and name (string-trim name)))
  (cond
    [(or (not plain) (string=? plain "")) '(sans-serif)]
    [else
     (define low (string-downcase plain))
     (list (office-font plain)
           (cond [(regexp-match? #px"mono|courier|consolas|menlo|\\bcode|(source|fira)code" low) 'monospace]
                 [(regexp-match? #rx"sans|gothic" low) 'sans-serif]
                 [(regexp-match? #rx"serif|times|georgia|garamond|cambria|palatino|book|roman|baskerville|century|didot|bodoni" low) 'serif]
                 [else 'sans-serif]))]))
(define (font-of marks times)
  (define script (if (hash-ref marks 'script #f) 2/3 1))
  (font #:family (families (hash-ref marks 'font #f)) #:size (max 1/2 (* times script (hash-ref marks 'size 18.0)))
        #:weight (if (hash-ref marks 'bold #f) 'bold 'normal) #:slant (if (hash-ref marks 'italic #f) 'italic 'normal)))

;; ---- laying out -------------------------------------------------------------------------------------

;; A line in its place. layout, i: of Rally's; x: where the layout is, or how the line stands in the room; top: of the line; marks: a list of
;; (vector from to marks), the pieces of the layout's text; over: how far to the right its column begins.
(struct set-line (layout i align left right top marks size over))
(struct set-text (lines height))

(define (part-of-height v usual) (if (eq? (car v) 'points) (cdr v) (* (cdr v) usual)))

(define (set-blocks blocks #:room room #:size [times 1] #:less [less 0])
  (define-values (lines height _after)
    (for/fold ([lines '()] [y 0] [after 0]) ([b (in-list (filter flow:text-block? blocks))] [i (in-naturals)])
      (define attrs (flow:node-attrs b))
      (define (its key usual) (hash-ref attrs key usual))
      (define size (* times (its 'size 18.0)))
      (define usual (* 1.2 size))
      (define (gap key) (let ([v (its key '(points . 0))]) (* (if (eq? (car v) 'points) times 1) (- 1 less) (part-of-height v usual))))
      (define start (+ y (if (zero? i) 0 (+ after (gap 'before)))))
      (define-values (its-lines end) (set-paragraph b attrs start room times less size))
      (values (append its-lines lines) end (gap 'after))))
  (set-text (reverse lines) height))

(define (line-within l) (list-ref (text-layout-lines (set-line-layout l)) (set-line-i l)))

(define (in-columns t count #:high high #:step step)
  (define first-top (let ([all (set-text-lines t)]) (if (null? all) 0 (set-line-top (first all)))))     ; not 0 where lines are closer or farther than usual
  (define-values (lines height _column _start)
    (for/fold ([lines '()] [height 0] [column 0] [start 0]) ([l (in-list (set-text-lines t))])
      (define-values (top end) (values (set-line-top l) (+ (set-line-top l) (layout-line-height (line-within l)))))
      ;; a bullet comes after the first line of its paragraph, and goes where that went
      (define next? (and (not (memq (set-line-align l) '(sign sign-right))) (< column (sub1 count)) (> top (+ start first-top)) (> (- end start) (* 1.01 high))))
      (define-values (its-column its-start) (if next? (values (add1 column) (- top first-top)) (values column start)))
      (values (cons (struct-copy set-line l [top (- top its-start)] [over (* its-column step)]) lines) (max height (- end its-start)) its-column its-start)))
  (set-text (reverse lines) height))

(define (set-text-width t)
  (for/fold ([most 0]) ([l (in-list (set-text-lines t))])
    (define line (line-within l))
    (max most (+ (set-line-over l) (set-line-left l) (set-line-right l) (layout-line-x line) (layout-line-width line)))))

;; Its lines, the last first, and where it ends.
(define (set-paragraph b attrs start room times less size)
  (define (its key usual) (hash-ref attrs key usual))
  (define rtl? (its 'rtl? #f))
  (define direction (if rtl? 'rtl 'auto))
  (define-values (margin indent) (values (its 'margin 0.0) (its 'indent 0.0)))
  (define align (its 'align 'left))
  (define spacing (its 'line '(part . 1.0)))
  (define (height-of natural) (if (eq? (car spacing) 'points) (* times (cdr spacing)) (* natural (max 0.1 (- (cdr spacing) less)))))
  (define bullet (its 'bullet #f))
  (define sign
    (and bullet
         (let ([marks (hasheq 'font (vector-ref bullet 1) 'size (* (its 'size 18.0) (vector-ref bullet 3)))])
           (lay-out-text (list (styled-run (vector-ref bullet 0) (font-of marks times) (vector-ref bullet 2)))))))
  (define sign-at (max 0 (+ margin indent)))
  ;; the first line begins at the margin, or after the bullet where that takes more
  (define first-indent
    (cond [sign (define end (+ sign-at (text-layout-width sign)))
                (if (<= (+ end (* 1/10 size)) margin) 0 (- (+ end (* 1/4 size)) margin))]
          [else (max (- margin) indent)]))
  (for/fold ([lines '()] [y start]) ([segment (in-list (segments (flow:text-block-content b)))] [n (in-naturals)])
    (define pieces (filter (lambda (p) (not (string=? (car p) ""))) segment))
    (define runs
      (if (null? pieces)
          (list (styled-run " " (font #:size (max 1/2 size)) "#000000"))
          (for/list ([p (in-list pieces)])
            (define marks (cdr p))
            (styled-run (car p) (font-of marks times) (hash-ref marks 'color "#000000") #:underline? (and (hash-ref marks 'underline #f) #t)))))
    ;; Rally begins a first line that hangs out at 0, and moves the others in
    (define beside (if (zero? n) (+ margin (min 0 first-indent)) margin))
    (define wide (and room (max 1 (- room beside))))
    (define-values (left right) (if rtl? (values 0 beside) (values beside 0)))
    (define layout (lay-out-text runs #:width wide #:direction direction #:indent (if (zero? n) first-indent 0) #:justify? (eq? align 'justify)))
    (define marks
      (for/fold ([out '()] [at 0] #:result (reverse out)) ([p (in-list pieces)])
        (define end (+ at (string-length (car p))))
        (values (cons (vector at end (cdr p)) out) end)))
    (for/fold ([lines lines] [y y]) ([line (in-list (text-layout-lines layout))] [i (in-naturals)])
      (define natural (layout-line-height line))
      (define high (height-of natural))
      (define top (+ y (- high natural)))
      (define own (set-line layout i align left right top marks size 0))
      (define with-sign
        (if (and sign (zero? n) (zero? i))
            (let ([its (car (text-layout-lines sign))])
              (list (set-line sign 0 (if rtl? 'sign-right 'sign) sign-at sign-at (+ top (- (layout-line-baseline line) (layout-line-top line)) (- (- (layout-line-baseline its) (layout-line-top its)))) '() size 0)))
            '()))
      (values (append with-sign (list own) lines) (+ y high)))))

;; The pieces of each line that the text itself ends, as (cons text marks).
(define (segments content)
  (define-values (now all)
    (for/fold ([now '()] [all '()]) ([c (in-list content)])
      (cond [(flow:run? c) (values (cons (cons (flow:run-text c) (flow:inline-marks c)) now) all)]
            [(and (flow:atom? c) (eq? (flow:atom-kind c) 'break)) (values '() (cons (reverse now) all))]
            [else (values now all)])))
  (reverse (cons (reverse now) all)))

;; ---- drawing ----------------------------------------------------------------------------------------

(define found-color "#ffe066")
(define (draw-set-text! g t x y wide #:find [find #f])
  (define found (make-hasheq))     ; layout -> the places in it
  (for ([l (in-list (set-text-lines t))])
    (define layout (set-line-layout l))
    (define line (line-within l))
    (define-values (left right) (values (set-line-left l) (set-line-right l)))
    ;; what the line itself is moved in by, where it is read from the left
    (define in (if (text-layout-rtl? layout) 0 (layout-line-x line)))
    (define free (- wide left right in (layout-line-width line)))
    (define at-x                    ; of the line's left end
      (+ x (set-line-over l) (case (set-line-align l)
             [(center) (+ left in (/ free 2))]
             [(right) (+ left in free)]
             [(sign) left]
             [(sign-right) (- wide right (layout-line-width line))]
             [else (if (text-layout-rtl? layout) left (+ left (layout-line-x line)))])))
    (define shift (- at-x (layout-line-x line)))
    (define top (+ y (set-line-top l)))
    (define (over from to draw)     ; for each stretch of the line between two places
      (define-values (a b) (values (max from (layout-line-from line)) (min to (layout-line-to line))))
      (when (< a b)
        (for ([r (in-list (text-layout-selection layout a b))] #:when (< (abs (- (rect-y r) (layout-line-top line))) 0.01)) (draw (+ shift (rect-x r)) (rect-w r) (rect-h r)))))
    (for ([m (in-list (set-line-marks l))])
      (define color (hash-ref (vector-ref m 2) 'highlight #f))
      (when color (over (vector-ref m 0) (vector-ref m 1) (lambda (x w h) (fill-rect! g color x top w h)))))
    (when find
      (for ([f (in-list (hash-ref! found layout (lambda () (find (text-layout-text layout)))))])
        (over (car f) (cdr f) (lambda (x w h) (fill-rect! g found-color x top w h)))))
    (draw-text-layout-line! g layout (set-line-i l) shift top)
    (for ([m (in-list (set-line-marks l))] #:when (hash-ref (vector-ref m 2) 'strike #f))
      (define size (set-line-size l))
      (define baseline (+ top (- (layout-line-baseline line) (layout-line-top line))))
      (over (vector-ref m 0) (vector-ref m 1)
            (lambda (x w _h) (fill-rect! g (hash-ref (vector-ref m 2) 'color "#000000") x (- baseline (* 0.3 size)) w (max 0.5 (* 0.05 size))))))))
