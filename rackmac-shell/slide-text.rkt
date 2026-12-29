#lang racket/base
;; The text of a shape or a table's cell on a slide, laid out and drawn. All lengths are points of the slide; the looks are in the paragraphs' attrs
;; and the pieces' marks (rackmac-pptx/text.rkt).
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/draw.rkt" draw-text-layout-line! fill-rect! font font-size gfx? lay-out-text make-box-run layout-line-baseline layout-line-from layout-line-height layout-line-to
                  layout-line-top layout-line-width layout-line-x rect-h rect-w rect-x rect-y styled-run styled-run-font styled-run-ink styled-run-text styled-run-underline? styled-run? text-layout-caret text-layout-lines text-layout-rtl?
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
  ;; The link of the words at px, py (link-target of rackmac-pptx/text.rkt), for a text that is drawn at x, y: (cons where words), or #f.
  [link-in-text (-> set-text? real? real? real? real? real? (or/c #f (cons/c (or/c string? symbol? list?) string?)))]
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
(define script-size 2/3)     ; of raised and lowered letters, beside the others
(define (font-of marks times)
  (define script (if (hash-ref marks 'script #f) script-size 1))
  (font #:family (families (hash-ref marks 'font #f)) #:size (max 1/2 (* times script (hash-ref marks 'size 18.0)))
        #:weight (if (hash-ref marks 'bold #f) 'bold 'normal) #:slant (if (hash-ref marks 'italic #f) 'italic 'normal)))

;; ---- laying out -------------------------------------------------------------------------------------

;; A line in its place. layout, i: of Rally's; x: where the layout is, or how the line stands in the room; top: of the line; marks: a list of
;; stretches, the pieces of the layout's text; over: how far to the right its column begins.
(struct set-line (layout i align left right top marks size over))
;; how: 'tab, or for raised and lowered letters Rally's run of them, or #f
(struct stretch (from to marks how))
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
      ;; what comes later in a show has its room already
      (values (if (its 'unseen? #f) lines (append its-lines lines)) end (gap 'after))))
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
    (define pieces (append-map tabs-apart (filter (lambda (p) (not (string=? (car p) ""))) segment)))
    ;; Rally begins a first line that hangs out at 0, and moves the others in
    (define beside (if (zero? n) (+ margin (min 0 first-indent)) margin))
    (define wide (and room (max 1 (- room beside))))
    (define-values (left right) (if rtl? (values 0 beside) (values beside 0)))
    (define (lay runs) (lay-out-text runs #:width wide #:direction direction #:indent (if (zero? n) first-indent 0) #:justify? (eq? align 'justify)))
    (define layout
      (lay (if (null? pieces)
               (list (styled-run " " (font #:size (max 1/2 size)) "#000000"))
               (runs-of pieces times lay beside (lambda (at) (stop-after at margin (its 'tabs '()) (its 'tab-step 72)))))))
    (define marks
      (for/fold ([out '()] [at 0] #:result (reverse out)) ([p (in-list pieces)])
        (define end (+ at (string-length (car p))))
        (values (cons (stretch at end (cdr p) (cond [(tab? p) 'tab] [(hash-ref (cdr p) 'script #f) (plain-run p times)] [else #f])) out) end)))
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

;; ---- tabs, and letters that are raised or lowered

(define (tab? piece) (string=? (car piece) "\t"))
(define (tabs-apart piece)
  (if (string-contains? (car piece) "\t") (for/list ([t (in-list (regexp-match* #rx"\t|[^\t]+" (car piece)))]) (cons t (cdr piece))) (list piece)))

;; Where the tab goes that begins at `at`, and how the words after it stand there: 'left, 'center or 'right. All from the room's left side. The paragraph's own places come
;; first, of which its margin is one, and after the last of them there is one at each step.
(define (stop-after at margin tabs step)
  (define least (+ at 1/2))
  (define own (filter (lambda (t) (> (car t) least)) (cons (cons margin 'left) tabs)))
  (if (null? own) (cons (* step (add1 (floor (/ least step)))) 'left) (argmin car own)))

(define (plain-run p times)
  (define marks (cdr p))
  (styled-run (car p) (font-of marks times) (hash-ref marks 'color "#000000") #:underline? (and (hash-ref marks 'underline #f) #t)))
(define most-tabs 100)       ; in a line, that are measured: each takes the text before it
;; Rally's runs. A tab is room as wide as it takes to the place where it goes.
(define (runs-of pieces times lay beside stop)
  ;; raised and lowered letters are drawn by draw-set-text!, and here only have their room
  (define (run-of p) (if (hash-ref (cdr p) 'script #f) (styled-run (car p) (font-of (cdr p) times) nothing) (plain-run p times)))
  (define (room p wide) (let ([size (* times (hash-ref (cdr p) 'size 18.0))]) (make-box-run (font-of (cdr p) times) nothing wide (* 0.7 size) (* 0.2 size))))
  (define-values (runs _length _tabs)
    (for/fold ([runs '()] [length 0] [tabs 0]) ([p (in-list pieces)] [after (in-list (tails pieces))])
      (define run
        (cond
          [(not (tab? p)) (run-of p)]
          [(= tabs most-tabs) (room p (hash-ref (cdr p) 'size 18.0))]
          [else
           (define at (+ beside (rect-x (text-layout-caret (lay (reverse (cons (room p 0) runs))) length))))
           (define to (stop at))
           (define words (if (eq? (cdr to) 'left) '() (takef after (lambda (p) (not (tab? p))))))
           (define wide (if (null? words) 0 (text-layout-width (lay-out-text (map run-of words)))))
           (room p (max 0 (- (car to) at (if (eq? (cdr to) 'center) (/ wide 2) wide))))]))
      (values (cons run runs) (+ length (string-length (car p))) (if (tab? p) (min most-tabs (add1 tabs)) tabs))))
  (reverse runs))
(define (tails l) (if (null? l) '() (cons (cdr l) (tails (cdr l)))))
(define nothing "#00000000")

;; The pieces of each line that the text itself ends, as (cons text marks).
(define (segments content)
  (define-values (now all)
    (for/fold ([now '()] [all '()]) ([c (in-list content)])
      (cond [(flow:run? c) (values (cons (cons (flow:run-text c) (flow:inline-marks c)) now) all)]
            [(and (flow:atom? c) (eq? (flow:atom-kind c) 'break)) (values '() (cons (reverse now) all))]
            [else (values now all)])))
  (reverse (cons (reverse now) all)))

;; ---- drawing ----------------------------------------------------------------------------------------

;; How far to the right of its own place a line's layout is drawn.
(define (line-shift l x wide)
  (define-values (layout line) (values (set-line-layout l) (line-within l)))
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
  (- at-x (layout-line-x line)))
;; proc is given the left side and the width of each stretch of the line between two places.
(define (over-stretch l shift from to proc)
  (define line (line-within l))
  (define-values (a b) (values (max from (layout-line-from line)) (min to (layout-line-to line))))
  (when (< a b)
    (for ([r (in-list (text-layout-selection (set-line-layout l) a b))] #:when (< (abs (- (rect-y r) (layout-line-top line))) 0.01)) (proc (+ shift (rect-x r)) (rect-w r)))))

(define (link-in-text t x y wide px py)
  (for*/or ([l (in-list (set-text-lines t))] #:when (<= 0 (- py y (set-line-top l)) (layout-line-height (line-within l)))
            [m (in-list (set-line-marks l))] #:when (hash-ref (stretch-marks m) 'link #f))
    (define here? #f)
    (over-stretch l (line-shift l x wide) (stretch-from m) (stretch-to m) (lambda (left w) (when (<= left px (+ left w)) (set! here? #t))))
    (and here? (cons (hash-ref (stretch-marks m) 'link) (substring (text-layout-text (set-line-layout l)) (stretch-from m) (stretch-to m))))))

(define found-color "#ffe066")
(define (draw-set-text! g t x y wide #:find [find #f])
  (define found (make-hasheq))     ; layout -> the places in it
  (for ([l (in-list (set-text-lines t))])
    (define layout (set-line-layout l))
    (define line (line-within l))
    (define shift (line-shift l x wide))
    (define top (+ y (set-line-top l)))
    (define (over from to draw) (over-stretch l shift from to (lambda (x w) (draw x w (layout-line-height line)))))
    (for ([m (in-list (set-line-marks l))])
      (define color (hash-ref (stretch-marks m) 'highlight #f))
      (when color (over (stretch-from m) (stretch-to m) (lambda (x w h) (fill-rect! g color x top w h)))))
    (when find
      (for ([f (in-list (hash-ref! found layout (lambda () (find (text-layout-text layout)))))])
        (over (car f) (cdr f) (lambda (x w h) (fill-rect! g found-color x top w h)))))
    (draw-text-layout-line! g layout (set-line-i l) shift top)
    (define size (set-line-size l))
    (define baseline (+ top (- (layout-line-baseline line) (layout-line-top line))))
    (for ([m (in-list (set-line-marks l))])
      (define-values (from to marks how) (values (stretch-from m) (stretch-to m) (stretch-marks m) (stretch-how m)))
      (define ink (hash-ref marks 'color "#000000"))
      (define-values (thick up) (values (max 0.5 (* 0.05 size)) (if (styled-run? how) (raised-by how (hash-ref marks 'script)) 0)))
      (when (styled-run? how)
        (define its-text (substring (styled-run-text how) (max 0 (- (layout-line-from line) from)) (min (- to from) (max 0 (- (layout-line-to line) from)))))
        (over from to (lambda (x _w _h) (draw-raised! g its-text how x (- baseline up)))))
      ;; Rally underlines words, and no room
      (when (and (eq? how 'tab) (hash-ref marks 'underline #f)) (over from to (lambda (x w _h) (fill-rect! g ink x (+ baseline (* 0.1 size)) w thick))))
      (when (hash-ref marks 'strike #f) (over from to (lambda (x w _h) (fill-rect! g ink x (- baseline up (* 0.3 (if (styled-run? how) (font-size (styled-run-font how)) size))) w thick)))))))

;; How far over the line, as most programs have it: a part of the size that the letters would have.
(define (raised-by run script) (* (if (eq? script 'up) 0.3 -0.25) (font-size (styled-run-font run)) (/ script-size)))
(define (draw-raised! g text run x baseline)
  (define layout (lay-out-text (list (styled-run text (styled-run-font run) (styled-run-ink run) #:underline? (styled-run-underline? run)))))
  (define line (car (text-layout-lines layout)))
  (draw-text-layout-line! g layout 0 x (- baseline (- (layout-line-baseline line) (layout-line-top line)))))
