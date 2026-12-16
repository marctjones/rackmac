#lang racket/base
;; The Phase 2 spike's layout (docs/TEXT-ENGINE-DESIGN.md §5, §6, §8): the visual rows of a
;; rackmac-text document, wrapped at a width or not, with `replace` decorations (folds) shown as a
;; placeholder the caret steps over. Pure: no canvas, no racket/gui. Text is measured through the
;; drawing layer (rackmac/ui/gfx.rkt), so the same rows are drawn by any backend.
;;
;; Only what is asked for is laid out. A row is found from its start by walking forward a
;; character at a time, never by laying out the whole line, so the first rows of a 5 MB line cost
;; what the first rows of a short one do. The scroll position is a row start (an offset), not a
;; pixel height, so nothing needs the height of the whole document.
;;
;; Phase 4, F0 (§8): a lay may also carry text styles (`mark` decorations whose spec is a
;; text-style, view-kinds.rkt), so one row can mix fonts of several sizes aligned on one baseline;
;; specs for its replaced ranges, drawn by their kind; and block widgets drawn below the row that
;; holds their position. Each row then has its own height. A lay with none of these (plain text)
;; lays out and measures exactly as before: every row lay-line-h tall, one font.
;;
;; Widths come from a per-character cache. racket/draw draws text with `combine?` #f character by
;; character, so a string's width is exactly the sum of its characters' widths (checked in
;; tests/text-view-spike-test.rkt): the cache is exact for this backend, not an estimate.
(require racket/list racket/math "../ui/gfx.rkt" "../text-lib.rkt" "engine-extensions.rkt" "view-kinds.rkt")
(provide (struct-out lay) make-lay lay-with-text (struct-out row) (struct-out seg)
         layout-row rows-from row-before row-containing display-line-start
         make-row-index row-index-map!
         row-x-of row-pos-at char-width fold-at state-folds
         move-char row-text-pieces
         fold-effect fold-field fold-extension
         unfold-effect unfold-hits? decoration-set-unfold   ; F2
         prose-wrap-width
         ;; Phase 4, F0
         state-replaces state-text-styles state-widgets lay-font-metrics seg-ascent
         lay-replace-spec widget-gap)

;; ---- folds as rackmac-text decorations --------------------------------------------------------

;; A state field holding the folds as a decoration set of `replace` decorations, mapped through
;; every change (a fold survives an edit inside it; one whose text is all deleted is dropped).
;; Effects, in the new document's coordinates, applied in order (F2, TEXT-ENGINE-DESIGN §8):
;;   fold-effect    adds one. value: (cons from to), drawn as the "…" chip (spec 'fold), or
;;                  (list from to spec), drawn by spec's kind (view-kinds.rkt)
;;   unfold-effect  removes folds. value: (cons from to): every fold that overlaps it (shares a
;;                  character with it), and one exactly on it. Other fields that keep folds of their
;;                  own (md-engine-folds.rkt's sections and front matter) honour it too, so one
;;                  effect opens whatever hides a range (Find, a click).
(define fold-effect (effect-type 'fold))
(define unfold-effect (effect-type 'unfold))
(define (fold-effect-decoration v)
  (if (and (pair? v) (exact-integer? (cdr v)))
      (decoration-replace (car v) (cdr v) 'fold)
      (decoration-replace (car v) (cadr v) (caddr v))))
;; Whether a fold [f, t) is opened by unfolding [from, to).
(define (unfold-hits? f t from to)
  (or (< (max f from) (min t to)) (and (= f from) (= t to))))
;; set without the folds an unfold of [from, to) opens.
(define (decoration-set-unfold set from to)
  (decoration-set-filter set (lambda (d) (not (unfold-hits? (decoration-from d) (decoration-to d) from to)))))
(define fold-field
  (state-field 'folds
               #:init (lambda (s) (decoration-set))
               #:update (lambda (v tr s)
                          (for/fold ([v (decoration-set-map v (transaction-changes tr))])
                                    ([e (transaction-effects tr)])
                            (cond
                              [(effect-of? e fold-effect) (decoration-set-add v (fold-effect-decoration (effect-value e)))]
                              [(effect-of? e unfold-effect) (decoration-set-unfold v (car (effect-value e)) (cdr (effect-value e)))]
                              [else v])))))
(define fold-extension
  (list fold-field (decoration-provider 'folds (lambda (s) (state-field-ref s fold-field)))))
(register-engine-extension! 'plain-text 'folds fold-extension #:priority 10)

;; The state's replace decorations as a sorted vector of (cons from to), overlaps merged.
(define (state-folds s)
  (define ds (for*/list ([p (in-list (state-decorations s))]
                         [d (in-list (decoration-set->list (cdr p)))]
                         #:when (eq? (decoration-kind d) 'replace))
               (cons (decoration-from d) (decoration-to d))))
  (define sorted (sort ds < #:key car))
  (list->vector
   (reverse
    (for/fold ([acc '()]) ([f (in-list sorted)])
      (if (and (pair? acc) (<= (car f) (cdar acc)))
          (cons (cons (caar acc) (max (cdar acc) (cdr f))) (cdr acc))
          (cons f acc))))))

;; ---- Phase 4, F0: what a decorated view lays out --------------------------------------------

;; Every provider's replace decorations: (values folds specs). folds: a sorted vector of (cons from
;; to), overlaps merged into one unit, as state-folds; specs: an immutable hash from a unit's start
;; to the spec it is drawn by. Where replaces overlap or nest, the unit is drawn by the spec of the
;; one that starts first (the longer, when two start together): a fold over a checkbox is a fold.
(define (state-replaces s)
  (define ds (for*/list ([p (in-list (state-decorations s))]
                         [d (in-list (decoration-set->list (cdr p)))]
                         #:when (eq? (decoration-kind d) 'replace))
               d))
  (define sorted (sort ds (lambda (a b) (or (< (decoration-from a) (decoration-from b))
                                            (and (= (decoration-from a) (decoration-from b))
                                                 (> (decoration-to a) (decoration-to b)))))))
  (define-values (units specs)
    (for/fold ([acc '()] [specs (hasheqv)]) ([d (in-list sorted)])
      (define f (decoration-from d)) (define t (decoration-to d))
      (if (and (pair? acc) (<= f (cdar acc)))
          (values (cons (cons (caar acc) (max (cdar acc) t)) (cdr acc)) specs)
          (values (cons (cons f t) acc) (if (decoration-spec d) (hash-set specs f (decoration-spec d)) specs)))))
  (values (list->vector (reverse units)) specs))

;; Every provider's `mark` decorations whose spec is a text-style, flattened: a sorted vector of
;; disjoint (vector from to style), where marks overlap their styles merged (text-style-merge,
;; outer first: the one that starts first, the longer when two start together).
(define (state-text-styles s)
  (define ms (for*/list ([p (in-list (state-decorations s))]
                         [d (in-list (decoration-set->list (cdr p)))]
                         #:when (and (eq? (decoration-kind d) 'mark) (text-style? (decoration-spec d))))
               d))
  (cond
    [(null? ms) (vector)]
    [else
     (define order (sort ms (lambda (a b) (or (< (decoration-from a) (decoration-from b))
                                              (and (= (decoration-from a) (decoration-from b))
                                                   (> (decoration-to a) (decoration-to b)))))))
     (define bounds (sort (remove-duplicates (append (map decoration-from ms) (map decoration-to ms))) <))
     ;; a sweep: `active` holds the marks over the current interval, in `order`'s order
     (define-values (runs _active _rest)
       (for/fold ([runs '()] [active '()] [rest order]) ([lo (in-list bounds)] [hi (in-list (cdr (append bounds (list #f))))])
         (define-values (starting rest*) (splitf-at rest (lambda (d) (= (decoration-from d) lo))))
         (define act (filter (lambda (d) (> (decoration-to d) lo)) (append active starting)))
         (define runs*
           (cond
             [(or (not hi) (null? act)) runs]
             [else
              (define st (for/fold ([st (text-style-spec (car act))]) ([d (in-list (cdr act))]) (text-style-merge st (decoration-spec d))))
              (if (and (pair? runs) (= (vector-ref (car runs) 1) lo) (equal? (vector-ref (car runs) 2) st))
                  (cons (vector (vector-ref (car runs) 0) hi st) (cdr runs))
                  (cons (vector lo hi st) runs))]))
         (values runs* act rest*)))
     (list->vector (reverse runs))]))
(define (text-style-spec d) (decoration-spec d))

;; Every provider's widgets: a vector of (vector pos spec), sorted by position (stable).
(define (state-widgets s)
  (define ws (for*/list ([p (in-list (state-decorations s))]
                         [d (in-list (decoration-set->list (cdr p)))]
                         #:when (eq? (decoration-kind d) 'widget))
               (vector (decoration-from d) (decoration-spec d))))
  (list->vector (sort ws < #:key (lambda (v) (vector-ref v 0)))))

;; ---- the layout's inputs ----------------------------------------------------------------------

;; text: a rackmac-text text. folds: a sorted vector of (cons from to). font: a font%. wrap: the
;; wrap width in px, or #f for no wrap. visible: with no wrap, how far right a row is measured
;; (past it, the row's text is not drawn and not measured). widths: the per-character cache.
;; line-h: a row's height, the text's height and its leading; text-dy: where the text sits in it.
;; F0: specs (a replaced unit's start -> its spec), styles (state-text-styles), widgets
;; (state-widgets), ctx (passed to the kinds), fw (font -> per-character widths, for fonts other
;; than `font`), metrics (font -> (vector height descent ascent)), leading, wsizes (spec -> sizes).
(struct lay (text folds font wrap visible line-h text-dy fold-w widths g ascii
                  specs styles widgets ctx fw metrics leading base wsizes))

(define (make-lay text folds font #:wrap [wrap #f] #:visible [visible 4000] #:widths [widths (make-hasheqv)]
                  #:leading [leading 1.25]
                  #:specs [specs (hasheqv)] #:styles [styles (vector)] #:widgets [widgets (vector)]
                  #:ctx [ctx (hasheq)] #:font-widths [fw (make-hasheq)])
  (define g (measure-gfx))
  (define-values (w h d a) (text-extent g "Xg" font))
  ;; whole pixels, with leading enough that no row's ink reaches into the next (descenders run
  ;; a few pixels past the font's height)
  (define lh (exact-ceiling (* leading h)))
  (define text-dy (exact-floor (/ (- lh h) 2)))
  (define metrics (make-hasheq))
  (hash-set! metrics font (vector h d (- h d)))
  (define L0 (lay text folds font wrap visible lh text-dy (text-width g " … " font) widths g #f
                  specs styles widgets ctx fw metrics leading (+ text-dy (- h d)) (make-hash)))
  ;; the widths of ASCII characters in a vector, read without a hash lookup
  (struct-copy lay L0 [ascii (for/vector #:length 128 ([i 128]) (char-width L0 (integer->char i)))]))

(define (lay-with-text L text folds)
  (struct-copy lay L [text text] [folds folds]))

;; A font's (vector height descent ascent), measured once per lay.
(define (lay-font-metrics L f)
  (hash-ref! (lay-metrics L) f
             (lambda () (define-values (w h d a) (text-extent (lay-g L) "Xg" f)) (vector h d (- h d)))))
;; Where a seg's text is drawn in its row: the row's baseline less the seg's font's ascent.
(define (seg-ascent L s) (vector-ref (lay-font-metrics L (seg-font s)) 2))

;; The wrap width for prose: the measure (prose-measure characters of "0", as buffer.rkt's
;; measure-width) or the view less its insets (layout.rkt's centered-inset), whichever is
;; narrower. Returns (values x-inset wrap-width).
(define (prose-wrap-width view-w font measure-chars centered-inset)
  (define measure (* measure-chars (text-width (measure-gfx) "0" font)))
  (define x (centered-inset view-w measure))
  (values x (max 40 (min measure (- view-w (* 2 x))))))

(define tab-stops 4)
;; c's width in the lay's font, or in font f.
(define (char-width L c [f #f])
  (define ws (if (or (not f) (eq? f (lay-font L))) (lay-widths L) (hash-ref! (lay-fw L) f make-hasheqv)))
  (or (hash-ref ws c #f)
      (let ([w (if (char=? c #\tab)
                   (* tab-stops (char-width L #\space f))
                   (text-width (lay-g L) (string c) (or f (lay-font L))))])
        (hash-set! ws c w)
        w)))

;; The spec a replaced unit starting at from is drawn by, or #f (the default chip).
(define (lay-replace-spec L from) (hash-ref (lay-specs L) from #f))
;; A replaced unit's width: its kind's, or the chip's.
(define (replace-width L from f)
  (define spec (lay-replace-spec L from))
  (define k (and spec (replace-kind-of spec)))
  (if k ((replace-kind-width k) spec f) (lay-fold-w L)))

;; The text style at pos: (values style-or-#f end), end where it stops holding (+inf.0: never).
(define (style-at L pos)
  (define v (lay-styles L))
  (define n (vector-length v))
  (cond
    [(zero? n) (values #f +inf.0)]
    [else
     (let loop ([lo 0] [hi n])                ; the first run whose `to` is > pos
       (if (< lo hi)
           (let ([mid (quotient (+ lo hi) 2)])
             (if (> (vector-ref (vector-ref v mid) 1) pos) (loop lo mid) (loop (add1 mid) hi)))
           (cond
             [(= lo n) (values #f +inf.0)]
             [else
              (define r (vector-ref v lo))
              (if (<= (vector-ref r 0) pos)
                  (values (vector-ref r 2) (vector-ref r 1))
                  (values #f (vector-ref r 0)))])))]))

;; The widgets at positions from <= p < to (p <= to for the document's last row), not hidden by a
;; replaced unit (strictly inside one): a list of (vector spec w h).
(define widget-gap 6)
(define (widgets-in L from to last?)
  (define v (lay-widgets L))
  (define n (vector-length v))
  (cond
    [(zero? n) '()]
    [else
     (define i0 (let loop ([lo 0] [hi n])       ; the first widget at or after from
                  (if (< lo hi)
                      (let ([mid (quotient (+ lo hi) 2)])
                        (if (>= (vector-ref (vector-ref v mid) 0) from) (loop lo mid) (loop (add1 mid) hi)))
                      lo)))
     (for/list ([i (in-range i0 n)]
                #:break (let ([p (vector-ref (vector-ref v i) 0)]) (if last? (> p to) (>= p to)))
                #:unless (let* ([p (vector-ref (vector-ref v i) 0)] [f (fold-at L p)]) (and f (< (car f) p))))
       (define spec (vector-ref (vector-ref v i) 1))
       (define k (widget-kind-of spec))
       (define-values (w h)
         (if k
             (apply values (hash-ref! (lay-wsizes L) spec
                                      (lambda () (call-with-values (lambda () ((widget-kind-size k) spec (lay-ctx L) (or (lay-wrap L) 600))) list))))
             (values 0 0)))
       (vector spec w h))]))

;; ---- folds ------------------------------------------------------------------------------------

;; The fold that contains pos (from <= pos < to), or else the first that starts after pos, or #f.
(define (fold-at L pos)
  (define v (lay-folds L))
  (let loop ([lo 0] [hi (vector-length v)])      ; the first fold whose `to` is > pos
    (if (< lo hi)
        (let ([mid (quotient (+ lo hi) 2)])
          (if (> (cdr (vector-ref v mid)) pos) (loop lo mid) (loop (add1 mid) hi)))
        (and (< lo (vector-length v)) (vector-ref v lo)))))

;; ---- rows -------------------------------------------------------------------------------------

;; A row: start, its first offset; next, the start of the row after it (#f for the document's
;; last row); segs, what it shows; hard?, whether it ends at a line break. A seg is text [from, to)
;; at x, w wide, in font (its color a tokens role or #f), or a replaced unit [from, to) (kind
;; 'fold; font: its spec, or #f) drawn by its kind. F0: text-h, the height of the row's text band
;; (where the caret and the selection are drawn); h, the whole row's, its widgets below included;
;; base, the baseline's offset from the row's top; widgets, a list of (vector spec w h) drawn
;; below the text band, top to bottom. A row built only for its next start (build? #f) has no
;; segs, and 0 for its sizes.
(struct row (start next segs hard? h text-h base widgets) #:transparent)
(struct seg (kind from to x w font color) #:transparent)

;; A cursor over the text that fetches it a piece at a time.
(define piece 1024)
(define (make-reader t)
  (define buf "") (define start 0)
  (lambda (p)
    (unless (and (>= p start) (< (- p start) (string-length buf)))
      (set! start p)
      (set! buf (text-ref-string t p (min (text-length t) (+ p piece)))))
    (string-ref buf (- p start))))

;; A row's sizes from its segs and widgets: a row in the lay's font alone, with no widget, is
;; line-h tall with the text at text-dy, as before F0. Otherwise the fonts on it share one
;; baseline: the band is the leading times the tallest ascent plus the deepest descent.
(define (make-row L start next segs hard? build?)
  (cond
    [(not build?) (row start next segs hard? 0 0 0 '())]
    [else
     (define F (lay-font L))
     (define last? (not next))
     (define ws (widgets-in L start (or next (text-length (lay-text L))) last?))
     ;; the fonts on the row: its text segs', and the lay's when it shows no text or a replaced unit
     (define fonts
       (remove-duplicates
        (append (for/list ([s (in-list segs)] #:when (eq? (seg-kind s) 'text)) (seg-font s))
                (if (for/and ([s (in-list segs)]) (eq? (seg-kind s) 'text)) (if (null? segs) (list F) '()) (list F)))
        eq?))
     (cond
       [(and (null? ws) (andmap (lambda (f) (eq? f F)) fonts))
        (row start next segs hard? (lay-line-h L) (lay-line-h L) (lay-base L) '())]
       [else
        (define all fonts)
        (define ms (map (lambda (f) (lay-font-metrics L f)) all))
        (define A (apply max (map (lambda (m) (vector-ref m 2)) ms)))
        (define D (apply max (map (lambda (m) (vector-ref m 1)) ms)))
        (define band (exact-ceiling (* (lay-leading L) (+ A D))))
        (define base (+ (exact-floor (/ (- band (+ A D)) 2)) A))
        (define wh (for/sum ([w (in-list ws)]) (+ (vector-ref w 2) widget-gap)))
        (row start next segs hard? (+ band (if (null? ws) 0 (+ wh widget-gap))) band base ws)])]))

;; The row that starts at pos. build?: #f skips building its segs (only the next start is
;; wanted: indexing a long line's rows).
(define (layout-row L pos [build? #t])
  (define t (lay-text L))
  (define len (text-length t))
  (define W (lay-wrap L))
  (define limit (or W (lay-visible L)))
  (define ref (make-reader t))
  (define ascii (lay-ascii L))
  (define F (lay-font L))
  ;; segs is built in reverse; (seg-start, seg-x) is the text seg being measured; (bp, bsegs) the
  ;; row as it would end after the last space (bp #f: no space yet); (f, fc, fend) the font and
  ;; color the text is measured in, until fend
  (define-values (st0 fend0) (style-at L pos))
  (let loop ([p pos] [x 0] [segs '()] [seg-start pos] [seg-x 0] [bp #f] [bsegs '()] [fold (fold-at L pos)]
             [f (if st0 (style-font F st0) F)] [fc (and st0 (text-style-color st0))] [fend fend0])
    (define (width c)
      (if (eq? f F)
          (let ([i (char->integer c)]) (if (< i 128) (vector-ref ascii i) (char-width L c)))
          (char-width L c f)))
    (define (flush) (if (and build? (> p seg-start)) (cons (seg 'text seg-start p seg-x (- x seg-x) f fc) segs) segs))
    (define (done next hard?) (make-row L pos next (reverse (flush)) hard? build?))
    (cond
      [(= p len) (done #f #t)]
      [(and fold (= p (car fold)))
       (define fw (replace-width L (car fold) f))
       (cond
         [(and W (> x 0) (> (+ x fw) W)) (done p #f)]
         [else
          (define segs* (if build? (cons (seg 'fold (car fold) (cdr fold) x fw (lay-replace-spec L (car fold)) #f) (flush)) '()))
          (define q (cdr fold))
          (define x* (+ x fw))
          (define-values (st e) (style-at L q))
          (loop q x* segs* q x* q segs* (fold-at L q) (if st (style-font F st) F) (and st (text-style-color st)) e)])]
      [(>= p fend)
       ;; a style starts or ends here: the seg so far closes, the next is measured in the new font
       (define-values (st e) (style-at L p))
       (define segs* (flush))
       (loop p x segs* p x bp bsegs fold (if st (style-font F st) F) (and st (text-style-color st)) e)]
      [else
       (define c (ref p))
       (cond
         [(char=? c #\newline) (done (add1 p) #t)]
         [else
          (define cw (width c))
          (cond
            [(and W (> x 0) (> (+ x cw) W))
             ;; wrap at the last space on the row, or mid-word when the row has none
             (if bp (make-row L pos bp (reverse bsegs) #f build?) (done p #f))]
            [(and (not W) (> x limit))
             ;; past the visible width of an unwrapped row: stop measuring, find where it ends
             (define segs* (flush))
             (make-row L pos (unwrapped-row-end L p) (reverse segs*) #t build?)]
            [else
             (define p* (add1 p))
             (define x* (+ x cw))
             ;; after a space, remember the row as it would end there (its text seg closed),
             ;; but go on measuring the same seg: one seg per run of text, not one per word
             (if (and W (char=? c #\space))
                 (loop p* x* segs seg-start seg-x p*
                       (if build? (cons (seg 'text seg-start p* seg-x (- x* seg-x) f fc) segs) '()) fold f fc fend)
                 (loop p* x* segs seg-start seg-x bp bsegs fold f fc fend))])])])))

;; Where an unwrapped row that has reached p ends: after the next line break that no fold hides.
(define (unwrapped-row-end L p)
  (define t (lay-text L))
  (let loop ([p p])
    (define e (text-line-end t (text-offset->line t p)))
    (define f (fold-at L p))
    (cond
      [(and f (<= (car f) e)) (loop (cdr f))]           ; a fold starts before the break: skip it
      [(= e (text-length t)) #f]
      [else (add1 e)])))

;; n rows from the row start pos (fewer at the end of the document).
(define (rows-from L pos n)
  (let loop ([p pos] [k n] [acc '()])
    (if (or (zero? k) (not p))
        (reverse acc)
        (let ([r (layout-row L p)])
          (loop (row-next r) (sub1 k) (cons r acc))))))

;; The start of the display line holding pos: the start of its text line, or of the line a fold
;; that hides that line's break begins on.
(define (display-line-start L pos)
  (define t (lay-text L))
  (let loop ([pos pos])
    (define ls (text-line->offset t (text-offset->line t pos)))
    (define f (and (> ls 0) (fold-at L (sub1 ls))))
    (if (and f (<= (car f) (sub1 ls))) (loop (car f)) ls)))

;; ---- the row index ---------------------------------------------------------------------------
;; Where each display line's rows start, found once: scrolling up through a long wrapped line,
;; or finding the caret's row in it, does not wrap it again from its start. A mutable hash from a
;; display line's start to its line-rows: the row starts found so far (in a growable vector) and,
;; once the line is complete, where it ends. An edit keeps what it cannot have changed
;; (row-index-map!); a change of width or folds needs a new index.
(struct line-rows ([starts #:mutable] [n #:mutable] [end #:mutable]))   ; end: #f until complete

(define (make-row-index) (make-hash))

(define (line-entry L idx dls)
  (hash-ref! idx dls (lambda () (let ([v (make-vector 8 0)]) (vector-set! v 0 dls) (line-rows v 1 #f)))))

(define (push! e s)
  (when (= (line-rows-n e) (vector-length (line-rows-starts e)))
    (define v (make-vector (* 2 (line-rows-n e)) 0))
    (vector-copy! v 0 (line-rows-starts e))
    (set-line-rows-starts! e v))
  (vector-set! (line-rows-starts e) (line-rows-n e) s)
  (set-line-rows-n! e (add1 (line-rows-n e))))

;; Finds row starts until one is past `upto`, or the line is complete.
(define (extend! L e upto)
  (let loop ()
    (define last (vector-ref (line-rows-starts e) (sub1 (line-rows-n e))))
    (unless (or (line-rows-end e) (> last upto))
      (define r (layout-row L last #f))
      (cond
        [(or (row-hard? r) (not (row-next r)))
         (set-line-rows-end! e (or (row-next r) (text-length (lay-text L))))]
        [else (push! e (row-next r)) (loop)]))))

;; The index of the last start <= pos (the entry is extended past pos).
(define (start-index e pos)
  (define v (line-rows-starts e))
  (let loop ([lo 0] [hi (line-rows-n e)])          ; v[lo] <= pos < v[hi]
    (if (<= (- hi lo) 1) lo
        (let ([mid (quotient (+ lo hi) 2)]) (if (<= (vector-ref v mid) pos) (loop mid hi) (loop lo mid))))))

;; The row holding pos (a caret at a soft break belongs to the row after it).
(define (row-containing L pos [idx (make-row-index)])
  (define e (line-entry L idx (display-line-start L pos)))
  (extend! L e pos)
  (layout-row L (vector-ref (line-rows-starts e) (start-index e pos))))

;; The row before the row that starts at start, or #f at the top.
(define (row-before L start [idx (make-row-index)])
  (cond
    [(zero? start) #f]
    [else
     (define dls (display-line-start L start))
     (cond
       [(= dls start)
        ;; the last row of the display line before
        (define e (line-entry L idx (display-line-start L (sub1 start))))
        (extend! L e +inf.0)
        (layout-row L (vector-ref (line-rows-starts e) (sub1 (line-rows-n e))))]
       [else
        (define e (line-entry L idx dls))
        (extend! L e start)
        (layout-row L (vector-ref (line-rows-starts e) (max 0 (sub1 (start-index e start)))))])]))

;; Carries the index through change set c (old coordinates to new): a line wholly before the
;; changed range keeps its rows; one wholly after moves with the text; a line the change starts
;; in keeps the rows that end before it (a row's start depends on the text up to the character
;; that overflowed the row before it, which lies in the row after: so the rows kept are those
;; whose next row also starts before the change); a line that starts inside the change is dropped.
(define (row-index-map! idx c)
  (define reps (changes-replacements c))
  (unless (null? reps)
    (define lo (apply min (map car reps)))
    (define hi (apply max (map cadr reps)))
    (define entries (hash->list idx))
    (hash-clear! idx)
    (for ([kv (in-list entries)])
      (define dls (car kv)) (define e (cdr kv))
      (cond
        ;; (an edit at a line's very end may lengthen it: the document's last line)
        [(and (line-rows-end e) (< (line-rows-end e) lo)) (hash-set! idx dls e)]
        [(> dls hi)
         (define v (line-rows-starts e))
         (for ([i (in-range (line-rows-n e))]) (vector-set! v i (changes-map-pos c (vector-ref v i))))
         (when (line-rows-end e) (set-line-rows-end! e (changes-map-pos c (line-rows-end e))))
         (hash-set! idx (changes-map-pos c dls) e)]
        [(<= dls lo)
         (define v (line-rows-starts e))
         (define keep (let loop ([i 1])                ; keep v[0..i): v[i] <= lo, its next too
                        (if (and (< (add1 i) (line-rows-n e)) (<= (vector-ref v (add1 i)) lo)) (loop (add1 i)) i)))
         (set-line-rows-n! e keep)
         (set-line-rows-end! e #f)
         (hash-set! idx dls e)]
        [else (void)]))))

;; ---- caret geometry ---------------------------------------------------------------------------

;; The x of the boundary before pos on row r (pos inside a fold counts as its start).
(define (row-x-of L r pos)
  (define ref (make-reader (lay-text L)))
  (let loop ([ss (row-segs r)] [x 0])
    (cond
      [(null? ss) x]
      [else
       (define s (car ss))
       (cond
         [(eq? (seg-kind s) 'fold)
          (if (< pos (seg-to s)) (seg-x s) (loop (cdr ss) (+ (seg-x s) (seg-w s))))]
         [(<= pos (seg-from s)) (seg-x s)]
         [(< pos (seg-to s))
          (+ (seg-x s) (for/sum ([p (in-range (seg-from s) pos)]) (char-width L (ref p) (seg-font s))))]
         [else (loop (cdr ss) (+ (seg-x s) (seg-w s)))])])))

;; The position on row r nearest x: a boundary of its text, or either side of a fold.
(define (row-pos-at L r x)
  (define ref (make-reader (lay-text L)))
  (define last-pos (if (and (row-next r) (row-hard? r)) (sub1 (row-next r)) (or (row-next r) (text-length (lay-text L)))))
  (define end-pos (if (and (row-next r) (not (row-hard? r))) (sub1 (row-next r)) last-pos))
  (let loop ([ss (row-segs r)])
    (cond
      [(null? ss) (max (row-start r) end-pos)]
      [else
       (define s (car ss))
       (cond
         [(>= x (+ (seg-x s) (seg-w s))) (loop (cdr ss))]
         [(eq? (seg-kind s) 'fold) (if (< x (+ (seg-x s) (/ (seg-w s) 2))) (seg-from s) (seg-to s))]
         [else
          (let walk ([p (seg-from s)] [px (seg-x s)])
            (cond
              [(= p (seg-to s)) (min p end-pos)]
              [else
               (define cw (char-width L (ref p) (seg-font s)))
               (if (< x (+ px (/ cw 2))) p (walk (add1 p) (+ px cw)))]))])])))

;; ---- motion -----------------------------------------------------------------------------------

;; One character left (dir -1) or right (+1) from pos, stepping over a fold whole: from its start,
;; right lands on its end; from its end, left lands on its start. Never inside one.
(define (move-char L pos dir)
  (define len (text-length (lay-text L)))
  (define p (max 0 (min len (+ pos dir))))
  (define f (fold-at L (if (> dir 0) pos p)))
  (cond
    [(and f (> dir 0) (= pos (car f))) (cdr f)]
    [(and f (< dir 0) (< (car f) pos) (<= pos (cdr f)) (>= p (car f))) (car f)]
    [else p]))

;; The text of a seg as pieces to draw: tabs are not drawn (the width cache gives them their
;; space), so a seg is split at them. A list of (cons x string).
(define (row-text-pieces L s)
  (define t (lay-text L))
  (define str (text-ref-string t (seg-from s) (seg-to s)))
  (cond
    [(not (for/or ([c (in-string str)]) (char=? c #\tab))) (list (cons (seg-x s) str))]
    [else
     (let loop ([i 0] [start 0] [x (seg-x s)] [x0 (seg-x s)] [acc '()])
       (cond
         [(= i (string-length str))
          (reverse (if (> i start) (cons (cons x0 (substring str start i)) acc) acc))]
         [else
          (define c (string-ref str i))
          (define x* (+ x (char-width L c (seg-font s))))
          (if (char=? c #\tab)
              (loop (add1 i) (add1 i) x* x* (if (> i start) (cons (cons x0 (substring str start i)) acc) acc))
              (loop (add1 i) start x* x0 acc))]))]))
