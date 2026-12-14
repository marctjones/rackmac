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
;; Widths come from a per-character cache. racket/draw draws text with `combine?` #f character by
;; character, so a string's width is exactly the sum of its characters' widths (checked in
;; tests/text-view-spike-test.rkt): the cache is exact for this backend, not an estimate.
(require racket/list racket/math "../ui/gfx.rkt" "../text-lib.rkt" "engine-extensions.rkt")
(provide (struct-out lay) make-lay lay-with-text (struct-out row) (struct-out seg)
         layout-row rows-from row-before row-containing display-line-start
         make-row-index row-index-map!
         row-x-of row-pos-at char-width fold-at state-folds
         move-char row-text-pieces
         fold-effect fold-field fold-extension
         prose-wrap-width)

;; ---- folds as rackmac-text decorations --------------------------------------------------------

;; A state field holding the folds as a decoration set of `replace` decorations, mapped through
;; every change; fold-effect adds one (value: (cons from to), in the new document's coordinates).
(define fold-effect (effect-type 'fold))
(define fold-field
  (state-field 'folds
               #:init (lambda (s) (decoration-set))
               #:update (lambda (v tr s)
                          (for/fold ([v (decoration-set-map v (transaction-changes tr))])
                                    ([e (transaction-effects tr)] #:when (effect-of? e fold-effect))
                            (decoration-set-add v (decoration-replace (car (effect-value e)) (cdr (effect-value e)) 'fold))))))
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

;; ---- the layout's inputs ----------------------------------------------------------------------

;; text: a rackmac-text text. folds: a sorted vector of (cons from to). font: a font%. wrap: the
;; wrap width in px, or #f for no wrap. visible: with no wrap, how far right a row is measured
;; (past it, the row's text is not drawn and not measured). widths: the per-character cache.
;; line-h: a row's height, the text's height and its leading; text-dy: where the text sits in it.
(struct lay (text folds font wrap visible line-h text-dy fold-w widths g ascii))

(define (make-lay text folds font #:wrap [wrap #f] #:visible [visible 4000] #:widths [widths (make-hasheqv)]
                  #:leading [leading 1.25])
  (define g (measure-gfx))
  (define-values (w h d a) (text-extent g "Xg" font))
  ;; whole pixels, with leading enough that no row's ink reaches into the next (descenders run
  ;; a few pixels past the font's height)
  (define lh (exact-ceiling (* leading h)))
  (define L0 (lay text folds font wrap visible lh (exact-floor (/ (- lh h) 2)) (text-width g " … " font) widths g #f))
  ;; the widths of ASCII characters in a vector, read without a hash lookup
  (struct-copy lay L0 [ascii (for/vector #:length 128 ([i 128]) (char-width L0 (integer->char i)))]))

(define (lay-with-text L text folds)
  (struct-copy lay L [text text] [folds folds]))

;; The wrap width for prose: the measure (prose-measure characters of "0", as buffer.rkt's
;; measure-width) or the view less its insets (layout.rkt's centered-inset), whichever is
;; narrower. Returns (values x-inset wrap-width).
(define (prose-wrap-width view-w font measure-chars centered-inset)
  (define measure (* measure-chars (text-width (measure-gfx) "0" font)))
  (define x (centered-inset view-w measure))
  (values x (max 40 (min measure (- view-w (* 2 x))))))

(define tab-stops 4)
(define (char-width L c)
  (define ws (lay-widths L))
  (or (hash-ref ws c #f)
      (let ([w (if (char=? c #\tab)
                   (* tab-stops (char-width L #\space))
                   (text-width (lay-g L) (string c) (lay-font L)))])
        (hash-set! ws c w)
        w)))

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
;; at x, w wide, or a fold [from, to) drawn as a placeholder.
(struct row (start next segs hard?) #:transparent)
(struct seg (kind from to x w) #:transparent)

;; A cursor over the text that fetches it a piece at a time.
(define piece 1024)
(define (make-reader t)
  (define buf "") (define start 0)
  (lambda (p)
    (unless (and (>= p start) (< (- p start) (string-length buf)))
      (set! start p)
      (set! buf (text-ref-string t p (min (text-length t) (+ p piece)))))
    (string-ref buf (- p start))))

;; The row that starts at pos. build?: #f skips building its segs (only the next start is
;; wanted: indexing a long line's rows).
(define (layout-row L pos [build? #t])
  (define t (lay-text L))
  (define len (text-length t))
  (define W (lay-wrap L))
  (define limit (or W (lay-visible L)))
  (define ref (make-reader t))
  (define ascii (lay-ascii L))
  (define (width c)
    (define i (char->integer c))
    (if (< i 128) (vector-ref ascii i) (char-width L c)))
  ;; segs is built in reverse; (seg-start, seg-x) is the text seg being measured; (bp, bsegs) the
  ;; row as it would end after the last space (bp #f: no space yet)
  (let loop ([p pos] [x 0] [segs '()] [seg-start pos] [seg-x 0] [bp #f] [bsegs '()] [fold (fold-at L pos)])
    (define (flush) (if (and build? (> p seg-start)) (cons (seg 'text seg-start p seg-x (- x seg-x)) segs) segs))
    (define (done next hard?) (row pos next (reverse (flush)) hard?))
    (cond
      [(= p len) (done #f #t)]
      [(and fold (= p (car fold)))
       (define fw (lay-fold-w L))
       (cond
         [(and W (> x 0) (> (+ x fw) W)) (done p #f)]
         [else
          (define segs* (if build? (cons (seg 'fold (car fold) (cdr fold) x fw) (flush)) '()))
          (define q (cdr fold))
          (define x* (+ x fw))
          (loop q x* segs* q x* q segs* (fold-at L q))])]
      [else
       (define c (ref p))
       (cond
         [(char=? c #\newline) (done (add1 p) #t)]
         [else
          (define cw (width c))
          (cond
            [(and W (> x 0) (> (+ x cw) W))
             ;; wrap at the last space on the row, or mid-word when the row has none
             (if bp (row pos bp (reverse bsegs) #f) (done p #f))]
            [(and (not W) (> x limit))
             ;; past the visible width of an unwrapped row: stop measuring, find where it ends
             (define segs* (flush))
             (row pos (unwrapped-row-end L p) (reverse segs*) #t)]
            [else
             (define p* (add1 p))
             (define x* (+ x cw))
             ;; after a space, remember the row as it would end there (its text seg closed),
             ;; but go on measuring the same seg: one seg per run of text, not one per word
             (if (and W (char=? c #\space))
                 (loop p* x* segs seg-start seg-x p*
                       (if build? (cons (seg 'text seg-start p* seg-x (- x* seg-x)) segs) '()) fold)
                 (loop p* x* segs seg-start seg-x bp bsegs fold))])])])))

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
          (+ (seg-x s) (for/sum ([p (in-range (seg-from s) pos)]) (char-width L (ref p))))]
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
               (define cw (char-width L (ref p)))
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
          (define x* (+ x (char-width L c)))
          (if (char=? c #\tab)
              (loop (add1 i) (add1 i) x* x* (if (> i start) (cons (cons x0 (substring str start i)) acc) acc))
              (loop (add1 i) start x* x0 acc))]))]))
