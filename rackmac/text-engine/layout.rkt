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
(require racket/list racket/math "../ui/gfx.rkt" "../text-lib.rkt" "engine-extensions.rkt" "view-kinds.rkt"
         (only-in "line-decorations.rkt" touched-lines))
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
         lay-replace-spec widget-gap
         ;; F0b
         text-style-runs-update state-line-decorations state-line-layout-sets line-margins label-font label-width margin-gap
         row-index-drop!
         line-layout-at row-indent)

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

;; the core's providers that never hold text-style marks (F0b): their sets change after every edit
;; (mapped), and the view need not restyle anything for that
;; Find's matches and misspellings are marks only, and folds replaces only (F2's disclosures live in
;; its own provider): the layout skips them when it gathers the other kinds.
(for ([n '(find-marks spelling)]) (register-style-source! n 'none #:kinds '(mark)))
(register-style-source! 'folds 'none #:kinds '(replace))
(register-style-source! 'extension-marks 'none)

;; Each provider's decorations of one kind ('replace 'widget 'line), as a list, gathered once per
;; set (sets are immutable, so a set seen before is not walked again), and not at all for a provider
;; that declared it holds none of that kind (register-style-source!'s #:kinds).
(define set-kind-parts (make-weak-hasheq))
(define (decorations-of-kind p kind)
  (define ks (style-source-kinds (car p)))
  (if (and ks (not (memq kind ks)))
      '()
      (let ([per (hash-ref! set-kind-parts (cdr p) make-hasheq)])
        (hash-ref! per kind
                   (lambda () (for/list ([d (in-list (decoration-set->list (cdr p)))]
                                         #:when (eq? (decoration-kind d) kind))
                                d))))))

;; Every provider's replace decorations: (values folds specs). folds: a sorted vector of (cons from
;; to), overlaps merged into one unit, as state-folds; specs: an immutable hash from a unit's start
;; to the spec it is drawn by. Where replaces overlap or nest, the unit is drawn by the spec of the
;; one that starts first (the longer, when two start together): a fold over a checkbox is a fold.
(define (state-replaces s)
  (define ds (for*/list ([p (in-list (state-decorations s))]
                         [d (in-list (decorations-of-kind p 'replace))])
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
  (list->vector
   (sweep-runs (for*/list ([p (in-list (state-decorations s))]
                           [d (in-list (decoration-set->list (cdr p)))]
                           #:when (and (eq? (decoration-kind d) 'mark) (text-style? (decoration-spec d))))
                 d))))
;; The runs of marks ms (text-style marks, any order): a sorted list of disjoint (vector from to style).
(define (sweep-runs ms)
  (cond
    [(null? ms) '()]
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
     (reverse runs)]))

;; F0b: the runs after transaction tr (old to new), from the runs before it, without sweeping every
;; mark: the runs map through the edit, and are swept again only where something restyled them:
;; the lines the edit touched, and where each provider whose set changed says it restyled
;; (register-style-source!, view-kinds.rkt). Returns (values runs where): where is the list of
;; (cons from to) swept again, in new's coordinates, or 'all when it swept everything (a provider
;; that did not say, or providers came or went). Equal to (state-text-styles new) always: a run maps
;; as a mark does except at an edit's edges, which lie on the touched lines.
(define (text-style-runs-update runs old new tr)
  (define c (transaction-changes tr))
  (define t (editor-state-text new))
  (define olds (state-decorations old))
  (define news (state-decorations new))
  (define touched (if (changes-empty? c) '() (touched-lines c t)))
  (define windows
    (and (equal? (map car olds) (map car news))
         (for/fold ([ws touched]) ([n (in-list news)] [o (in-list olds)])
           #:break (not ws)
           (cond
             [(eq? (cdr n) (cdr o)) ws]
             [else
              (define dirty (style-source-dirty (car n)))
              (cond
                [(eq? dirty 'none) ws]
                [(eq? dirty 'lines) (and (not (changes-empty? c)) ws)]   ; already in touched
                [(procedure? dirty) (let ([r (dirty old new tr)]) (and (list? r) (append r ws)))]
                [else #f])]))))
  (cond
    [(not windows) (values (state-text-styles new) 'all)]
    [(and (null? windows) (changes-empty? c)) (values runs '())]
    [else
     (define ws (merge-spans windows))
     ;; Every edit lies inside the windows (they hold the touched lines), so a run that ends before
     ;; the first window starts is where it was, and one that starts after the last window ends
     ;; (counted in the old text: that end less the change in length) moved by the change in
     ;; length: those are copied; only the runs between are mapped, cut and swept.
     (define lo (car (car ws)))
     (define hi (cdr (last ws)))
     (define delta (- (editor-state-length new) (editor-state-length old)))
     (define n (vector-length runs))
     (define i0 (first-index n (lambda (i) (> (vector-ref (vector-ref runs i) 1) lo))))
     (define j0 (max i0 (first-index n (lambda (i) (>= (vector-ref (vector-ref runs i) 0) (- hi delta))))))
     ;; the neighbours on each side join the middle, so runs that now meet are joined as a sweep joins them
     (define i1 (max 0 (sub1 i0)))
     (define j1 (min n (add1 j0)))
     (define (shift r) (vector (+ (vector-ref r 0) delta) (+ (vector-ref r 1) delta) (vector-ref r 2)))
     (define mapped
       (for*/list ([i (in-range i1 j1)]
                   [r (in-value (vector-ref runs i))]
                   [a (in-value (cond [(< i i0) (vector-ref r 0)] [(>= i j0) (+ (vector-ref r 0) delta)]
                                      [else (changes-map-pos c (vector-ref r 0) #:side 'after)]))]
                   [b (in-value (cond [(< i i0) (vector-ref r 1)] [(>= i j0) (+ (vector-ref r 1) delta)]
                                      [else (changes-map-pos c (vector-ref r 1) #:side 'before)]))]
                   #:when (< a b))
         (vector a b (vector-ref r 2))))
     ;; outside the windows, the mapped runs (cut at the windows' edges); inside each, a sweep of
     ;; the marks that meet it, cut to it
     (define outside
       (for*/list ([r (in-list mapped)] [piece (in-list (cut-out r ws))]) piece))
     (define inside
       (for*/list ([w (in-list ws)]
                   [r (in-list (sweep-runs
                                (for*/list ([p (in-list news)]
                                            [d (in-list (decorations-in (cdr p) (car w) (max (cdr w) (add1 (car w)))))]
                                            #:when (and (eq? (decoration-kind d) 'mark) (text-style? (decoration-spec d))))
                                  d)))]
                   [a (in-value (max (car w) (vector-ref r 0)))]
                   [b (in-value (min (cdr w) (vector-ref r 1)))]
                   #:when (< a b))
         (vector a b (vector-ref r 2))))
     (define middle (join-runs (sort (append outside inside) < #:key (lambda (r) (vector-ref r 0)))))
     (define out (make-vector (+ i1 (length middle) (- n j1)) #f))
     (vector-copy! out 0 runs 0 i1)
     (for ([r (in-list middle)] [k (in-naturals i1)]) (vector-set! out k r))
     ;; past the windows: moved by the change in length, or, for a restyle that changed none (a code
     ;; coloring result), the very same runs, so a result does not allocate a run per run of the text
     (if (zero? delta)
         (vector-copy! out (+ i1 (length middle)) runs j1 n)
         (for ([i (in-range j1 n)] [k (in-naturals (+ i1 (length middle)))]) (vector-set! out k (shift (vector-ref runs i)))))
     (values out ws)]))
;; The least i in 0..n for which (ok? i) holds, ok? false then true (n when never).
(define (first-index n ok?)
  (let loop ([lo 0] [hi n])
    (if (< lo hi)
        (let ([mid (quotient (+ lo hi) 2)]) (if (ok? mid) (loop lo mid) (loop (add1 mid) hi)))
        lo)))
;; Spans (cons from to), sorted and merged where they meet or overlap.
(define (merge-spans spans)
  (let loop ([ss (sort spans < #:key car)] [acc '()])
    (cond
      [(null? ss) (reverse acc)]
      [(and (pair? acc) (<= (car (car ss)) (cdar acc)))
       (loop (cdr ss) (cons (cons (caar acc) (max (cdar acc) (cdr (car ss)))) (cdr acc)))]
      [else (loop (cdr ss) (cons (car ss) acc))])))
;; Run r less the spans ws (sorted, disjoint): its pieces outside them.
(define (cut-out r ws)
  (define a (vector-ref r 0)) (define b (vector-ref r 1)) (define st (vector-ref r 2))
  (let loop ([a a] [ws ws] [acc '()])
    (cond
      [(>= a b) (reverse acc)]
      [(or (null? ws) (>= (car (car ws)) b)) (reverse (cons (vector a b st) acc))]
      [(<= (cdr (car ws)) a) (loop a (cdr ws) acc)]
      [else (loop (max a (cdr (car ws))) (cdr ws) (if (< a (car (car ws))) (cons (vector a (car (car ws)) st) acc) acc))])))
;; Sorted disjoint runs with neighbours of the same style that meet joined, as a sweep makes them.
(define (join-runs rs)
  (reverse
   (for/fold ([acc '()]) ([r (in-list rs)])
     (if (and (pair? acc) (= (vector-ref (car acc) 1) (vector-ref r 0)) (equal? (vector-ref (car acc) 2) (vector-ref r 2)))
         (cons (vector (vector-ref (car acc) 0) (vector-ref r 1) (vector-ref r 2)) (cdr acc))
         (cons r acc)))))

;; F0b: every provider's `line` decorations: a vector of (vector pos spec), sorted by position (stable).
(define (state-line-decorations s)
  (define ls (for*/list ([p (in-list (state-decorations s))]
                         [d (in-list (decorations-of-kind p 'line))])
               (vector (decoration-from d) (decoration-spec d))))
  (list->vector (sort ls < #:key (lambda (v) (vector-ref v 0)))))

;; The sets of the providers whose line decorations only place rows (register-style-source!'s
;; #:kinds '(line-layout): line-layouts, no gutter, label or space above), e.g. Markdown's indents.
;; Not gathered (a note has thousands, and their set is new after every edit): the layout looks up
;; the line it lays out in each (line-layout-at), in O(log n).
(define (state-line-layout-sets s)
  (for/list ([p (in-list (state-decorations s))]
             #:when (let ([ks (style-source-kinds (car p))]) (and ks (memq 'line-layout ks))))
    (cdr p)))

;; The labels' font: smaller than the text's, plain.
(define (label-font font) (style-font font (text-style 0.8 #f #f #f #f)))
(define margin-gap 8)
;; A label's width in the labels' font lf, measured once per (font, label).
(define label-widths (make-weak-hasheq))
(define (label-width str lf)
  (hash-ref! (hash-ref! label-widths lf make-hash) str (lambda () (text-width (measure-gfx) str lf))))
;; The left margin the line decorations lines (state-line-decorations) need beside text in font:
;; (values gutter-w label-w): the gutter column (the widest gutter kind's width; 0 when none) and
;; the labels' column (the widest label; 0 when none). The view puts the labels left of the gutter,
;; the gutter just left of the text, margin-gap between them and from the text.
(define (line-margins lines font)
  (define lf (label-font font))
  (for/fold ([gw 0] [lw 0]) ([v (in-vector lines)])
    (define sp (vector-ref v 1))
    (define k (gutter-kind-of sp))
    (values (if k (max gw ((gutter-kind-width k) sp font)) gw)
            (if (and (line-style? sp) (line-style-label sp)) (max lw (label-width (line-style-label sp) lf)) lw))))
(define (text-style-spec d) (decoration-spec d))

;; Every provider's widgets: a vector of (vector pos spec), sorted by position (stable).
(define (state-widgets s)
  (define ws (for*/list ([p (in-list (state-decorations s))]
                         [d (in-list (decorations-of-kind p 'widget))])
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
;; spacing: px added to a row's text height (text%'s line spacing: UI-DESIGN's prose 4, code 1), or
;; #f for the leading (a multiple of the text's height).
(struct lay (text folds font wrap visible line-h text-dy fold-w widths g ascii
                  specs styles widgets ctx fw metrics leading base wsizes lines spacing line-sets))

(define (make-lay text folds font #:wrap [wrap #f] #:visible [visible 4000] #:widths [widths (make-hasheqv)]
                  #:leading [leading 1.25] #:spacing [spacing #f]
                  #:specs [specs (hasheqv)] #:styles [styles (vector)] #:widgets [widgets (vector)]
                  #:ctx [ctx (hasheq)] #:font-widths [fw (make-hasheq)] #:lines [lines (vector)]
                  #:line-layouts [line-sets '()])
  (define g (measure-gfx))
  (define-values (w h d a) (text-extent g "Xg" font))
  ;; whole pixels, with leading enough that no row's ink reaches into the next (descenders run
  ;; a few pixels past the font's height), or the spacing asked for
  (define lh (band-height h leading spacing))
  (define text-dy (exact-floor (/ (- lh h) 2)))
  (define metrics (make-hasheq))
  (hash-set! metrics font (vector h d (- h d)))
  (define L0 (lay text folds font wrap visible lh text-dy (text-width g " … " font) widths g #f
                  specs styles widgets ctx fw metrics leading (+ text-dy (- h d)) (make-hash) lines spacing line-sets))
  ;; the widths of ASCII characters in a vector, read without a hash lookup
  (struct-copy lay L0 [ascii (for/vector #:length 128 ([i 128]) (char-width L0 (integer->char i)))]))

;; A row's text band for text h px tall: h and the spacing, or h times the leading; whole pixels.
(define (band-height h leading spacing)
  (if spacing (+ (exact-ceiling h) spacing) (exact-ceiling (* leading h))))

(define (lay-with-text L text folds)
  (struct-copy lay L [text text] [folds folds]))

;; A font's (vector height descent ascent), measured once per lay.
(define (lay-font-metrics L f)
  (hash-ref! (lay-metrics L) f
             (lambda ()
               (define-values (w h d a) (text-extent (lay-g L) "Xg" f))
               ;; #578: a shifted font (a superscript, a subscript) rides above or below the baseline by its
               ;; shift times its height: its ascent grows (or shrinks) by that, and a lowered one's descent
               ;; grows, so the row band holds it and seg-ascent draws it there
               (define up (* (font-shift f) h))
               (vector (+ h (abs up)) (if (< up 0) (- d up) d) (+ (- h d) up)))))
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
(define (replace-width L from f [room #f])
  (define spec (lay-replace-spec L from))
  (define k (and spec (replace-kind-of spec)))
  (define-values (bw bh) (replace-box L spec (or room (lay-wrap L) 600)))
  (cond [bw bw]
        [k ((replace-kind-width k) spec f)]
        [else (lay-fold-w L)]))

;; F5: a sized replaced unit's box for `room` px, (values w h), or (values #f #f) when its kind has no
;; size. The height is kept by (spec, w) too, for make-row (which knows the seg's width, not the room).
(define (replace-box L spec room)
  (define k (and spec (replace-kind-of spec)))
  (cond
    [(and k (replace-kind-size k))
     (define wh (hash-ref! (lay-wsizes L) (list 'replace spec room)
                           (lambda () (call-with-values (lambda () ((replace-kind-size k) spec (lay-ctx L) room)) list))))
     (hash-set! (lay-wsizes L) (list 'replace-h spec (car wh)) (cadr wh))
     (values (car wh) (cadr wh))]
    [else (values #f #f)]))
(define (box-height L s)
  (and (eq? (seg-kind s) 'fold) (seg-font s)
       (hash-ref (lay-wsizes L) (list 'replace-h (seg-font s) (seg-w s)) #f)))

;; F5: the line-layout of the line holding pos and that line's start: (values spec-or-#f start).
;; From the gathered line decorations, else from the line-layout providers' sets (state-line-layout-sets).
(define (line-layout-at L pos)
  (define v (lay-lines L))
  (define n (vector-length v))
  (define sets (lay-line-sets L))
  (cond
    [(and (zero? n) (null? sets)) (values #f 0)]
    [else
     (define t (lay-text L))
     (define ln (text-offset->line t pos))
     (define ls (text-line->offset t ln))
     (define le (text-line-end t ln))
     (define i0 (let loop ([lo 0] [hi n])
                  (if (< lo hi)
                      (let ([mid (quotient (+ lo hi) 2)])
                        (if (>= (vector-ref (vector-ref v mid) 0) ls) (loop lo mid) (loop (add1 mid) hi)))
                      lo)))
     (values (or (for/first ([i (in-range i0 n)]
                             #:break (> (vector-ref (vector-ref v i) 0) le)
                             #:when (line-layout? (vector-ref (vector-ref v i) 1)))
                   (vector-ref (vector-ref v i) 1))
                 (for*/first ([set (in-list sets)]
                              [d (in-list (decorations-in set ls (add1 le)))]
                              #:when (and (eq? (decoration-kind d) 'line) (<= ls (decoration-from d) le)
                                          (line-layout? (decoration-spec d))))
                   (decoration-spec d)))
             ls)]))

;; F5: where the row starting at pos begins (px) under the line-layout ll of the line starting at ls.
;; A line-layout/px's indent and hang are px (Markdown's lists and quotes), any other's line heights.
(define (row-indent L ll ls pos)
  (cond
    [(not ll) 0]
    [else
     (define hang (line-layout-hang ll))
     (define unit (if (line-layout/px? ll) 1 (lay-line-h L)))
     ;; not rounded: each level of indent is then the same step (1.15 lines is 27.6 px at 24 px)
     (+ (* (or (line-layout-indent ll) 0) unit)
        (cond [(= pos ls) 0]
              [(eq? hang 'first) (if (lay-replace-spec L ls) (replace-width L ls (lay-font L)) 0)]
              [(real? hang) (* hang unit)]
              [else 0]))]))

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

;; F0b: the line decorations drawn on the row that starts at start, when it is the first row of a
;; text line: (values above specs), above the space above it in px (the most any line-style asks,
;; in line heights), specs the line decorations' specs, in order. (values 0 '()) on any other row.
(define (lines-at L start)
  (define v (lay-lines L))
  (define n (vector-length v))
  (define t (lay-text L))
  (cond
    [(or (zero? n) (not (or (zero? start) (char=? (text-char-ref t (sub1 start)) #\newline)))) (values 0 '())]
    [else
     (define end (text-line-end t (text-offset->line t start)))
     (define i0 (let loop ([lo 0] [hi n])       ; the first at or after start
                  (if (< lo hi)
                      (let ([mid (quotient (+ lo hi) 2)])
                        (if (>= (vector-ref (vector-ref v mid) 0) start) (loop lo mid) (loop (add1 mid) hi)))
                      lo)))
     (define specs (for/list ([i (in-range i0 n)] #:break (> (vector-ref (vector-ref v i) 0) end))
                     (vector-ref (vector-ref v i) 1)))
     (define above (for/fold ([a 0]) ([sp (in-list specs)] #:when (line-style? sp)) (max a (or (line-style-above sp) 0))))
     (values (exact-round (* above (lay-line-h L))) specs)]))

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
;; F0b: above, the space above the text band (part of h; the band starts that far down); lines,
;; the specs of the line decorations drawn on it (lines-at).
(struct row (start next segs hard? h text-h base widgets above lines) #:transparent)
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
(define (make-row L start next segs0 hard? build? #:align [align #f])
  ;; F5: a right- or center-aligned line's row moves right by the room it leaves (wrapped views)
  (define segs
    (if (and build? (memq align '(right center)) (lay-wrap L) (pair? segs0))
        (let* ([end (for/fold ([e 0]) ([s (in-list segs0)]) (max e (+ (seg-x s) (seg-w s))))]
               [room (max 0 (- (lay-wrap L) end))]
               [dx (if (eq? align 'right) room (exact-floor (/ room 2)))])
          (for/list ([s (in-list segs0)]) (struct-copy seg s [x (+ (seg-x s) dx)])))
        segs0))
  (define boxes (if build? (filter values (map (lambda (s) (box-height L s)) segs)) '()))
  (cond
    [(not build?) (row start next segs hard? 0 0 0 '() 0 '())]
    [else
     (define F (lay-font L))
     (define-values (above lines) (lines-at L start))
     (define last? (not next))
     (define ws (widgets-in L start (or next (text-length (lay-text L))) last?))
     ;; the fonts on the row: its text segs', and the lay's when it shows no text or a replaced unit
     ;; (a row that shows only hidden text, a code fence's, is as tall as that text's font: a thin band)
     (define texts (for/list ([s (in-list segs)] #:when (eq? (seg-kind s) 'text)) (seg-font s)))
     (define hiddens (if (null? texts) (for/list ([s (in-list segs)] #:when (eq? (seg-kind s) 'hidden)) (seg-font s)) '()))
     (define fonts
       (remove-duplicates
        (cond
          [(for/or ([s (in-list segs)]) (eq? (seg-kind s) 'fold)) (append texts (list F))]
          [(pair? texts) texts]
          [(pair? hiddens) hiddens]
          [else (list F)])
        eq?))
     (cond
       [(and (null? ws) (null? boxes) (andmap (lambda (f) (eq? f F)) fonts))
        (row start next segs hard? (+ above (lay-line-h L)) (lay-line-h L) (lay-base L) '() above lines)]
       [else
        (define all fonts)
        (define ms (map (lambda (f) (lay-font-metrics L f)) all))
        (define A (apply max (map (lambda (m) (vector-ref m 2)) ms)))
        (define D (apply max (map (lambda (m) (vector-ref m 1)) ms)))
        (define band (max (band-height (+ A D) (lay-leading L) (lay-spacing L)) (apply max 0 boxes)))
        (define base (+ (exact-floor (/ (- band (+ A D)) 2)) A))
        (define wh (for/sum ([w (in-list ws)]) (+ (vector-ref w 2) widget-gap)))
        (row start next segs hard? (+ above band (if (null? ws) 0 (+ wh widget-gap))) band base ws above lines)])]))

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
  ;; F5: the line's layout: the row starts at x0 and aligns as its line says
  (define-values (ll ls) (line-layout-at L pos))
  (define x0 (row-indent L ll ls pos))
  (define align (and ll (line-layout-align ll)))
  ;; hid: the text being measured is hidden (view-kinds.rkt's hidden-style): no width, a 'hidden seg
  (let loop ([p pos] [x x0] [segs '()] [seg-start pos] [seg-x x0] [bp #f] [bsegs '()] [fold (fold-at L pos)]
             [f (if st0 (style-font F st0) F)] [fc (and st0 (text-style-color st0))] [fend fend0]
             [hid (hidden-style? st0)])
    (define (width c)
      (cond
        [hid 0]
        [(eq? f F) (let ([i (char->integer c)]) (if (< i 128) (vector-ref ascii i) (char-width L c)))]
        [else (char-width L c f)]))
    (define (flush) (if (and build? (> p seg-start)) (cons (seg (if hid 'hidden 'text) seg-start p seg-x (- x seg-x) f fc) segs) segs))
    (define (done next hard?) (make-row L pos next (reverse (flush)) hard? build? #:align align))
    (cond
      [(= p len) (done #f #t)]
      [(and fold (= p (car fold)))
       (define fw (replace-width L (car fold) f (- (or W 600) x)))
       (cond
         [(and W (> x x0) (> (+ x fw) W)) (done p #f)]
         [else
          (define segs* (if build? (cons (seg 'fold (car fold) (cdr fold) x fw (lay-replace-spec L (car fold)) #f) (flush)) '()))
          (define q (cdr fold))
          (define x* (+ x fw))
          (define-values (st e) (style-at L q))
          (loop q x* segs* q x* q segs* (fold-at L q) (if st (style-font F st) F) (and st (text-style-color st)) e
                (hidden-style? st))])]
      [(>= p fend)
       ;; a style starts or ends here: the seg so far closes, the next is measured in the new font
       (define-values (st e) (style-at L p))
       (define segs* (flush))
       (loop p x segs* p x bp bsegs fold (if st (style-font F st) F) (and st (text-style-color st)) e (hidden-style? st))]
      [else
       (define c (ref p))
       (cond
         [(char=? c #\newline) (done (add1 p) #t)]
         [else
          (define cw (width c))
          (cond
            [(and W (> x x0) (> (+ x cw) W))
             ;; wrap at the last space on the row, or mid-word when the row has none
             (if bp (make-row L pos bp (reverse bsegs) #f build? #:align align) (done p #f))]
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
                       (if build? (cons (seg (if hid 'hidden 'text) seg-start p* seg-x (- x* seg-x) f fc) segs) '()) fold f fc fend hid)
                 (loop p* x* segs seg-start seg-x bp bsegs fold f fc fend hid))])])])))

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

;; Drops from the index every display line that meets from..to (F0b: where text styles changed
;; with no edit there, so its rows may break elsewhere).
(define (row-index-drop! idx from to)
  (for ([kv (in-list (hash->list idx))])
    (define dls (car kv)) (define e (cdr kv))
    (define last (vector-ref (line-rows-starts e) (sub1 (line-rows-n e))))
    (when (and (<= dls to) (or (not (line-rows-end e)) (>= (line-rows-end e) from)) (>= (max last (or (line-rows-end e) last)) from))
      (hash-remove! idx dls))))

;; ---- caret geometry ---------------------------------------------------------------------------

;; The x of the boundary before pos on row r (pos inside a fold counts as its start).
(define (row-x-of L r pos)
  (define ref (make-reader (lay-text L)))
  ;; a row with no segs (a blank line) is at its line's indent, where its text would start
  (define x0 (if (null? (row-segs r))
                 (let-values ([(ll ls) (line-layout-at L (row-start r))]) (row-indent L ll ls (row-start r)))
                 0))
  (let loop ([ss (row-segs r)] [x x0])
    (cond
      [(null? ss) x]
      [else
       (define s (car ss))
       (cond
         [(eq? (seg-kind s) 'fold)
          (if (< pos (seg-to s)) (seg-x s) (loop (cdr ss) (+ (seg-x s) (seg-w s))))]
         [(<= pos (seg-from s)) (seg-x s)]
         [(eq? (seg-kind s) 'hidden) (if (< pos (seg-to s)) (seg-x s) (loop (cdr ss) (seg-x s)))]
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
         [(and (eq? (seg-kind s) 'hidden) (pair? (cdr ss))) (loop (cdr ss))]
         [(eq? (seg-kind s) 'hidden) (if (< x (seg-x s)) (seg-from s) (min (seg-to s) end-pos))]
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
