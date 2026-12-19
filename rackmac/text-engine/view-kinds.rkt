#lang racket/base
;; What the engine's view draws for a decoration it does not know itself (docs/TEXT-ENGINE-DESIGN.md
;; §8, Phase 4, F0): the registry of `replace` kinds and `widget` kinds, and `text-style`, the spec of
;; a `mark` decoration that changes the font (size, weight, slant, face) and the ink of the text.
;;
;; This file is the seam between the view's core (view.rkt, layout.rkt: owned by the lead, frozen
;; for F1 to F3) and the features that draw something: each feature registers its kinds from its own
;; file, at module level, and never edits the core. A decoration's spec names its kind:
;;
;;   a symbol            the kind is the symbol ('fold)
;;   a list or vector    the kind is its first element: (list 'checkbox #t), (vector 'image "a.png")
;;   a text-style        a mark that styles the text (only `mark` decorations)
;;   anything else       no kind: drawn as the view's default (a replace as the "…" chip)
;;
;; Specs must be plain data, `equal?` when they mean the same: the view compares frames row by row,
;; and the layout is rebuilt when the decorations change, so a spec made fresh after every edit (a
;; closure, a mutable struct) would redraw every row and relayout on every keystroke.
;;
;;   (register-replace-kind! name #:width w #:draw d [#:click c] [#:size z])
;;     width  (spec font) -> px          how wide the replaced range is drawn; font: the text's at it
;;     size   (spec ctx max-w) -> (values w h), optional (F5): the unit is a box w wide and h tall
;;            (max-w: the room left on its row), and the row's text band is at least h tall, so
;;            a block (a Docling table or picture) stands in the text as one unit; width is then
;;            not asked
;;     draw   (g spec x y w h ctx) -> any  draws it in the box (x y w h): a row's text band
;;     click  (spec from to state [view]) -> a click result (below), or #f: a click places the caret
;;            before or after it, as on any replaced range.
;;   (register-widget-kind! name #:size s #:draw d)
;;     size   (spec ctx max-w) -> (values w h)   a block below the row that holds its position
;;     draw   (g spec x y w h ctx) -> any
;;
;; F0b: `line` decorations (rackmac-text's decoration-line: a position, drawn on the line holding
;; it) are drawn by the view on that line's first row, two ways:
;;
;;   a line-style        (line-style above label label-color): space above the row, in body lines
;;                       (a multiple of the view's line height, so it follows zoom), and a label
;;                       right-aligned in the left margin, smaller, in label-color (a tokens role,
;;                       'text-2 when #f). Several on one line: the most space, every label (joined).
;;   a gutter kind       a spec whose kind is registered with register-gutter-kind!: drawn in the
;;                       gutter, a column just left of the text (a fold's disclosure triangle)
;;
;;   (register-gutter-kind! name #:width w #:draw d [#:click c])
;;     width  (spec font) -> px              the column is as wide as its widest
;;     draw   (g spec x y w h ctx) -> any    in the box (x y w h): the column's part of the row's band
;;     click  (spec pos state [view]) -> a click result, or #f: a click there places the caret as on the text
;;
;;   a line-layout       (line-layout indent hang align) (F5): where the line's rows stand. indent,
;;                       in body line heights (it follows zoom), moves every row of the line right;
;;                       hang, more for the rows after the first (in line heights, or 'first: the
;;                       width of the replaced unit the line starts with, a list marker hanging in
;;                       the indent); align 'left, 'right or 'center within the wrap width (only in
;;                       a wrapped view). A line with none is laid out as before.
;;
;; A click result, what a replace kind's or a gutter kind's click returns (click-result->transaction):
;;   #f or '()           not taken
;;   a list              of edits (list from to string), in the state's coordinates, and effects
;;                       (rackmac-text `effect`s: an unfold), in any order: ONE transaction. With edits
;;                       it is one undo step (user event 'toggle) and the selection maps through them;
;;                       effects alone change no text and are no undo step. The caret does not move.
;;   a transaction       made by the kind itself on the state it was given: dispatched as it is
;;
;; A provider of text-style marks says what its updates restyle (register-style-source!), so the
;; view keeps the text-style runs by mapping them through each edit and sweeping again only there.
;;   ctx: a hash the view passes through (the view's 'resource-dir, for paths relative to the
;;   document; 'ink, 'quiet, 'font). Width and size run during layout, outside any paint: they may
;;   measure (measure-gfx) and read files (cache what they read), never draw.
;;
;; Registering a name again replaces it (a module re-instantiated by a test). While an extension
;; loads, each registration records an owner.rkt undo that puts back what the name held before (a
;; built-in's kind, an earlier registration, or nothing), so unloading the extension restores it
;; (VIEW-API-A, docs/VIEW-API-DESIGN.md §2). A built-in's registration records nothing.
;;
;; A click is called with one more argument, the view clicked in (VIEW-API-A §5): a replace kind's
;; (spec from to state view), a gutter kind's (spec pos state view). A click that does not take it is
;; adapted once, here, so (spec from to state) and (spec pos state) still work. rackmac/api's door
;; (buffer-api.rkt) turns the view into the tab.
;;
;; Every registration, and every undo of one, calls the handlers added with on-view-kinds-changed!
;; with 'kinds or 'style-source: view.rkt's lays every open view out again (text-view%'s
;; kinds-changed!), so a kind loaded or unloaded with tabs open is drawn, or gone, at once.
(require racket/draw racket/class (only-in "../owner.rkt" register-undo!))
(provide register-replace-kind! register-widget-kind! replace-kind-of widget-kind-of spec-kind
         on-view-kinds-changed!                       ; VIEW-API-A: view.rkt's relayout
         (struct-out replace-kind) (struct-out widget-kind)
         (struct-out line-layout)                     ; F5
         (struct-out line-layout/px)                  ; Markdown's list and quote indents
         (struct-out line-layout/painted)             ; and its markers, quote rules, code boxes, rules
         register-page-look! state-page-look
         ;; F0b
         (struct-out line-style) register-gutter-kind! gutter-kind-of (struct-out gutter-kind)
         register-style-source! style-source-dirty style-source-kinds
         (struct-out text-style) text-style-merge style-font set-style-mono-face!
         (struct-out hidden-style)                    ; Markdown's hidden markup
         (struct-out shifted-style) font-shift super-shift sub-shift)   ; #578

(struct replace-kind (name width draw click size))   ; size: #f, or F5's box (above)
(struct widget-kind (name size draw))

(struct gutter-kind (name width draw click))

;; ---- registration, undo and the change notifier (VIEW-API-A) -----------------------------------------
(define change-handlers '())
(define (on-view-kinds-changed! f) (set! change-handlers (append change-handlers (list f))))
(define (changed! what) (for ([f (in-list change-handlers)]) (f what)))

;; Sets name to v in table h; while an extension loads, records the undo that puts back the old entry
;; unless the name was registered again since.
(define (put! h name v kind what)
  (define had? (hash-has-key? h name))
  (define old (hash-ref h name #f))
  (hash-set! h name v)
  (register-undo! kind (lambda ()
                         (when (eq? (hash-ref h name #f) v)
                           (if had? (hash-set! h name old) (hash-remove! h name))
                           (changed! what))))
  (changed! what))

;; A click that takes the view, from one that may not: n is the arity without the view.
(define (with-view click n)
  (cond [(not click) #f]
        [(procedure-arity-includes? click (add1 n)) click]
        [(= n 4) (lambda (spec from to s view) (click spec from to s))]
        [else (lambda (spec pos s view) (click spec pos s))]))

(define replace-kinds (make-hasheq))
(define gutter-kinds (make-hasheq))
(define (register-gutter-kind! name #:width width #:draw draw #:click [click #f])
  (put! gutter-kinds name (gutter-kind name width draw (with-view click 3)) 'gutter-kind 'kinds))
(define (gutter-kind-of spec) (let ([k (spec-kind spec)]) (and k (hash-ref gutter-kinds k #f))))

;; A line decoration's spec that the view draws itself (above).
(struct line-style (above label label-color) #:transparent)
;; F5: a line decoration's spec that places the line's rows (above).
(struct line-layout (indent hang align) #:transparent)
;; The same in px, not line heights: an indent that keeps its width whatever the line's height
;; (Markdown's list and quote indents, UI-DESIGN §2.2's 24 px a level, 16 px hang).
(struct line-layout/px line-layout () #:transparent)
;; A line-layout/px that also draws (Markdown's Formatted view, whose markup is hidden): marker, a
;; string drawn right-aligned just left of the line's first row (a bullet, a list number), or #f;
;; rules, the x (px from the text's left edge) of a 2 px vertical rule on each of the line's rows
;; (a quote's); band, a ui/tokens.rkt role filling each row's text band from the indent to the wrap
;; width under the text (a code block's box), or #f; hr?, a horizontal rule across the row (a
;; thematic break, whose `---` is hidden).
(struct line-layout/painted line-layout/px (marker rules band hr?) #:transparent)

;; ---- the page a decorated view sets a state on ---------------------------------------------------
;; 'page (the default): the prose measure, centered, at the view's line spacing. 'source: the same
;; measure at the normal inset, at the code's line spacing (Markdown Source, as on text%: "the
;; 80-column measure is kept but not centered", in the mono Standard style). A feature registers
;; (state -> 'source or #f); md-engine-styles.rkt says a note in Source.
(define page-looks '())
(define (register-page-look! f) (set! page-looks (cons f page-looks)))
(define (state-page-look s) (or (for/or ([f (in-list page-looks)]) (f s)) 'page))

;; ---- text-style sources (F0b) -----------------------------------------------------------------
;; What a decoration provider's update can restyle, by the provider's name, so the view need not
;; sweep every mark after each edit (layout.rkt's text-style-runs-update):
;;   'none     it never holds text-style marks (Find's matches, misspellings, folds)
;;   'lines    only the lines the transaction's edits touched (a line-decorations.rkt field: those
;;             register themselves)
;;   a procedure (old-state new-state transaction) -> (listof (cons from to)) in the new state's
;;             coordinates, or 'all: where it restyled (a provider that reads a change report)
;; A provider never registered is swept whole whenever its set changes.
;; #:kinds, if given, lists the decoration kinds the provider ever holds ('mark 'replace 'widget
;; 'line, or 'line-layout: line decorations that are all line-layouts, which the layout looks up a
;; line at a time instead of gathering them): the layout then skips its set when it gathers the kinds it lacks (a provider of ~45k
;; marks is not walked for replaces, widgets and lines on every keystroke).
(define style-sources (make-hasheq))
(define source-kinds (make-hasheq))
(define (register-style-source! name dirty #:kinds [kinds #f])
  (unless (or (memq dirty '(none lines)) (procedure? dirty))
    (raise-argument-error 'register-style-source! "(or/c 'none 'lines procedure?)" dirty))
  (define had (cons (hash-ref style-sources name #f) (hash-ref source-kinds name #f)))
  (define (set-to! d k)
    (if d (hash-set! style-sources name d) (hash-remove! style-sources name))
    (if k (hash-set! source-kinds name k) (hash-remove! source-kinds name)))
  (set-to! dirty kinds)
  (register-undo! 'style-source (lambda ()
                                  (when (and (eq? (hash-ref style-sources name #f) dirty)
                                             (eq? (hash-ref source-kinds name #f) kinds))
                                    (set-to! (car had) (cdr had))
                                    (changed! 'style-source))))
  (changed! 'style-source))
(define (style-source-dirty name) (hash-ref style-sources name #f))
(define (style-source-kinds name) (hash-ref source-kinds name #f))
(define widget-kinds (make-hasheq))

(define (register-replace-kind! name #:width [width (lambda (spec font) 0)] #:draw draw #:click [click #f] #:size [size #f])
  (put! replace-kinds name (replace-kind name width draw (with-view click 4) size) 'replace-kind 'kinds))
(define (register-widget-kind! name #:size size #:draw draw)
  (put! widget-kinds name (widget-kind name size draw) 'widget-kind 'kinds))

(define (spec-kind spec)
  (cond [(symbol? spec) spec]
        [(and (pair? spec) (symbol? (car spec))) (car spec)]
        [(and (vector? spec) (> (vector-length spec) 0) (symbol? (vector-ref spec 0))) (vector-ref spec 0)]
        [else #f]))
(define (replace-kind-of spec) (let ([k (spec-kind spec)]) (and k (hash-ref replace-kinds k #f))))
(define (widget-kind-of spec) (let ([k (spec-kind spec)]) (and k (hash-ref widget-kinds k #f))))

;; ---- text styles ------------------------------------------------------------------------------

;; A mark's spec that changes the text itself. size: a multiplier of the view's font size (1.0: the
;; same). bold?, italic?: #t or #f. face: 'mono, 'prose or #f (the view's). color: a ui/tokens.rkt
;; role ('heading, 'text-2) or #f (the text's ink). Where two meet, text-style-merge: sizes multiply,
;; the flags or, the inner (later) face and color win, as md-style.rkt's role stack folds.
(struct text-style (size bold? italic? face color) #:transparent)
;; A text-style whose characters are not drawn and take no width: Markdown's hidden markup in the
;; Formatted view (md-engine-styles.rkt). Its font still counts for the height of a row that shows
;; nothing else (a code fence's row is a thin band, at the style's size). The caret never stops
;; strictly inside a run of hidden characters (view.rkt's caret stops). skip?: the line is passed
;; over by the caret as a whole (a code fence, a setext underline, a rule's `---`).
(struct hidden-style text-style (skip?) #:transparent)
;; A text-style whose characters sit off the baseline, as a word processor's superscript and subscript:
;; shift is a fraction of the run's own font height, positive raised, negative lowered (#578). The
;; layout reads it through `font-shift` (below): the font the style makes is remembered with its shift.
(struct shifted-style text-style (shift) #:transparent)
(define super-shift 0.5)
(define sub-shift -0.25)

(define (text-style-merge a b)
  (define size (* (text-style-size a) (text-style-size b)))
  (define bold? (or (text-style-bold? a) (text-style-bold? b)))
  (define italic? (or (text-style-italic? a) (text-style-italic? b)))
  (define face (or (text-style-face b) (text-style-face a)))
  (define color (or (text-style-color b) (text-style-color a)))
  (define shift (+ (if (shifted-style? a) (shifted-style-shift a) 0) (if (shifted-style? b) (shifted-style-shift b) 0)))
  (cond
    [(or (hidden-style? a) (hidden-style? b))
     (hidden-style size bold? italic? face color
                   (or (and (hidden-style? a) (hidden-style-skip? a)) (and (hidden-style? b) (hidden-style-skip? b))))]
    [(not (zero? shift)) (shifted-style size bold? italic? face color shift)]
    [else (text-style size bold? italic? face color)]))

;; The font a style gives over base (the view's font), made once per (base, style).
(define fonts (make-weak-hasheq))
;; font -> its baseline shift (a fraction of its height), for the fonts of shifted styles only
(define font-shifts (make-weak-hasheq))
(define (font-shift f) (hash-ref font-shifts f 0))
(define (style-font base st)
  (define per (hash-ref! fonts base make-hash))
  (hash-ref! per st
             (lambda ()
               (define f (make-style-font base st))
               (when (shifted-style? st) (hash-set! font-shifts f (shifted-style-shift st)))
               f)))
(define (make-style-font base st)
  (define face (send base get-face))
  (define family (if (eq? (text-style-face st) 'mono) 'modern (send base get-family)))
  (make-font #:size (* (send base get-size) (text-style-size st))
             #:face (if (eq? (text-style-face st) 'mono) (mono-face) face)
             #:family family
             #:style (if (text-style-italic? st) 'italic (send base get-style))
             #:weight (if (text-style-bold? st) 'bold (send base get-weight))
             #:size-in-pixels? (send base get-size-in-pixels)
             #:smoothing (send base get-smoothing)
             #:hinting (send base get-hinting)))

;; The code face: set by the app (text-engine/document.rkt, from the theme), so this module needs no
;; racket/gui. #f until then: the 'modern family's default.
(define mono-face* #f)
(define (mono-face) mono-face*)
(define (set-style-mono-face! f) (set! mono-face* f))
