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
;;     click  (spec from to state) -> a click result (below), or #f: a click places the caret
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
;;     click  (spec pos state) -> a click result, or #f: a click there places the caret as on the text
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
;; Registering a name again replaces it (a module re-instantiated by a test).
(require racket/draw racket/class)
(provide register-replace-kind! register-widget-kind! replace-kind-of widget-kind-of spec-kind
         (struct-out replace-kind) (struct-out widget-kind)
         (struct-out line-layout)                     ; F5
         (struct-out line-layout/px)                  ; Markdown's list and quote indents
         register-page-look! state-page-look
         ;; F0b
         (struct-out line-style) register-gutter-kind! gutter-kind-of (struct-out gutter-kind)
         register-style-source! style-source-dirty style-source-kinds
         (struct-out text-style) text-style-merge style-font set-style-mono-face!)

(struct replace-kind (name width draw click size))   ; size: #f, or F5's box (above)
(struct widget-kind (name size draw))

(struct gutter-kind (name width draw click))

(define replace-kinds (make-hasheq))
(define gutter-kinds (make-hasheq))
(define (register-gutter-kind! name #:width width #:draw draw #:click [click #f])
  (hash-set! gutter-kinds name (gutter-kind name width draw click)))
(define (gutter-kind-of spec) (let ([k (spec-kind spec)]) (and k (hash-ref gutter-kinds k #f))))

;; A line decoration's spec that the view draws itself (above).
(struct line-style (above label label-color) #:transparent)
;; F5: a line decoration's spec that places the line's rows (above).
(struct line-layout (indent hang align) #:transparent)
;; The same in px, not line heights: an indent that keeps its width whatever the line's height
;; (Markdown's list and quote indents, UI-DESIGN §2.2's 24 px a level, 16 px hang).
(struct line-layout/px line-layout () #:transparent)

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
  (hash-set! style-sources name dirty)
  (if kinds (hash-set! source-kinds name kinds) (hash-remove! source-kinds name)))
(define (style-source-dirty name) (hash-ref style-sources name #f))
(define (style-source-kinds name) (hash-ref source-kinds name #f))
(define widget-kinds (make-hasheq))

(define (register-replace-kind! name #:width [width (lambda (spec font) 0)] #:draw draw #:click [click #f] #:size [size #f])
  (hash-set! replace-kinds name (replace-kind name width draw click size)))
(define (register-widget-kind! name #:size size #:draw draw)
  (hash-set! widget-kinds name (widget-kind name size draw)))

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
;; the flags or, the inner (later) face and color win, as md-engine-styles.rkt's role stack folds.
(struct text-style (size bold? italic? face color) #:transparent)

(define (text-style-merge a b)
  (text-style (* (text-style-size a) (text-style-size b))
              (or (text-style-bold? a) (text-style-bold? b))
              (or (text-style-italic? a) (text-style-italic? b))
              (or (text-style-face b) (text-style-face a))
              (or (text-style-color b) (text-style-color a))))

;; The font a style gives over base (the view's font), made once per (base, style).
(define fonts (make-weak-hasheq))
(define (style-font base st)
  (define per (hash-ref! fonts base make-hash))
  (hash-ref! per st
             (lambda ()
               (define face (send base get-face))
               (define family (if (eq? (text-style-face st) 'mono) 'modern (send base get-family)))
               (make-font #:size (* (send base get-size) (text-style-size st))
                          #:face (if (eq? (text-style-face st) 'mono) (mono-face) face)
                          #:family family
                          #:style (if (text-style-italic? st) 'italic (send base get-style))
                          #:weight (if (text-style-bold? st) 'bold (send base get-weight))
                          #:size-in-pixels? (send base get-size-in-pixels)
                          #:smoothing (send base get-smoothing)
                          #:hinting (send base get-hinting)))))

;; The code face: set by the app (text-engine/document.rkt, from the theme), so this module needs no
;; racket/gui. #f until then: the 'modern family's default.
(define mono-face* #f)
(define (mono-face) mono-face*)
(define (set-style-mono-face! f) (set! mono-face* f))
