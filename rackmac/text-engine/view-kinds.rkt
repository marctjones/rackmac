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
;;   (register-replace-kind! name #:width w #:draw d [#:click c])
;;     width  (spec font) -> px          how wide the replaced range is drawn; font: the text's at it
;;     draw   (g spec x y w h ctx) -> any  draws it in the box (x y w h): a row's text band
;;     click  (spec from to state) -> (listof (list from to string)) or #f
;;            what a click on it does to the text; the view dispatches it as ONE transaction (one
;;            undo step, user event 'toggle) and the caret does not move. #f: a click places the
;;            caret before or after it, as on any replaced range.
;;   (register-widget-kind! name #:size s #:draw d)
;;     size   (spec ctx max-w) -> (values w h)   a block below the row that holds its position
;;     draw   (g spec x y w h ctx) -> any
;;   ctx: a hash the view passes through (the view's 'resource-dir, for paths relative to the
;;   document; 'ink, 'quiet, 'font). Width and size run during layout, outside any paint: they may
;;   measure (measure-gfx) and read files (cache what they read), never draw.
;;
;; Registering a name again replaces it (a module re-instantiated by a test).
(require racket/draw racket/class)
(provide register-replace-kind! register-widget-kind! replace-kind-of widget-kind-of spec-kind
         (struct-out replace-kind) (struct-out widget-kind)
         (struct-out text-style) text-style-merge style-font set-style-mono-face!)

(struct replace-kind (name width draw click))
(struct widget-kind (name size draw))

(define replace-kinds (make-hasheq))
(define widget-kinds (make-hasheq))

(define (register-replace-kind! name #:width width #:draw draw #:click [click #f])
  (hash-set! replace-kinds name (replace-kind name width draw click)))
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
;; the flags or, the inner (later) face and color win, as md-style.rkt's role stack folds.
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
