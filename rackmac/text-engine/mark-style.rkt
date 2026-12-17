#lang racket/base
;; How the new engine's view draws a `mark` decoration (docs/TEXT-ENGINE-DESIGN.md §4.3, §8 Phase 3,
;; step 4): the spec a mark carries, resolved to a style. Pure: no GUI, so the state fields that make
;; marks (find-marks.rkt, spell-marks.rkt) and rackmac/api (an extension's decorations, #544) can
;; build specs without loading the view.
;;
;; A mark's spec is one of:
;;   'match      Find's match: a `match` wash under the text; the view draws the current match (the
;;               one the selection is exactly on) with the `match-current` wash and an outline.
;;   'spelling   a misspelling: a wavy underline in `error` (rust ink), as spell.rkt draws on text%.
;;   a mark-style, made with make-mark-style: a background wash, an underline (or a line through
;;               the text, 'strike: Markdown's ~~), or both, each named
;;               by a ui/tokens.rkt role (so it follows light and dark).
;;   an immutable hasheq with 'kind 'extension (rackmac/api's extension decorations, #544): any of
;;               'background (a role), 'underline ('line or 'wavy) and 'color (the underline's role,
;;               'accent by default); read as the mark-style with those fields.
;; Any other spec is drawn as a `match` wash (the view's behaviour before this module).
(require racket/contract/base)
(provide (struct-out mark-style) known-style-role? style-roles spec->mark-style
         (contract-out
          [make-mark-style (->* ()
                                (#:background (or/c #f symbol?)
                                 #:underline (or/c #f 'straight 'wavy 'strike)
                                 #:underline-color symbol?)
                                mark-style?)]))

;; background: a token role or #f; underline: #f, 'straight, 'wavy or 'strike; underline-color: a role.
;; Transparent, so two equal styles are equal? (the view compares rows' specs to redraw only the
;; rows that changed).
(struct mark-style (background underline underline-color) #:transparent)

;; The roles ui/tokens.rkt has (listed here, not read from it, to keep this module free of
;; racket/draw; tests/text-engine-spell-test.rkt checks the two lists are the same).
(define style-roles
  '(surface text text-2 text-disabled stroke line-highlight selection accent match match-current
    info success warning error status-bg comment string constant keyword heading face-error
    bench bench-heading bench-text bench-rule bench-hover))
(define (known-style-role? r) (and (memq r style-roles) #t))

(define (make-mark-style #:background [background #f] #:underline [underline #f]
                         #:underline-color [underline-color 'accent])
  (when (and background (not (known-style-role? background)))
    (raise-arguments-error 'make-mark-style "not a ui/tokens.rkt role" "background" background))
  (unless (known-style-role? underline-color)
    (raise-arguments-error 'make-mark-style "not a ui/tokens.rkt role" "underline-color" underline-color))
  (mark-style background underline underline-color))

(define match-style (mark-style 'match #f 'accent))
(define spelling-style (mark-style #f 'wavy 'error))

;; The style a spec draws with ('match is kept as the symbol: the view tells the current match).
;; A mark-style built without make-mark-style (struct constructor) whose roles are unknown is drawn
;; as a match wash rather than raising while the view paints.
(define (spec->mark-style spec)
  (cond
    [(eq? spec 'match) 'match]
    [(eq? spec 'spelling) spelling-style]
    [(and (mark-style? spec)
          (or (not (mark-style-background spec)) (known-style-role? (mark-style-background spec)))
          (memq (mark-style-underline spec) '(#f straight wavy strike))
          (known-style-role? (mark-style-underline-color spec)))
     spec]
    [(and (hash? spec) (immutable? spec) (eq? (hash-ref spec 'kind #f) 'extension))
     (define u (hash-ref spec 'underline #f))
     (spec->mark-style (mark-style (hash-ref spec 'background #f)
                                   (case u [(line straight) 'straight] [(wavy) 'wavy] [(strike) 'strike] [(#f) #f] [else 'bad])
                                   (hash-ref spec 'color 'accent)))]
    [else match-style]))
