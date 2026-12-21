#lang racket/base
;; How the new engine's view draws a `mark` decoration (docs/TEXT-ENGINE-DESIGN.md §4.3, §8 Phase 3,
;; step 4): the spec a mark carries, resolved to a style. Pure: no GUI, so the state fields that make
;; marks and rackmac/api (an extension's decorations, #544) can build specs without loading the view.
;;
;; A mark's spec is one of:
;;   a mark kind's name, a symbol registered with register-mark-kind! (below): drawn in the kind's style.
;;               Find registers 'match (find-marks.rkt), Spelling 'spelling (spell-marks.rkt).
;;   a mark-style, made with make-mark-style: a background wash, an underline (or a line through
;;               the text, 'strike: Markdown's ~~), or both, each named
;;               by a ui/tokens.rkt role (so it follows light and dark).
;;   an immutable hasheq with 'kind 'extension (rackmac/api's extension decorations, #544): any of
;;               'background (a role), 'underline ('line or 'wavy) and 'color (the underline's role,
;;               'accent by default); read as the mark-style with those fields.
;; Any other spec is drawn as a `match` wash (the view's behaviour before this module).
;;
;; A mark kind (fast path, ENGINE-CUT: the engine names no feature) says, besides its style:
;;   current?    whether the mark the selection is exactly on is drawn as the current one (the `match-current`
;;               wash and an outline; Find's current match)
;;   print?      whether it is printed (Find's matches and misspellings belong to the screen, not the page)
;;   ranges      (state -> list of (from . to), or #f for a state without the kind's field): the marks a state
;;               holds; with set-effect, (ranges -> effect) setting them outright (no edit, no undo step), how a
;;               document sets the kind's marks (text-engine/document.rkt's set-kind-marks!), in an edit group too.
;; A kind registered while an extension loads goes when it unloads.
(require racket/contract/base (only-in "../owner.rkt" register-undo!))
(provide (struct-out mark-style) known-style-role? style-roles spec->mark-style
         register-mark-kind! mark-kind-of mark-kind? mark-kind-name mark-kind-current? mark-kind-print?
         mark-kind-ranges mark-kind-set-effect current-mark-spec? printed-mark-spec?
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

;; the style of a spec nothing names: a `match` wash
(define default-style (mark-style 'match #f 'accent))

;; ---- mark kinds ------------------------------------------------------------------------------------

(struct mark-kind (name style current? print? ranges set-effect))
(define mark-kinds (make-hasheq))   ; name -> mark-kind

;; A #:set-effect's effect type holds text positions (the kind's ranges), so it must declare #:map
;; (rally/rally-text/state.rkt), or an edit group's end carries stale ranges (document.rkt's end-group-now!).
;; The one known exception is 'match (find-marks.rkt's find-marks-effect), tracked by #590.
(define (register-mark-kind! name #:style style #:current? [current? #f] #:print? [print? #t]
                             #:ranges [ranges #f] #:set-effect [set-effect #f])
  (unless (symbol? name) (raise-argument-error 'register-mark-kind! "symbol?" name))
  (unless (mark-style? style) (raise-argument-error 'register-mark-kind! "mark-style?" style))
  (when (and set-effect (not ranges))
    (raise-arguments-error 'register-mark-kind! "a kind that sets its marks also reads them (#:ranges)" "name" name))
  (define before (hash-ref mark-kinds name #f))
  (define k (mark-kind name style current? print? ranges set-effect))
  (hash-set! mark-kinds name k)
  (register-undo! 'mark-kind (lambda ()
                               (when (eq? (hash-ref mark-kinds name #f) k)
                                 (if before (hash-set! mark-kinds name before) (hash-remove! mark-kinds name))))))
;; The kind a spec names, or #f.
(define (mark-kind-of spec) (and (symbol? spec) (hash-ref mark-kinds spec #f)))
;; Whether a mark with this spec is drawn as the current one when the selection is exactly on it.
(define (current-mark-spec? spec) (let ([k (mark-kind-of spec)]) (and k (mark-kind-current? k))))
;; Whether a mark with this spec is printed.
(define (printed-mark-spec? spec) (let ([k (mark-kind-of spec)]) (or (not k) (mark-kind-print? k))))

;; The style a spec draws with. A mark-style built without make-mark-style (struct constructor) whose
;; roles are unknown is drawn as a match wash rather than raising while the view paints.
(define (spec->mark-style spec)
  (cond
    [(mark-kind-of spec) => mark-kind-style]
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
    [else default-style]))
