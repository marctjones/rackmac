#lang racket/base
;; The text model's public library (TEXT-API, docs/TEXT-API-DESIGN.md; PLAN-2026-12-18-BEYOND-EMACS.md §4, wave 7):
;; the one door an extension uses to read a note's text and build what a view draws. Require it beside rackmac/api:
;;
;;   (require rackmac/api rackmac/text-api)
;;
;; It holds the immutable text (length, slices, offset to line and back), change sets and mapping a position
;; through them, selections, decorations and decoration sets, state fields and decoration providers, the
;; transaction vocabulary (effects, annotations, filters) and the undo tree's reads. It is a library, not a feature:
;; the code stays in rackmac-text/ (reached through text-lib.rkt) and this module only RE-EXPORTS. Nothing is
;; defined here but four wrappers that give a struct constructor a contract. eval.rkt attaches the app's own instance to
;; every extension; rackmac-text/ is public too (a sibling library), without these contracts: this is the guarded door.
;;
;; Four names are NOT exported here because rackmac/api already exports them, under contracts, and a module that
;; requires both would clash: `editor-state?`, `editor-state-length`, `transaction?`, `state-field?`.
;; (`state-field?` is in api.rkt; the others come from buffer-api.rkt.) Take them from rackmac/api.
;;
;; The list is BACKLOG's: every identifier a feature module takes from text-lib.rkt (tools/api-backlog.rkt's
;; `uses-of`), and the predicates of the structs those identifiers read, which a contract and an extension need.
;; tests/text-api-test.rkt holds the list to the backlog.
;;
;; Every export is exactly one of:
;;  * a function under a contract (`contract-out` here);
;;  * a STRUCT ACCESSOR OR PREDICATE, bare on purpose (a reader is called per decoration or per character; a
;;    contract costs about 35 ns a call; the struct already refuses a wrong argument). The lint checks each on the
;;    instantiated value;
;;  * a named value: `empty-decoration-set` and the three annotation types.
(require racket/contract/base racket/class
         (only-in "text-engine/note-view.rkt" state-note-view state-source-view?)
         (only-in "text-lib.rkt"
                  text? changes? decoration? decoration-set? editor-state? transaction? effect? effect-type?
                  annotation-type? state-field? selection? sel-range? history? decoration-provider? transaction-filter?
                  add-to-history-annotation time-annotation user-event-annotation empty-decoration-set
                  decoration-from decoration-kind decoration-spec decoration-to
                  editor-state-selection editor-state-text effect-value history-current
                  sel-range-anchor sel-range-head selection-main-index selection-ranges
                  transaction-changes transaction-effects transaction-selection transaction-start
                  apply-transaction changes changes-apply changes-empty? changes-map-pos changes-replacements
                  decoration-line decoration-mark decoration-replace decoration-widget decoration-set
                  decoration-set->list decoration-set-add decoration-set-count decoration-set-filter
                  decoration-set-map decoration-set-remove-starting decorations-in editor-state-length
                  effect-of? effect-type history-can-redo? history-can-undo? history-extension
                  make-editor-state make-selection make-transaction redo-transaction sel-range-from sel-range-to
                  selection-cursor selection-main selection-single state-decorations state-field state-field-ref
                  state-history string->text text->string text-char-ref text-length text-line->offset
                  text-line-count text-line-end text-offset->line text-ref-string transaction-annotation
                  transaction-doc-changed? transaction-with-selection undo-transaction)
         (prefix-in rt: (only-in "text-lib.rkt" effect sel-range decoration-provider transaction-filter)))

;; The tab's view, the module's one definition beyond re-exports. A tab's engine document is found by what it
;; answers (as md-engine-view.rkt does: text-engine/document.rkt is not required here, it would make a cycle,
;; document.rkt -> md-engine-styles -> note-view), then its state is asked. #f: the tab has no engine document,
;; or its note has no two views.
(define (buffer-note-view tab)
  (define (answers? o name n) (and (object? o) (object-method-arity-includes? o name n)))
  (define d (and (answers? tab 'local-ref 2) (send tab local-ref 'document #f)))
  (and (answers? d 'get-state 0) (state-note-view (send d get-state))))

(define nat exact-nonnegative-integer?)
(define side/c (or/c 'before 'after))
;; what make-transaction takes for its changes: a change set, or ranges (list from to string)
(define changes-arg/c (or/c changes? (listof (list/c nat nat string?))))

;; the four struct constructors, under contracts
(define (effect type value) (rt:effect type value))
(define (sel-range anchor head) (rt:sel-range anchor head))
(define (decoration-provider name proc) (rt:decoration-provider name proc))
(define (transaction-filter name proc) (rt:transaction-filter name proc))

(provide
 ;; ---- the structs' predicates and readers (bare) ----------------------------------------------------------
 text? changes? decoration? decoration-set? effect? annotation-type?
 selection? sel-range? history? decoration-provider? transaction-filter?
 decoration-from decoration-kind decoration-spec decoration-to
 editor-state-selection editor-state-text effect-value history-current
 sel-range-anchor sel-range-head selection-main-index selection-ranges
 transaction-changes transaction-effects transaction-selection transaction-start
 ;; ---- hot readers of immutable text, bare on purpose (TEXT-API's cost check: they run per line in a decoration
 ;; build, +5% to +15% each when contracted; a bad argument already raises Racket's own error) ----------------
 text-ref-string text-line->offset text-line-end
 ;; ---- values ----------------------------------------------------------------------------------------------
 add-to-history-annotation time-annotation user-event-annotation empty-decoration-set
 (contract-out
  ;; the wrappers above
  ;; plain functions over a struct (not struct predicates), so contracted
  ;; the view a note is shown in, 'formatted or 'source (#f: a state or tab without the two views)
  [state-note-view (-> editor-state? (or/c 'formatted 'source #f))]
  [state-source-view? (-> editor-state? boolean?)]
  [buffer-note-view (-> any/c (or/c 'formatted 'source #f))]
  [effect-type? (-> any/c boolean?)]
  [effect (-> effect-type? any/c effect?)]
  [sel-range (-> nat nat sel-range?)]
  [decoration-provider (-> symbol? (procedure-arity-includes/c 1) decoration-provider?)]
  [transaction-filter (-> symbol? procedure? transaction-filter?)]
  ;; text (rope.rkt)
  [string->text (-> string? text?)]
  [text->string (-> text? string?)]
  [text-length (-> text? nat)]
  [text-line-count (-> text? nat)]
  [text-char-ref (-> text? nat char?)]
  [text-offset->line (-> text? nat nat)]
  ;; change sets (changes.rkt)
  [changes (-> nat (listof (list/c nat nat string?)) changes?)]
  [changes-apply (-> changes? text? text?)]
  [changes-empty? (-> changes? boolean?)]
  [changes-map-pos (->* (changes? nat) (#:side side/c) nat)]
  [changes-replacements (-> changes? (listof (list/c nat nat string?)))]
  ;; selections (markers.rkt)
  [make-selection (->* ((listof sel-range?)) (nat) selection?)]
  [selection-cursor (-> nat selection?)]
  [selection-single (->* (nat) (nat) selection?)]
  [selection-main (-> selection? sel-range?)]
  [sel-range-from (-> sel-range? nat)]
  [sel-range-to (-> sel-range? nat)]
  ;; decorations (decorations.rkt)
  [decoration-mark (-> nat nat any/c decoration?)]
  [decoration-replace (->* (nat nat) (any/c) decoration?)]
  [decoration-widget (->* (nat any/c) (#:side side/c) decoration?)]
  [decoration-line (-> nat any/c decoration?)]
  ;; `list?`, not `(listof decoration?)`: that would walk a whole note's decorations a second time, and the
  ;; constructor already refuses a member that is not a decoration
  [decoration-set (->* () (list?) decoration-set?)]
  [decoration-set-add (->* (decoration-set?) #:rest (listof decoration?) decoration-set?)]
  [decoration-set->list (-> decoration-set? (listof decoration?))]
  [decoration-set-count (-> decoration-set? nat)]
  [decoration-set-filter (-> decoration-set? (procedure-arity-includes/c 1) decoration-set?)]
  [decoration-set-map (-> decoration-set? changes? decoration-set?)]
  [decoration-set-remove-starting (-> decoration-set? nat nat (values decoration-set? (listof decoration?)))]
  [decorations-in (-> decoration-set? nat nat (listof decoration?))]
  ;; states, fields and transactions (state.rkt)
  [make-editor-state (->* () ((or/c string? text? bytes?) #:selection (or/c selection? #f) #:properties any/c
                                                          #:extensions list?)
                          editor-state?)]
  [state-field (-> symbol? #:init any/c #:update procedure? state-field?)]
  [state-field-ref (-> editor-state? state-field? any/c)]
  ;; one entry per provider: (cons its name its decoration set)
  [state-decorations (-> editor-state? (listof (cons/c any/c decoration-set?)))]
  [effect-type (->* (symbol?) (#:map (or/c procedure? #f)) effect-type?)]
  [effect-of? (-> effect? effect-type? boolean?)]
  [make-transaction (->* (editor-state?) (#:changes changes-arg/c #:selection (or/c selection? #f)
                                          #:effects (listof effect?) #:annotations (listof pair?))
                         transaction?)]
  [apply-transaction (-> editor-state? transaction? editor-state?)]
  [transaction-annotation (->* (transaction? annotation-type?) (any/c) any/c)]
  [transaction-doc-changed? (-> transaction? boolean?)]
  [transaction-with-selection (-> transaction? selection? transaction?)]
  ;; the undo tree's reads
  [history-extension (->* () (#:group-ms real?) any/c)]
  [state-history (-> editor-state? history?)]
  [history-can-undo? (-> history? boolean?)]
  [history-can-redo? (-> history? boolean?)]
  [undo-transaction (-> editor-state? transaction?)]
  [redo-transaction (->* (editor-state?) (any/c) transaction?)]))
