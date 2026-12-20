#lang racket/base
;; Find's matches as `mark` decorations in an editor-state field (docs/TEXT-ENGINE-DESIGN.md §4.3,
;; §8 Phase 3, step 3). Pure: no GUI. The find bar (ui/find-bar.rkt, through find-highlight.rkt and
;; the engine document's set-kind-marks! of the 'match mark kind registered below) sends the matches as an effect; the field maps them through
;; every later change, as decorations map (§4.3: text typed at an edge is outside a match, text all
;; deleted drops it), so the highlights stay on their matches while typing until the find bar sends
;; the matches again. The view (view.rkt) draws every provider's `mark` decorations under the text;
;; it is the view, not this field, that tells the current match (the one the selection is exactly
;; on, as find-highlight.rkt does for text%).
(require "../../text-lib.rkt" "../../text-engine/engine-extensions.rkt" "../../text-engine/mark-style.rkt" (only-in "../../text-engine/style-sources.rkt" register-style-source!))
(provide find-marks-effect find-marks-field find-marks-extension
         find-marks-transaction state-find-mark-ranges)

;; value: a list of (cons from to) in the new document's coordinates; it replaces the matches.
(define find-marks-effect (effect-type 'find-marks))

;; The marks for ranges in a document len long: an empty range (a regular expression such as x*
;; matches nothing) or one past the end is no mark.
(define (ranges->decorations ranges len)
  (for*/list ([r (in-list ranges)]
              [from (in-value (max 0 (min (car r) len)))]
              [to (in-value (max 0 (min (cdr r) len)))]
              #:when (< from to))
    (decoration-mark from to 'match)))

(define find-marks-field
  (state-field 'find-marks
               #:init (lambda (s) empty-decoration-set)
               #:update (lambda (v tr s)
                          (define set (for/last ([e (in-list (transaction-effects tr))]
                                                 #:when (effect-of? e find-marks-effect))
                                        (effect-value e)))
                          (if set
                              (decoration-set (ranges->decorations set (editor-state-length s)))
                              (decoration-set-map v (transaction-changes tr))))))

(define find-marks-extension
  (list find-marks-field (decoration-provider 'find-marks (lambda (s) (state-field-ref s find-marks-field)))))
(register-engine-extension! 'plain-text 'find-marks find-marks-extension #:priority 20)
;; marks only: the layout skips the provider when it gathers the other kinds, and the view restyles nothing for it
;; (a set of ~45k matches is not walked on every keystroke)
(register-style-source! 'find-marks 'none #:kinds '(mark))

;; The 'match mark kind: a `match` wash, the match the selection is exactly on drawn as the current one, not
;; printed; a document sets and reads its matches through it (document.rkt's set-kind-marks!, kind-mark-ranges).
(register-mark-kind! 'match #:style (make-mark-style #:background 'match) #:current? #t #:print? #f
                     #:ranges (lambda (s) (and (has-find-marks? s) (state-find-mark-ranges s)))
                     #:set-effect (lambda (ranges) (effect find-marks-effect ranges)))
(define (has-find-marks? s)
  (with-handlers ([exn:fail? (lambda (e) #f)]) (state-field-ref s find-marks-field) #t))

;; A transaction that sets the matches (no change to the text: no undo step, nothing modified).
(define (find-marks-transaction s ranges)
  (make-transaction s #:effects (list (effect find-marks-effect ranges))))

;; The matches the state holds now, mapped through every change since they were set, sorted.
(define (state-find-mark-ranges s)
  (for/list ([d (in-list (decoration-set->list (state-field-ref s find-marks-field)))])
    (cons (decoration-from d) (decoration-to d))))
