#lang racket/base
;; Find's matches as `mark` decorations in an editor-state field (docs/TEXT-ENGINE-DESIGN.md §4.3,
;; §8 Phase 3, step 3). Pure: no GUI. The find bar (ui/find-bar.rkt, through find-highlight.rkt and
;; the engine document's set-find-marks!) sends the matches as an effect; the field maps them through
;; every later change, as decorations map (§4.3: text typed at an edge is outside a match, text all
;; deleted drops it), so the highlights stay on their matches while typing until the find bar sends
;; the matches again. The view (view.rkt) draws every provider's `mark` decorations under the text;
;; it is the view, not this field, that tells the current match (the one the selection is exactly
;; on, as find-highlight.rkt does for text%).
(require "../text-lib.rkt" "engine-extensions.rkt")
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

;; A transaction that sets the matches (no change to the text: no undo step, nothing modified).
(define (find-marks-transaction s ranges)
  (make-transaction s #:effects (list (effect find-marks-effect ranges))))

;; The matches the state holds now, mapped through every change since they were set, sorted.
(define (state-find-mark-ranges s)
  (for/list ([d (in-list (decoration-set->list (state-field-ref s find-marks-field)))])
    (cons (decoration-from d) (decoration-to d))))
