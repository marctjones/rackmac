#lang racket/base
;; The view's change notifier and its text-style sources (VIEW-API-A, F0b; split out of view-kinds.rkt by ENGINE-CUT so
;; a state field's own module, pure, can say what its provider restyles: find-marks.rkt, spell-marks.rkt). Pure (no GUI).
;; view-kinds.rkt re-exports all of it.
;;
;; Every registration, and every undo of one, calls the handlers added with on-view-kinds-changed!
;; with 'kinds or 'style-source: view.rkt's lays every open view out again.
(require (only-in "../owner.rkt" register-undo!))
(provide on-view-kinds-changed! changed!
         register-style-source! style-source-dirty style-source-kinds)

(define change-handlers '())
(define (on-view-kinds-changed! f) (set! change-handlers (append change-handlers (list f))))
(define (changed! what) (for ([f (in-list change-handlers)]) (f what)))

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
