#lang racket/base
;; For the program that has the window: requiring this offers the libraries to parts (docs/ELEMENTS.md), and gives what the program
;; needs to show the views that parts register.
(require (only-in "editor.rkt") (only-in "elements.rkt") (only-in "live-forms.rkt") (only-in "views.rkt") "identity.rkt" "kinds.rkt" "../rackmac-kernel/window.rkt")
(provide (struct-out described) view? element-view? element-view-build view-title (struct-out key-press))

(define here (variable-reference->empty-namespace (#%variable-reference)))
(define (offer! name file needs)
  (define path
    (resolved-module-path-name
     (module-path-index-resolve (module-path-index-join file (variable-reference->module-path-index (#%variable-reference))))))
  (offer-library! name path here #:needs needs #:identity libraries-identity))
(offer! 'rackmac/elements "elements.rkt" '(view elements))
(offer! 'rackmac/editor "editor.rkt" '(view elements))
(offer! 'rackmac/live "live-forms.rkt" '(view elements))      ; TRIAL
(offer! 'rackmac/views "views.rkt" #f)
