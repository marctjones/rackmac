#lang racket/base
;; Views as data for parts, `(require rackmac/views)`: every part may have one. A view is described with Rally's vocabulary for it
;; (rally/describe.rkt, which loads nothing that draws), and what a person does in it comes back as data.
;;
;;   (define count 0)
;;   (define counter
;;     (described-view "Counter"
;;                     (lambda () (column/data (text/data (format "~a" count)) (button/data "More" #:action 'more)))
;;                     #:on-event (lambda (e) (when (eq? (view-event-id e) 'more) (set! count (add1 count))))))
;;   (register! 'panel 'counter (panel "Counter" 'right counter))     ; with rackmac/shell
;;
;; It is described when it is first shown, after each event, and when the part says that it changed: (view-changed! counter).
(require racket/contract/base (except-in "../rally/rally/describe.rkt" drag-description plain-data?) "described-drag.rkt" "kinds.rkt")
(provide (all-from-out "../rally/rally/describe.rkt") drag-description
         key-press? key-press-type key-press-key key-press-mods
         (contract-out
          [described-view (->* (string? (procedure-arity-includes/c 0)) (#:on-event (procedure-arity-includes/c 1)) described-view/c)]
          [rename described? described-view? (-> any/c boolean?)]
          [view-changed! (-> described-view/c void?)]))

(define described-view/c (flat-named-contract 'described-view? described?))
(define (described-view title describe #:on-event [on-event void])
  (described (string->immutable-string title) describe on-event (make-semaphore)))
(define (view-changed! v) (semaphore-post (described-bell v)))
