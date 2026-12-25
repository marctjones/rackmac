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
(require (except-in "../rally/rally/describe.rkt" drag-description plain-data?) (prefix-in rally: (only-in "../rally/rally/describe.rkt" drag-description))
         "kinds.rkt")
(provide (all-from-out "../rally/rally/describe.rkt") (rename-out [drag-without-files drag-description])
         described-view (rename-out [described? described-view?]) view-changed!
         key-press? key-press-type key-press-key key-press-mods)

(define (described-view title describe #:on-event [on-event void])
  (unless (string? title) (raise-argument-error 'described-view "string?" title))
  (unless (and (procedure? describe) (procedure-arity-includes? describe 0)) (raise-argument-error 'described-view "(-> description?)" describe))
  (unless (and (procedure? on-event) (procedure-arity-includes? on-event 1)) (raise-argument-error 'described-view "(-> view-event? any)" on-event))
  (described (string->immutable-string title) describe on-event (make-semaphore)))
(define (view-changed! v)
  (unless (described? v) (raise-argument-error 'view-changed! "described-view?" v))
  (semaphore-post (described-bell v)))

;; A file's path is not something that a part may drag out of the window.
(define drag-without-files
  (make-keyword-procedure
   (lambda (ks vs . args)
     (when (memq '#:files ks) (raise-arguments-error 'drag-description "a part may not drag files out"))
     (keyword-apply rally:drag-description ks vs args))))
