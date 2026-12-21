#lang racket/base
;; The non-modal row above the document that says its file changed, was deleted or was renamed
;; (#80, #81): one line of text and a few buttons (the old UI design: border 8, spacing 8). What to
;; say and which buttons come from external-change.rkt, which builds the banner and registers it in
;; the window's bars (window-bars.rkt): `message-of` and `actions-of` answer for a document; what
;; each button does is `on-action`, given the action symbol, so tests can answer without a window.
;;
;; The banner's state is two signals, the sentence and the buttons (label . action), which
;; change-banner-view draws on Rally: show-for! sets them, the view only reads them.
(require racket/contract/base
         (only-in "../../../../rally/signal.rkt" signal signal-ref signal-set! with-transaction)
         (only-in "../../../../rally/layout.rkt" row)
         (only-in "../../../../rally/controls/simple.rkt" text button)
         (only-in "../../../../rally/elements/signal-view.rkt" signal-view)
         (only-in "../../../../rally/element.rkt" element?))

(define action/c (cons/c string? symbol?))

;; doc: the document the banner speaks of now, or #f
(struct change-banner (message-of actions-of on-action text actions [doc #:mutable]))

(provide
 (contract-out
  [change-banner? (-> any/c boolean?)]
  [make-change-banner (->* () (#:message-of (-> any/c (or/c #f string?))
                               #:actions-of (-> any/c (listof action/c))
                               #:on-action (-> any/c symbol? any))
                           change-banner?)]
  [change-banner-show-for! (-> change-banner? any/c boolean?)]
  [change-banner-current-text (-> change-banner? string?)]
  [change-banner-current-labels (-> change-banner? (listof string?))]
  [change-banner-do-action! (-> change-banner? symbol? void?)]
  [change-banner-view (-> change-banner? element?)]))

(define (make-change-banner #:message-of [message-of (lambda (b) #f)] #:actions-of [actions-of (lambda (b) '())]
                            #:on-action [on-action void])
  (change-banner message-of actions-of on-action (signal "") (signal '()) #f))

;; Shows the banner for `b`'s pending question; #t when there is one.
(define (change-banner-show-for! cb b)
  (set-change-banner-doc! cb b)
  (define msg (and b ((change-banner-message-of cb) b)))
  (with-transaction
    (signal-set! (change-banner-text cb) (or msg ""))
    (signal-set! (change-banner-actions cb) (if msg ((change-banner-actions-of cb) b) '())))
  (and msg #t))

(define (change-banner-current-text cb) (signal-ref (change-banner-text cb)))
(define (change-banner-current-labels cb) (map car (signal-ref (change-banner-actions cb))))
(define (change-banner-do-action! cb act)
  (define b (change-banner-doc cb))
  (when b ((change-banner-on-action cb) b act))
  (void))

;; The sentence takes the room the buttons leave (it never makes the window wider), and the buttons
;; sit at the end, one per action.
(define (change-banner-view cb)
  (row #:padding 8 #:gap 8 #:align 'center
       (text (change-banner-text cb) #:grow 1 #:min-width 0)
       (signal-view (change-banner-actions cb)
                    (lambda (a) (button (car a) #:action (lambda () (change-banner-do-action! cb (cdr a)))))
                    #:key car #:orientation 'horizontal #:gap 8)))
