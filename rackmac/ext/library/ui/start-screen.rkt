#lang racket/base
;; The start screen on Rally (#277, #782; docs/PRODUCT.md, "The start screen"): in the document area, centered in a
;; column, the title and the subtitle, the actions as one row of equal buttons (New Note, Add Folder…,
;; Open…, From Template…), Recent while the Library sidebar is hidden, and Get Started as a link with
;; its detail. Rally elements over a signal of the model (start-screen.rkt's start-model), rebuilt when
;; documents open and close and when the sidebar shows or hides; it is registered with the window's
;; start-screen slot (rackmac/start-slot.rkt), so the window shell places it without knowing whose it is.
;;
;; Look: the theme's (Rally's light and dark themes follow the system appearance); the actions are
;; ordinary buttons, Recent a list whose rows a click opens, Get Started a subtle button.
;;
;;   (make-start-screen) -> (values element first-action)   first-action takes the keyboard
(require racket/list racket/contract/base
         "../start-screen.rkt"
         "../../../command.rkt" "../../../hook.rkt"
         (only-in "../../../owner.rkt" register-undo!)
         (only-in "../../../start-slot.rkt" register-start-screen!)
         (only-in "../../../sidebar-slot.rkt" sidebar-shown-signal)
         (only-in "../../../../rally/element.rkt" element?)
         (only-in "../../../../rally/layout.rkt" column [row hrow])
         "../../../../rally/signal.rkt"
         "../../../../rally/item-source.rkt"
         (only-in "../../../../rally/elements/text.rkt" text)
         (only-in "../../../../rally/elements/button.rkt" button)
         (only-in "../../../../rally/elements/list-view.rkt" list-view))
(provide (contract-out [make-start-screen (-> (values element? element? signal?))]))

(define column-width 520)
(define row-h 28)

;; -> (values the element, the first action (the keyboard's default), the model signal)
(define (make-start-screen)
  (define model (signal (current-start-model)))
  (define (refresh!) (signal-set! model (current-start-model)))
  (define m0 (signal-ref model))
  (define actions
    (for/list ([a (in-list (start-model-actions m0))])
      (button (cdr a) #:grow 1 #:name (cdr a) #:action (lambda () (run-command/safe (car a))))))
  (define recent (signal-map (lambda (m) (or (start-model-recent m) '())) model))
  (define recent-shown? (signal-map (lambda (m) (and (start-model-recent m) #t)) model))
  (define recent-list
    (list-view #:name "Recent" #:role 'list-box #:row-height row-h
               #:source (signal-map (lambda (rs) (list-source rs #:label car #:key caddr #:cells (lambda (r) (list (cadr r))))) recent)
               #:columns '(("" #f) ("" 160))
               #:empty empty-recent-text
               #:height (signal-map (lambda (rs) (* row-h (max 1 (min 10 (length rs))))) recent)
               #:visible? recent-shown?
               #:on-activate (lambda (r) (activate-start-recent! (caddr r)))))
  (define link (start-model-link m0))
  (define element
    (column #:padding 48 #:gap 12 #:name "Start"
            (column #:gap 12 #:max-width column-width
                    (text (start-model-title m0) #:style-class 'heading)
                    (text (start-model-subtitle m0) #:style-class 'caption)
                    (apply hrow #:gap 8 actions)
                    (text "Recent" #:style-class 'caption #:visible? recent-shown?)
                    recent-list
                    (if link
                        (hrow #:gap 6
                              (button (cdr link) #:style-class 'subtle #:name (cdr link)
                                      #:action (lambda () (run-command/safe (car link))))
                              (text (or (start-model-link-detail m0) "") #:style-class 'caption))
                        (text "")))))
  ;; the model follows the documents and the sidebar (Recent shows only while the sidebar is hidden)
  (define hooks (list (cons 'buffers-changed (lambda () (refresh!)))
                      (cons 'library-changed (lambda () (refresh!)))))
  (for ([h+p (in-list hooks)]) (add-hook! (car h+p) (cdr h+p)))
  (define stop (signal-observe! (sidebar-shown-signal) (lambda (on?) (refresh!))))
  (register-undo! 'start-screen-view
                  (lambda () (for ([h+p (in-list hooks)]) (remove-hook! (car h+p) (cdr h+p))) (stop)))
  (values element (if (pair? actions) (car actions) element) model))

(define first-action #f)
(register-start-screen!
 (lambda ()
   (define-values (el first m) (make-start-screen))
   (set! first-action first)
   el)
 #:focus-target (lambda () first-action))
