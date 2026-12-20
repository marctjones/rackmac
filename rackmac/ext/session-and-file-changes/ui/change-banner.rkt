#lang racket/base
;; The non-modal row above the document that says its file changed, was deleted or was renamed
;; (#80, #81): one line of text and a few buttons, like docx-banner.rkt's InfoBar (docs/UI-DESIGN.md:
;; border 8, spacing 8). What to say and which buttons come from external-change.rkt, which builds the
;; banner and registers it in the window's bars (frame.rkt): `message-of` and `actions-of` answer for
;; a document; what each button does is `on-action`, given the action symbol, so tests can answer
;; without a window. Its label and buttons are Rackmac's own controls (ui/controls/, §8 of
;; docs/TEXT-ENGINE-DESIGN.md, "The chrome", step 2); the buttons take no keyboard focus, so a click
;; leaves it in the document, and the banner can go away under the pointer with nothing focused in it.
(require racket/class racket/gui/base "../../../ui/layout.rkt" "../../../ui/controls/main.rkt")
(provide change-banner%)

(define change-banner%
  (class horizontal-panel%
    (init-field [message-of (lambda (b) #f)] [actions-of (lambda (b) '())] [on-action void])
;; Each control's canvas carries its focus ring's room on every side (focus-margin): the border and
    ;; spacing give it back, keeping 8 px between the boxes.
    (super-new [border (- bar-border focus-margin)] [spacing (- bar-spacing (* 2 focus-margin))]
               [stretchable-height #f] [alignment '(left center)])
    (define text (new bar-label-control% [parent this] [label ""] [stretchable-width #t]))
    (define button-box (new horizontal-panel% [parent this] [stretchable-width #f]
                            [spacing (- bar-spacing (* 2 focus-margin))]))
    (define doc #f)
    (define labels '())
    ;; Shows the banner for `b`'s pending question; returns #t when there is one.
    (define/public (show-for! b)
      (set! doc b)
      (define msg (and b (message-of b)))
      (send text set-label (or msg ""))
      (set! labels (if msg (actions-of b) '()))
      (send button-box change-children (lambda (cs) '()))
      (for ([l (in-list labels)])
        (define act (cdr l))
        (new button-control% [parent button-box] [label (car l)] [takes-focus? #f]
             [callback (lambda (bt e) (do-action! act))]))
      (and msg #t))
    (define/public (current-labels) (map car labels))
    (define/public (current-text) (send text get-label))
    (define/public (do-action! act) (when doc (on-action doc act)))))
