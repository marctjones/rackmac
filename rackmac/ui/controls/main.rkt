#lang racket/base
;; Rackmac's controls: rally's (../../../rally/, the toolkit package these grew into, 2026-12-20),
;; drawn in Rackmac's theme, plus the two that draw Rackmac's icons. Requiring this module installs
;; the theme: Rackmac's roles from ui/tokens.rkt in the current appearance, its fonts from theme.rkt
;; and its radii and list metrics from ui/layout.rkt; a change of theme repaints every control.
;;
;;   bar.rkt             icon-button-control%  bar-label-control%: for the rows beside the document
;;   toolbar-button.rkt  toolbar-button-control%: the toolbar's icon button, no focus
;;
;; rally's metric names (radius-sm, list-pad and the rest) are not re-exported: Rackmac's code reads
;; them from ui/layout.rkt, which gives the theme the same values.
(require racket/class
         (except-in "../../../rally/look.rkt"
                    focus-width radius-sm radius-md list-row-pad list-pad list-inset list-indent list-marker)
         (only-in "../../../rally/theme.rkt" make-theme set-theme-source!)
         "../../../rally/field-model.rkt" "../../../rally/host/gui/main.rkt"
         "bar.rkt" "toolbar-button.rkt"
         (prefix-in layout: "../layout.rkt") "../tokens.rkt" (only-in "../../theme.rkt" ui-font)
         "../../hook.rkt")
(provide (all-from-out "../../../rally/look.rkt" "../../../rally/field-model.rkt" "../../../rally/host/gui/main.rkt"
                       "bar.rkt" "toolbar-button.rkt")
         rackmac-theme)

;; Rackmac's theme now, made once per appearance. The font is read once, as the controls always did.
(define font (ui-font))
(define cached #f)
(define (rackmac-theme)
  (define key (list current-appearance (layout:list-row-pad)))
  (unless (and cached (equal? (car cached) key))
    (set! cached
          (cons key (make-theme #:colors (for/hasheq ([r (in-list (roles))]) (values r (token r)))
                                #:font font
                                #:metrics (hasheq 'radius-sm layout:radius-sm 'radius-md layout:radius-md
                                                  'list-row-pad (layout:list-row-pad) 'list-pad layout:list-pad
                                                  'list-inset layout:list-inset 'list-indent layout:list-indent
                                                  'list-marker layout:list-marker)))))
  (cdr cached))
(set-theme-source! rackmac-theme)
(add-hook! 'theme-changed (lambda _ (refresh-all-controls!)))
