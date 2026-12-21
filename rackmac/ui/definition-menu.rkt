#lang racket/base
;; The right-click "Show Definition" item (docs/TEXT-FIRST-SURFACES-DESIGN.md §5.2), shared by the
;; toolbar's buttons, the status bar's segments and the Settings dialog's rows. The item opens the
;; recorded site through definition-site.rkt's `definition-opener`; showing the popup goes through
;; a parameter, so tests see the menu a right-click would have shown.
(require racket/class racket/gui/base "../definition-site.rkt" "controls/popup-pool.rkt")
(provide definition-menu popup-definition-menu! definition-popup-shower)

;; A popup-menu% with Show Definition for the first of candidates ((cons kind name) ...) that has
;; a recorded site, or #f when none does.
(define (definition-menu candidates)
  (define loc (first-definition-site candidates))
  (and loc
       (let ([m (fresh-popup-menu)])
         (new menu-item% [parent m] [label "Show Definition"]
              [callback (lambda (item e) ((definition-opener) loc))])
         m)))

(define definition-popup-shower
  (make-parameter (lambda (window menu x y) (send window popup-menu menu x y))))

;; Shows the menu at (x, y) of window; #t when there was something to show.
(define (popup-definition-menu! window candidates x y)
  (define m (definition-menu candidates))
  (when m ((definition-popup-shower) window m x y))
  (and m #t))
