#lang racket/base
;; The window-bars (window-bars.rkt) of one Rally window: the bars registered above and below the
;; document, as two elements a window shell puts around its document area. Each is a column of the
;; bars shown there now; a bar keeps its element (and its fields' text) while it is hidden.
;;
;;   (define-values (bars above below) (rally-window-bars #:refresh-tabs refresh!))
;;   (column above document below status)   (set-current-bars-window! bars)
(require racket/contract/base
         (only-in "../rally/signal.rkt" signal signal-set!)
         (only-in "../rally/elements/signal-view.rkt" signal-view)
         (only-in "../rally/element.rkt" element?)
         "window-bars.rkt")

(provide (contract-out
          [rally-window-bars (->* () (#:refresh-tabs (-> any)) (values bars-window? element? element?))]))

(define (rally-window-bars #:refresh-tabs [refresh-tabs void])
  (define above (signal '()))
  (define below (signal '()))
  (define bw-box (box #f))
  (define (changed!)
    (define bw (unbox bw-box))
    (when bw
      (signal-set! above (bars-window-shown bw 'above))
      (signal-set! below (bars-window-shown bw 'below))))
  (define bw (make-bars-window #:on-change changed! #:refresh-tabs refresh-tabs))
  (set-box! bw-box bw)
  (changed!)
  ;; each shown bar is (key . element): kept by its key
  (define (view s) (signal-view s cdr #:key car))
  (values bw (view above) (view below)))
