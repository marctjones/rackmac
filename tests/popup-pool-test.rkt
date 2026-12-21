#lang racket/base
;; Popups are used again once closed (rackmac/ui/controls/popup-pool.rkt, #725): on Windows each popup-menu%
;; holds a native menu that racket/gui never frees, so one popup per right-click leaked a handle per click.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require rackunit racket/class  "../rackmac/ui/controls/popup-pool.rkt")

(test-case "a popup built and not yet closed is never taken back, so its reader sees its items"
  (define a (fresh-popup-menu))
  (new menu-item% [label "One"] [parent a] [callback void])
  (define b (fresh-popup-menu))
  (check-false (eq? a b))
  (check-equal? (length (send a get-items)) 1))

(test-case "a popup that closed is the next one handed out, emptied; closing twice counts once"
  (define a (fresh-popup-menu))
  (new menu-item% [label "One"] [parent a] [callback void])
  (new separator-menu-item% [parent a])
  (popup-closed! a)
  (popup-closed! a)
  (check-equal? (popup-pool-size) 1)
  (define b (fresh-popup-menu))
  (check-eq? b a)
  (check-equal? (send b get-items) '())
  (check-equal? (popup-pool-size) 0))

(test-case "a hundred right-clicks use one popup"
  (define seen (make-hasheq))
  (for ([_ (in-range 100)])
    (define m (fresh-popup-menu))
    (hash-set! seen m #t)
    (new menu-item% [label "Cut"] [parent m] [callback void])
    (popup-closed! m))
  (check-equal? (hash-count seen) 1))
