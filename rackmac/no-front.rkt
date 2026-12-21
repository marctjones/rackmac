#lang racket/base
;; Keep Rackmac from taking keyboard focus when its windows appear. Rally's macOS host never
;; activates the app when RALLY_NO_ACTIVATE=1, which it reads when it loads, so this must run
;; before Rally's host does: require this module first. The app turns it on with
;; RACKMAC_NO_FRONT=1 (background launches); tests/no-front.rkt turns it on unconditionally.
(provide enable-no-front! no-front-requested?)

(define (enable-no-front!) (void (putenv "RALLY_NO_ACTIVATE" "1")))
(define (no-front-requested?) (and (getenv "RACKMAC_NO_FRONT") #t))

(when (no-front-requested?) (enable-no-front!))
