#lang racket/base
;; Required first by a test of Rackmac on Rally with no window system: Rally's host is the headless
;; test backend (rally/host/window.rkt reads RALLY_HOST once, when it loads), so call-soon,
;; call-after and the clipboard run in Rally's own queue and never load racket/gui.
(void (putenv "RALLY_HOST" "headless"))
