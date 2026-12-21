#lang racket/base
;; What the app on Rally takes from Rally's host, installed into the GUI-free modules that need it:
;; the Rally counterpart of gui-host.rkt, so with this one loaded racket/gui never is (rally#20's
;; PoC). rally-app.rkt requires it before it opens its window, then calls host.rkt's set-host-window!
;; with that window.
;;
;; Installed here: the text engine's view class (text-view-rally%, a Rally element) and the system
;; appearance (Rally's host reads it from the OS on every host). Not yet, and so off on Rally:
;;   - the OS control font (theme.rkt keeps racket/draw's default UI font): Rally's host fonts, rally#41
;;   - printing (text-engine/document.rkt's printer): Rally has no printing yet, rackmac#777
;;   - a text asked for in the middle of a command (command.rkt's text-prompt answers #f): rackmac#758,
;;     whose fix is that such commands declare the text as an argument for the palette
;;   - the drawn panels (panels.rkt's set-panel-shell!): the right-hand slot and panel dialogs on Rally,
;;     rackmac#774
;;   - the object with the keyboard (projection.rkt's set-focused-object-reader!): Rally's lists are not
;;     projections yet, so Find in a list falls back to the find bar, rackmac#775
(require (only-in "host.rkt" system-appearance)
         (only-in "theme.rkt" set-system-appearance-reader!)
         (only-in "text-engine/view-core.rkt" set-text-view-class!)
         (only-in "text-engine/view-rally.rkt" text-view-rally%))

(set-text-view-class! text-view-rally%)
(set-system-appearance-reader! system-appearance)
