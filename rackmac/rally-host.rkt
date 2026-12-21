#lang racket/base
;; What the app takes from Rally's host, installed into the GUI-free modules that need it. rally-app.rkt
;; requires it before it opens its window, then calls host.rkt's set-host-window! with that window.
;;
;; Installed here: the text engine's view class (text-view-rally%, a Rally element), the system
;; appearance (Rally's host reads it from the OS on every host), the yes-or-no prompt, and the host loop's
;; event wrapper: every event steps out of a command that waits in the loop (docs/COMMAND-CONTEXT-DESIGN.md),
;; so a click on a tab then moves the person's focus, not the command's tab. Not yet:
;;   - the OS control font (theme.rkt keeps racket/draw's default UI font): Rally's host fonts, rally#41
;;   - printing (text-engine/document.rkt's printer): Rally has no printing yet, rackmac#777
;;   - a text asked for in the middle of a command (command.rkt's text-prompt answers #f): rackmac#758,
;;     whose fix is that such commands declare the text as an argument for the palette
;;   - the drawn panels (panels.rkt's set-panel-shell!): the right-hand slot and panel dialogs on Rally,
;;     rackmac#774
;;   - the object with the keyboard (projection.rkt's set-focused-object-reader!): Rally's lists are not
;;     projections yet, so Find in a list falls back to the find bar, rackmac#775
(require (only-in "host.rkt" system-appearance ask-choice/modal)
         (only-in "command.rkt" set-confirm-prompt! call-outside-command)
         (only-in "../rally/host/window.rkt" set-event-wrapper!)
         (only-in "theme.rkt" set-system-appearance-reader!)
         (only-in "text-engine/view-core.rkt" set-text-view-class!)
         (only-in "text-engine/view-rally.rkt" text-view-rally%))

(set-text-view-class! text-view-rally%)
(set-event-wrapper! call-outside-command)
(set-system-appearance-reader! system-appearance)
;; A yes-or-no asked in the middle of a command (command.rkt's confirm-prompt): Rally's alert, the
;; cautious answer (no) the default.
(set-confirm-prompt!
 (lambda (title message yes no)
   (eqv? 0 (ask-choice/modal message (list yes no) #:title title #:default 1))))
