#lang racket/base
;; What the app on racket/gui takes from the window system, installed into the GUI-free modules
;; that need it: theme.rkt's system appearance and control font, the text engine's printer, and
;; its view class (text-engine/view.rkt installs its canvas view as it loads). The app on Rally installs the
;; same from Rally's host instead (rally#39, rally#41), so those modules never load racket/gui.
(require racket/class racket/gui/base "theme.rkt" (only-in "command.rkt" set-text-prompt! set-confirm-prompt!) (only-in "editor.rkt" ui-parent) "text-engine/view.rkt"
         (only-in "text-engine/document.rkt" set-printer-dc-maker!)
         (only-in "projection.rkt" set-focused-object-reader!))

;; Off macOS, the system appearance is read from the panel background's brightness.
(unless (eq? (system-type 'os) 'macosx)
  (set-system-appearance-reader!
   (lambda ()
     (define c (get-panel-background))
     (if (< (+ (send c red) (send c green) (send c blue)) 384) 'dark 'light))))
(set-system-control-font! normal-control-font)
(set-printer-dc-maker! (lambda () (new printer-dc%)))
(set-text-prompt! (lambda (title label initial) (get-text-from-user title label (ui-parent) initial)))
(set-confirm-prompt!
 (lambda (title message yes no)
   (eq? 1 (message-box/custom title message yes no #f (ui-parent) '(caution default=2) 2))))

;; The object with the keyboard (projection.rkt's focused-object): the focus window's focus object.
(set-focused-object-reader!
 (lambda ()
   (define w (get-top-level-focus-window))
   (and w (send w get-focus-object))))
