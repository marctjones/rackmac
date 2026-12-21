#lang racket/base
;; What the app on racket/gui takes from the window system, installed into the GUI-free modules
;; that need it: theme.rkt's system appearance and control font, the text engine's printer, and
;; its view class (text-engine/view.rkt installs its canvas view as it loads). The app on Rally installs the
;; same from Rally's host instead (rally#39, rally#41), so those modules never load racket/gui.
(require racket/class racket/gui/base (only-in racket/math exact-round) "theme.rkt" (only-in "command.rkt" set-text-prompt! set-confirm-prompt!) (only-in "editor.rkt" ui-parent) "text-engine/view.rkt"
         (only-in "text-engine/document.rkt" set-printer-dc-maker!)
         (only-in "projection.rkt" set-focused-object-reader!)
         (only-in "host.rkt" set-event-loop!))

;; Off macOS, the system appearance is read from the panel background's brightness.
(unless (eq? (system-type 'os) 'macosx)
  (set-system-appearance-reader!
   (lambda ()
     (define c (get-panel-background))
     (if (< (+ (send c red) (send c green) (send c blue)) 384) 'dark 'light))))
(set-system-control-font! normal-control-font)
;; Callbacks, timers and the clipboard on racket/gui's own loop: its eventspace is the one that runs here.
(set-event-loop!
 #:call-soon (lambda (thunk) (queue-callback thunk #t))
 #:call-after (lambda (ms thunk)
                (define t (new timer% [notify-callback thunk] [interval (max 1 (exact-round ms))] [just-once? #t]))
                (lambda () (send t stop)))
 #:clipboard-text (lambda () (send the-clipboard get-clipboard-string 0))
 #:set-clipboard-text! (lambda (str) (send the-clipboard set-clipboard-string str 0)))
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
