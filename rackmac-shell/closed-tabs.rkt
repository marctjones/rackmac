#lang racket/base
;; Reopen Closed Tab: the files whose tabs were closed since Rackmac started, the last first (files.rkt).
(require (only-in "../rally/rally/main.rkt" call-soon)
         "../rackmac-kernel/main.rkt" "files.rkt" "menus.rkt" "workspace.rkt")
(provide reopen-closed-tab)

(define-command (reopen-closed-tab)
  #:title "Reopen Closed &Tab" #:help "Opens the file again whose tab was closed last, where the tab was. What Undo knew of it is gone."
  #:repeatable? #f #:applies (lambda (_ctx) (closed-any?))
  (call-soon (lambda ()
               (unless (reopen-closed!)
                 (change-workspace! (message-change (make-message "There is no closed tab whose file is still there.")))))))
(void (register! 'menu-item 'reopen-closed-tab (menu-item 'reopen-closed-tab 'file 10 20))
      (register! 'key-binding (key-chord "Mod+Shift+T") (invocation-template 'reopen-closed-tab '())))
