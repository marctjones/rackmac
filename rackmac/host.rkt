#lang racket/base
;; The OS services the core asks for, through Rally's host (rally/host/window.rkt), so no core module
;; requires racket/gui for them (rally#20, the PoC with racket/gui never loaded). Rally picks the host
;; at startup (RALLY_HOST: cocoa, gtk, gui or headless); this module only names what the core uses and
;; adds the modal forms its commands need.
;;
;; Rally's services never block: a dialog's answer arrives later, on the host's thread. Save, Close
;; and Quit are synchronous (they return whether the document was saved, and Quit must have every
;; answer before it exits), so their prompts run the host's loop until the answer comes, as NSAlert's
;; runModal and racket/gui's message-box do (Rally's wait-for-answer).
;;
;;   (host-window) (set-host-window! w)  the window dialogs attach to: the shell's Rally window, or #f
;;   (choose-file/modal mode ...)     -> a list of paths, or #f when cancelled
;;   (ask-choice/modal message buttons ...) -> the index of the button chosen, or #f when dismissed
;;
;; and, as Rally provides them: call-soon, call-after (-> cancel thunk), clipboard-text, choose-file and
;; ask-choice (their answer comes to a callback),
;; set-clipboard-text!, system-appearance, current-host.
(require racket/contract/base
         (rename-in "../rally/host/window.rkt"
                    [call-soon rally:call-soon] [call-after rally:call-after]
                    [clipboard-text rally:clipboard-text] [set-clipboard-text! rally:set-clipboard-text!]))
(provide
 (contract-out
  [host-window (-> any/c)]
  [set-host-window! (-> any/c void?)]
  [choose-file/modal (->* ((or/c 'open 'save))
                          (#:title (or/c #f string?) #:directory (or/c #f path-string?)
                           #:name (or/c #f string?) #:filters (listof (list/c string? (listof string?)))
                           #:multiple? boolean?)
                          (or/c #f (listof path?)))]
  [ask-choice/modal (->* (string? (listof string?))
                         (#:title (or/c #f string?) #:detail (or/c #f string?)
                          #:default (or/c #f exact-nonnegative-integer?))
                         (or/c #f exact-nonnegative-integer?))])
 current-host call-soon call-after clipboard-text set-clipboard-text! system-appearance choose-file ask-choice
 wait-for-answer set-event-loop!)

;; The event loop and clipboard the core's callbacks and copies go to: Rally's host, unless the
;; racket/gui shell installs its own (gui-host.rkt: queue-callback, timer%, the-clipboard), whose loop
;; is the one that runs there. Goes with the racket/gui path (tech-debt rackmac#792).
(define soon rally:call-soon)
(define after rally:call-after)
(define get-clip rally:clipboard-text)
(define set-clip rally:set-clipboard-text!)
(define (set-event-loop! #:call-soon s #:call-after a #:clipboard-text g #:set-clipboard-text! c)
  (set! soon s) (set! after a) (set! get-clip g) (set! set-clip c))
(define (call-soon thunk) (soon thunk))
(define (call-after ms thunk) (after ms thunk))
(define (clipboard-text) (get-clip))
(define (set-clipboard-text! str) (set-clip str))

;; Set by the window shell once its Rally window is open. A racket/gui frame% is not a Rally window,
;; so the racket/gui shell leaves it #f and the dialog attaches to Rally's own choice of window. App
;; state, not a parameter: a host's callbacks may run on another thread than the one that set it (the
;; racket/gui host's eventspace), as editor.rkt's ui-parent does.
(define the-window #f)
(define (host-window) the-window)
(define (set-host-window! w) (set! the-window w))

(define (choose-file/modal mode #:title [title #f] #:directory [dir #f] #:name [name #f]
                           #:filters [filters '()] #:multiple? [multiple? #f])
  (define r
    (wait-for-answer
     (lambda (done)
       (choose-file (host-window) mode done #:title title #:directory dir #:name name
                    #:filters filters #:multiple? multiple?))))
  (and r (map string->path r)))

(define (ask-choice/modal message buttons #:title [title #f] #:detail [detail #f] #:default [default #f])
  (wait-for-answer
   (lambda (done)
     (ask-choice (host-window) message buttons done #:title title #:detail detail #:default default))))
