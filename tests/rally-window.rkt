#lang racket/base
;; Required first by a test that drives the app's window, in place of racket/gui's: Rally's headless host
;; (headless-host.rkt, before rally/host/window.rkt loads), the app's window on it, the host's loop for the
;; test to run, and key and mouse events made by hand as the text engine reads them. No window system is
;; used and racket/gui is never loaded, so a test runs the same on macOS, Linux and Windows (#795).
;; A helper, not a test (its empty test submodule is at the end).
(require "headless-host.rkt")   ; first: Rally's host is chosen when rally/host/window.rkt loads
(require racket/class racket/contract/base
         (only-in "../rally/host/window.rkt" run-host-step! window-run-frame! window-closed? window-close!)
         (only-in "../rackmac/editor.rkt" current-buffer new-buffer! set-current-buffer!)
         (only-in "../rackmac/rally-app.rkt" open-rally-app))
(provide
 (contract-out
  [open-test-window! (->* () (#:width real? #:height real?) any)]
  [make-test-window! (->* () (#:width real? #:height real?) any)]
  [test-window (-> any)]
  [pump! (->* () (exact-nonnegative-integer?) void?)]
  [pump-for! (-> (>=/c 0) void?)]
  [pump-until! (->* ((-> any)) (#:timeout (>=/c 0)) any)])
 fake-key-event% fake-mouse-event%)

;; The app's window (rally-app.rkt) on the current tab, made once per test module, with no built-in
;; extension loaded: a test loads what it tests. The window's document area follows the current tab, so a
;; tab the test makes current gets its view as it would in the app.
(define win #f)
(define (open-test-window! #:width [w 760] #:height [h 560])
  (unless (and win (not (window-closed? win)))
    (make-test-window! #:width w #:height h))
  win)
;; Another window, always a new one, which open-test-window! then answers.
(define (make-test-window! #:width [w 760] #:height [h 560])
  (unless (current-buffer) (set-current-buffer! (new-buffer! "Untitled")))
  (set! win (open-rally-app #f #:width w #:height h #:load-extensions? #f))
  (pump!)
  win)
(define (test-window) (or win (open-test-window!)))

;; n turns of the host's loop: what call-soon and call-after queued runs, and each open window draws a frame.
(define (pump! [n 3])
  (for ([_ (in-range n)])
    (run-host-step! #:timeout 0)
    (when (and win (not (window-closed? win))) (window-run-frame! win))))
;; The host's loop for `seconds` (a timer that is due in that time fires).
(define (pump-for! seconds)
  (define end (+ (current-inexact-milliseconds) (* 1000 seconds)))
  (let loop ()
    (pump! 1)
    (when (< (current-inexact-milliseconds) end) (sleep 0.002) (loop))))
;; The host's loop until (ready?) answers true, or #:timeout seconds pass; the answer, or #f.
(define (pump-until! ready? #:timeout [timeout 10])
  (define end (+ (current-inexact-milliseconds) (* 1000 timeout)))
  (let loop ()
    (pump! 1)
    (or (ready?)
        (and (< (current-inexact-milliseconds) end) (begin (sleep 0.002) (loop))))))

;; The host's Mod key: Command on macOS, Ctrl elsewhere, as keymaps resolve "Mod" (keymap.rkt) and a click
;; with it is a Command-click (view-core.rkt's command-down?). [mod-down #t] on an event below holds it, so a
;; test reads the same on every system.
(define mac? (eq? (system-type 'os) 'macosx))

;; A key as the text engine reads one (view-core.rkt's handle-key-event!, input.rkt's dispatch-key-event): the
;; fields racket/gui's key-event% had, made by hand, and mod-down.
(define fake-key-event%
  (class object%
    (init-field [key-code #\nul] [shift-down #f] [control-down #f] [meta-down #f] [alt-down #f]
                [caps-down #f] [mod3-down #f] [x 0] [y 0] [time-stamp 0] [key-release-code 'press])
    (init [mod-down #f])
    (when mod-down (if mac? (set! meta-down #t) (set! control-down #t)))
    (super-new)
    (define/public (get-key-code) key-code)
    (define/public (set-key-code c) (set! key-code c))
    (define/public (get-key-release-code) key-release-code)
    (define/public (get-shift-down) shift-down)
    (define/public (get-control-down) control-down)
    (define/public (get-meta-down) meta-down)
    (define/public (get-alt-down) alt-down)
    (define/public (get-caps-down) caps-down)
    (define/public (get-mod3-down) mod3-down)
    (define/public (get-x) x)
    (define/public (get-y) y)
    (define/public (get-time-stamp) time-stamp)
    (define/public (get-other-shift-key-code) #f)
    (define/public (get-other-altgr-key-code) #f)
    (define/public (get-other-shift-altgr-key-code) #f)
    (define/public (get-other-caps-key-code) #f)))

;; A mouse event as the text engine reads one (view-core.rkt's on-event): racket/gui's mouse-event% fields, and
;; mod-down.
(define fake-mouse-event%
  (class object%
    (init-field [event-type 'motion] [x 0] [y 0] [left-down #f] [middle-down #f] [right-down #f]
                [shift-down #f] [control-down #f] [meta-down #f] [alt-down #f] [time-stamp 0]
                [caps-down #f] [mod3-down #f] [click-count 1])
    (init [mod-down #f])
    (when mod-down (if mac? (set! meta-down #t) (set! control-down #t)))
    (super-new)
    (define/public (get-event-type) event-type)
    (define/public (get-x) x)
    (define/public (get-y) y)
    (define/public (get-left-down) left-down)
    (define/public (get-middle-down) middle-down)
    (define/public (get-right-down) right-down)
    (define/public (get-shift-down) shift-down)
    (define/public (get-control-down) control-down)
    (define/public (get-meta-down) meta-down)
    (define/public (get-alt-down) alt-down)
    (define/public (get-caps-down) caps-down)
    (define/public (get-time-stamp) time-stamp)
    (define/public (get-click-count) click-count)
    (define/public (button-down? [which 'any])
      (and (memq event-type '(left-down right-down middle-down))
           (or (eq? which 'any) (eq? (string->symbol (format "~a-down" which)) event-type))))
    (define/public (button-up? [which 'any])
      (and (memq event-type '(left-up right-up middle-up))
           (or (eq? which 'any) (eq? (string->symbol (format "~a-up" which)) event-type))))
    (define/public (button-changed? [which 'any]) (or (button-down? which) (button-up? which)))
    (define/public (dragging?) (and (eq? event-type 'motion) (or left-down middle-down right-down) #t))
    (define/public (moving?) (eq? event-type 'motion))
    (define/public (entering?) (eq? event-type 'enter))
    (define/public (leaving?) (eq? event-type 'leave))))

(module test racket/base)
