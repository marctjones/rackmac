#lang racket/base
;; Required first by a test that drives the app's window, in place of racket/gui's: Rally's headless host
;; (headless-host.rkt, before rally/host/window.rkt loads), the app's window on it, the host's loop for the
;; test to run, and key and mouse events made by hand as the text engine reads them. No window system is
;; used and racket/gui is never loaded, so a test runs the same on macOS, Linux and Windows (#795).
;; A helper, not a test (its empty test submodule is at the end).
(require "headless-host.rkt")   ; first: Rally's host is chosen when rally/host/window.rkt loads
(require racket/class racket/contract/base racket/list
         (only-in "../rally/host/window.rkt" run-host-step! window-run-frame! window-closed? window-close! window-root
                  headless-window-key! headless-window-type! headless-activate!)
         (only-in "../rally/root.rkt" root-focused)
         (only-in "../rackmac/editor.rkt" current-buffer new-buffer! set-current-buffer!)
         (only-in "../rackmac/rally-app.rkt" open-rally-app rally-app-menu-bar)
         (only-in "../rackmac/command.rkt" find-command command-menu command-title command-checked-title command-checked
                  command-checked? command-enabled? run-command/safe)
         (only-in "../rackmac/menu-registry.rkt" submenu-specs submenu-spec-title submenu-spec-entries
                  menu-entry-label menu-entry-action menu-entry-enabled? menu-entry-checked?)
         (only-in "../rally/menu-bar.rkt" menu-bar*-menus bar-menu*-label bar-menu*-items menu-command*?
                  menu-command*-label menu-command*-action menu-command*-enabled? menu-command*-checked?))
(provide
 (contract-out
  [open-test-window! (->* () (#:width real? #:height real?) any)]
  [make-test-window! (->* () (#:width real? #:height real?) any)]
  [test-window (-> any)]
  [pump! (->* () (exact-nonnegative-integer?) void?)]
  [pump-for! (-> (>=/c 0) void?)]
  [pump-until! (->* ((-> any)) (#:timeout (>=/c 0)) any)]
  [menu-for-title (-> string? any)]
  [test-menu-bar (-> list?)]
  [menu-item-for (-> symbol? any)]
  [checkable-item? (-> any/c boolean?)]
  [shown-element (-> any)]
  [window-press! (->* ((or/c char? symbol?)) (#:mods (listof (or/c 'mod 'shift 'control 'alt 'meta))) void?)]
  [window-type! (-> string? void?)]
  [window-activate! (-> boolean? void?)])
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

;; ---- the window as the person uses it -----------------------------------------------------------------

;; The element that has the keyboard in the window: the shown document's view (its get-element), a bar's field
(define (shown-element) (root-focused (window-root (test-window))))
;; A key pressed in the window, as the keyboard sends it: the window's menu shortcuts first, then the element with
;; the keyboard. 'mod in #:mods is the host's Mod key.
(define (window-press! key #:mods [mods '()])
  (headless-window-key! (test-window) key
                        #:mods (for/list ([m (in-list mods)]) (if (eq? m 'mod) (if mac? 'meta 'control) m)))
  (pump!))
;; The window comes to the front (#t) or goes behind another (#f), as a click would
(define (window-activate! on?)
  (headless-activate! (test-window) on?)
  (pump!))
;; Text typed in the window, as the system's text input commits it to the element with the keyboard
(define (window-type! text)
  (headless-window-type! (test-window) text)
  (pump!))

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
    ;; what the key would type with Shift, AltGr (Option), both, or Caps Lock; and Windows' AltGr flag
    (define other-shift #f) (define other-altgr #f) (define other-shift-altgr #f) (define other-caps #f)
    (define altgr? #f)
    (define/public (get-other-shift-key-code) other-shift)
    (define/public (set-other-shift-key-code c) (set! other-shift c))
    (define/public (get-other-altgr-key-code) other-altgr)
    (define/public (set-other-altgr-key-code c) (set! other-altgr c))
    (define/public (get-other-shift-altgr-key-code) other-shift-altgr)
    (define/public (set-other-shift-altgr-key-code c) (set! other-shift-altgr c))
    (define/public (get-other-caps-key-code) other-caps)
    (define/public (set-other-caps-key-code c) (set! other-caps c))
    (define/public (get-control+meta-is-altgr) altgr?)
    (define/public (set-control+meta-is-altgr on?) (set! altgr? on?))))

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

;; ---- the menu bar, as the window shows it (rally-app-menu-bar) ----------------------------------------
;; A menu, or a submenu by its title (menu-registry.rkt's register-submenu!), as an object: get-label, get-items
;; (menu items and #f for a separator). #f when the bar has no such menu now (a scoped menu, Format for a Racket
;; tab), and for a submenu when its entries are empty.
(define test-menu%
  (class object%
    (init-field label make-items)   ; make-items: -> the items as the menu would show them now
    (super-new)
    (define items (make-items))
    (define/public (get-label) label)
    (define/public (get-items) items)
    ;; opening a menu reads its items again, as the host does each time it shows one
    (define/public (on-demand) (set! items (make-items)))))
;; An item: get-label, is-enabled?, is-checked?, and command, which runs it as a click on it would.
(define test-menu-item%
  (class object%
    (init-field label action enabled? checked?)
    (super-new)
    (define/public (get-label) label)
    (define/public (get-plain-label) label)
    (define/public (is-enabled?) enabled?)
    (define/public (is-checked?) checked?)
    (define/public (command . _) (action))))
(define (item-of i)
  (and (menu-command*? i)
       (new test-menu-item% [label (menu-command*-label i)] [action (menu-command*-action i)]
            [enabled? (menu-command*-enabled? i)] [checked? (menu-command*-checked? i)])))

;; Every menu on the bar now, in order.
(define (test-menu-bar)
  (for/list ([m (in-list (menu-bar*-menus (rally-app-menu-bar)))])
    (new test-menu% [label (bar-menu*-label m)] [make-items (lambda () (map item-of (bar-menu*-items m)))])))

(define (menu-for-title title)
  (or (for/first ([m (in-list (menu-bar*-menus (rally-app-menu-bar)))] #:when (equal? (bar-menu*-label m) title))
        (new test-menu% [label title]
             [make-items (lambda ()
                           (define now (for/first ([m (in-list (menu-bar*-menus (rally-app-menu-bar)))]
                                                   #:when (equal? (bar-menu*-label m) title))
                                         m))
                           (if now (map item-of (bar-menu*-items now)) '()))]))
      (for/first ([sm (in-list (submenu-specs))] #:when (equal? (submenu-spec-title sm) title))
        (and (pair? ((submenu-spec-entries sm)))
             (new test-menu% [label title]
                  [make-items (lambda ()
                                (for/list ([e (in-list ((submenu-spec-entries sm)))])
                                  (and (not (eq? e 'separator))
                                       (new test-menu-item% [label (menu-entry-label e)] [action (menu-entry-action e)]
                                            [enabled? (menu-entry-enabled? e)]
                                            [checked? (menu-entry-checked? e)]))))])))))

;; The item that runs the command named `name`, when its menu on the bar has it now, or #f. It follows the
;; command as the bar does each time it is rebuilt: its label (the checked title while on), whether it is lit and
;; whether it is checked are read when asked.
(define command-item%
  (class object%
    (init-field name)
    (super-new)
    (define (c) (find-command name))
    (define/public (get-label)
      (if (and (command-checked (c)) (command-checked-title (c)) (command-checked? (c)))
          (command-checked-title (c))
          (command-title (c))))
    (define/public (get-plain-label) (get-label))
    (define/public (is-enabled?) (command-enabled? (c)))
    (define/public (is-checked?) (command-checked? (c)))
    (define/public (checkable?) (and (command-checked (c)) #t))
    (define/public (command . _) (run-command/safe name))))
(define (menu-item-for name)
  (define c (find-command name))
  (define m (and c (command-menu c) (menu-for-title (command-menu c))))
  (define labels (and c (filter values (list (command-title c) (command-checked-title c)))))
  (and m
       (for/or ([i (in-list (send m get-items))]) (and i (member (send i get-label) labels)))
       (new command-item% [name name])))
;; Whether an item has an on/off state (a command's #:checked): racket/gui's checkable-menu-item%.
(define (checkable-item? i) (and (is-a? i command-item%) (send i checkable?)))

(module test racket/base)
