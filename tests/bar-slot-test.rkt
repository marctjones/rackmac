#lang racket/base
;; The window's bars (window-bars.rkt; fast path §2 rule 8): rows above and below the document, each
;; built once per window, shown by its owner, in order, and each going alone when unregistered or
;; when the extension that registered it unloads. GUI-free: a window here is a bars-window, with a
;; plain value as each bar's view.
(require "isolated-home.rkt")   ; first: before any ../rackmac module reads a setting
(require rackunit racket/list "../rackmac/window-bars.rkt" "../rackmac/owner.rkt")

(define (builder label) (lambda () (window-bar label (list 'controller label))))
(define changes 0)
(define (new-window!)
  (define w (make-bars-window #:on-change (lambda () (set! changes (add1 changes)))))
  (set-current-bars-window! w)
  w)
(define (shown w where) (map cdr (bars-window-shown w where)))

(define w1 (new-window!))

(test-case "two bars registered show in order, and each unregisters alone"
  (register-bar! 'test-one (builder "one") #:where 'above #:order 60)
  (register-bar! 'test-two (builder "two") #:where 'above #:order 70)
  (check-equal? (main-bar 'test-one) '(controller "one") "main-bar gives the controller")
  (check-equal? (shown w1 'above) '() "a new bar starts hidden")
  (define before changes)
  (set-bar-shown! 'test-two #t)
  (set-bar-shown! 'test-one #t)
  (check-true (> changes before) "the shell hears each change")
  (check-equal? (shown w1 'above) '("one" "two") "in order")
  (check-true (bar-shown? 'test-one))
  (unregister-bar! 'test-one)
  (check-false (main-bar 'test-one))
  (check-equal? (shown w1 'above) '("two") "the second stays, still shown")
  (unregister-bar! 'test-two)
  (check-equal? (shown w1 'above) '())
  (check-false (memq 'test-two (registered-bars))))

(test-case "a bar registered by an extension goes when it unloads; one registered later reaches every window"
  (define w2 (new-window!))
  (define ext (make-extension "bars"))
  (parameterize ([current-extension ext])
    (register-bar! 'test-ext (builder "ext") #:where 'below))
  (check-not-false (main-bar 'test-ext) "built in the current window")
  (set-current-bars-window! w1)
  (check-not-false (main-bar 'test-ext) "and in the window that was already open")
  (set-bar-shown! 'test-ext #t)
  (check-equal? (shown w1 'below) '("ext"))
  (check-equal? (shown w2 'below) '() "shown in one window only")
  (unload-extension! ext)
  (check-false (main-bar 'test-ext))
  (check-equal? (shown w1 'below) '())
  (check-false (memq 'test-ext (registered-bars)))
  (close-bars-window! w2))

(test-case "one bar above and one below: a window made after they registered builds both"
  (register-bar! 'test-up (builder "up") #:where 'above)
  (register-bar! 'test-down (builder "down") #:where 'below)
  (define w3 (new-window!))
  (set-bar-shown! 'test-up #t)
  (set-bar-shown! 'test-down #t)
  (check-equal? (shown w3 'above) '("up"))
  (check-equal? (shown w3 'below) '("down"))
  (unregister-bar! 'test-down)
  (unregister-bar! 'test-up)
  (close-bars-window! w3)
  (set-current-bars-window! w1))

(test-case "a bar that is not registered cannot be shown; with no window nothing is"
  (set-bar-shown! 'nothing #t)
  (check-false (bar-shown? 'nothing))
  (set-current-bars-window! #f)
  (check-false (main-bar 'test-one))
  (set-current-bars-window! w1))

(test-case "tab notes: the first that has one is the tab's"
  (register-tab-note! (lambda (b) (and (eq? b 'gone) "deleted")))
  (check-equal? (tab-note 'gone) "deleted")
  (check-false (tab-note 'here)))
