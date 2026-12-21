#lang racket/base
;; Commands with an on/off state (#333): #:checked makes a checkable menu item whose check is
;; refreshed when the menu opens. Driven through the app's window on Rally's headless host.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class
         "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt"
         "../rackmac/editor.rkt" "../rackmac/toolbar.rkt" "../rackmac/hook.rkt")

(define f (open-test-window!))
(define state #f)
(define-command (checked-probe)
  #:title "Probe Setting" #:menu "View" #:menu-order 29 #:icon "wrap"
  #:checked (lambda () state)
  #:checked-title "Probe Off" #:checked-icon "check"
  (set! state (not state)))

(define (item name) (menu-item-for name))
(define (open-view!) (send (menu-for-title "View") on-demand))

(test-case "a #:checked command is a checkable menu item that follows its state"
  (check-true (checkable-item? (item 'checked-probe)))
  (open-view!)
  (check-false (send (item 'checked-probe) is-checked?))
  (run-command 'checked-probe)
  (open-view!)
  (check-true (send (item 'checked-probe) is-checked?))
  (check-true (command-checked? (find-command 'checked-probe))))

(test-case "commands without #:checked stay plain items"
  (check-false (checkable-item? (item 'zoom-in)))
  (check-false (command-checked? (find-command 'zoom-in))))

(test-case "a failing #:checked thunk reads as off, never breaks the menu"
  (define-command (checked-broken) #:title "Broken Probe" #:menu "View" #:menu-order 29 #:icon "wrap"
    #:checked (lambda () (error "boom")) (void))
  (check-false (command-checked? (find-command 'checked-broken)))
  (open-view!))

(test-case "Word Wrap shows its state"   ; Show Toolbar waits for the toolbar row on Rally (#836)
  (define b (new-buffer! "wrap" #:mode 'text-mode))
  (set-current-buffer! b)
  (open-view!)
  (check-true (send (menu-item-for 'toggle-word-wrap) is-checked?) "notes wrap")
  (run-command 'toggle-word-wrap) (open-view!)
  (check-false (send (menu-item-for 'toggle-word-wrap) is-checked?)))

