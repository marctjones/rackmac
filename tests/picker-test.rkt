#lang racket/base
;; Drives the real picker, a Rally window (picker-driver.rkt): type a query, press Enter, check the
;; result. A watchdog closes the picker so a regression fails instead of hanging.
(require "headless-host.rkt")   ; first: the picker is a Rally window, on the headless host
(require "no-front.rkt")   ; then: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class "../rackmac/picker.rkt" "picker-driver.rkt")

(define items '(("Save" "⌘S" save) ("Save As…" "⇧⌘S" save-as) ("Select All" "⌘A" select-all) ("Undo" "⌘Z" undo)))

(define (run-pick script) (run-picker (lambda () (pick "Test" items #:detail-heading "Shortcut")) script))

(test-case "typing filters, Enter chooses the top match"
  (check-equal?
   (run-pick (lambda (s)
               (send s type! "sela")
               (check-equal? (send s get-row-count) 1 "only Select All matches")
               (send s key! 'enter)))
   'select-all))

(test-case "Down moves the selection"
  (check-equal?
   (run-pick (lambda (s)
               (send s key! 'down)
               (send s key! 'enter)))
   'save-as))

(test-case "Escape cancels"
  (check-false (run-pick (lambda (s) (send s key! 'escape)))))

(test-case "no match then Enter returns #f"
  (check-false
   (run-pick (lambda (s)
               (send s type! "zzzz")
               (send s key! 'enter)))))

(test-case "no picker is open once pick returns"
  (run-pick (lambda (s) (send s key! 'escape)))
  (check-false (current-picker)))

(test-case "the picker shows no menu bar, also where Rally draws one (#808)"
  (define rally-root (dynamic-require "../rally/root.rkt" 'root-element))
  (define bar-frame? (dynamic-require "../rally/elements/menu-strip.rkt" 'menu-bar-frame?))
  (check-false
   (run-pick (lambda (s)
               (check-false (bar-frame? (rally-root (send s get-root))) "the tree is the picker's own")
               (send s key! 'escape)))))
