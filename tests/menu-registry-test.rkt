#lang racket/base
;; The menu bar's registries (rackmac/menu-registry.rkt): a group's scope, a submenu, undo with an extension, and the
;; window's rebuild handler. frame.rkt re-exports the two `register-` forms, which tests/menu-kinds-test.rkt exercises
;; through the bar itself; this checks the registries with no window.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; first: before any ../rackmac module reads a setting
(require rackunit "../rackmac/menu-registry.rkt" "../rackmac/owner.rkt" )

(define changes 0)
(set-menus-changed-handler! (lambda () (set! changes (add1 changes))))   ; as a window does; frame.rkt's is replaced here

(test-case "a group with no scope applies; a scope decides; each registration asks for a redraw"
  (check-true (group-applies? "Edit" 6))
  (define on? #f)
  (register-menu-group-scope! "Edit" 6 (lambda () on?))
  (check-equal? changes 1)
  (check-false (group-applies? "Edit" 6))
  (set! on? #t)
  (check-true (group-applies? "Edit" 6))
  (check-not-false (member (cons "Edit" 6) (group-scope-keys))))

(test-case "a submenu is registered by title, and an extension's leaves with it"
  (define before changes)
  (define e (make-extension 'seams-test))
  (parameterize ([current-extension e])
    (register-submenu! "Seams Test" #:menu "Edit" #:menu-order 99 #:eager? #t void))
  (define spec (for/first ([s (in-list (submenu-specs))] #:when (equal? (submenu-spec-title s) "Seams Test")) s))
  (check-not-false spec)
  (check-equal? (submenu-spec-parent spec) "Edit")
  (check-equal? (submenu-spec-order spec) 99)
  (check-true (submenu-spec-eager? spec))
  (check-equal? changes (add1 before))
  (unload-extension! e)
  (check-false (for/or ([s (in-list (submenu-specs))]) (equal? (submenu-spec-title s) "Seams Test")))
  (check-equal? changes (+ before 2) "unloading asks for a redraw too"))

(test-case "frame.rkt re-exports the same registrations"
  (check-eq? frame:register-submenu! register-submenu!)
  (check-eq? frame:register-menu-group-scope! register-menu-group-scope!))
