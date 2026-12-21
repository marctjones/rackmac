#lang racket/base
;; F6 with the window's panes built (Library's move, on Rally since #782): the window asks the side-panel slot
;; (sidebar-slot.rkt) and the start-screen slot (start-slot.rkt) for their panes when it is made, outside the
;; extension's load, so the hooks the sidebar and the start screen add then are taken back by Library's own undo
;; records ('library-sidebar, 'start-screen-view), not by the loader's recording. migration-test's F6 builds no pane,
;; so this file does: Library loaded through the loader, both panes built as rally-app.rkt builds them, Library
;; unloaded, and the hook count is the core's again, with both slots empty.
;; Loader only (rule 6): no Library module is required here.
(require "headless-host.rkt")   ; first: the panes are Rally elements; no racket/gui
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit
         "with-builtin-extensions.rkt"
         (only-in "../rackmac/hook.rkt" hook-entry-count)
         (only-in "../rackmac/sidebar-slot.rkt" sidebar-pane sidebar-registered?)
         (only-in "../rackmac/start-slot.rkt" start-screen-pane start-screen-registered?))

;; What rally-app.rkt's window asks for when it is made.
(define (build-panes!) (values (sidebar-pane) (start-screen-pane)))

;; Once first, so the core modules Library uses for the first time are in (they are the app's, and stay: rule 2).
(with-builtin-extensions '(library) (build-panes!) (void))
(define c0 (hook-entry-count))

(test-case "unloading Library after the window's panes were built leaves no sidebar or start-screen hook behind"
  (define added-by-panes #f)
  (with-builtin-extensions '(library)
    (define before (hook-entry-count))
    (define-values (side start) (build-panes!))
    (check-true (and side start #t) "Library registered a sidebar and a start screen")
    (set! added-by-panes (- (hook-entry-count) before)))
  (check-true (> added-by-panes 0) "the sidebar and the start screen added Library's hooks")
  (check-equal? (hook-entry-count) c0 "after unload: the core's hooks only")
  (check-false (sidebar-registered?) "the side-panel slot is empty again")
  (check-false (start-screen-registered?) "the start-screen slot is empty again"))
