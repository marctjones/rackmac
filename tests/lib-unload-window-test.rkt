#lang racket/base
;; F6 with the window built (Library's move): the sidebar's and the start screen's builders run when a window is made,
;; outside the extension's load, so the hooks they add are taken back by Library's own undo records
;; (sidebar.rkt 'sidebar-hooks, start-screen.rkt 'start-screen-hooks), not by the loader's recording. migration-test's
;; F6 builds no window, so this file does: Library loaded through the loader, a window made, Library unloaded, and the
;; hook count is what the core alone leaves for a window.
;; Loader only (rule 6): no Library module is required here.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class
         "with-builtin-extensions.rkt"
         (only-in "../rackmac/hook.rkt" hook-entry-count)
         (only-in "../rackmac/frame.rkt" make-main-frame))

(define (window!) (send (make-main-frame) reflow-container))

;; Once first, so the core modules Library uses for the first time are in (they are the app's, and stay: rule 2), and a
;; window without Library, so what a window adds by itself is known.
(with-builtin-extensions '(library) (void))
(window!)
(define c0 (hook-entry-count))
(window!)
(define per-window (- (hook-entry-count) c0))

(test-case "unloading Library after a window was built leaves no sidebar or start-screen hook behind"
  (define added-by-library-window #f)
  (with-builtin-extensions '(library)
    (define before (hook-entry-count))
    (window!)
    (set! added-by-library-window (- (hook-entry-count) before per-window)))
  (check-true (> added-by-library-window 0) "the window's sidebar and start screen added Library's hooks")
  (check-equal? (hook-entry-count) (+ c0 per-window per-window) "after unload: the core's, and one window's per window"))
