#lang racket/base
;; The window's three single slots (fast path rule 8): the sidebar's builder, the start screen's builder and
;; the file-drop handler (frame.rkt). Each holds one value; one an extension fills while it loads goes back to
;; what it was when the extension unloads (owner.rkt), unless something replaced it since. The Library fills
;; all three (library/sidebar.rkt, start-screen.rkt, drop-link.rkt).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/list
         "../rackmac/frame.rkt" (submod "../rackmac/frame.rkt" for-test) "../rackmac/owner.rkt")

(define setters (list register-sidebar! register-start-screen! set-file-drop-handler!))
(define names '("sidebar" "start screen" "file drop"))

(define (slot i) (list-ref (slot-values) i))

(for ([fill! (in-list setters)] [i (in-naturals)] [name (in-list names)])
  (test-case (format "the ~a slot: an extension's value goes on unload, and the earlier one comes back" name)
    (define base (lambda _ 'base))
    (define mine (lambda _ 'mine))
    (fill! base)                                    ; no extension loading: nothing to undo
    (check-eq? (slot i) base)
    (define ext (make-extension (format "slot-~a" i)))
    (parameterize ([current-extension ext]) (fill! mine))
    (check-eq? (slot i) mine)
    (check-equal? (apply + (hash-values (extension-counts ext))) 1 "one undo recorded")
    (unload-extension! ext)
    (check-eq? (slot i) base "back to what it held before"))

  (test-case (format "the ~a slot: unloading leaves a value registered after the extension's" name)
    (define mine (lambda _ 'mine))
    (define later (lambda _ 'later))
    (define ext (make-extension (format "slot-later-~a" i)))
    (parameterize ([current-extension ext]) (fill! mine))
    (fill! later)                                   ; e.g. a reload's fresh registration
    (unload-extension! ext)
    (check-eq? (slot i) later "not wiped, not put back to the extension's")))
