#lang racket/base
;; The window's bars (frame.rkt's register-bar!; fast path §2 rule 8): a list of rows above and
;; below the document, each built once per window, shown by its owner, in order, and each going
;; alone when unregistered or when the extension that registered it unloads.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/gui/base racket/list
         "../rackmac/frame.rkt" "../rackmac/owner.rkt"
         "../rackmac/ext/find/find-bar.rkt" "../rackmac/ext/session-and-file-changes/external-change.rkt")

(define f (make-main-frame))

(define (rows) (send (main-frame) get-children))   ; the current window's
(define (row-index p) (index-of (rows) p eq?))
(define (body-index) (row-index (main-body)))
(define (test-bar% label) (class horizontal-panel% (super-new) (define/public (name) label)))
(define (builder label) (lambda (parent) (new (test-bar% label) [parent parent] [stretchable-height #f])))

(test-case "Find's bar and the file-change banner are registered, below and above the document"
  (check-not-false (memq 'find (registered-bars)))
  (check-not-false (memq 'file-change (registered-bars)))
  (show-find-bar!)
  (check-true (> (row-index (main-find-bar)) (body-index)) "the find bar is below the document")
  (hide-find-bar!)
  (check-false (row-index (main-find-bar)) "hidden: not a row")
  (check-false (bar-shown? 'find)))

(test-case "two bars registered show in order, and each unregisters alone"
  (register-bar! 'test-one (builder "one") #:where 'above #:order 60)
  (register-bar! 'test-two (builder "two") #:where 'above #:order 70)
  (define one (main-bar 'test-one))
  (define two (main-bar 'test-two))
  (check-false (row-index one) "a new bar starts hidden")
  (set-bar-shown! 'test-two #t)
  (set-bar-shown! 'test-one #t)
  (check-true (< (row-index one) (row-index two) (body-index)) "in order, above the document")
  (unregister-bar! 'test-one)
  (check-false (main-bar 'test-one))
  (check-false (row-index one) "the first is gone")
  (check-eq? (main-bar 'test-two) two "the second stays")
  (check-true (< (row-index two) (body-index)) "and is still shown")
  (unregister-bar! 'test-two)
  (check-false (row-index two))
  (check-false (memq 'test-two (registered-bars))))

(test-case "a bar registered by an extension goes when it unloads; one registered later reaches every window"
  (define f2 (make-main-frame))                 ; a second window, now the current one
  (define ext (make-extension "bars"))
  (parameterize ([current-extension ext])
    (register-bar! 'test-ext (builder "ext") #:where 'below))
  (check-not-false (main-bar 'test-ext) "built in the current window")
  (select-main-frame! f)
  (check-not-false (main-bar 'test-ext) "and in the window that was already open")
  (set-bar-shown! 'test-ext #t)
  (check-true (> (row-index (main-bar 'test-ext)) (body-index)))
  (define p (main-bar 'test-ext))
  (unload-extension! ext)
  (check-false (main-bar 'test-ext))
  (check-false (row-index p))
  (check-false (memq 'test-ext (registered-bars)))
  (check-not-false (main-find-bar) "Find's bar is untouched")
  (close-main-frame! f2))

(test-case "one bar above and one below: a window made after they registered builds both, each in its place"
  (register-bar! 'test-up (builder "up") #:where 'above)
  (register-bar! 'test-down (builder "down") #:where 'below)
  (define f3 (make-main-frame))                 ; made after both registered (built-ins load first)
  (define up (main-bar 'test-up))
  (define down (main-bar 'test-down))
  (check-not-false up)
  (check-not-false down)
  (check-eq? (send up get-parent) f3)
  (set-bar-shown! 'test-up #t)
  (set-bar-shown! 'test-down #t)
  (check-true (< (row-index up) (body-index) (row-index down)) "above, the document, below")
  (unregister-bar! 'test-down)
  (check-false (row-index down))
  (check-true (< (row-index up) (body-index)) "the one above stays")
  (unregister-bar! 'test-up)
  (close-main-frame! f3))
