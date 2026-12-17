#lang racket/base
;; The one patch library (rackmac/patch.rkt; DESIGN.md §1, Shared foundations item 5): the same
;; `edit` the Markdown library makes, normalization (sorting, merging, dropping no-ops, refusing
;; overlap), the new string, positions carried across a patch, and a patch on a document as one
;; undo step.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class
         "../rackmac/patch.rkt" (prefix-in md: "../rackmac/markdown-lib.rkt") "../rackmac/editor.rkt"
         (only-in "../rackmac/buffer-api.rkt" text-engine-buffer?)
         (only-in "../rackmac/buffer-caret.rkt" buffer-text text-model-document))

(test-case "an edit is the Markdown library's edit"
  (check-true (md:edit? (edit 0 1 "x")))
  (check-true (edit? (md:edit 0 1 "x"))))

(test-case "normalize: sorted, insertions at one point merged, no-ops dropped, overlap refused"
  (define text "hello world")
  (check-equal? (normalize-edits text (list (edit 6 11 "there") (edit 0 5 "hi")))
                (list (edit 0 5 "hi") (edit 6 11 "there")))
  (check-equal? (normalize-edits text (list (edit 5 5 ",") (edit 5 5 " and")))
                (list (edit 5 5 ", and")))
  (check-equal? (normalize-edits text (list (edit 0 5 "hello"))) '() "setting text to itself writes nothing")
  (check-exn exn:fail? (lambda () (normalize-edits text (list (edit 0 5 "a") (edit 3 8 "b"))))))

(test-case "apply-edits and map-position"
  (define es (normalize-edits "hello world" (list (edit 0 5 "hi") (edit 11 11 "!"))))
  (check-equal? (apply-edits "hello world" es) "hi world!")
  (check-equal? (map-position es 6) 3)
  (check-equal? (map-position es 11 'before) 8)
  (check-equal? (map-position es 11 'after) 9))

(test-case "a patch on a document is one undo step, in the engine's document (G2)"
  (define b (new-buffer! "patch" #:shown? #f #:text "hello world"))
  (check-true (text-engine-buffer? b) "a tab the app makes is an engine tab")
  (check-true (apply-edits! b (normalize-edits "hello world" (list (edit 0 5 "hi") (edit 6 11 "there")))))
  (check-equal? (buffer-text b) "hi there" "into the document, not the tab's empty text%")
  (check-true (send b is-modified?))
  (send (text-model-document b) undo)
  (check-equal? (buffer-text b) "hello world" "one undo takes the whole patch back"))

(test-case "a document that refuses edits gets none of the patch"
  (define b (new-buffer! "patch-ro" #:shown? #f #:text "hello world"))
  (send b set-read-only! "Read-only for the test.")
  (check-false (apply-edits! b (list (edit 0 5 "hi"))))
  (check-equal? (buffer-text b) "hello world"))
