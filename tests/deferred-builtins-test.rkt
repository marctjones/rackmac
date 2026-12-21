#lang racket/base
;; Load on first use (#618): with deferral on, as at launch, Word, Docling and Publishing stay out of the start-up
;; load; opening one of their files loads that one first; the rest load together afterwards, and then every
;; built-in the person wants is loaded, as without deferral.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/list
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/eval.rkt" defer-builtins! load-builtin-extensions! load-deferred-builtins!
                  ensure-builtin-for-path! loaded-extensions builtins-wanted builtin-extension-names)
         (only-in "../rackmac/editor.rkt" prepare-open!)
         (only-in "../rackmac/owner.rkt" extension-name))

(define deferred '("word" "docling" "publishing"))
(define (loaded-names) (map extension-name (loaded-extensions)))
(define (loaded? n) (and (member n (loaded-names)) #t))

(define f (make-main-frame))

(defer-builtins!)
(void (load-builtin-extensions!))

(test-case "the three wait at start-up, and the others load"
  (for ([n (in-list deferred)]) (check-false (loaded? n) n))
  (check-true (loaded? "library"))
  (check-true (loaded? "markdown")))

(test-case "a file of a waiting built-in loads that one only"
  (check-true (ensure-builtin-for-path! (string->path "/tmp/Brief.DOCX")) "case of the extension does not matter")
  (check-true (loaded? "word"))
  (check-false (loaded? "publishing"))
  (check-false (ensure-builtin-for-path! (string->path "/tmp/Brief.docx")) "already loaded: nothing more to load")
  (check-false (ensure-builtin-for-path! (string->path "/tmp/note.md")) "a file no waiting built-in opens"))

(test-case "opening goes through the same door (open-file!, recovery)"
  (prepare-open! (string->path "/tmp/book.scrbl"))
  (check-true (loaded? "publishing")))

(test-case "after the window is up, the rest load, and nothing the person wants is missing"
  (load-deferred-builtins!)
  (check-true (loaded? "docling"))
  (check-eq? (builtins-wanted) 'all "this test runs with every built-in wanted")
  (check-equal? (remove* (loaded-names) (builtin-extension-names)) '())
  (check-false (ensure-builtin-for-path! (string->path "/tmp/x.json")) "deferral is over"))
