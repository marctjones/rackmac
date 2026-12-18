#lang racket/base
;; Two main windows (frame.rkt): each keeps its own view of a document, so both can show the same tab;
;; the window last brought forward (select-main-frame!, which a window's activation runs) is the one the
;; main-* accessors answer for; closing a window (close-main-frame!) releases its views and leaves the
;; other working; closing a tab releases its views in every window. A document that keeps one view only
;; (a table) moves it to the window that shows it. Nothing leaks: a released view no longer follows the
;; document, and no window's panel keeps it. Both windows are built but never shown.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/class racket/gui/base racket/file
         "../rackmac/commands.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt"
         (only-in "../rackmac/buffer-api.rkt" insert-text)
         (only-in "../rackmac/buffer-caret.rkt" buffer-text)
         (only-in "../rackmac/document-view.rkt" buffer-document)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))
(require (only-in "../rackmac/lang-engines.rkt") (only-in "../rackmac/lang-table.rkt"))

(define (note text)
  (define b (new-buffer! "w.md" #:mode 'markdown-mode))
  (insert-text text b)
  (set-current-buffer! b)
  b)
(define (views-of b) (send (engine-document-of b) get-views))
(define (holds? panel v) (and (memq v (send panel get-children)) #t))

(test-case "two windows showing one tab each have their own view; closing one leaves the other"
  (define f1 (make-main-frame))
  (define b (note "one two three"))
  (define v1 (main-document-view))
  (define tabs1 (main-tabs))
  (check-true (holds? tabs1 v1))
  (define f2 (make-main-frame))
  (check-eq? (main-frame) f2)
  (define v2 (main-document-view))
  (define tabs2 (main-tabs))
  (check-not-eq? v2 v1 "the second window makes its own view")
  (check-true (holds? tabs2 v2))
  (check-true (holds? tabs1 v1) "the first window keeps its own")
  (check-equal? (length (views-of b)) 2)
  ;; back to the first window: its view, not a new one
  (select-main-frame! f1)
  (check-eq? (main-frame) f1)
  (check-eq? (main-document-view) v1)
  (check-equal? (length (views-of b)) 2)
  ;; close the first: the second works on, with its view
  (close-main-frame! f1)
  (check-eq? (main-frame) f2)
  (check-eq? (main-document-view) v2)
  (check-equal? (views-of b) (list v2) "the closed window's view is released")
  (check-false (holds? tabs1 v1))
  (insert-text " four" b)
  (check-equal? (buffer-text b) "one two three four")
  (check-eq? (send (engine-document-of b) current-view) v2)
  ;; the tab closes: its last view goes too
  (kill-buffer! b)
  (check-equal? (views-of b) '())
  (check-false (holds? tabs2 v2))
  (close-main-frame! f2))

(test-case "a tab closed while two windows show it releases both views"
  (define f1 (make-main-frame))
  (define b (note "alpha"))
  (define v1 (main-document-view))
  (define tabs1 (main-tabs))
  (define f2 (make-main-frame))
  (define v2 (main-document-view))
  (define tabs2 (main-tabs))
  (check-equal? (length (views-of b)) 2)
  (kill-buffer! b)
  (check-equal? (views-of b) '())
  (check-false (holds? tabs1 v1))
  (check-false (holds? tabs2 v2))
  (close-main-frame! f2)
  (check-eq? (main-frame) f1)
  (close-main-frame! f1))

(test-case "a document with one view (a table) moves it to the window that shows it"
  (define f1 (make-main-frame))
  (define csv (make-temporary-file "rackmac-windows~a.csv"))
  (display-to-file "name,amount\nSmith,10\nJones,20\n" csv #:exists 'truncate)
  (define b (open-file! csv))
  (set-current-buffer! b)
  (define doc (buffer-document b))
  (check-false (object-method-arity-includes? doc 'release-one-view! 1) "a table document keeps one view")
  (define v1 (main-document-view))
  (define tabs1 (main-tabs))
  (check-true (holds? tabs1 v1))
  (define f2 (make-main-frame))
  (define v2 (main-document-view))
  (check-not-eq? v2 v1)
  (check-eq? (send doc current-view) v2)
  (check-false (holds? tabs1 v1) "the first window no longer holds the moved view")
  (select-main-frame! f1)
  (define v3 (main-document-view))
  (check-eq? (send doc current-view) v3 "shown again in the first window, it moves back")
  (check-true (holds? tabs1 v3))
  (close-main-frame! f1)
  (check-eq? (main-frame) f2)
  (check-eq? (main-document-view) (send doc current-view) "the second window shows it again")
  (kill-buffer! b)
  (close-main-frame! f2))
