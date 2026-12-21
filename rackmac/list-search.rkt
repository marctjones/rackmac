#lang racket/base
;; Finding in a list that is not a document (docs/TEXT-FIRST-SURFACES-DESIGN.md §4): the Library's
;; lists, the outline, a panel. Copy, Select All, Find and Save act on the list that has the keyboard
;; when one has; Find asks for the words and selects the next row with them, and Find Next and Find
;; Previous step on with the same words. Core (fast path §4): Base's commands (commands.rkt) and
;; Find's (ui/find-bar.rkt, which asks for the words) both use it, so neither requires the other.
(require racket/class "projection.rkt")
(provide projection-in-focus set-focus-reader! search-list! find-in-list!)

;; The list with the keyboard, if any: a thunk -> the focused text projection, else #f. Only the window
;; knows where the keyboard is, so the app installs its reader with set-focus-reader! (gui-host.rkt on
;; racket/gui); until one does, no list has the keyboard. A parameter so tests can stand in for the
;; keyboard focus, which a hidden window never has.
(define focus-reader (lambda () #f))
(define (set-focus-reader! f) (set! focus-reader f))
(define projection-in-focus (make-parameter (lambda () (focus-reader))))

(define list-query #f)

;; Find in list p: the words q become the list's last search, and the next row with them is selected.
;; #f when no row has them.
(define (search-list! p q)
  (set! list-query q)
  (send p projection-find! q 'forward))

;; Find Next/Previous in the focused list with the last words searched there; #f when no list has
;; the keyboard (the find bar handles it).
(define (find-in-list! dir)
  (define p ((projection-in-focus)))
  (and p (is-a? p list-projection<%>)
       (begin (when list-query (send p projection-find! list-query dir)) #t)))
