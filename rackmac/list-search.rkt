#lang racket/base
;; Finding in a list that is not a document (docs/TEXT-FIRST-SURFACES-DESIGN.md §4): the Library's
;; lists, the outline, a panel. Copy, Select All, Find and Save act on the list that has the keyboard
;; when one has; Find asks for the words and selects the next row with them, and Find Next and Find
;; Previous step on with the same words. Core (fast path §4): Base's commands (commands.rkt) and
;; Find's (ui/find-bar.rkt, which asks for the words) both use it, so neither requires the other.
(require racket/class racket/gui/base "projection.rkt")
(provide projection-in-focus search-list! find-in-list!)

;; The list with the keyboard, if any: the focused control when it is a text projection, else #f. A
;; parameter so tests can stand in for the keyboard focus, which a hidden window never has.
(define (focused-projection)
  (define w (get-top-level-focus-window))
  (define o (and w (send w get-focus-object)))
  (and o (is-a? o text-projection<%>) o))
(define projection-in-focus (make-parameter focused-projection))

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
