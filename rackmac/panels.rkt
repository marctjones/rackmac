#lang racket/base
;; Which panels are shown (DESIGN.md §1, Shared foundations item 6; docs/TEXT-FIRST-SURFACES-DESIGN.md
;; §6): a panel registered with #:place 'right shows in the window's right-hand slot once something
;; asks for it (its own View command, usually), and the slot is shown exactly while at least one of
;; its panels is; one registered with #:place 'dialog opens in a dialog of its own
;; (show-panel-dialog!). This module keeps that state and no window: the window shell draws it, and
;; installs itself with set-panel-shell! (none does yet on Rally: rackmac#774), so the API and the
;; extensions that show panels never load a window system.
(require racket/contract/base racket/list "panel.rkt")
(provide
 (contract-out
  [panel-shown? (-> symbol? boolean?)]
  [set-panel-shown! (-> symbol? any/c void?)]
  [shown-panel-names (-> (listof symbol?))]
  [panel-view-for (-> symbol? any/c)]
  [show-panel-dialog! (-> symbol? any)]
  [make-panel-view (-> any/c panel? any/c)]   ; #f with no shell that draws panels
  [set-panel-shell! (->* ()
                         (#:rebuild (-> any)
                          #:view-for (-> symbol? any/c)
                          #:show-dialog (-> symbol? any)
                          #:sidebar-drawn? (-> symbol? boolean?)
                          #:make-view (-> any/c panel? any/c))
                         void?)]))

;; What the window shell does with the state. With none installed (no window yet, or a test with
;; none, and the Rally window until rackmac#774), nothing is drawn: no panel has a view (make-panel-view
;; answers #f, and a document with a described view shows that it does not open here), and a dialog panel
;; cannot open.
(define shell-rebuild void)
(define shell-view-for (lambda (name) #f))
(define shell-show-dialog
  (lambda (name) (raise-arguments-error 'show-panel-dialog! "no window shell is installed" "panel" name)))
(define shell-sidebar-drawn? (lambda (name) #f))
(define shell-make-view (lambda (parent p) #f))
(define (set-panel-shell! #:rebuild [rebuild shell-rebuild] #:view-for [view-for shell-view-for]
                          #:show-dialog [show-dialog shell-show-dialog]
                          #:sidebar-drawn? [sidebar-drawn? shell-sidebar-drawn?]
                          #:make-view [make-view shell-make-view])
  (set! shell-make-view make-view)
  (set! shell-rebuild rebuild)
  (set! shell-view-for view-for)
  (set! shell-show-dialog show-dialog)
  (set! shell-sidebar-drawn? sidebar-drawn?))

(define shown '())          ; names of the panels asked for, in the order asked

;; A 'sidebar panel is shown only while the shell draws it: a section the Library sidebar hosts is
;; not such a view, so it never says it is shown (a View command's tick) yet: PLATFORM-DESIGN §3,
;; G2, still open.
(define (panel-shown? name)
  (define p (find-panel name))
  (and (memq name shown) p
       (or (not (eq? (panel-place p) 'sidebar)) (shell-sidebar-drawn? name))
       #t))
(define (shown-panel-names) (filter find-panel shown))

;; The shell's view of a shown panel (its rows, selection), or #f.
(define (panel-view-for name) (shell-view-for name))

(define (set-panel-shown! name on?)
  (set! shown (if on? (if (memq name shown) shown (append shown (list name))) (remq name shown)))
  (shell-rebuild)
  (void))

;; A view of panel p drawn in parent, a container of the shell's (a basic-document%'s view goes where
;; the editor goes): an object with refresh!, get-list, focus and dispose!.
(define (make-panel-view parent p) (shell-make-view parent p))

;; Shows a 'dialog panel until the person closes it.
(define (show-panel-dialog! name) (shell-show-dialog name))
