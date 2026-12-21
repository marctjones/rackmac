#lang racket/base
;; The menu bar's registries (no GUI): which groups of a menu belong to one kind of document, and the
;; submenus a feature adds. A format or a feature registers here; frame.rkt, which draws the bar,
;; reads them (and re-exports the two `register-` forms, so every caller keeps working). They sit
;; in the shell, beside the command registry and the toolbar's, so that a format (docx-format,
;; docx-review) can register a menu group without requiring the window (docs/PLAN-2026-12-18-BEYOND-EMACS.md,
;; SEAMS). Undoable like every registry here: an extension's group or submenu leaves with it.
(require "owner.rkt")
(provide register-menu-scope! menu-scope menu-scope-titles
         register-menu-group-scope! group-applies? group-scope-keys
         register-submenu! (struct-out submenu-spec) submenu-specs
         set-menus-changed-handler! call-with-menus-held menus-held? defer-menus-rebuild!)

;; The window sets this to its menu-bar rebuild; until it does (a test with no window, a format loaded
;; first) a change draws nothing, and the bar is built from the registries when it is made.
(define menus-changed (lambda () (void)))
(define (set-menus-changed-handler! proc) (set! menus-changed proc))

;; Loading or unloading extensions changes the menus once per registration (each command, scope and submenu). The
;; loader holds the menus while it works, and the bar is rebuilt once at the end: on Windows racket/gui never
;; destroys a removed menu (RemoveMenu, not DestroyMenu), so each rebuild leaks every menu's USER handle, and a
;; reload of every built-in (the smoke) reached the process's limit of 10,000 and crashed.
(define hold-depth 0)
(define pending? #f)
(define (menus-held?) (positive? hold-depth))
(define (defer-menus-rebuild!) (set! pending? #t))
(define (call-with-menus-held thunk)
  (dynamic-wind
   (lambda () (set! hold-depth (add1 hold-depth)))
   thunk
   (lambda ()
     (set! hold-depth (sub1 hold-depth))
     (when (and (zero? hold-depth) pending?)
       (set! pending? #f)
       (menus-changed)))))

;; A whole top menu that belongs to a kind of document: on the bar while `applies?` is true, even
;; when every item is dimmed (a read-only note keeps its Format menu), and off it otherwise. A menu
;; with no scope is on the bar while any of its items is usable (Paragraph, an extension's menu).
(define menu-scopes (make-hash))      ; title -> thunk
(define (register-menu-scope! title applies?)
  (define old (hash-ref menu-scopes title #f))
  (hash-set! menu-scopes title applies?)
  (register-undo! 'menu-scope
                  (lambda ()
                    (if old (hash-set! menu-scopes title old) (hash-remove! menu-scopes title))
                    (menus-changed)))
  (menus-changed))
(define (menu-scope title) (hash-ref menu-scopes title #f))   ; its applies? thunk, or #f
(define (menu-scope-titles) (hash-keys menu-scopes))

;; A group inside an always-present menu that belongs to one kind of document (a .docx's Track
;; Changes in Review, say) is hidden, separator included, while `applies?` is false. A group is the
;; tens digit of #:menu-order. Without a scope a group is always there, with its items dimmed or
;; lit by their #:when. Undoable, like every registry here, so an extension's group leaves with it.
(define group-scopes (make-hash))     ; (cons title group) -> thunk
(define (register-menu-group-scope! title group applies?)
  (define key (cons title group))
  (define old (hash-ref group-scopes key #f))
  (hash-set! group-scopes key applies?)
  (register-undo! 'menu-group-scope
                  (lambda ()
                    (if old (hash-set! group-scopes key old) (hash-remove! group-scopes key))
                    (menus-changed)))
  (menus-changed))
(define (group-applies? title group)
  (define applies? (hash-ref group-scopes (cons title group) #f))
  (or (not applies?) (and (applies?) #t)))
;; Every (cons title group) that has a scope.
(define (group-scope-keys) (hash-keys group-scopes))

;; A submenu (File > Open Recent, #275) is a menu item that opens a nested menu% instead of
;; running a command. `populate!` is called with that menu% right before it opens (its own
;; demand-callback, same mechanism as the top-level menus) and is expected to add its
;; items fresh each time -- "rebuilt from the store on demand" -- so it is never built once and
;; left stale. Registered once by the feature that owns it (e.g. rackmac/library/open-recent.rkt)
;; and, like every other registry here, undoable so an extension's own submenu unloads with it.
(struct submenu-spec (title parent order populate! eager?))
(define submenus (make-hash))         ; title -> submenu-spec
(define (submenu-specs) (hash-values submenus))

;; eager?: also fill it when the menu bar is built, so it is never empty when reached without its demand
;; callback (Accessibility, VoiceOver, a script), as View > Editor Theme was. Only for a populate! that is
;; quick and has no side effects: New from Template's seeds the templates folder, so it stays on demand.
(define (register-submenu! title #:menu parent #:menu-order order #:eager? [eager? #f] populate!)
  (define old (hash-ref submenus title #f))
  (hash-set! submenus title (submenu-spec title parent order populate! eager?))
  (register-undo! 'submenu
                  (lambda ()
                    (if old (hash-set! submenus title old) (hash-remove! submenus title))
                    (menus-changed)))
  (menus-changed))
