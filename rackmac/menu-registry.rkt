#lang racket/base
;; The menu bar's registries (no GUI): which groups of a menu belong to one kind of document, and the
;; submenus a feature adds. A format or a feature registers here; rally-app.rkt, which draws the bar,
;; reads them. They sit
;; in the shell, beside the command registry and the toolbar's, so that a format (docx-format,
;; docx-review) can register a menu group without requiring the window (docs/PLAN-2026-12-18-BEYOND-EMACS.md,
;; SEAMS). Undoable like every registry here: an extension's group or submenu leaves with it.
(require racket/contract/base "owner.rkt"
         (only-in "command.rkt" find-command command-title command-checked command-checked-title
                  command-checked? command-enabled? run-command/safe))
(provide register-menu-scope! menu-scope menu-scope-titles
         register-menu-group-scope! group-applies? group-scope-keys
         register-submenu! (struct-out submenu-spec) submenu-specs
         (contract-out
          [menu-entry (->* (string? (-> any)) (#:enabled? any/c #:checked? any/c) menu-entry?)]
          [menu-entry? (-> any/c boolean?)]
          [menu-entry-label (-> menu-entry? string?)]
          [menu-entry-action (-> menu-entry? (-> any))]
          [menu-entry-enabled? (-> menu-entry? boolean?)]
          [menu-entry-checked? (-> menu-entry? boolean?)]
          [command-menu-entry (-> symbol? (or/c #f menu-entry?))]
          [menu-entries/c contract?])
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

;; One row of a submenu, as data: whatever draws the menu bar (rally-app.rkt) makes the item. checked? is
;; #t for a check item that is on; the label carries no shortcut (the bar shows it from the keymap).
(struct menu-entry* (label action enabled? checked?))
(define (menu-entry label action #:enabled? [enabled? #t] #:checked? [checked? #f])
  (menu-entry* label action (and enabled? #t) (and checked? #t)))
(define (menu-entry? v) (menu-entry*? v))
(define menu-entry-label menu-entry*-label)
(define menu-entry-action menu-entry*-action)
(define menu-entry-enabled? menu-entry*-enabled?)
(define menu-entry-checked? menu-entry*-checked?)
;; What a submenu's entries thunk returns: entries, with 'separator between groups.
(define menu-entries/c (listof (or/c menu-entry? 'separator)))

;; A command as a submenu row: its title (the checked title while it is on), run through
;; run-command/safe; #f when no command has that name (an extension that is not loaded).
(define (command-menu-entry name)
  (define c (find-command name))
  (and c
       (let ([on? (and (command-checked c) (command-checked? c))])
         (menu-entry (if (and on? (command-checked-title c)) (command-checked-title c) (command-title c))
                     (lambda () (run-command/safe name))
                     #:enabled? (command-enabled? c)
                     #:checked? on?))))

;; A submenu (File > Open Recent, #275) is a menu item that opens a nested menu instead of running a
;; command. `entries` (a thunk answering menu-entries/c) is called each time the bar is built, so it is
;; never stale. Registered once by the feature that owns it and, like every other registry here,
;; undoable so an extension's own submenu unloads with it.
(struct submenu-spec (title parent order entries eager?))
(define submenus (make-hash))         ; title -> submenu-spec
(define (submenu-specs) (hash-values submenus))

;; eager?: its entries are quick and have no side effects, so the bar may ask for them whenever it is
;; built. Rally's menu bar has no submenus yet (rally#79): until it does, the app shows an eager
;; submenu's entries as a group of their parent menu, and a submenu that is not eager (New from
;; Template seeds the templates folder) only through its commands in the palette (rackmac#820).
(define (register-submenu! title #:menu parent #:menu-order order #:eager? [eager? #f] entries)
  (define old (hash-ref submenus title #f))
  (hash-set! submenus title (submenu-spec title parent order entries eager?))
  (register-undo! 'submenu
                  (lambda ()
                    (if old (hash-set! submenus title old) (hash-remove! submenus title))
                    (menus-changed)))
  (menus-changed))
