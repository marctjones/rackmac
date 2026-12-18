#lang racket/base
;; Built-in modes. Every one uses the same public define-mode that user code gets.
;; The Languages that hold a codec are defined with it, in the text engine's modules (wave 3, R):
;; text-mode, the root, in lang-plain-text.rkt; markdown-mode in lang-markdown-engine.rkt; prog-mode,
;; the parent of the code Languages, in lang-code-engine.rkt. Here: their keys, and Racket.
(require "mode.rkt" "keymap.rkt")
(provide code-keymap markdown-key-pairs)

;; run-code-only (#288): Run Selection/Run Document (rackmac/commands.rkt, bound here via
;; #:key-keymap) live only for prog-mode and its children -- ⌘Return does nothing in a note
;; because it is simply unbound there, not merely disabled. prog-mode's keymap.
(define code-keymap (make-keymap 'code))

(define-mode racket-mode
  #:label "Racket"
  #:parent 'prog-mode
  #:files '("*.rkt" "*.rktl" "*.ss")             ; *.scrbl is Scribble's (lang-scribble.rkt)
  #:locals '((comment-start . ";"))
  #:doc "Racket source: syntax coloring and ; comments.")


;; Enter/Tab/Shift-Tab in a list (#337, md-lists.rkt), Enter/Tab/Shift-Tab in a pipe table (#343,
;; #414, md-tables.rkt), and Promote/Demote heading and Move Section Up/Down on a heading line
;; (#299, outline-structure.rkt), are bound ahead of the global keymap's plain "Enter"/"Tab"/
;; "Shift-Tab", "Outdent/Indent Lines" and "Move Line Up/Down" commands, by NAME: a keymap only
;; ever stores command symbols (keymap.rkt), so this module never has to require md-lists.rkt,
;; md-tables.rkt or outline-structure.rkt (which would cycle back through editor.rkt -- see
;; md-view.rkt's note on why it avoids the same thing). md-tables.rkt's table-tab/table-shift-tab/
;; table-enter take "Tab"/"Shift-Tab"/"Enter" here instead of md-lists.rkt's own markdown-indent/
;; markdown-outdent/markdown-enter, and fall through BY NAME to those exactly when the caret is
;; not inside a pipe table, so list behavior is unchanged.
;; markdown-mode's keymap (lang-markdown-engine.rkt).
(define markdown-key-pairs
  (list (cons "Enter" 'table-enter)
        (cons "Tab" 'table-tab)
        (cons "Shift-Tab" 'table-shift-tab)
        (cons "Mod-[" 'promote-heading)
        (cons "Mod-]" 'demote-heading)
        (cons "Alt-Up" 'move-section-up)
        (cons "Alt-Down" 'move-section-down)))
