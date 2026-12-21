#lang racket/base
;; Inline formatting, in the core (fast path, Document kinds lane; was md-format.rkt's): Bold, Italic,
;; Strikethrough and Insert Link, with Office's names and keys (⌘B ⌘I ⌘K), and the Format menu's scope.
;; They know no document format. A Language whose documents have inline formatting names a procedure in its
;; `inline-format` local, (document kind) -> void, kind 'strong 'emph 'strike or 'link; these commands run it
;; on the current document. Markdown names md-format.rkt's md-inline-format, a .docx docx-format.rkt's
;; docx-inline-format, a Docling page docling-view.rkt's docling-inline-format. So any one of those features
;; can be left out and the others keep ⌘B.
;;
;; The commands apply while the current document's Language has the local and the document can be edited; the
;; Format menu is on the bar while it has the local, dimmed while the document is read-only, and off it for
;; plain text, code and the start screen (docs/PRODUCT.md, "Menus"). The format's own Format items (Markdown's
;; Inline Code and headings, Word's alignment) are that feature's commands, in the same menu.
(require racket/class "command.rkt" "editor.rkt"
         (only-in "document-kind.rkt" document-open? editable-document?)
         (only-in "menu-registry.rkt" register-menu-scope!))
(provide inline-formatter has-inline-format? inline-formattable?)

;; The current Language's inline formatter, or #f.
(define (inline-formatter [b (current-buffer)]) (send b local-ref 'inline-format #f))
(define (has-inline-format? [b (current-buffer)]) (and (document-open?) (inline-formatter b) #t))
(define (inline-formattable? [b (current-buffer)]) (and (has-inline-format? b) (editable-document?)))
;; The Format menu belongs to documents that have formatting: it stays on the bar, dimmed, while one of
;; them is read-only, and is off it for plain text, code and the start screen (docs/PRODUCT.md, "Menus").
(register-menu-scope! "Format" has-inline-format?)

(define (inline-format! kind)
  (define b (current-buffer))
  (define f (inline-formatter b))
  (when f (f b kind)))

(define-command (toggle-bold)
  #:title "Bold" #:menu "Format" #:menu-order 10 #:keys ("Mod-b")
  #:aliases ("bold" "strong")
  #:help "Make the selection, or the word at the cursor, bold."
  #:when inline-formattable?
  (inline-format! 'strong))

(define-command (toggle-italic)
  #:title "Italic" #:menu "Format" #:menu-order 11 #:keys ("Mod-i")
  #:aliases ("italic" "emphasis")
  #:help "Make the selection, or the word at the cursor, italic."
  #:when inline-formattable?
  (inline-format! 'emph))

(define-command (toggle-strikethrough)
  #:title "Strikethrough" #:menu "Format" #:menu-order 13
  #:aliases ("strikethrough" "strike through" "cross out")
  #:help "Cross out the selection, or the word at the cursor."
  #:when inline-formattable?
  (inline-format! 'strike))

(define-command (insert-link)
  #:title "Insert Link…" #:menu "Format" #:menu-order 20 #:icon "link" #:keys ("Mod-k")
  #:aliases ("insert link" "hyperlink" "link" "edit link")
  #:help "Make the selection a link, asking for its address (in Formatted); on a link, change its address. In Markdown Source, wrap the selection with the cursor in the URL."
  #:when inline-formattable?
  (inline-format! 'link))
