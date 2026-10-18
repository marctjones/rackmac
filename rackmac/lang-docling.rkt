#lang racket/base
;; Docling documents as a Language (docs/DOCLING-MODE-DESIGN.md): a JSON file whose first key
;; says `"schema_name": "DoclingDocument"` opens as "Docling Document", shown as the page it
;; describes (docling-view.rkt) and saved as the JSON it is, through its codec (DESIGN.md §1,
;; Shared foundations item 2).
;; The page is edited in place (docling-edit.rkt): typing, deleting and pasting inside a paragraph's
;; text, saved into the JSON by docs/DOCLING-MODE-DESIGN.md §3's rules. Show Block Labels and Show Page Headers and Footers apply to every
;; open Docling document; they are in the command palette, not the menus (which show #:when items
;; dimmed in every document, and Docling is a niche), and their settings are in Settings.
(require racket/class
         "mode.rkt" "command.rkt" "editor.rkt" "settings.rkt" "keymap.rkt" "annotations.rkt" "headings.rkt" "docling-view.rkt" "docling-edit.rkt")
(provide docling-shown?)

;; Enter is bound by name, as the Markdown Language binds its list commands, ahead of the global
;; "Newline and Indent".
(define docling-keymap (make-keymap/pairs 'docling-mode (list (cons "Enter" 'docling-enter)
                                                              (cons "Mod-u" 'docling-underline)
                                                              (cons "Mod-Alt-u" 'toggle-docling-source))))

(define-mode docling-mode
  #:label "Docling Document"
  #:parent 'text-mode
  #:keymap docling-keymap
  #:locals `((edit-guard . ,docling-edit-allowed?) (restyle-edit . ,docling-restyle-edit!)
             (inline-format . ,docling-inline-format))
  #:sniff docling-sniff-rx
  #:codec (codec docling-load! docling-save)
  #:highlighter docling-highlight!
  #:on-enable docling-view-enable!
  #:on-disable docling-view-disable!
  #:doc "A Docling document (JSON), shown as the page it describes: its labels, lists, tables, pictures and comments, exactly as the file says. Text is edited in place; only what Docling can say is written back.")

;; Whether a document is a Docling document shown as its page (a .json set to this Language that
;; is not one shows as text). docling/model.rkt's `docling-document?` asks the same of a parsed file.
(define (docling-shown? [b (current-buffer)])
  (and (eq? (send b get-mode) 'docling-mode) (docling-document-of b) #t))

;; A paragraph is one item: Enter does nothing on a Docling page until items can be split. (A page
;; that did not parse is plain text: the command is not enabled there, so the key is the usual one.)
(define-command (docling-enter)
  #:title "New Paragraph"
  #:aliases ("docling enter")
  #:help "Start a new paragraph in a Docling document, once items can be split."
  #:when docling-shown?
  (void))

;; Bold, Italic, Strikethrough and Insert Link (⌘B, ⌘I, ⌘K) are the Format menu's own commands,
;; which ask the Language how to format (md-format.rkt `inline-format`). Underline and the two
;; scripts are Docling's flags with no Markdown counterpart, so they are commands of their own,
;; in the palette (⌘U for underline; the scripts have no key: ⌘= and ⌘⇧= are Zoom).
(define-command (docling-underline)
  #:title "Underline" #:aliases ("underline" "docling underline")
  #:help "Underline the words the selection touches, or the word at the cursor."
  #:when docling-shown?
  (when (docling-shown?) (docling-format! (current-buffer) 'underline)))
(define-command (docling-superscript)
  #:title "Superscript" #:aliases ("superscript" "raise text")
  #:help "Raise the words the selection touches, or the word at the cursor."
  #:when docling-shown?
  (when (docling-shown?) (docling-format! (current-buffer) 'super)))
(define-command (docling-subscript)
  #:title "Subscript" #:aliases ("subscript" "lower text")
  #:help "Lower the words the selection touches, or the word at the cursor."
  #:when docling-shown?
  (when (docling-shown?) (docling-format! (current-buffer) 'sub)))

(register-headings-provider! 'docling-mode docling-headings)          ; the Outline
(register-annotation-provider! 'docling-mode docling-annotation-provider)   ; comments in the shared panel

;; Show JSON (⌥⌘U, as Show Markdown Source is on a note): the editor holds the document's JSON, read-only.
;; Its own command, bound by the Language's keymap, because the Markdown one is titled for Markdown and
;; menu titles are fixed; it is in the palette and has no menu entry.
(define (docling-viewable?)
  (define b (current-buffer))
  (and (eq? (send b get-mode) 'docling-mode) (or (docling-shown? b) (docling-source-view? b))))
(define-command (toggle-docling-source)
  #:title "Show JSON" #:checked-title "Show Page"
  #:aliases ("docling json" "show json" "document json" "show page")
  #:help "Show a Docling document's JSON, read-only, or go back to the page."
  #:when docling-viewable?
  #:checked (lambda () (and (docling-viewable?) (docling-source-view? (current-buffer)) #t))
  (define b (current-buffer))
  (cond [(docling-source-view? b) (docling-show-page! b)]
        [(docling-shown? b) (docling-show-source! b)]))

(define (rerender-all!)
  (for ([b (in-list (all-buffers))] #:when (docling-shown? b))
    (docling-rerender! b)))

(define-command (toggle-docling-labels)
  #:title "Show Block Labels"
  #:aliases ("docling labels" "block labels" "label margin")
  #:help "Show or hide each block's Docling label in the left margin of Docling documents."
  #:when docling-shown?
  #:checked (lambda () (setting-ref 'docling-show-labels))
  (setting-set! 'docling-show-labels (not (setting-ref 'docling-show-labels)))
  (rerender-all!))

(define-command (toggle-docling-furniture)
  #:title "Show Page Headers and Footers"
  #:aliases ("docling furniture" "page headers" "page footers")
  #:help "Show or hide the page headers and footers of Docling documents."
  #:when docling-shown?
  #:checked (lambda () (setting-ref 'docling-show-furniture))
  (setting-set! 'docling-show-furniture (not (setting-ref 'docling-show-furniture)))
  (rerender-all!))

