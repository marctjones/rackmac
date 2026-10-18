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
         "mode.rkt" "command.rkt" "docling/structure.rkt" "docling/model.rkt" "editor.rkt" "settings.rkt" "keymap.rkt" "annotations.rkt" "headings.rkt" "docling-view.rkt" "docling-edit.rkt" "docling-source-page.rkt" "docling-open.rkt")
(provide docling-shown?)

;; Enter is bound by name, as the Markdown Language binds its list commands, ahead of the global
;; "Newline and Indent".
(define docling-keymap (make-keymap/pairs 'docling-mode (list (cons "Enter" 'docling-enter)
                                                              (cons "Backspace" 'docling-backspace)
                                                              (cons "Alt-Up" 'docling-move-up)
                                                              (cons "Alt-Down" 'docling-move-down)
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

;; Enter splits the paragraph at the caret into two items of the same label (docling/structure.rkt).
;; (A page that did not parse is plain text: the command is not enabled there, so the key is the
;; usual one.)
(define-command (docling-enter)
  #:title "New Paragraph"
  #:aliases ("docling enter" "split paragraph")
  #:help "Split the paragraph at the cursor into two items of the same kind."
  #:when docling-shown?
  (docling-split! (current-buffer)))

;; Backspace at the start of a paragraph joins it to the one before when their kinds allow it, or
;; moves the cursor there; anywhere else it is the usual Backspace (the command is not enabled).
(define (docling-at-start?) (and (docling-shown?) (docling-at-paragraph-start? (current-buffer))))
(define-command (docling-backspace)
  #:title "Join with Previous Paragraph"
  #:aliases ("docling backspace" "merge paragraph" "join paragraphs")
  #:help "At the start of a paragraph: join it to the one before when both are the same kind of text."
  #:when docling-at-start?
  (docling-merge-back! (current-buffer)))

;; Move Up and Down (⌥↑ ⌥↓) swap the paragraph, with what is under it, with the one before or after.
(define (docling-on-text?)
  (and (docling-shown?) (docling-editable?)
       (let ([i (docling-caret-info)]) (and i (eq? (hd-kind i) 'text)))))
(define-command (docling-move-up)
  #:title "Move Paragraph Up" #:aliases ("move up" "move block up" "docling move up")
  #:help "Swap the paragraph, with the items under it, with the one before."
  #:when docling-on-text?
  (docling-move! (current-buffer) -1))
(define-command (docling-move-down)
  #:title "Move Paragraph Down" #:aliases ("move down" "move block down" "docling move down")
  #:help "Swap the paragraph, with the items under it, with the one after."
  #:when docling-on-text?
  (docling-move! (current-buffer) 1))

;; Paragraph Type: one command for each, in the palette (the Format menu is shared with every
;; Language, and shows #:when items dimmed). Each is checked while the paragraph has that type.
(define (type-checked? label level)
  (lambda ()
    (define i (and (docling-on-text?) (docling-caret-info)))
    (and i (equal? (hd-label i) label) (equal? (block-level (hd-block i)) level))))
(for ([t (in-list paragraph-types)])
  (define name (car t))
  (define label (cadr t))
  (define level (caddr t))
  (register-command! (string->symbol (string-append "docling-type-" (regexp-replace* #rx" " (string-downcase name) "-")))
                     (lambda () (docling-set-type! (current-buffer) label level))
                     #:title (string-append "Paragraph Type: " name)
                     #:aliases (list (string-downcase name) (string-append "style " (string-downcase name)))
                     #:help (format "Make the paragraph a ~a." name)
                     #:when docling-on-text?
                     #:checked (type-checked? label level)))

;; Lists (dl-lists, §3 rule 5): markers are literal text. Enter suggests the next one; these change only
;; what they say they change.
(define (docling-on-list-item?)
  (and (docling-on-text?) (equal? (hd-label (docling-caret-info)) "list_item")))
(define-command (docling-renumber-list)
  #:title "Renumber List" #:aliases ("renumber" "number list" "fix list numbers" "docling renumber")
  #:help "Count the numbered items of the list the cursor is in again, in the pattern of its first; other lists and bullets are not touched."
  #:when docling-on-list-item?
  (docling-apply! (current-buffer) renumber-list))
(define-command (docling-list-numbered)
  #:title "Make List Item Numbered" #:aliases ("number this item" "numbered item" "docling numbered")
  #:help "Number this list item: the number after the numbered item before it, or 1."
  #:when docling-on-list-item?
  (docling-apply! (current-buffer) list-numbered))
(define-command (docling-list-bulleted)
  #:title "Make List Item Bulleted" #:aliases ("bullet this item" "bulleted item" "docling bulleted")
  #:help "Make this list item a bullet, with the bullet the list's other bullets use."
  #:when docling-on-list-item?
  (docling-apply! (current-buffer) list-bulleted))

;; The source page: the page the paragraph came from, with its box (docling-source-page.rkt).
(define-command (docling-show-source-page)
  #:title "Show Source Page" #:aliases ("source page" "page image" "provenance" "show page box")
  #:help "Show the page the paragraph at the cursor came from, with its box outlined, in a window that follows the cursor."
  #:when docling-shown?
  (show-source-page!))

(define-command (docling-move-to-furniture)
  #:title "Move to Furniture" #:aliases ("page header" "furniture layer" "docling furniture layer")
  #:help "Make the paragraph part of the page furniture (a header, a footer), dimmed and apart from the body."
  #:when docling-on-text?
  (docling-set-layer! (current-buffer) "furniture"))
(define-command (docling-move-to-body)
  #:title "Move to Body" #:aliases ("body layer" "docling body layer")
  #:help "Make the paragraph part of the body again."
  #:when docling-on-text?
  (docling-set-layer! (current-buffer) "body"))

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

