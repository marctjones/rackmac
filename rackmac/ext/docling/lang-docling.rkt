#lang racket/base
;; Docling documents as a Language (docs/DOCLING-MODE-DESIGN.md): a JSON file whose first key
;; says `"schema_name": "DoclingDocument"` opens as "Docling Document", shown as the page it
;; describes (docling-view.rkt) and saved as the JSON it is, through its codec (DESIGN.md §1,
;; Shared foundations item 2).
;; The page is edited in place (docling-edit.rkt), in the text engine (F5+F5b): typing, deleting and
;; pasting inside a paragraph's text, saved into the JSON by docs/DOCLING-MODE-DESIGN.md §3's rules. Show Block Labels and Show Page Headers and Footers apply to every
;; open Docling document; they are in the command palette, not the menus, and their settings are in
;; Settings. The paragraph commands (Paragraph Type, Move, layers, lists, Source Page) are in a "Paragraph"
;; menu that frame.rkt shows only while one of them applies, that is, on a Docling page, and in a toolbar
;; group for this Language only (toolbar.rkt `#:mode`), so no other document sees them.
(require racket/class racket/string racket/gui/base (only-in "../../hook.rkt" add-hook!)
         "../../mode.rkt" "../../command.rkt" "../../toolbar.rkt" "model/structure.rkt" "model/model.rkt" "model/check.rkt" "../../editor.rkt" "../../settings.rkt" "../../keymap.rkt" "../../annotations.rkt" "../../headings.rkt" "docling-view.rkt" "docling-edit.rkt" "docling-source-page.rkt" "docling-open.rkt"
         (only-in "../../document-kind.rkt" register-kind-view!)
         (only-in "../../text-engine/structure.rkt" structure-heading)
         (only-in "../../lang-plain-text.rkt" register-engine-language!)
         (only-in "../../backup-restorers.rkt" register-backup-restorer!)
         (only-in "../../inline-format.rkt"))     ; the core's Bold, Italic, Strikethrough, Insert Link, which run `inline-format`
(provide docling-open-source-page docling-shown?)

;; Enter is bound by name, as the Markdown Language binds its list commands, ahead of the global
;; "Newline and Indent".
(define docling-keymap (make-keymap/pairs 'docling-mode (list (cons "Enter" 'docling-enter)
                                                              (cons "Backspace" 'docling-backspace)
                                                              (cons "Shift-Enter" 'docling-line-break)
                                                              (cons "Alt-Up" 'docling-move-up)
                                                              (cons "Alt-Down" 'docling-move-down)
                                                              (cons "Mod-u" 'docling-underline)
                                                              (cons "Mod-Alt-u" 'toggle-docling-source))))

;; The same headings for rackmac/api's buffer-outline (the `outline` local, below): a Docling page is a text
;; tab, but its headings are the model's titles and section headers, which its text does not mark.
(define (docling-outline b)
  (for/list ([h (in-list (docling-headings b))])
    (structure-heading (doc-heading-level h) (doc-heading-start h) (doc-heading-end h) (doc-heading-text h))))

(define-mode docling-mode
  #:label "Docling Document"
  #:kind 'docling
  #:parent 'text-mode
  #:keymap docling-keymap
  #:locals `((inline-format . ,docling-inline-format)
             (outline . ,docling-outline))   ; rackmac/api's buffer-outline (#560): the page's headings
  #:sniff docling-sniff-rx
  #:codec (codec docling-load! docling-save)
  #:on-enable docling-view-enable!
  #:on-disable docling-view-disable!
  #:doc "A Docling document (JSON), shown as the page it describes: its labels, lists, tables, pictures and comments, exactly as the file says. Text is edited in place; only what Docling can say is written back.")
;; A page's view, for the menus (document-kind.rkt's active-view): its JSON, or the page with or without Structure.
(register-kind-view! 'docling (lambda (b) (cond [(docling-source-view? b) 'json]
                                                [(setting-ref 'docling-show-labels) 'structure]
                                                [else 'reading])))

;; Whether a document is a Docling document shown as its page (a .json set to this Language that
;; is not one shows as text). docling/model.rkt's `docling-document?` asks the same of a parsed file.
(define (docling-shown? [b (current-buffer)])
  (and (eq? (send b get-mode) 'docling-mode) (docling-document-of b) (page-document b) #t))
;; The page is an engine document (docling-document.rkt): a tab that leaves this Language for
;; another engine Language keeps it until the other's codec replaces it, and plain text's 'mode-changed
;; hook leaves it alone (lang-plain-text.rkt).
(register-engine-language! 'docling-mode #:kind 'docling)
;; A backup (recovery.rkt) holds the document's JSON (docling-document.rkt's backup-source):
;; put back, it is read as the page again, with the edits it holds, and unsaved.
(register-backup-restorer! 'docling-mode
                           (lambda (b text enc eol caret)
                             (send b local-set! 'encoding enc)
                             (send b local-set! 'eol eol)
                             (docling-load! b (string->bytes/utf-8 text))
                             (define d (page-document b))
                             (when d (send d set-modified #t))))
;; The paragraph the caret is in.
(define (caret-para b) (let-values ([(s e) (page-selection b)]) (position-paragraph b s)))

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
;; Shift-Enter (and Enter in a code block) puts a line break inside the item's text.
(define-command (docling-line-break)
  #:title "Insert Line Break" #:menu "Paragraph" #:menu-order 60
  #:aliases ("line break" "soft return" "new line in paragraph" "docling line break")
  #:help "Break the line here without starting a new paragraph (⇧↩)."
  #:when docling-on-text?
  (docling-insert-break! (current-buffer)))

(define-command (docling-move-up)
  #:title "Move Paragraph Up" #:menu "Paragraph" #:menu-order 30
  #:aliases ("move up" "move block up" "docling move up")
  #:help "Swap the paragraph, with the items under it, with the one before (⌥↑)."
  #:when docling-on-text?
  (docling-move! (current-buffer) -1))
(define-command (docling-move-down)
  #:title "Move Paragraph Down" #:menu "Paragraph" #:menu-order 31 #:aliases ("move down" "move block down" "docling move down")
  #:help "Swap the paragraph, with the items under it, with the one after (⌥↓)."
  #:when docling-on-text?
  (docling-move! (current-buffer) 1))

;; Paragraph Type: one command for each, in the Paragraph menu (a rule after List Item, as the list of types
;; groups body styles and special ones) and behind the toolbar's ¶ button. Each is checked while the
;; paragraph has that type. Titles are the type's name: the palette tells them from Markdown's Heading 1
;; to 3 by the category it shows (the menu: Paragraph, not Format).
(define (type-checked? label level)
  (lambda ()
    (define i (and (docling-on-text?) (docling-caret-info)))
    (and i (equal? (hd-label i) label) (equal? (block-level (hd-block i)) level))))
(define (type-command-name name)
  (string->symbol (string-append "docling-type-" (regexp-replace* #rx" " (string-downcase name) "-"))))
(for ([t (in-list paragraph-types)] [order (in-list '(10 11 12 13 14 15 16 17 18 20 21 22 23 24))])
  (define name (car t))
  (define label (cadr t))
  (define level (caddr t))
  (register-command! (type-command-name name)
                     (lambda () (docling-set-type! (current-buffer) label level))
                     #:title name #:menu "Paragraph" #:menu-order order
                     #:aliases (list (string-downcase name) (string-append "style " (string-downcase name))
                                     (string-append "paragraph type " (string-downcase name)))
                     #:help (format "Make the paragraph a ~a." name)
                     #:when docling-on-text?
                     #:checked (type-checked? label level)))

;; Lists (dl-lists, §3 rule 5): markers are literal text. Enter suggests the next one; these change only
;; what they say they change.
(define (docling-on-list-item?)
  (and (docling-on-text?) (equal? (hd-label (docling-caret-info)) "list_item")))
(define-command (docling-renumber-list)
  #:title "Renumber List" #:menu "Paragraph" #:menu-order 40 #:aliases ("renumber" "number list" "fix list numbers" "docling renumber")
  #:help "Count the numbered items of the list the cursor is in again, in the pattern of its first; other lists and bullets are not touched."
  #:when docling-on-list-item?
  (docling-apply! (current-buffer) renumber-list))
(define-command (docling-list-numbered)
  #:title "Make List Item Numbered" #:menu "Paragraph" #:menu-order 41 #:aliases ("number this item" "numbered item" "docling numbered")
  #:help "Number this list item: the number after the numbered item before it, or 1."
  #:when docling-on-list-item?
  (docling-apply! (current-buffer) list-numbered))
(define-command (docling-list-bulleted)
  #:title "Make List Item Bulleted" #:menu "Paragraph" #:menu-order 42 #:aliases ("bullet this item" "bulleted item" "docling bulleted")
  #:help "Make this list item a bullet, with the bullet the list's other bullets use."
  #:when docling-on-list-item?
  (docling-apply! (current-buffer) list-bulleted))

;; The source page: the page the paragraph came from, with its box (docling-source-page.rkt).
(define-command (docling-show-source-page)
  #:title "Show Source Page" #:menu "Paragraph" #:menu-order 50 #:aliases ("source page" "page image" "provenance" "show page box")
  #:help "Show the page the paragraph at the cursor came from, with its box outlined, in a window that follows the cursor."
  #:when docling-shown?
  (show-source-page!))

;; A picture placeholder on a PDF page opens its source page (docling-view.rkt `picture-clicked!`). A
;; parameter so tests see the request without a window.
(define docling-open-source-page (make-parameter (lambda (b) (show-source-page!))))
(add-hook! 'docling-show-source-page (lambda (b) (set-current-buffer! b) ((docling-open-source-page) b)))

;; Go to Page (§11.3): a document converted from pages is long, and its page numbers are its landmarks.
(define (docling-paged-shown?) (and (docling-shown?) (docling-paged? (current-buffer))))
(define-command (docling-go-to-page [n (ask-number "Page number" #:min 1 #:describe "a page number")])
  #:title "Go to Page…" #:aliases ("go to page" "page number" "jump to page")
  #:help "Move to the first paragraph that came from a page of the source PDF."
  #:when docling-paged-shown?
  (unless (docling-go-to-page! (current-buffer) n)
    (message "No paragraph came from page ~a." n)))

;; Check Conversion (§11.5): marks of likely conversion errors, shown in Structure, each with its fix.
(define (structure-on!)
  (unless (setting-ref 'docling-show-labels)
    (setting-set! 'docling-show-labels #t)
    (for ([b (in-list (all-buffers))] #:when (docling-shown? b)) (docling-set-structure! b #t))))
(define (docling-editable-shown?) (and (docling-shown?) (docling-editable?)))
(define-command (docling-check-conversion)
  #:title "Check Conversion" #:menu "Paragraph" #:menu-order 70
  #:aliases ("check conversion" "conversion errors" "find conversion problems" "review conversion")
  #:help "Mark what the converter probably got wrong (headings read as bold text, paragraphs split at a page break, broken accents, ...) and show the structure; Next Mark and Fix This step through them."
  #:when docling-shown?
  (define b (current-buffer))
  (structure-on!)
  (define marks (docling-compute-marks! b))
  (cond [(null? marks) (message "Check Conversion found nothing to look at.")]
        [else (docling-goto-mark! b 1 #:first? #t)
              (message "Check Conversion: ~a ~a. ~a" (length marks) (if (= 1 (length marks)) "mark" "marks")
                       (mark-note (docling-paragraph-mark b (caret-para b))))]))
(define (marks-shown?) (and (docling-shown?) (pair? (docling-marks (current-buffer)))))
(define (go-mark! dir)
  (define b (current-buffer))
  (define p (docling-goto-mark! b dir))
  (if p
      (message "~a" (mark-note (docling-paragraph-mark b p)))
      (message "No marks left.")))
(define-command (docling-next-mark)
  #:title "Next Mark" #:menu "Paragraph" #:menu-order 71 #:aliases ("next conversion mark" "next problem")
  #:help "Go to the next paragraph Check Conversion marked, and say why."
  #:when marks-shown?
  (go-mark! 1))
(define-command (docling-previous-mark)
  #:title "Previous Mark" #:menu "Paragraph" #:menu-order 72 #:aliases ("previous conversion mark" "previous problem")
  #:help "Go to the previous paragraph Check Conversion marked, and say why."
  #:when marks-shown?
  (go-mark! -1))
(define (on-mark?)
  (and (docling-editable-shown?)
       (let ([b (current-buffer)]) (docling-paragraph-mark b (caret-para b)))
       #t))
(define-command (docling-fix-mark)
  #:title "Fix This" #:menu "Paragraph" #:menu-order 73 #:aliases ("fix conversion mark" "fix this" "accept fix")
  #:help "Make the change Check Conversion suggests for the marked paragraph at the cursor: a paragraph type, a join, composed accents, ..."
  #:when on-mark?
  (docling-fix-mark! (current-buffer)))

(define-command (docling-move-to-furniture)
  #:title "Move to Furniture" #:menu "Paragraph" #:menu-order 32 #:aliases ("page header" "furniture layer" "docling furniture layer")
  #:help "Make the paragraph part of the page furniture (a header, a footer), dimmed and apart from the body."
  #:when docling-on-text?
  (docling-set-layer! (current-buffer) "furniture"))
(define-command (docling-move-to-body)
  #:title "Move to Body" #:menu "Paragraph" #:menu-order 33 #:aliases ("body layer" "docling body layer")
  #:help "Make the paragraph part of the body again."
  #:when docling-on-text?
  (docling-set-layer! (current-buffer) "body"))

;; Bold, Italic, Strikethrough and Insert Link (⌘B, ⌘I, ⌘K) are the Format menu's own commands,
;; which ask the Language how to format (inline-format.rkt runs its `inline-format`). Underline and the two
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

;; the Outline, made again when the page's headings may have changed (docling-view.rkt says when)
(register-headings-provider! 'docling-mode docling-headings #:refresh-on 'docling-headings-changed)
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
  #:title "Show Structure" #:menu "View" #:menu-order 25
  #:aliases ("docling labels" "block labels" "label margin" "structure view" "reading view" "show structure")
  #:help "Name each block of a Docling document (Title, Heading 2, List Item, ...) in a margin left of the text, and show page headers, footers and text found inside pictures; or go back to the Reading view."
  #:when docling-shown?
  #:checked (lambda () (setting-ref 'docling-show-labels))
  (define on? (not (setting-ref 'docling-show-labels)))
  (setting-set! 'docling-show-labels on?)
  (for ([b (in-list (all-buffers))] #:when (docling-shown? b))
    (docling-set-structure! b on?)))

(define-command (toggle-docling-furniture)
  #:title "Show Page Headers and Footers"
  #:aliases ("docling furniture" "page headers" "page footers")
  #:help "Show or hide the page headers and footers of Docling documents in the Reading view (Structure always shows them)."
  #:when docling-shown?
  #:checked (lambda () (setting-ref 'docling-show-furniture))
  (setting-set! 'docling-show-furniture (not (setting-ref 'docling-show-furniture)))
  (rerender-all!))


;; ---- the toolbar -----------------------------------------------------------------------------------
;; A group for Docling pages only (`#:mode 'docling-mode`, as md-toolbar.rkt does for notes): Bold, Italic,
;; Link and Underline, a Paragraph Type popup, the list buttons, Move Up and Down, and at the end the
;; JSON toggle and the source page. Bold, Italic and Link are the Format menu's own commands (they ask the
;; Language how to format, inline-format.rkt).

;; The popup's backing command, as heading-menu is for the Heading button (md-toolbar.rkt): it exists so
;; the button has a title, a hover hint and a #:when to dim by; its items are the Paragraph Type commands.
(define-command (docling-type-menu)
  #:title "Paragraph Type" #:aliases ("paragraph type" "paragraph styles" "docling styles")
  #:help "Choose what kind of paragraph this is: a title, a heading, text, a list item, code and so on."
  #:when docling-on-text?
  (message "Paragraph > Title, Heading 1 to 6, Text and the rest; or the toolbar's ¶ button."))

(add-toolbar-item! 'toggle-bold #:group 'format #:mode 'docling-mode #:edits? #t #:label "B")
(add-toolbar-item! 'toggle-italic #:group 'format #:mode 'docling-mode #:edits? #t #:label "I")
(add-toolbar-item! 'docling-underline #:group 'format #:mode 'docling-mode #:edits? #t #:label "U")
(add-toolbar-item! 'insert-link #:group 'format #:mode 'docling-mode #:edits? #t)
(add-toolbar-item! 'docling-type-menu #:group 'format #:mode 'docling-mode #:edits? #t #:label "¶▾"
                   #:items (for/list ([t (in-list paragraph-types)]) (type-command-name (car t))))
(add-toolbar-item! 'docling-list-bulleted #:group 'format #:mode 'docling-mode #:edits? #t #:label "•")
(add-toolbar-item! 'docling-list-numbered #:group 'format #:mode 'docling-mode #:edits? #t #:label "1.")
;; Move Up, Move Down and Show Source Page are not formatting: they stay in the Paragraph menu, the
;; palette and (Show Source Page) each picture's placeholder, not in the Format group, which matches a
;; note's group in size and order (toolbar audit, 2026-10-20: eleven buttons made the row wider than
;; the window).
;; The two views: Reading or Structure (the gutter), and the page or its JSON. The formatting buttons are
;; #:edits?, so the JSON view (read-only) keeps only these.
(add-toolbar-item! 'toggle-docling-labels #:group 'format #:mode 'docling-mode #:label "¶")
(add-toolbar-item! 'toggle-docling-source #:group 'format #:mode 'docling-mode)
