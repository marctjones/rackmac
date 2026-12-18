#lang racket/base
;; Formatting commands for Word documents (docs/RICH-DOCUMENTS-DESIGN.md §3.3 rule 6, rd-surface-edit
;; #449), with Office's names and keys: Bold ⌘B, Italic ⌘I, Underline ⌘U, Strikethrough, Insert Link ⌘K,
;; alignment ⌘L ⌘E ⌘R ⌘J, Increase and Decrease Indent ⌘] ⌘[, line spacing, space before and after,
;; bulleted and numbered lists, and the styles the document defines. Each is a core operation on the
;; document (rackmac-docx/format.rkt), so it is one undo step and, with Track Changes on, a recorded
;; formatting change (§3.3 rule 6).
;;
;; - Bold, Italic, Strikethrough and Insert Link are the notes' own commands (md-format.rkt), which ask
;;   the Language's `inline-format` local; that is how a .docx and a Docling page share ⌘B, ⌘I and ⌘K. So
;;   those keys, the Format menu's items and the buttons need no second command.
;; - With nothing selected a character command applies to the word at the caret, as in notes (typing
;;   "pending" formatting at a bare caret is not built); a paragraph command applies to the paragraph.
;; - ⌘L (Select Line), ⌘] and ⌘[ (the code editor's Indent and Outdent) are taken by other commands in
;;   the registry, so a .docx binds them in its own keymap (lang-docx.rkt): Align Left, Increase and
;;   Decrease Indent. They are not in the shortcut table; ⌘E, ⌘R, ⌘J and ⌘U are.
;; - The Format menu's Markdown groups (headings, lists, Mark Done, table rows) are hidden on a .docx;
;;   this module's groups (70 and up) are hidden everywhere else.
(require racket/class racket/list racket/string racket/gui/base
         "command.rkt" "editor.rkt" "toolbar.rkt" "menu-registry.rkt" "keymap.rkt"
         (only-in "document-kind.rkt" docx-document?)
         "docx-document.rkt"
         (only-in "md-format.rkt")       ; Bold, Italic, Strikethrough and Insert Link, which a .docx shares (inline-format)
         (only-in "docx-lib.rkt" selection-format paragraph-state toggle-run-format set-alignment change-indent
                  set-line-spacing toggle-space style-id-for set-paragraph-style
                  toggle-list set-hyperlink hyperlink-at para-state-list-kind))
(provide docx-keymap docx-inline-format docx-link-prompt docx-selection-range)

;; The keys only a .docx takes (see the header); lang-docx.rkt makes this the mode's keymap.
(define docx-keymap (make-keymap 'docx-mode))

(define (the-docx) (and (docx-document?) (docx-document-of (current-buffer))))
(define (editing? [d (the-docx)]) (and d (not (send d typing-refusal)) #t))
(define (docx-editing?) (editing?))

;; ---- the selection as a range -------------------------------------------------------------------

(define (word-char? c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\_ #\' #\’))))

;; The range the character commands act on: the selection, or the word at the caret; #f when neither.
(define (docx-selection-range d)
  (define s (send d get-start-position))
  (define e (send d get-end-position))
  (cond
    [(< s e) (send d selection-locator)]
    [else
     (define l (send d line-at s))
     (and l (line-id l)
          (let* ([t (line-text l)] [o (- s (line-start l))] [n (string-length t)]
                 [a (let loop ([i o]) (if (and (> i 0) (word-char? (string-ref t (sub1 i)))) (loop (sub1 i)) i))]
                 [b (let loop ([i o]) (if (and (< i n) (word-char? (string-ref t i))) (loop (add1 i)) i))])
            (and (< a b) (cons (cons (line-id l) a) (cons (line-id l) b)))))]))

;; The range the paragraph commands act on: the selection, or the caret.
(define (paragraph-range d)
  (or (send d selection-locator)
      (let ([l (send d position->locator (send d get-start-position))]) (and l (cons l l)))))

;; Runs a core operation on the selection range, one undo step; the selection is left where it was.
(define (run-on-range! op #:words? [words? #f] #:none-message [none "Select some text first."])
  (define d (the-docx))
  (when (and d (editing? d))
    (define r (if words? (docx-selection-range d) (paragraph-range d)))
    (cond [r (send d apply-op! (lambda (st) (op st r)))]
          [else (message "~a" none)])))

;; ---- characters ---------------------------------------------------------------------------------

(define (format! kind) (run-on-range! (lambda (st r) (toggle-run-format st r kind)) #:words? #t))

(define-command (docx-underline)
  #:title "Underline" #:menu "Format" #:menu-order 70 #:keys ("Mod-u") #:key-keymap docx-keymap
  #:aliases ("underline")
  #:help "Underline the selection, or the word at the cursor."
  #:when docx-editing?
  (format! 'underline))

;; The Language's `inline-format` (md-format.rkt's Bold, Italic, Strikethrough, Insert Link ask for it).
(define (docx-inline-format b kind)
  (case kind
    [(strong) (format! 'bold)]
    [(emph) (format! 'italic)]
    [(strike) (format! 'strike)]
    [(link) (set-link!)]
    [else (void)]))

;; Asks for an address: the current one (or "") is offered; a string, "" for none, or #f to leave it.
;; A parameter so tests answer it.
(define docx-link-prompt
  (make-parameter (lambda (current) (get-text-from-user "Insert Link" "Address:" #f (or current "")))))

(define (set-link!)
  (define d (the-docx))
  (when (and d (editing? d))
    (define r (send d selection-locator))
    (cond
      [(or (not r) (= (send d get-start-position) (send d get-end-position)))
       (message "Select the text to make into a link.")]
      [else
       (define current (hyperlink-at (send d get-edit-state) (car r)))
       (define answer ((docx-link-prompt) current))
       (when answer
         (define url (let ([u (string-trim answer)]) (and (not (string=? u "")) u)))
         (send d apply-op! (lambda (st) (set-hyperlink st r url))))])))

;; ---- paragraphs ---------------------------------------------------------------------------------

(define (align! jc) (run-on-range! (lambda (st r) (set-alignment st r jc))))

(define-command (docx-align-left)
  #:title "Align Left" #:menu "Format" #:menu-order 71 #:aliases ("align left" "left align")
  #:help "Align the paragraph to the left margin (⌘L in a Word document)." #:when docx-editing?
  (align! "left"))
(define-command (docx-align-center)
  #:title "Center" #:menu "Format" #:menu-order 72 #:keys ("Mod-e") #:key-keymap docx-keymap
  #:aliases ("center" "align center" "centre")
  #:help "Center the paragraph between the margins." #:when docx-editing?
  (align! "center"))
(define-command (docx-align-right)
  #:title "Align Right" #:menu "Format" #:menu-order 73 #:keys ("Mod-r") #:key-keymap docx-keymap
  #:aliases ("align right" "right align")
  #:help "Align the paragraph to the right margin." #:when docx-editing?
  (align! "right"))
(define-command (docx-align-justify)
  #:title "Justify" #:menu "Format" #:menu-order 74 #:keys ("Mod-j") #:key-keymap docx-keymap
  #:aliases ("justify" "align justified" "full justify")
  #:help "Line up both margins of the paragraph." #:when docx-editing?
  (align! "both"))
(define-command (docx-align-menu)
  #:title "Alignment" #:aliases ("alignment" "align")
  #:help "Choose left, centered, right or justified text." #:when docx-editing?
  (message "Format > Align Left, Center, Align Right or Justify; or the toolbar's Alignment button."))

(define-command (docx-indent-more)
  #:title "Increase Indent" #:menu "Format" #:menu-order 80 #:icon "indent"
  #:aliases ("increase indent" "indent" "demote" "indent paragraph")
  #:help "Indent the paragraph half an inch, or move a list item down a level (⌘] in a Word document)."
  #:when docx-editing?
  (run-on-range! (lambda (st r) (change-indent st r 1))))
(define-command (docx-indent-less)
  #:title "Decrease Indent" #:menu "Format" #:menu-order 81
  #:aliases ("decrease indent" "outdent" "unindent" "promote")
  #:help "Take half an inch off the paragraph's indent, or move a list item up a level (⌘[ in a Word document)."
  #:when docx-editing?
  (run-on-range! (lambda (st r) (change-indent st r -1))))

(define-command (docx-line-single)
  #:title "Single Line Spacing" #:menu "Format" #:menu-order 82 #:aliases ("single spacing" "line spacing 1")
  #:help "Single line spacing for the paragraph." #:when docx-editing?
  (run-on-range! (lambda (st r) (set-line-spacing st r 1))))
(define-command (docx-line-one-half)
  #:title "1.5 Line Spacing" #:menu "Format" #:menu-order 83 #:aliases ("1.5 spacing" "line spacing 1.5")
  #:help "One and a half line spacing for the paragraph." #:when docx-editing?
  (run-on-range! (lambda (st r) (set-line-spacing st r 1.5))))
(define-command (docx-line-double)
  #:title "Double Line Spacing" #:menu "Format" #:menu-order 84 #:aliases ("double spacing" "line spacing 2")
  #:help "Double line spacing for the paragraph." #:when docx-editing?
  (run-on-range! (lambda (st r) (set-line-spacing st r 2))))
(define-command (docx-space-before)
  #:title "Space Before Paragraph" #:menu "Format" #:menu-order 85 #:aliases ("space before" "add space before")
  #:help "Add 12 points before the paragraph, or take it away if it has some." #:when docx-editing?
  (run-on-range! (lambda (st r) (toggle-space st r 'before))))
(define-command (docx-space-after)
  #:title "Space After Paragraph" #:menu "Format" #:menu-order 86 #:aliases ("space after" "add space after")
  #:help "Add 12 points after the paragraph, or take it away if it has some." #:when docx-editing?
  (run-on-range! (lambda (st r) (toggle-space st r 'after))))

;; ---- lists --------------------------------------------------------------------------------------

(define (list-kind-here kind)
  (define d (the-docx))
  (define r (and d (paragraph-range d)))
  (and r (eq? kind (para-state-list-kind (paragraph-state (send d get-edit-state) r)))))

(define-command (docx-bulleted-list)
  #:title "Bulleted List" #:menu "Format" #:menu-order 90 #:icon "list"
  #:aliases ("bullets" "bulleted list" "bullet list" "unordered list")
  #:help "Make the paragraphs a bulleted list, or take them out of one."
  #:when docx-editing? #:checked (lambda () (list-kind-here 'bullet))
  (run-on-range! (lambda (st r) (toggle-list st r 'bullet))))
(define-command (docx-numbered-list)
  #:title "Numbered List" #:menu "Format" #:menu-order 91 #:icon "list-ordered"
  #:aliases ("numbering" "numbered list" "number list" "ordered list")
  #:help "Make the paragraphs a numbered list, or take them out of one."
  #:when docx-editing? #:checked (lambda () (list-kind-here 'number))
  (run-on-range! (lambda (st r) (toggle-list st r 'number))))

;; ---- styles -------------------------------------------------------------------------------------

;; The style called `name` in this document, or #f.
(define (document-style name)
  (define d (the-docx))
  (and d (style-id-for (send d get-model) name)))

(define (style! name)
  (define id (document-style name))
  (cond [id (run-on-range! (lambda (st r) (set-paragraph-style st r id)))]
        [else (message "This document has no ~a style." name)]))

(define-syntax-rule (define-style-command cmd title order name aliases)
  (define-command (cmd)
    #:title title #:menu "Format" #:menu-order order #:aliases aliases
    #:help (string-append "Give the paragraph this document's " name " style.")
    #:when (lambda () (and (docx-editing?) (document-style name) #t))
    (style! name)))
(define-style-command docx-style-normal "Normal" 100 "Normal" ("normal style" "body text" "clear style"))
(define-style-command docx-style-title "Title" 101 "Title" ("title style"))
(define-style-command docx-style-heading-1 "Heading 1" 102 "heading 1" ("heading 1" "h1" "heading one"))
(define-style-command docx-style-heading-2 "Heading 2" 103 "heading 2" ("heading 2" "h2" "heading two"))
(define-style-command docx-style-heading-3 "Heading 3" 104 "heading 3" ("heading 3" "h3" "heading three"))

(define-command (docx-style-menu)
  #:title "Styles" #:aliases ("styles" "paragraph style" "apply style")
  #:help "Choose a paragraph style the document defines: Normal, Title or a heading."
  #:when docx-editing?
  (message "Format > Normal, Title, Heading 1, 2 or 3; or the toolbar's Styles button."))

;; ---- the Format menu and the toolbar -------------------------------------------------------------

;; Menu groups are the tens digit of #:menu-order. Ours are 7 to 10 and belong to a .docx; the
;; Markdown groups 3 (headings), 4 (lists, quote), 5 (Mark Done) and 6 (table rows) do not.
(for ([g '(7 8 9 10)]) (register-menu-group-scope! "Format" g docx-document?))
(for ([g '(3 4 5 6)]) (register-menu-group-scope! "Format" g (lambda () (not (docx-document?)))))

(add-toolbar-item! 'toggle-bold #:group 'format #:mode 'docx-mode #:edits? #t #:label "B")
(add-toolbar-item! 'toggle-italic #:group 'format #:mode 'docx-mode #:edits? #t #:label "I")
(add-toolbar-item! 'docx-underline #:group 'format #:mode 'docx-mode #:edits? #t #:label "U")
(add-toolbar-item! 'insert-link #:group 'format #:mode 'docx-mode #:edits? #t)
(add-toolbar-item! 'docx-style-menu #:group 'format #:mode 'docx-mode #:edits? #t #:label "¶▾"
                   #:items '(docx-style-normal docx-style-title docx-style-heading-1 docx-style-heading-2 docx-style-heading-3))
(add-toolbar-item! 'docx-align-menu #:group 'format #:mode 'docx-mode #:edits? #t #:label "≡▾"
                   #:items '(docx-align-left docx-align-center docx-align-right docx-align-justify))
(add-toolbar-item! 'docx-bulleted-list #:group 'format #:mode 'docx-mode #:edits? #t #:label "•")
(add-toolbar-item! 'docx-numbered-list #:group 'format #:mode 'docx-mode #:edits? #t #:label "1.")

;; The keys other commands own in the registry (see the header).
(keymap-bind! docx-keymap "Mod-l" 'docx-align-left)
(keymap-bind! docx-keymap "Mod-]" 'docx-indent-more)
(keymap-bind! docx-keymap "Mod-[" 'docx-indent-less)
