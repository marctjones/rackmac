#lang racket/base
;; The names every kind of document shares (DESIGN.md §1, Shared foundations items 3, 4 and 6).
;;
;; `document<%>` is what commands use to edit the current document, whatever owns it: selection,
;; insert, delete, undo, find, copy, the visible text (word count reads it), save, modified state
;; and focus, plus the edit version, read-only reason, and the edit sequences and edit-operation
;; question core sends without asking first. `buffer%` implements it first (a text%
;; owns the document); the `.docx` view implements it later (a model owns the document).
;;
;; `text-projection<%>` is the read-only text that a surface which is not a document (the
;; picker, Library lists, the outline) gives to Copy, Select All, Find and Open as Document.
;;
;; An `anchor` is a place in a document that outlives edits only while nothing has changed: the
;; document, its edit version when the anchor was made, and a locator -- an offset range
;; (start . end) in documents a text% owns, (block-id . offset) in documents a model owns. An
;; anchor whose version no longer matches is stale.
;;
;; `author-name` is the one setting both editors write comments and revisions under.
(require racket/class "settings.rkt")
(provide document<%> text-projection<%> text-model<%> document-supports?
         (struct-out anchor) make-anchor anchor-stale?)

;; What a document can do, asked by capability instead of by class (docs/TEXT-ENGINE-DESIGN.md,
;; Phase 0), so a document from another engine can answer yes without being a text%. A document
;; lists its capabilities with a `document-capabilities` method; one without that method has none.
;;   text    it is edited as text by position: the buffer functions in rackmac/api (buffer-api.rkt)
;;           and the features built on them apply to it. buffer% says so, and so does the new
;;           engine's document (text-model<%>, below); features that still send text% methods to the
;;           tab (Find's highlights, spell check) ask document-kind.rkt's text%-document?, which the
;;           new engine's document is not.
;;   zoom    it draws its text at the app's text size (theme.rkt's font-size), so View > Zoom
;;           applies: buffer% and the new engine's document (document-kind.rkt's zoomable-document?).
;;   print   it prints itself with print-document!: buffer% and the new engine's document.
;;   own-text  its document-text is the tab's text, and the tab's text% holds no copy: buffer-caret.rkt's
;;           buffer-text (word count, readers of an open file) asks it. The CSV grid (D5b).
(define (document-supports? doc capability)
  (and (object? doc)
       (object-method-arity-includes? doc 'document-capabilities 0)
       (memq capability (send doc document-capabilities))
       #t))

(define document<%>
  (interface ()
    get-start-position get-end-position set-position     ; selection
    insert delete undo redo                              ; editing
    find-string                                          ; find
    copy                                                 ; copy
    document-text                                        ; the visible text (word count, copy, find)
    file-bytes                                           ; save: what the file holds (the tab writes it)
    is-modified? set-modified                            ; modified state
    take-focus!                                          ; focus
    edit-version                                         ; changes with every edit (anchors)
    read-only-reason                                     ; #f, or why the document cannot be edited
    ;; Sent by core without a check (PLATFORM-DESIGN §10.3 point 3; stated here since #560, so a
    ;; document missing one fails when it is made, not at the first command that sends it):
    begin-edit-sequence end-edit-sequence                ; (. _) a group of edits, one undo step; nest
    can-do-edit-operation?))                             ; (op [recursive?]) -> boolean: 'copy, 'paste, 'undo...
;; Core also sends `typing-refusal` and `save-refusal` when a document has them (each #f, or why typing or
;; Save is refused): optional, asked with object-method-arity-includes?.

;; A document whose text is not a text% but is read by position all the same: the new engine's
;; (docs/TEXT-ENGINE-DESIGN.md §8, Phase 3; rackmac/text-engine/document.rkt). The tab holds no copy
;; of it, so what reads a tab's text (word count, the status bar's line and column, a panel
;; reading an open file) asks through buffer-caret.rkt's readers, which ask this. Positions are
;; character offsets from 0, lines numbered from 1. The seam (buffer-api.rkt) works on such a
;; document through these methods and document<%>'s, so it claims the `text` capability.
(define text-model<%>
  (interface ()
    text-length                                          ; how many characters
    text-selection                                       ; (cons start end), start <= end
    text-position->line                                  ; position -> line, from 1
    text-line-start                                      ; line (from 1) -> its first position
    text-line-end                                        ; line (from 1) -> where it ends, before its break
    text-line-count                                      ; how many lines (an empty last one counts)
    text-replace!                                        ; (s e str) -> #t, or #f when refused; the selection maps
    edit-refusal                                         ; #f, or why an edit would be refused
    text-move-caret!                                     ; (dir extend? unit), as an arrow key moves it
    word-bounds-at                                       ; pos -> (values start end) of the word around it
    word-wrap? set-word-wrap!                            ; Word Wrap
    set-text!                                            ; the document becomes a locked page of this text
    begin-edit-sequence end-edit-sequence                ; an edit group: one transaction, one undo step
    add-changes-watcher! remove-changes-watcher!         ; (change-set -> any), each change applied
    get-tab))                                            ; the buffer% it is attached to

(define text-projection<%>
  (interface ()
    projection-text                                      ; the surface's text, as Copy and Find see it
    projection-title))                                   ; what Open as Document names the new document

(struct anchor (document version locator) #:transparent)

(define (make-anchor doc locator) (anchor doc (send doc edit-version) locator))

(define (anchor-stale? a)
  (not (= (anchor-version a) (send (anchor-document a) edit-version))))

(define-setting author-name
  #:contract string? #:default "" #:category "Editing"
  #:doc "Your name, as it appears on comments and changes you make in Word and Docling documents.")
