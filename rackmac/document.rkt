#lang racket/base
;; The names every kind of document shares (DESIGN.md §1, Shared foundations items 3, 4 and 6).
;;
;; `document<%>` is what commands use to edit the current document, whatever owns it: selection,
;; insert, delete, undo, find, copy, the visible text (word count reads it), save, modified state
;; and focus, plus the edit version, read-only reason, and the edit sequences and edit-operation
;; question core sends without asking first. The engine's document implements it (text-model<%>,
;; below), and so do the documents a model owns (the `.docx` view, the CSV grid). The tab, buffer%,
;; is not a document: it holds one (document-view.rkt's buffer-document).
;;
;; `text-projection<%>` is the read-only text that a surface which is not a document (the
;; picker, Library lists, the outline) gives to Copy, Select All, Find and Open as Document.
;;
;; An `anchor` is a place in a document that outlives edits only while nothing has changed: the
;; document, its edit version when the anchor was made, and a locator -- an offset range
;; (start . end) in text documents, (block-id . offset) in documents a model owns. An
;; anchor whose version no longer matches is stale.
;;
;; `author-name` is the one setting both editors write comments and revisions under.
(require racket/class "settings.rkt")
(provide document<%> text-projection<%> text-model<%> document-supports?
         (struct-out anchor) make-anchor anchor-stale?)

;; What a document can do, asked by capability instead of by class (docs/TEXT-ENGINE-DESIGN.md,
;; Phase 0), so a document from another engine can answer yes without sharing a class. A document
;; lists its capabilities with a `document-capabilities` method; one without that method has none.
;;   text    it is edited as text by position: the buffer functions in rackmac/api (buffer-api.rkt)
;;           and the features built on them apply to it. The engine's document says so
;;           (text-model<%>, below).
;;   zoom    it draws its text at the app's text size (theme.rkt's font-size), so View > Zoom
;;           applies: the engine's document (document-kind.rkt's zoomable-document?).
;;   print   it prints itself with print-document!: the engine's document.
;;   own-text  its document-text is the tab's text: buffer-caret.rkt's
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

;; A document whose text is read by position: the engine's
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

;; doc: a document, or a tab, which stands for the document it holds (a tab keeps no edit version;
;; document-view.rkt's buffer-document, read here by the tab's own local so this module needs no tab)
(define (make-anchor doc locator)
  (define d (if (object-method-arity-includes? doc 'edit-version 0) doc (send doc local-ref 'document #f)))
  (anchor d (send d edit-version) locator))

(define (anchor-stale? a)
  (not (= (anchor-version a) (send (anchor-document a) edit-version))))

(define-setting author-name
  #:contract string? #:default "" #:category "Editing"
  #:doc "Your name, as it appears on comments and changes you make in Word and Docling documents.")
