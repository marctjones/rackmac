#lang racket/base
;; Documents that a model owns and that show in a view of their own instead of the editor canvas
;; (DESIGN.md §1, Shared foundations items 1 and 3; docs/RICH-DOCUMENTS-DESIGN.md §4.2).
;;
;; A tab is always a buffer% (editor.rkt makes it, the codec fills it). When a Language's model
;; owns the document -- a .docx's rackmac-docx model, later a table -- the codec's load half
;; attaches that document to the tab, and `current-document` (editor.rkt) returns it instead of
;; the buffer. The buffer then holds only derived text, locked, for what still reads a buffer
;; (word count, Library search); it is never edited on its own.
;;
;; `document-view<%>` is what frame.rkt and commands.rkt need beyond document<%>: a view to put
;; where the canvas goes, released natively when the tab closes, plus Select All and Print, which
;; document<%> leaves to the text%. Nothing here assumes the selection is an offset range: a
;; table selects cells, and its commands go through these methods, never through positions.
(require racket/class "document.rkt" (only-in "hook.rkt" run-hook))
(provide document-view<%> buffer-document attach-document! detach-document!)

(define document-view<%>
  (interface (document<%>)
    make-view          ; parent area -> the panel frame.rkt shows in place of the canvas
    release-view!      ; frees what the view holds natively (the tab closed)
    select-all         ; selects the whole document, in its own terms
    print-document!    ; prints the document as its view shows it
    document-outline)) ; -> its headings (TEXT-ENGINE-DESIGN §4.5 item 5; #560): a list of structure-heading
                       ;    (text-engine/structure.rkt), from and to offsets in its document-text, '() for none.
                       ;    rackmac/api's buffer-outline asks it, so a provider's outline is read as a text tab's is.

;; The document a tab shows: the one its Language attached, else the buffer itself.
(define (buffer-document b) (or (send b local-ref 'document #f) b))
;; Runs 'document-attached on every attach (an extension's too, through rackmac/api), so what follows a
;; tab's document (the structure provider) sees one attached after the tab's Language was set:
;; new-buffer! sets the Language first, when there is no document yet.
(define (attach-document! b doc)
  (send b local-set! 'document doc)
  (run-hook 'document-attached b))
(define (detach-document! b) (send b local-remove! 'document))
