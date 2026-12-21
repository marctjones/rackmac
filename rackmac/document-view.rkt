#lang racket/base
;; Documents that a model owns and that show in a view of their own instead of the editor canvas
;; (DESIGN.md §1, Shared foundations items 1 and 3; docs/RICH-DOCUMENTS-DESIGN.md §4.2).
;;
;; A tab is always a buffer% (editor.rkt makes it, the codec fills it), and always has a document:
;; the engine's for text, or one a Language's model owns (a .docx's rackmac-docx model, a table),
;; which the codec's load half attaches. `current-document` (editor.rkt) returns it. The tab holds
;; no text of its own.
;;
;; `document-view<%>` is what the window (rally-app.rkt) and commands.rkt need beyond document<%>: a
;; view to put where the text view goes, released when the tab closes, plus Select All and Print, which
;; document<%> does not have. Nothing here assumes the selection is an offset range: a
;; table selects cells, and its commands go through these methods, never through positions.
(require racket/class "document.rkt" (only-in "hook.rkt" run-hook))
(provide document-view<%> buffer-document attach-document! detach-document!)

(define document-view<%>
  (interface (document<%>)
    make-view          ; #f -> the view the window shows in the document area: an object answering get-element
                       ;    (its Rally element) and get-focus-element (the element that takes the keyboard)
    release-view!      ; frees what the view holds (the tab closed, or a reload replaced the document)
    select-all         ; selects the whole document, in its own terms
    print-document!    ; prints the document as its view shows it
    document-outline)) ; -> its headings (TEXT-ENGINE-DESIGN §4.5 item 5; #560): a list of structure-heading
                       ;    (text-engine/structure.rkt), from and to offsets in its document-text, '() for none.
                       ;    rackmac/api's buffer-outline asks it, so a provider's outline is read as a text tab's is.

;; The document a tab shows. Every tab has one (editor.rkt's make-tab! attaches an empty plain-text
;; one; a Language's codec replaces it); never the tab itself (wave 3, K).
(define (buffer-document b) (send b local-ref 'document #f))
;; Runs 'document-attached on every attach (an extension's too, through rackmac/api), so what follows a
;; tab's document (the structure provider) sees one attached after the tab's Language was set:
;; new-buffer! sets the Language first, when there is no document yet.
(define (attach-document! b doc)
  (send b local-set! 'document doc)
  (run-hook 'document-attached b)
  (send b modified-changed!))          ; the new document owns the tab's modified flag
(define (detach-document! b) (send b local-remove! 'document))
