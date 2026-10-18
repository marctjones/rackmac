#lang racket/base
;; Docling documents as a Language (docs/DOCLING-MODE-DESIGN.md): a JSON file whose first key
;; says `"schema_name": "DoclingDocument"` opens as "Docling Document", shown as the page it
;; describes (docling-view.rkt) and saved as the JSON it is, through its codec (DESIGN.md §1,
;; Shared foundations item 2).
;; Read-only in this version. Show Block Labels and Show Page Headers and Footers apply to every
;; open Docling document; they are in the command palette, not the menus (which show #:when items
;; dimmed in every document, and Docling is a niche), and their settings are in Settings.
(require racket/class
         "mode.rkt" "command.rkt" "editor.rkt" "settings.rkt" "docling-view.rkt")
(provide docling-shown?)

(define-mode docling-mode
  #:label "Docling Document"
  #:parent 'text-mode
  #:sniff docling-sniff-rx
  #:codec (codec docling-load! docling-save)
  #:highlighter docling-highlight!
  #:on-enable docling-view-enable!
  #:on-disable docling-view-disable!
  #:doc "A Docling document (JSON), shown as the page it describes: its labels, lists, tables, pictures and comments, exactly as the file says. Read-only for now.")

;; Whether a document is a Docling document shown as its page (a .json set to this Language that
;; is not one shows as text). docling/model.rkt's `docling-document?` asks the same of a parsed file.
(define (docling-shown? [b (current-buffer)])
  (and (eq? (send b get-mode) 'docling-mode) (docling-document-of b) #t))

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

