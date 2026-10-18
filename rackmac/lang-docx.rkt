#lang racket/base
;; Word documents (.docx) as a Language (docs/RICH-DOCUMENTS-DESIGN.md §8, rd-open), on Track 0's
;; codec (DESIGN.md §1, Shared foundations item 2). `#:sniff` claims a zip whose first entries are
;; a Word document's, before anything decodes the file, so it is never locked as binary; `#:files`
;; claims a .docx whose head says otherwise. The codec's load half reads the bytes into the
;; rackmac-docx model and attaches a docx-document% to the tab, which then shows the native view
;; (frame.rkt, document-view.rkt); its save half writes the model back, byte for byte where nothing
;; changed. Opening is read-only, with the reason, until editing is enabled (rd-ops).
;;
;; The tab's own text% gets the document's text as derived, locked text, so what still reads a
;; buffer (word count, the Library's index) sees the document's words; nothing edits it.
(require racket/class "mode.rkt" "document-view.rkt" "docx-document.rkt" "docx-view.rkt"
         "docx-comments.rkt"                ; the Comments panel's provider for this Language
         (only-in "docx-lib.rkt" open-docx [document-text docx-text]))
(provide docx-sniff docx-read-only-reason docx-document-of docx-search-text)

(define docx-read-only-reason "Read-only: editing Word documents is not available yet.")

;; A zip (PK\3\4) with a word/ entry among the names in its first bytes.
(define (docx-sniff head)
  (and (>= (bytes-length head) 4)
       (equal? (subbytes head 0 4) #"PK\3\4")
       (regexp-match? #rx#"word/" head)))

(define (docx-load! b bs)
  (send b local-set! 'docx-bytes bs)          ; what Save writes back if the file cannot be read
  (detach-document! b)
  (with-handlers ([exn:fail? (lambda (e)
                               (send b set-read-only!
                                     (format "This Word document could not be read: ~a" (exn-message e))))])
    (define d (new docx-document% [tab b] [model (open-docx bs)]))
    (send b call-with-write-access
          (lambda ()
            (send b erase)
            (send b insert (send d document-text) 0)
            (send b set-position 0)))
    (attach-document! b d)
    (send b set-read-only! docx-read-only-reason)))

;; What a search index should hold for a .docx: its text with every tracked change accepted, so a
;; search finds what the document says and not what was deleted; #f when it cannot be read.
(define (docx-search-text bs)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (docx-text (open-docx bs) #:view 'accepted)))

(define (docx-save b)
  (define d (docx-document-of b))
  (if d (send d file-bytes) (send b local-ref 'docx-bytes #"")))

(when docx-view-available?
  (docx-view-maker (lambda (doc parent) (new docx-view% [parent parent] [document doc]))))

(define-mode docx-mode
  #:label "Word Document"
  #:parent 'text-mode
  #:files '("*.docx")
  #:sniff docx-sniff
  #:codec (codec docx-load! docx-save)
  #:doc "A Word document (.docx), shown with its formatting, numbering, tracked changes and comments. Read-only for now.")
