#lang racket/base
;; The Word document's banner (docs/RICH-DOCUMENTS-DESIGN.md §8, rd-banner; §2.4): an InfoBar row
;; above the view (docs/UI-DESIGN.md: border 8, spacing 8, one line of text) that says why the
;; document is read-only and what in it is not shown as editable text -- the content report's
;; warnings (charts, equations, embedded objects, hidden text, restrictions) -- so nobody works on a
;; document unaware of what it holds. Show Details lists each item and where it is, and choosing one
;; selects its place; Open in Word hands the file to Word. Both are parameters, so tests answer them.
;; Its label and buttons are Rackmac's own controls (ui/controls/; docs/TEXT-ENGINE-DESIGN.md §8,
;; "The chrome", step 2); the buttons take no keyboard focus, so a click leaves it in the document.
(require racket/class racket/list racket/string racket/system
         "../../picker.rkt" "../../editor.rkt"
         (only-in "docx-lib.rkt" content-item-message content-item-label content-item-examples))
(provide banner-text banner-detail-items pick-banner-detail open-in-word show-banner-details! open-document-in-word!)

;; The banner's line, or #f when there is nothing to say.
(define (banner-text reason warnings)
  (define about
    (cond [(null? warnings) #f]
          [(null? (cdr warnings)) (content-item-message (car warnings))]
          [else (format "~a things in this document are not shown as editable text." (length warnings))]))
  (cond [(and reason about) (string-append reason " " about)]
        [else (or reason about)]))

;; Show Details' rows: (list title where value), value the (block-id . offset) to select or #f.
(define (banner-detail-items warnings)
  (append*
   (for/list ([w (in-list warnings)])
     (define examples (content-item-examples w))
     (if (null? examples)
         (list (list (content-item-message w) "" #f))
         (for/list ([ex (in-list examples)])
           (list (content-item-message w)
                 (let ([d (cdr ex)]) (if (and (string? d) (not (string=? d ""))) d ""))
                 (car ex)))))))

;; items -> the chosen row's value, or #f.
(define pick-banner-detail
  (make-parameter (lambda (items) (pick "Not Shown as Editable Text" items #:detail-heading "Where"))))

;; path -> #t when Word took the file.
(define open-in-word
  (make-parameter
   (lambda (path)
     (and (find-executable-path "open")
          (system* (find-executable-path "open") "-b" "com.microsoft.Word" (path->string path))))))

;; What the banner's two buttons do, for document (a docx-document%). The banner itself (a row above the
;; Word view) comes back with the Word view on Rally, rackmac#678.

;; Show Details…: the things not shown as editable text, picked; the document selects the chosen one.
(define (show-banner-details! document)
  (define loc ((pick-banner-detail) (banner-detail-items (send document content-warnings))))
  (define pos (and loc (send document locator->position loc)))
  (when pos
    (send document set-position pos (min (send document last-position) (add1 pos)))
    (send document take-focus!)))

;; Open in Word.
(define (open-document-in-word! document)
  (define tab (send document get-tab))
  (define p (send tab get-path))
  (cond [(not p) (message "Save the document first, so Word can open it.")]
        [((open-in-word) p) (message "Opening ~a in Word." (send tab get-name))]
        [else (message "Word did not open ~a. Is Microsoft Word installed?" (send tab get-name))]))
