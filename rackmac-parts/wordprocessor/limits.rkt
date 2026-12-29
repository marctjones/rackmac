#lang rackmac/part
;; What the files of a format have no place for, and what cannot be tracked as a change: the commands that make such things are grey there and say why, so that nobody first learns it
;; from saving. A command added later that a format cannot store gets its line here. That the file can hold a change is checked as it is made all the same (rackmac-shell/docx.rkt).
(require racket/list rackmac/shell rackmac/text "format.rkt" "tracked.rkt")
(provide add-limits!)

(define (add-limits!)
  (define (limit! scope commands why #:note [note #f] #:when [when #f])
    (define its (make-command-limit why #:note note #:when when))
    (for ([name (in-list commands)]) (register! 'command-limit name its #:scope scope)))
  ;; always, by the format of the file
  (define (not-in! kind file commands)
    (limit! (in-kind kind) commands #:note (string-append "not in " file)
            (format "Rackmac cannot put this in an ~a file. Open a Copy as .docx, in the File menu, makes a document that can have it." file)))
  (not-in! 'rtf ".rtf" '(wordprocessor-contents wordprocessor-reply wordprocessor-resolve))
  (not-in! 'open-text ".odt" '(wordprocessor-reference wordprocessor-contents wordprocessor-section-break wordprocessor-section-break-here wordprocessor-page-start))
  ;; while changes are tracked
  (for ([kind (in-list '(open-text rtf))] [file (in-list '("An .odt file" "An .rtf file"))])
    (define why (format "~a cannot keep this as a tracked change. Turn off Track Changes to do it." file))
    (limit! (in-kind kind) letter-commands why #:when letters-need-record?)
    (limit! (in-kind kind) paragraph-commands why #:when paragraphs-need-record?)
    (limit! (in-kind kind) table-commands why #:when tracks?))
  (limit! (in-kind 'docx) whole-commands "This cannot be tracked, and the author of this document wants every change to be tracked. Remove Restriction, in Find a Command, makes a copy without that." #:when forced?)
  (limit! (in-kind 'docx) whole-commands "This cannot be tracked. Turn off Track Changes to do it." #:when tracks?))

(define letter-commands
  '(wordprocessor-bold wordprocessor-italic wordprocessor-underline wordprocessor-strikethrough wordprocessor-font wordprocessor-text-size wordprocessor-text-color wordprocessor-highlight))
(define paragraph-commands
  '(wordprocessor-normal wordprocessor-title wordprocessor-heading-1 wordprocessor-heading-2 wordprocessor-heading-3 wordprocessor-heading-4
    wordprocessor-heading-5 wordprocessor-heading-6 wordprocessor-align-left wordprocessor-align-center
    wordprocessor-align-right wordprocessor-justify wordprocessor-bullets wordprocessor-numbering wordprocessor-list-in wordprocessor-list-out wordprocessor-space-before
    wordprocessor-space-after wordprocessor-line-spacing))
(define table-commands
  '(wordprocessor-insert-table wordprocessor-row-above wordprocessor-row-below wordprocessor-column-left wordprocessor-column-right wordprocessor-delete-row
    wordprocessor-delete-column wordprocessor-delete-table wordprocessor-signatures))
;; Those that no format has a tracked change for.
(define whole-commands
  '(wordprocessor-merge-cells wordprocessor-split-cell wordprocessor-contents wordprocessor-remove-contents wordprocessor-section-break wordprocessor-section-break-here
    wordprocessor-remove-section-break wordprocessor-paper wordprocessor-margins wordprocessor-portrait wordprocessor-landscape wordprocessor-header wordprocessor-footer
    wordprocessor-header-picture wordprocessor-logo-width wordprocessor-logo-description wordprocessor-page-numbers wordprocessor-page-start wordprocessor-first-page
    wordprocessor-first-header wordprocessor-first-footer wordprocessor-even-header wordprocessor-even-footer wordprocessor-own-header))

(define (tracks? ctx) (tracking? (context-value ctx)))
(define (forced? ctx) (tracking-forced? (context-value ctx)))
;; What the person typed since tracking began is new as a whole, and can have any look.
(define ((need-record? places) ctx)
  (define document (document-at ctx))
  (and (tracking? document) (context-selection ctx)
       (let ([me (author ctx)])
         (define (own? stretch)
           (define all (property-set-in (document-properties document) (car stretch) (cdr stretch)))
           (define mine (filter (lambda (p) (and (eq? (third p) 'inserted) (equal? (first (fourth p)) me))) all))
           (= (for/sum ([p (in-list mine)]) (- (min (cdr stretch) (second p)) (max (car stretch) (first p)))) (- (cdr stretch) (car stretch))))
         (not (andmap own? (places document (selection-at ctx)))))))
(define letters-need-record?
  (need-record? (lambda (document selection) (let-values ([(from to) (chosen-words document selection)]) (words-in document from to)))))
(define paragraphs-need-record?
  (need-record? (lambda (document selection) (for/list ([end (in-list (ends-in document selection))]) (cons end (add1 end))))))
