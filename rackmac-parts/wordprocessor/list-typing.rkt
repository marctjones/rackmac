#lang rackmac/part
;; What typing does in a list, as in Word: Tab at the start of an item, or over several, moves them a level in, and Shift+Tab a level out; Enter in an empty item moves it a level
;; out, and at the first level ends the list. All else is typed (typing.rkt).
(require racket/list rackmac/documents rackmac/docx rackmac/editor rackmac/shell rackmac/text "format.rkt" "paragraphs.rkt" "tracked.rkt" "typing.rkt")
(provide typed-in-lists item-keys)

(define (typed-in-lists e document) (or (list-step e document) (typed e document)))

;; What stands for Shift+Tab in an edit. No file has it as a letter, and typing.rkt would leave it out.
(define out "\v")
(define (list-step e document)
  (define change (edit-change e))
  (define edits (if (document-change? change) (document-change-edits change) '()))
  (define string (and (= (length edits) 1) (third (first edits))))
  (define typed? (memq (hash-ref (edit-note e) 'purpose 'edit) '(edit)))
  (and typed? (member string (list "\t" "\n" out))
       (let-values ([(from to) (values (first (first edits)) (second (first edits)))])
         (define ends (items-for document from to))
         (define end (and (pair? ends) (first ends)))
         (cond [(not end) #f]
               [(equal? string "\t") (stepped e document ends (lambda (end) (item-moved document end 1)))]
               [(equal? string out) (stepped e document ends (lambda (end) (item-moved document end -1)))]
               [(not (= from to end)) #f]
               [else (stepped e document ends (lambda (end) (if (zero? (second (item-at document end))) (as-item document end #f) (item-moved document end -1))))]))))

;; The breaks of the items that a key at this place, or over this stretch, is for; '() where it is a letter as any other. In a table Tab goes to the next cell.
(define (items-for document from to)
  (define ends (ends-in document (list from to)))
  (define (item? end) (and (item-at document end) (not (hash-ref (property-set-at (document-properties document) end) 'ends #f))))
  (if (and (pair? ends) (andmap item? ends) (if (= from to) (= from (paragraph-start document (breaks-of document (first ends)))) (pair? (rest ends))))
      ends
      '()))

;; The change of these items, or #f where it would need a record that the file has no place for.
(define (stepped e document ends step)
  (define-values (sets removals)
    (for/fold ([sets '()] [removals '()]) ([end (in-list ends)])
      (define-values (s r) (step end))
      (values (append s sets) (append r removals))))
  (define-values (marks unmarks)
    (if (tracking? document) (paragraphs-marked document sets removals (list (hash-ref (edit-note e) 'author "Author") (time-stamp))) (values '() '())))
  (and (not (and (pair? marks) (other-format document)))
       (text-change document '() #:set (append sets marks) #:remove (append removals unmarks))))

;; Tab and Shift+Tab in a text, as an edit that says so. Tab is one that is typed, but in a table, where both go from cell to cell; so does Shift+Tab beside a list what it does
;; everywhere. Enter needs none of this: it is an edit that typed-in-lists is asked about.
(define ((item-key string) record c)
  (define d (view-context-document c))
  (define document (document-record-value record))
  (define s (selection-main (text-view-state-selection (view-context-state c))))
  (define-values (from to) (values (sel-range-from s) (sel-range-to s)))
  (define end (paragraph-end document from))
  (define cell? (and end (hash-ref (property-set-at (document-properties document) end) 'ends #f)))
  (and (not cell?) (or (string=? string "\t") (pair? (items-for document from to)))
       (make-transaction d #:changes (list (list from to string)))))
(define item-keys (list (cons 'tab (item-key "\t")) (cons '(shift tab) (item-key out))))
