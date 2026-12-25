#lang rackmac/part
;; Marks the words that the system's spelling checker does not know, in notes and plain text.
(require rackmac/editor rackmac/shell rackmac/spelling racket/list)
(provide start)

(define (start _grants)
  (register! 'setting 'spelling.check
             (make-setting-spec 'spelling.check boolean? #t #:doc "Whether words that may be misspelled are marked." #:scopes '(document kind folder everywhere)))
  (register! 'settings-item 'spelling.check
             (settings-item "Check spelling" "Marks words that the system's dictionary does not have." "Text" 30 'switch))
  (register! 'derived 'spelling (derived marks 400 #:of 'record #:when 'spelling.check) #:doc "The words that may be misspelled.")
  (register! 'selection-decorations 'spelling shown))

(define (marks record)
  (define text (prose-in record))
  (decoration-set (if text (for/list ([m (in-list (misspellings text))]) (style-range (misspelled-from m) (misspelled-to m) 'error)) '())))

;; All but the one that the caret is at the end of: that word may still be being typed.
(define (shown record selection)
  (define all (hash-ref (document-record-derived record) 'spelling #f))
  (define at (and selection (sel-range-empty? (selection-main selection)) (sel-range-from (selection-main selection))))
  (cond [(not (decoration-set? all)) '()]
        [(and at (ormap (lambda (d) (= (decoration-to d) at)) (decorations-in all (max 0 (- at 1)) at)))
         (list (decoration-set-filter all (lambda (d) (not (= (decoration-to d) at)))))]
        [else (list all)]))
