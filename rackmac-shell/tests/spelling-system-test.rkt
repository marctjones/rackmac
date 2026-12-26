#lang racket/base
;; The part spelling asks the system's own checker, which Rally loads at that moment: a part may read no file, so it was refused, and no word was
;; ever marked (rackmac #901). The other tests have a stand-in for the checker. Nothing is taught to it here.
(require "isolated.rkt" "support.rkt" rackunit (only-in "../../rally/rally/platform/spelling.rkt" current-spelling-backend)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../spelling.rkt" "../workspace.rkt")

(void (current-spelling-backend #f))
(start-shell!)

(test-case "a part's check reaches the system's checker, or says what the system lacks"
  (define view (open-file! (put! "note.md" "The gardn opens at nine.")))
  (define (record) (view-record (current-workspace) view))
  (until "a check" (lambda () (or (spelling-problem) (hash-ref (document-record-derived (record)) 'spelling #f))))
  (unless (spelling-problem) (check-equal? (map misspelled-word (misspellings-of (record))) '("gardn")))
  (check-equal? (for/list ([r (in-list (recent-reports 200))] #:when (eq? (report-level r) 'error)) (report-message r)) '()))
