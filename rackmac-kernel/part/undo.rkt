#lang racket/base
;; Rally's undo for parts, `(require rackmac/undo)`, and the form in which a document's history is kept. Left out are the
;; queues, which hold a procedure: a history that a part made would run that part's code in the part that takes its place
;; (docs/REDESIGN.md §3.12). A history has the two of this library: `everything`, for the Undo key, with the steps whose source is
;; 'person and those of the assistant's requests; and `assistants`, with only the latter, so that what the person types does not take away their Redo.
(require racket/match (only-in "../../rally/rally/text.rkt"
                  history? make-history undo-queue history-record history-map history-undo history-redo
                  history-undo-at history-undo-plan undo-plan-dependents history-node-source
                  history-can-undo? history-can-redo? history-undo-step history-redo-step
                  history-current history-steps history-node-label history-node-time history-node-count))
(provide history? empty-history history-record history-map history-undo history-redo
         assistants assistant-source assistant-source? history-undo-at history-undo-plan undo-plan-dependents history-node-source
         history-can-undo? history-can-redo? history-undo-step history-redo-step
         history-current history-steps history-node-label history-node-time history-node-count
         (struct-out past))

;; The source of all that one request to the assistant changed: the request's number.
(define (assistant-source request) (list 'assistant request))
(define (assistant-source? v) (match v [(list 'assistant (? exact-positive-integer?)) #t] [_ #f]))
(define everything (undo-queue 'everything (lambda (source) (or (eq? source 'person) (assistant-source? source)))))
(define assistants (undo-queue 'assistants assistant-source?))
(define empty-history (make-history #:queues (list everything assistants)))

;; What a history part keeps for each document. version: of the document, up to which it is recorded. group: what the last
;; step is grouped by. last: the commit that made it (documents.rkt), which the next typing may join, or #f. before: what was kept before the
;; run that committed last, for when that run is taken back, or #f.
(struct past (version history group last before) #:authentic #:sealed)
