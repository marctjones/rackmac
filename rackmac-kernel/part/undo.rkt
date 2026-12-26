#lang racket/base
;; Rally's undo for parts, `(require rackmac/undo)`, and the form in which a document's history is kept. Left out are the
;; queues, which hold a procedure: a history that a part made would run that part's code in the part that takes its place
;; (docs/REDESIGN.md §3.12). A history has the one queue of Rally's own: the steps whose source is 'person.
(require (only-in "../../rally/rally/text.rkt"
                  history? empty-history history-record history-map history-undo history-redo
                  history-can-undo? history-can-redo? history-undo-step history-redo-step
                  history-current history-steps history-node-label history-node-time history-node-count))
(provide history? empty-history history-record history-map history-undo history-redo
         history-can-undo? history-can-redo? history-undo-step history-redo-step
         history-current history-steps history-node-label history-node-time history-node-count
         (struct-out past))

;; What a history part keeps for each document. version: of the document, up to which it is recorded. group: what the last
;; step is grouped by. last: the commit that made it (documents.rkt), which the next typing may join, or #f. before: what was kept before the
;; run that committed last, for when that run is taken back, or #f.
(struct past (version history group last before) #:authentic #:sealed)
