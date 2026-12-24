#lang rackmac/part
;; Undo (docs/REDESIGN.md §3.12). It listens to the documents' commits and records them; Undo commits what takes the last step
;; back, through the documents service like any change. The cell has a past for each document that was changed.
;;
;; What is recorded depends on the commits alone (steps.rkt). So a history that is behind, or was put back with the documents
;; (#938), comes right by hearing the commits after the one it knows, whether they are told, asked for or played again.
(require rackmac/documents rackmac/undo "steps.rkt")
(provide start)

(define (start _grants)
  (define cell
    (provide-service! 'history #:undo (lambda (d) (move d 'undo)) #:redo (lambda (d) (move d 'redo)) #:steps (lambda (d) (steps d))))

  (define (update! number f)
    (define now (cell-ref cell))
    (define old (hash-ref now number #f))
    (define new (f old))
    (cond [(eq? new old) new]
          [(cell-swap! cell now (if new (hash-set now number new) (hash-remove now number))) new]
          [else (update! number f)]))

  ;; A commit after a gap waits for the others: they are in the documents' log.
  (define (hear c)
    (define number (commit-document c))
    (define version (commit-version c))
    (void
     (cond
       [(not (commit-after c)) (update! number (lambda (_) #f))]
       [else
        (update! number (lambda (p)
                          (cond [(not p) (record-commit (past-from (sub1 version)) c)]
                                [(<= version (past-version p)) p]
                                [(= version (add1 (past-version p))) (record-commit p c)]
                                [else (catch-up p number)])))])))

  ;; When the log no longer has them all, the steps before cannot be told from what changed since, and undo begins anew.
  (define (catch-up p number)
    (define missed (call-service 'documents 'since number (past-version p)))
    (if missed
        (for/fold ([p p]) ([c (in-list missed)]) (record-commit p c))
        (past-from (snapshot-version (call-service 'documents 'read number)))))

  ;; The document as it is, and its past up to there.
  (define (now-and-past d)
    (define s (call-service 'documents 'read d))
    (define number (snapshot-document s))
    (values s (update! number (lambda (p)
                                (cond [(not p) (past-from (snapshot-version s))]
                                      [(< (past-version p) (snapshot-version s)) (catch-up p number)]
                                      [else p])))))

  (define (move d purpose)
    (check-caller d 'commit-one)
    (define-values (s p) (now-and-past d))
    (define-values (change label) (change-for p purpose (snapshot-value s)))
    (and change
         (call-service 'documents 'commit-one d (snapshot-version s) change
                       (if label (hasheq 'purpose purpose 'label label) (hasheq 'purpose purpose)))))
  (define (steps d)
    (check-caller d 'read)
    (define-values (_s p) (now-and-past d))
    (step-labels p))

  (register! 'change-listener 'history hear)
  ;; Asked for every menu, so it looks at what is recorded and calls nobody.
  (define ((can? step-of) ctx)
    (define p (hash-ref (cell-ref cell) (context-document ctx) #f))
    (and p (step-of (past-history p)) #t))
  (register! 'command 'undo
             (make-command 'undo (lambda (_ctx d) (move d 'undo) (void))
                           #:applies (can? history-can-undo?)
                           #:title "Undo" #:help "Takes back the last thing done to the document." #:arguments one-document))
  (register! 'command 'redo
             (make-command 'redo (lambda (_ctx d) (move d 'redo) (void))
                           #:applies (can? history-can-redo?)
                           #:title "Redo" #:help "Does again what Undo took back last." #:arguments one-document))
  (void))

(define one-document (list (make-argument 'document document-handle-type)))

;; This part may change every document, so it asks whether its caller may.
(define (check-caller d operation)
  (unless (if (document-handle? d)
              (document-handle-allows? d operation)
              (caller-holds? (if (eq? operation 'read) '(documents read) '(documents change))))
    (raise-arguments-error 'history "the caller was not given this document" "operation" operation)))
