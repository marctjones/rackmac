#lang rackmac/part
;; The open documents, and the one way to change one (docs/REDESIGN.md §3.12). All that matters is in the service's cell: a
;; table from each document's number to its record. A step works out the next table and swaps it in whole; when another came
;; first it is worked out again from what is there then, and only the one that was swapped in is told to the listeners.
(require racket/list "table.rkt" rackmac/documents)
(provide start)

(define (start _grants)
  (define cell
    (provide-service! 'documents
                      #:open (lambda (kind value) (open kind value)) #:close (lambda (d) (close (number-of d)))
                      #:read (lambda (d) (read-one (number-of d))) #:since (lambda (d version) (since (number-of d) version))
                      #:commit (lambda (edits) (commit-all edits))
                      #:commit-one (lambda (d base change note) (let ([made (commit-all (list (edit d base change note)))]) (and made (first made))))
                      #:hand (lambda (d operations) (hand (number-of d) operations))
                      #:take-back (lambda (run) (take-back run))
                      #:change-kind (lambda (d kind) (change-kind (number-of d) kind))))

  ;; step: table -> (values table commits answer). A table of #f changes nothing.
  (define (change-table! step)
    (define now (cell-ref cell))
    (define-values (next commits answer) (step now))
    (cond [(not next) answer]
          [(cell-swap! cell now next) (for ([c (in-list commits)]) (tell c (kind-of (if (commit-after c) next now) c))) answer]
          [else (change-table! step)]))
  (define (kind-of table c) (record-kind (table-record table (commit-document c))))
  (define (tell c kind)
    (for ([listener (in-list (registered 'change-listener (commit-document c) kind))]) (call-registered listener #f c)))

  (define (open kind value)
    (unless (symbol? kind) (raise-argument-error 'open "symbol?" kind))
    (change-table! (lambda (table) (let-values ([(next number) (table-open table kind value)]) (values next '() number)))))
  (define (change-kind number kind)
    (unless (symbol? kind) (raise-argument-error 'change-kind "symbol?" kind))
    (change-table! (lambda (table) (values (table-change-kind table number kind) '() (void)))))
  (define (close number)
    (change-table! (lambda (table) (let-values ([(next closing) (table-close table number (call-origin))]) (values next (list closing) (void))))))

  (define (read-one number)
    (define r (table-record (cell-ref cell) number))
    (snapshot number (record-kind r) (record-version r) (record-value r)))
  (define (since number version) (commits-since (table-record (cell-ref cell) number) version))

  ;; All of the edits or none.
  (define (commit-all edits)
    (define from (call-origin))
    (change-table!
     (lambda (table)
       (let loop ([left edits] [table table] [commits '()])
         (cond
           [(null? left) (values table (reverse commits) (reverse (map commit-version commits)))]
           [else
            (define e (first left))
            (define number (number-of (edit-document e)))
            (define filters (registered 'change-filter number (record-kind (table-record table number))))
            (define-values (next made) (table-commit table number e from (lambda (value c) (through filters e value c))))
            (if next (loop (rest left) next (cons made commits)) (values #f '() #f))])))))

  ;; The edit's change after the filters, or #f when one refused it.
  (define (through filters e value change)
    (for/fold ([change change]) ([f (in-list filters)] #:break (not change))
      (call-registered f change (struct-copy-change e change) value)))
  (define (struct-copy-change e change) (edit (edit-document e) (edit-base e) change (edit-note e)))

  (define (take-back run)
    (define from (call-origin))
    (change-table! (lambda (table) (let-values ([(next commits) (table-take-back table run from)]) (values next commits (void))))))

  (define (hand number operations)
    (table-record (cell-ref cell) number)
    (make-document-handle 'documents number operations))
  (void))

(define (number-of d) (if (document-handle? d) (document-handle-value d) d))
