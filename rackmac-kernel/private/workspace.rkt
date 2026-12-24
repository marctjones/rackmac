#lang racket/base
;; What is open now (docs/KERNEL.md §3.4). The documents are in the documents service's cell, which the kernel reads without a
;; call. Tabs, views and carets belong to whoever has the window, who registers how to ask for the whole; with no window the
;; workspace is the documents alone.
(require racket/list racket/treelist "cell.rkt" "documents.rkt" "register.rkt" "registry.rkt" "service.rkt" "value.rkt")
(provide open-documents current-workspace)

(define-registry-kind workspace-source
  #:key symbol? #:value (lambda (v) (and (procedure? v) (procedure-arity-includes? v 0))) #:access 'kernel
  #:doc "Gives the workspace as it is now. The newest one is asked, at every command, so it computes nothing twice.")

;; number -> record, and 'next: the very value that the provider of the documents service keeps, so eq? tells whether anything
;; changed.
(define (open-documents)
  (define slot (newest-entry (current-registry) 'service-slot 'documents))
  (if slot (cell-value (service-slot-cell (entry-value slot))) (hasheqv)))

(define (current-workspace)
  (define sources (entries-of (current-registry) 'workspace-source))
  (if (pair? sources) ((entry-value (first sources))) (documents-only (open-documents))))

(define (documents-only table)
  (define documents
    (for/hasheqv ([(number r) (in-hash table)] #:when (record? r))
      (values number (new-document-record number (record-kind r) (record-value r) #f #:version (record-version r)))))
  (struct-copy workspace empty-workspace
               [documents documents]
               [order (list->treelist (sort (hash-keys documents) <))]
               [version (for/sum ([r (in-hash-values documents)]) (add1 (document-record-version r)))]))
