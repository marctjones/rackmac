#lang racket/base
;; What is computed from a document in the background, such as how a note looks when it is formatted:
;;
;;   (register! 'derived 'markdown-look (derived formatted-look 40) #:scope (in-kind 'markdown))
;;
;; The procedure is given the document's value, once nothing has changed it for so many milliseconds. What it gives is in the
;; record's `derived` under the entry's name. It is no part of the document: nobody undoes or saves it. A decoration set there
;; moves with each edit until the next one is computed.
(require racket/contract/base racket/treelist (only-in "../rally/main.rkt" call-after call-soon signal-observe! signal-peek)
         "../rackmac-kernel/main.rkt" "registry-changes.rkt" "workspace.rkt")
(provide (contract-out [struct derived ([compute (-> any/c any/c)] [pause exact-nonnegative-integer?])]))

(struct derived (compute pause) #:transparent)
(define-registry-kind derived
  #:key symbol? #:value derived? #:role 'task #:access '(documents read)
  #:doc "Something computed from a document in the background.")

;; Of one value of one document. asked: the content version it was last wanted for. computing?: whether a task is at it; there is
;; never more than one. Only Rally's interface thread uses these.
(struct job (asked computing?) #:transparent)
(define jobs (hash))   ; (cons document name) -> job
(define (set-job! key j) (set! jobs (hash-set jobs key j)))

;; What the last look was at: a caret that moved, or a message, asks for nothing.
(define seen (cons #f #f))
(define (look-at! w)
  (define r (current-registry))
  (define now (cons (workspace-documents w) (registry-generation r)))
  (unless (and (eq? (car seen) (car now)) (eqv? (cdr seen) (cdr now)))
    (set! seen now)
    (look-again! w r)))
(define (look-again! w r)
  (define wanted
    (for*/hash ([number (in-treelist (workspace-order w))] [e (in-list (resolve-every 'derived (root-scope-chain w r number)))])
      (values (cons number (entry-key e)) e)))
  ;; whoever registered it is gone, or it no longer applies here
  (for* ([(number record) (in-hash (workspace-documents w))] [name (in-hash-keys (document-record-derived record))]
         #:unless (hash-has-key? wanted (cons number name)))
    (arrange! (derived-change number (document-record-version record) name #f)))
  (set! jobs (for/hash ([(key j) (in-hash jobs)] #:when (hash-has-key? wanted key)) (values key j)))
  (for ([(key e) (in-hash wanted)])
    (define version (document-record-content-version (workspace-document w (car key))))
    (define j (hash-ref jobs key (lambda () (job #f #f))))
    (unless (eqv? (job-asked j) version)
      (set-job! key (job version (job-computing? j)))
      (unless (job-computing? j) (compute-after-pause! key e version)))))

(define (compute-after-pause! key e version)
  (void (call-after (derived-pause (entry-value e))
                    (lambda ()
                      (define j (hash-ref jobs key #f))
                      (when (and j (eqv? (job-asked j) version) (not (job-computing? j))) (compute! key e j))))))

(define (compute! key e j)
  (define record (workspace-document (signal-peek workspace-signal) (car key)))
  (when record
    (define asked (document-record-content-version record))
    (set-job! key (job asked #t))
    (spawn-task #:name (cdr key)
                (lambda (_w)
                  ;; whatever becomes of it, the next one may start
                  (dynamic-wind
                   void
                   (lambda ()
                     (define made ((derived-compute (entry-value e)) (document-record-value record)))
                     (arrange! (derived-change (car key) (document-record-version record) (cdr key) made)))
                   (lambda () (call-soon (lambda () (ended! key e asked)))))))))
(define (ended! key e computed)
  (define j (hash-ref jobs key #f))
  (when j
    (set-job! key (job (job-asked j) #f))
    (unless (eqv? (job-asked j) computed) (compute-after-pause! key e (job-asked j)))))

(void (signal-observe! workspace-signal look-at!)
      (signal-observe! (registry-signal) (lambda (_) (look-at! (signal-peek workspace-signal)))))
