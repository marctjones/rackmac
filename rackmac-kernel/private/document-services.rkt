#lang racket/base
;; The services for documents and undo, as the kernel declares them (docs/REDESIGN.md §3.12): their operations, what a
;; caller needs for each, and their cells. What a document, a change or a history is, only their providers know.
(require racket/contract/base "grant.rkt" "kinds.rkt" "presentation-type.rkt" "register.rkt" "service.rkt")
(provide service-kinds document-handle-type)

;; Whether a provider has these operations, each a procedure that takes so many arguments.
(define ((provides? . operations) v)
  (and (hash? v) (immutable? v)
       (for/and ([o (in-list operations)])
         (define f (hash-ref v (car o) #f))
         (and (procedure? f) (procedure-arity-includes? f (cdr o))))))

(define (declare-service! name provides doc #:operations operations #:follows [follows #f])
  (void (register! 'service-slot name #:doc doc
                   (make-service-slot name (flat-named-contract (format "the operations of ~a" name) provides) #f #:doc doc
                                      #:operations operations #:cell-form 'hash #:cell-value (hasheqv) #:follows follows))))

(define change '(documents change))
(define read '(documents read))

;; A document is named by its number, or by a handle that the provider made for some of these operations.
;;   (open kind value)            -> number             (close document) -> void
;;   (read document)              -> snapshot
;;   (commit (listof edit))       -> (listof version), all of them made, or #f and none is
;;   (commit-one document base change note) -> version, or #f; the one that a handle opens
;;   (since document version)     -> (listof commit), oldest first, or #f when the log no longer has them all
;;   (hand document operations)   -> handle
;;   (take-back run)              -> void: what the run changed is changed back
;;   (change-kind document kind)  -> void: its value is one of this kind from now on, such as a text whose file was given another ending
(declare-service! 'documents
                  (provides? '(open . 2) '(close . 1) '(read . 1) '(commit . 1) '(commit-one . 4) '(since . 2) '(hand . 2) '(take-back . 1) '(change-kind . 2))
                  "The open documents: their values, and every change to one."
                  #:operations (hasheq 'open (operation change #t) 'close (operation change #t)
                                       'read (operation read #f) 'since (operation read #f)
                                       'commit (operation change #t) 'commit-one (operation change #t)
                                       'hand (operation change #f) 'take-back (operation '(full) #t) 'change-kind (operation '(full) #t)))

;; It keeps no calls: each undo is a change that documents makes, and those are played again (#938). Its provider looks at the
;; caller itself, since the handles that open a document are of the other service.
;;   (undo document), (redo document) -> version, or #f when there is nothing to undo
;;   (steps document)                 -> labels of what Undo would take back, newest first
;;   (undo-of document source)        -> takes back every step of that source (rackmac/undo), whatever came after: 'done; 'beside when the person has since
;;                                       changed what it did, which stays; 'stuck when
;;                                       it cannot be told from what came after; 'busy when the document changed meanwhile or refused; or #f when there is none
;;   (redo-of document source)        -> does them again, when they are the last of the assistant's that were undone: the same answers but 'beside
(declare-service! 'history (provides? '(undo . 1) '(redo . 1) '(steps . 1) '(undo-of . 2) '(redo-of . 2))
                  "Undo and redo for the open documents."
                  #:operations (hasheq 'undo (operation 'anyone #f) 'redo (operation 'anyone #f) 'steps (operation 'anyone #f)
                                       'undo-of (operation 'anyone #f) 'redo-of (operation 'anyone #f))
                  #:follows 'documents)

(define-registry-kind change-filter
  #:key symbol? #:combine 'all #:role 'commit #:access '(documents change) #:value (and/c procedure? (lambda (f) (procedure-arity-includes? f 2)))
  #:doc "Sees each edit before it is made, with the document's value: gives a change, the same or another, or #f to refuse it.")
(define-registry-kind change-listener
  #:key symbol? #:combine 'all #:role 'commit #:access '(documents read) #:value (and/c procedure? (lambda (f) (procedure-arity-includes? f 1)))
  #:doc "Told of each change to a document, after it.")

(define-presentation-type document-handle
  #:contract handle? #:noun "document" #:doc "One open document, as the documents service hands it out.")

;; The person's settings. It keeps no calls either: what it does to its document, documents makes again.
;;   (open text)                  -> void: the settings as they were saved, or #f for none
;;   (text)                       -> string, to be saved
;;   (set name value scope), (remove name scope) -> void; scope as in the file, or #f for everywhere
;;   (lines)                      -> (listof (list name value scope line)), those in force
;;   (problems)                   -> (listof string)
;;   (hand operations)            -> handle: the settings as a document
;;   (resume)                     -> void: see provide.rkt
(declare-service! 'settings (provides? '(open . 1) '(text . 0) '(set . 3) '(remove . 2) '(lines . 0) '(problems . 0) '(hand . 1) '(resume . 0))
                  "What the person has set, and where."
                  #:operations (hasheq 'open (operation '(full) #f) 'text (operation #f #f) 'set (operation #f #f) 'remove (operation #f #f)
                                       'lines (operation #f #f) 'problems (operation #f #f) 'hand (operation '(full) #f) 'resume (operation '(full) #f))
                  #:follows 'documents)

;; kind -> the service whose provider calls its entries
(define service-kinds (hasheq 'change-filter 'documents 'change-listener 'documents))
