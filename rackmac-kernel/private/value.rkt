#lang racket/base
;; Values (docs/KERNEL.md §3): docrefs, gen:document, document kinds, document records and the workspace. Everything here
;; is an immutable value; changing one is transaction.rkt's.
(require racket/generic racket/contract/base racket/treelist racket/path "presentable.rkt" "history.rkt" "ambient.rkt")
(provide (struct-out docref) root? settings-docref
         gen:document document? document-encode document-summary
         (struct-out document-kind) make-document-kind document-kind-problem
         (struct-out document-record) document-modified? new-document-record
         (struct-out workspace) empty-workspace workspace-document workspace-ref workspace-next-docref
         (struct-out view-state) view-id? make-view-state
         (struct-out message) make-message message-limit)

;; ---- roots (§3.1) ---------------------------------------------------------------------------------

(struct docref (n)
  #:authentic
  #:methods gen:equal+hash
  [(define (equal-proc a b rec) (= (docref-n a) (docref-n b)))
   (define (hash-proc a rec) (docref-n a))
   (define (hash2-proc a rec) (docref-n a))]
  #:property prop:custom-write (lambda (d port mode) (fprintf port "#<docref:~a>" (docref-n d))))
(define (root? v) (or (docref? v) (eq? v 'workspace)))
(define settings-docref (docref 0))

;; ---- documents (§3.2, §3.3) -----------------------------------------------------------------------

(define-generics document
  (document-encode document)     ; -> bytes?
  (document-summary document))   ; -> string?, one line

;; methods: for a kind that a part defines, its functions by name (part-kind.rkt); else #f, and its values have their own.
(struct document-kind (name parent value/c decode empty files examples doc round-trip type generator place-message methods)
  #:transparent)

(define (make-document-kind name #:value/c value/c #:decode decode #:empty empty #:examples examples #:doc doc
                            #:parent [parent #f] #:files [files '()] #:round-trip [round-trip 'exact] #:type [type #f]
                            #:generator [generator #f] #:place-message [place-message #f])
  (define kind (document-kind name parent value/c decode empty files examples doc round-trip type generator place-message #f))
  (for ([e (in-list (cons (empty) examples))])
    (define problem (document-kind-problem kind e))
    (when problem (raise-arguments-error 'make-document-kind problem "kind" name "example" e)))
  kind)

;; What is wrong with a value of the kind, or #f: it must be the kind's, a document, presentable, and survive its file.
(define (document-kind-problem kind v)
  (define (text x) (presented-text->string (present-text x)))
  (cond
    [(not ((flat-contract-predicate (document-kind-value/c kind)) v)) "the value does not satisfy the kind's value/c"]
    [(not (document? v)) "the value does not implement gen:document"]
    [(not (presentable? v)) "the value does not implement gen:presentable"]
    [(stand-in-text? (present-text v)) "the value could not be shown as text"]
    [else
     (define again ((document-kind-decode kind) (document-encode v)))
     (cond [(eq? (document-kind-round-trip kind) 'lossy)
            (and (not (equal? (text again) (text v))) "decoding what was encoded gives another text")]
           [else (and (not (equal? again v)) "decoding what was encoded gives another value")])]))

;; ---- the workspace (§3.4, §3.5) -------------------------------------------------------------------

;; content-version: the version of the last change that was not derived data. A word count does not make a note modified.
;; saved-version: the content version that needs no saving, which a document begins with, or #f when its content is work that
;; is on no disk, as what is recovered after a crash is.
(struct document-record (ref kind value source version content-version saved-version modes history)
  #:transparent
  #:methods gen:presentable
  [(define (present-text r) (text-of-value (document-record-value r)))
   (define (present-title r) (record-title r))
   (define (present-key r) (document-record-ref r))
   (define (present-cells r) (list (record-title r)))])
;; Outside #:methods, where the name means the public function with its fallbacks.
(define (text-of-value v) (present-text v))
(define (record-title r)
  (define source (document-record-source r))
  (if source (path->string (file-name-from-path source)) "Untitled"))
(define (new-document-record ref kind value source)
  (document-record ref kind value source 0 0 0 '() empty-history))
(define (document-modified? r)
  (define saved (document-record-saved-version r))
  (or (not saved) (> (document-record-content-version r) saved)))

(struct view-state (ref presentation selection scroll modes) #:transparent)
(define (make-view-state ref #:presentation [presentation 'text] #:selection [selection #f] #:scroll [scroll #f]
                         #:modes [modes '()])
  (view-state ref presentation selection scroll modes))
(define (view-id? v) (or (symbol? v) (exact-nonnegative-integer? v)))

(struct message (text level owner)
  #:transparent
  #:methods gen:presentable
  [(define (present-text m) (message-text m))])
;; Whose words these are is read, never given, as a transaction's origin is.
(define (make-message text #:level [level 'info]) (message text level (current-owner)))
(define message-limit 200)

;; next: the number the next opened document gets. It only grows, so a docref is never used twice, not even after
;; the opening is undone.
(struct workspace (documents order layout focus views messages version history next)
  #:transparent
  #:methods gen:presentable
  [(define (present-text w) (parts->text (workspace-parts w)))
   (define (present-title w) "Workspace")
   (define (present-parts w) (workspace-parts w))
   (define (present-part-ref w key)
     (if (docref? key)
         (hash-ref (workspace-documents w) key #f)
         (for/first ([m (in-treelist (workspace-messages w))] #:when (equal? m key)) m)))])
(define (workspace-parts w)
  (treelist-append (for/treelist ([ref (in-treelist (workspace-order w))]) (hash-ref (workspace-documents w) ref))
                   (workspace-messages w)))
(define empty-workspace (workspace (hash) (treelist) #f #f (hash) (treelist) 0 empty-history 1))
(define (workspace-document w ref) (hash-ref (workspace-documents w) ref #f))
(define (workspace-ref w root)
  (cond [(eq? root 'workspace) w]
        [(workspace-document w root) => document-record-value]
        [else (raise-arguments-error 'workspace-ref "no such document is open" "root" root)]))
(define (workspace-next-docref w) (docref (workspace-next w)))
