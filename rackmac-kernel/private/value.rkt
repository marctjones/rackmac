#lang racket/base
;; Values (docs/KERNEL.md §3): kinds of document, and the workspace: what is open and how it is arranged, at one moment. All of
;; it is immutable. The documents themselves are the documents service's; whoever has the window makes a workspace of them and
;; its views (workspace.rkt).
(require racket/contract/base racket/treelist racket/path "ambient.rkt" "presentable.rkt")
(provide document-number? root?
         (struct-out document-kind) make-document-kind document-kind-problem
         (struct-out document-record) new-document-record document-modified?
         (struct-out workspace) empty-workspace workspace-document workspace-ref
         (struct-out view-state) view-id? make-view-state
         (struct-out message) make-message message-limit)

;; An open document is named by the number the documents service gave it, which no other gets while Rackmac runs.
(define (document-number? v) (exact-positive-integer? v))
(define (root? v) (or (document-number? v) (eq? v 'workspace)))

;; ---- kinds of document (§3.3) ---------------------------------------------------------------------

;; decode: (bytes #:source path) -> value. encode: value -> bytes. methods: for a kind that a part defines, its functions by
;; name (part-kind.rkt); else #f.
(struct document-kind (name parent value/c decode encode empty files examples doc round-trip methods) #:transparent)

(define (make-document-kind name #:value/c value/c #:decode decode #:encode encode #:empty empty #:examples examples #:doc doc
                            #:parent [parent #f] #:files [files '()] #:round-trip [round-trip 'exact])
  (define kind (document-kind name parent value/c decode encode empty files examples doc round-trip #f))
  (for ([e (in-list (cons (empty) examples))])
    (define problem (document-kind-problem kind e))
    (when problem (raise-arguments-error 'make-document-kind problem "kind" name "example" e)))
  kind)

;; What is wrong with a value of the kind, or #f: it must be the kind's, presentable, and survive its file.
(define (document-kind-problem kind v)
  (define (text x) (presented-text->string (present-text x)))
  (cond
    [(not ((flat-contract-predicate (document-kind-value/c kind)) v)) "the value does not satisfy the kind's value/c"]
    [(not (presentable? v)) "the value cannot be shown as text"]
    [(stand-in-text? (present-text v)) "the value could not be shown as text"]
    [else
     (define bytes ((document-kind-encode kind) v))
     (define again ((document-kind-decode kind) bytes))
     (cond [(not (equal? (text again) (text v))) "decoding what was encoded gives another text"]
           [(and (eq? (document-kind-round-trip kind) 'exact) (not (equal? ((document-kind-encode kind) again) bytes)))
            "encoding what was decoded gives another file"]
           [else #f])]))

;; ---- the workspace (§3.4, §3.5) -------------------------------------------------------------------

;; What is known of an open document. ref, kind, value and version are as the documents service has them. The rest is the
;; window's. source: its file, or #f. content-version: the version of the last change that was somebody's work, and not made in
;; the background. saved-version: the content version that needs no saving, or #f when its content is on no disk, as what is
;; recovered after a crash is. modes: symbols, those turned on last first. derived: name -> what was computed from it.
(struct document-record (ref kind value version source content-version saved-version modes derived)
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
(define (new-document-record ref kind value source #:version [version 0])
  (document-record ref kind value version source version version '() (hasheq)))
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
;; Whose words these are is read, never given.
(define (make-message text #:level [level 'info]) (message text level (current-owner)))
(define message-limit 200)

;; documents: number -> record. order: the numbers of those that have a tab, as they were opened. version: another number for
;; each workspace that differs.
(struct workspace (documents order layout focus views messages version)
  #:transparent
  #:methods gen:presentable
  [(define (present-text w) (parts->text (workspace-parts w)))
   (define (present-title w) "Workspace")
   (define (present-parts w) (workspace-parts w))
   (define (present-part-ref w key)
     (if (document-number? key)
         (hash-ref (workspace-documents w) key #f)
         (for/first ([m (in-treelist (workspace-messages w))] #:when (equal? m key)) m)))])
(define (workspace-parts w)
  (treelist-append (for/treelist ([ref (in-treelist (workspace-order w))]) (hash-ref (workspace-documents w) ref))
                   (workspace-messages w)))
(define empty-workspace (workspace (hasheqv) (treelist) #f #f (hash) (treelist) 0))
(define (workspace-document w ref) (hash-ref (workspace-documents w) ref #f))
(define (workspace-ref w root)
  (cond [(eq? root 'workspace) w]
        [(workspace-document w root) => document-record-value]
        [else (raise-arguments-error 'workspace-ref "no such document is open" "root" root)]))
