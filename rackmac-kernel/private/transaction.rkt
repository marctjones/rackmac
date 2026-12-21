#lang racket/base
;; Transactions as data, and applying one as a pure function (docs/KERNEL.md §4.1 to §4.3, §4.7). The running editor's
;; state is store.rkt's; nothing here touches it.
(require (for-syntax racket/base racket/syntax syntax/parse) racket/generic racket/treelist
         "change.rkt" "value.rkt" "history.rkt" "ambient.rkt" "errors.rkt")
(provide open-change close-change view-change focus-change layout-change message-change saved-change source-change
         mode-change
         open-change? close-change? close-change-ref message-change? message-change-message open-change-kind
         (struct-out transaction) (struct-out origin) make-transaction
         apply-transaction with-base with-change root-version
         record-in-history undo-transaction redo-transaction history-labels restore-histories)

;; ---- the workspace's own changes ------------------------------------------------------------------

;; Each is a small struct whose apply takes a workspace. None shifts anything another refers to (documents and views are
;; named by ids), so all are neutral, and one computed for an older workspace still means the same thing.
(define-syntax (define-workspace-change stx)
  (syntax-parse stx
    [(_ (name:id field:id ...) (w:id) body ...)
     (define/with-syntax (field-of ...)
       (for/list ([f (in-list (syntax->list #'(field ...)))]) (format-id #'name "~a-~a" #'name f)))
     #'(struct name (field ...)
         #:transparent
         #:sealed   ; what a confined owner may commit is told by the struct, so nothing else may pass for one
         #:methods gen:change
         [(define (change-apply c w) (let ([field (field-of c)] ...) body ...))
          (define (change-rebase c over) c)
          (define (change-neutral? c) #t)])]))

(define (need-document who w ref)
  (or (workspace-document w ref) (raise-stale "~a: the document is not open" who)))
(define (set-record w r) (struct-copy workspace w [documents (hash-set (workspace-documents w) (document-record-ref r) r)]))

(define-workspace-change (open-change kind value source) (w)
  (define ref (workspace-next-docref w))
  (values (struct-copy workspace w
                       [documents (hash-set (workspace-documents w) ref (new-document-record ref kind value source))]
                       [order (treelist-add (workspace-order w) ref)]
                       [next (add1 (workspace-next w))])
          (close-change ref)))

(define-workspace-change (close-change ref) (w)
  (when (equal? ref settings-docref) (raise-refused "the settings document is always open"))
  (define record (need-document 'close-change w ref))
  (define shown (for/hash ([(id v) (in-hash (workspace-views w))] #:when (equal? (view-state-ref v) ref)) (values id v)))
  (define at (treelist-index-of (workspace-order w) ref))
  (values (struct-copy workspace w
                       [documents (hash-remove (workspace-documents w) ref)]
                       [order (treelist-delete (workspace-order w) at)]
                       [views (for/hash ([(id v) (in-hash (workspace-views w))] #:unless (hash-has-key? shown id)) (values id v))]
                       [focus (and (not (hash-has-key? shown (workspace-focus w))) (workspace-focus w))])
          (reopen-change record at shown (workspace-focus w))))

;; Only an inverse: the same record, with its history, back where it was.
(define-workspace-change (reopen-change record at shown focus) (w)
  (define ref (document-record-ref record))
  (values (struct-copy workspace w
                       [documents (hash-set (workspace-documents w) ref record)]
                       [order (treelist-insert (workspace-order w) (min at (treelist-length (workspace-order w))) ref)]
                       [views (for/fold ([views (workspace-views w)]) ([(id v) (in-hash shown)]) (hash-set views id v))]
                       [focus focus])
          (close-change ref)))

(define-workspace-change (view-change id view) (w)
  (when view (need-document 'view-change w (view-state-ref view)))
  (define old (hash-ref (workspace-views w) id #f))
  (define refocus? (and (not view) (equal? (workspace-focus w) id)))
  (define back (view-change id old))
  (values (struct-copy workspace w
                       [views (if view (hash-set (workspace-views w) id view) (hash-remove (workspace-views w) id))]
                       [focus (if refocus? #f (workspace-focus w))])
          (if refocus? (change-sequence (list back (focus-change id))) back)))

(define-workspace-change (focus-change id) (w)
  (when (and id (not (hash-has-key? (workspace-views w) id))) (raise-stale "focus-change: there is no view ~a" id))
  (values (struct-copy workspace w [focus id]) (focus-change (workspace-focus w))))

(define-workspace-change (layout-change layout) (w)
  (values (struct-copy workspace w [layout layout]) (layout-change (workspace-layout w))))

(define-workspace-change (message-change message) (w)
  (define all (treelist-add (workspace-messages w) message))
  (define kept (if (> (treelist-length all) message-limit) (treelist-drop all (- (treelist-length all) message-limit)) all))
  (values (struct-copy workspace w [messages kept]) (messages-change (workspace-messages w))))
(define-workspace-change (messages-change messages) (w)
  (values (struct-copy workspace w [messages messages]) (messages-change (workspace-messages w))))

(define-workspace-change (saved-change ref version) (w)
  (define r (need-document 'saved-change w ref))
  (values (set-record w (struct-copy document-record r [saved-version version])) (saved-change ref (document-record-saved-version r))))

(define-workspace-change (source-change ref source) (w)
  (define r (need-document 'source-change w ref))
  (values (set-record w (struct-copy document-record r [source source])) (source-change ref (document-record-source r))))

;; target: a docref or a view id. Turning a mode on puts it in front of the others, where the scope chain looks first.
(define-workspace-change (mode-change target mode on?) (w)
  (define others (remq mode (target-modes w target)))
  (set-modes w target (if on? (cons mode others) others)))
(define-workspace-change (modes-change target modes) (w) (set-modes w target modes))
(define (target-modes w target)
  (cond [(docref? target) (document-record-modes (need-document 'mode-change w target))]
        [(hash-ref (workspace-views w) target #f) => view-state-modes]
        [else (raise-stale "mode-change: there is no view ~a" target)]))
(define (set-modes w target modes)
  (define back (modes-change target (target-modes w target)))
  (values (if (docref? target)
              (set-record w (struct-copy document-record (workspace-document w target) [modes modes]))
              (struct-copy workspace w
                           [views (hash-update (workspace-views w) target (lambda (v) (struct-copy view-state v [modes modes])))]))
          back))

;; ---- transactions (§4.2) --------------------------------------------------------------------------

;; Both are opaque and sealed: struct-info on a transparent one, or a subtype of an open one, would hand any code a
;; constructor, and with it another's name.
(define-syntax-rule (define-opaque name (field ...) (accessor ...))
  (struct name (field ...)
    #:sealed
    #:property prop:equal+hash
    (list (lambda (a b rec) (and (rec (accessor a) (accessor b)) ...))
          (lambda (v rec) (+ (rec (accessor v)) ...))
          (lambda (v rec) (+ (rec (accessor v)) ...)))
    #:property prop:custom-write
    (lambda (v port mode)
      (fprintf port "#<~a" 'name)
      (begin (write-string " " port) (print (accessor v) port)) ...
      (write-string ">" port))))
(define-opaque origin (owner event command run) (origin-owner origin-event origin-command origin-run))
(define-opaque transaction (root change base label undoable? origin)
  (transaction-root transaction-change transaction-base transaction-label transaction-undoable? transaction-origin))

;; The origin is read from the kernel's parameters, never given, so code cannot sign another's name.
(define (current-origin)
  (define run (current-run))
  (origin (current-owner) (and run (active-run-event run)) (and run (active-run-command run)) (and run (active-run-id run))))

;; Messages and saved marks are never undo steps, whoever asks.
(define (make-transaction root change #:base base #:label [label #f] #:undoable? [undoable? #t])
  (transaction root change base label (and undoable? (not (or (message-change? change) (saved-change? change)))) (current-origin)))
(define (with-base tx base) (struct-copy transaction tx [base base]))
(define (with-change tx change) (struct-copy transaction tx [change change]))

(define (root-version w root)
  (cond [(eq? root 'workspace) (workspace-version w)]
        [(workspace-document w root) => document-record-version]
        [else #f]))

;; ---- applying (§4.3) ------------------------------------------------------------------------------

(define (apply-transaction w tx)
  (define root (transaction-root tx))
  (define version (root-version w root))
  (unless version (raise-stale "apply-transaction: the document is not open"))
  (unless (= version (transaction-base tx))
    (raise-stale "apply-transaction: the change was made for version ~a, and the current one is ~a" (transaction-base tx) version))
  (define change (transaction-change tx))
  (define-values (new inverse) (if (eq? root 'workspace) (change-apply change w) (apply-to-document w root tx)))
  (define next (struct-copy workspace new [version (add1 (workspace-version w))]))
  (values next (struct-copy transaction tx [change inverse] [base (root-version next root)])))

(define (apply-to-document w ref tx)
  (define r (workspace-document w ref))
  (define change (transaction-change tx))
  (define-values (value inverse) (change-apply change (document-record-value r)))
  (define version (add1 (document-record-version r)))
  ;; Derived data (not undoable, and moving nothing) leaves a note as unmodified as it was.
  (define derived? (and (not (transaction-undoable? tx)) (change-neutral? change)))
  (define record
    (struct-copy document-record r
                 [value value] [version version]
                 [content-version (if derived? (document-record-content-version r) version)]))
  (define views
    (if (change-neutral? change)
        (workspace-views w)
        (for/fold ([views (workspace-views w)])
                  ([(id v) (in-hash (workspace-views w))] #:when (equal? (view-state-ref v) ref))
          (hash-set views id (struct-copy view-state v [selection (change-map-selection change (view-state-selection v))])))))
  (values (struct-copy workspace (set-record w record) [views views]) inverse))

;; ---- history (§4.7) -------------------------------------------------------------------------------

;; Undo and redo are ordinary transactions whose change also says which step the history goes to.
(struct history-step-change (change from to)
  #:transparent
  #:methods gen:change
  [(define/generic apply-inner change-apply)
   (define/generic inner-neutral? change-neutral?)
   (define/generic map-inner change-map-selection)
   (define (change-apply c value)
     (define-values (new inverse) (apply-inner (history-step-change-change c) value))
     (values new (history-step-change inverse (history-step-change-to c) (history-step-change-from c))))
   (define (change-rebase c over)
     (define inner (rebase-inner (history-step-change-change c) over))
     (and inner (struct-copy history-step-change c [change inner])))
   (define (change-neutral? c) (inner-neutral? (history-step-change-change c)))
   (define (change-map-selection c selection) (map-inner (history-step-change-change c) selection))])
(define (rebase-inner c over) (change-rebase c over))

(define (root-history w root)
  (cond [(eq? root 'workspace) (workspace-history w)]
        [(workspace-document w root) => document-record-history]
        [else #f]))
(define (set-root-history w root h)
  (cond [(eq? root 'workspace) (struct-copy workspace w [history h])]
        [(workspace-document w root) => (lambda (r) (set-record w (struct-copy document-record r [history h])))]
        [else w]))

;; w, the workspace tx gave, with tx in its root's history.
(define (record-in-history w tx inverse #:time time #:previous-run [previous-run #f] #:group-ms [group-ms 500])
  (define root (transaction-root tx))
  (define h (root-history w root))
  (define c (transaction-change tx))
  (define o (transaction-origin tx))
  (cond
    [(not h) w]
    [(history-step-change? c)
     (unless (= (history-step-change-from c) (history-current h)) (raise-stale "undo: the document has moved on"))
     (set-root-history w root (history-move h (history-step-change-to c) (history-step-change-change (transaction-change inverse))))]
    [(transaction-undoable? tx)
     (set-root-history w root
                       (history-record h c (transaction-change inverse) #:label (transaction-label tx) #:run (origin-run o)
                                       #:time time #:group (and (eq? (origin-event o) 'person) (origin-command o))
                                       #:previous-run previous-run #:group-ms group-ms))]
    [else (set-root-history w root (history-transform h c))]))

;; Stop's rollback leaves no step and no mark: each root that is still there gets the history it had in `before`, and a
;; document its content's version, since its content is what it was.
(define (restore-histories w before)
  (for/fold ([w (struct-copy workspace w [history (workspace-history before)])]) ([(ref r) (in-hash (workspace-documents before))])
    (define now (workspace-document w ref))
    (if now
        (set-record w (struct-copy document-record now
                                   [history (document-record-history r)] [content-version (document-record-content-version r)]))
        w)))

(define ((history-transaction next verb) w root)
  (define h (root-history w root))
  (define-values (change label to) (if h (next h) (values #f #f #f)))
  (and change
       (make-transaction root (history-step-change change (history-current h) to) #:base (root-version w root)
                         #:label (if label (string-append verb " " label) verb))))
(define undo-transaction (history-transaction history-undo "Undo"))
(define redo-transaction (history-transaction history-redo "Redo"))

(define (history-labels w root)
  (define h (root-history w root))
  (if h (values (history-undo-labels h) (history-redo-labels h)) (values '() '())))
