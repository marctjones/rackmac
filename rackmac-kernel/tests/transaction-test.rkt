#lang racket/base
;; Changes, transactions and undo as values (#879, #880), and undo on the running store.
(require rackunit racket/list rackcheck "../main.rkt" "support.rkt" (only-in "../private/kstate.rkt" current-kstate kstate-replace!) "generators.rkt"
         (only-in "../../rally/rally-text/main.rkt" selection-cursor selection-main sel-range-head property-set-put empty-property-set property-set->list decoration-set decoration-mark decoration-set->list decoration-from))

(define many (make-config #:tests 300))
(define-syntax-rule (check-law name config body) (test-case name (check-property config body)))
(define (value-after c v) (let-values ([(new _i) (change-apply c v)]) new))
(define (applied-both c v) (let-values ([(new inverse) (change-apply c v)]) (cons new inverse)))

;; ---- the text kind --------------------------------------------------------------------------------

(define gen:value+two
  (gen:let ([v gen:text-value] [a (gen:edits (text-value-length v))] [b (gen:edits (text-value-length v))]) (list v a b)))

(define (rich v)   ; with a property and a decoration field wherever there is text
  (define n (text-value-length v))
  (if (< n 3)
      v
      (value-after (text-change '() #:effects (list (set-field 'marks (decoration-set (list (decoration-mark 1 (sub1 n) (hasheq)) (decoration-mark 0 2 (hasheq)))))
                                                    (set-field 'count n)))
                   (make-text-value (text-value-string v) #:properties (property-set-put empty-property-set 0 2 'bold #t)))))
(define (same? a b)
  (define (marks v) (let ([m (text-value-field v 'marks)]) (and m (for/list ([d (decoration-set->list m)]) (decoration-from d)))))
  (and (equal? (text-value-string a) (text-value-string b))
       (equal? (property-set->list (text-value-properties a)) (property-set->list (text-value-properties b)))
       (equal? (marks a) (marks b)) (equal? (text-value-field a 'count) (text-value-field b 'count))))

(check-law "a text change and its inverse, with properties and decorations" many
           (property ([x gen:value+two])
             (define v (rich (first x)))
             (define r (applied-both (text-change (second x)) v))
             (check-true (same? (value-after (cdr r) (car r)) v))))

(check-law "rebasing agrees with the other order, for edits that do not touch" many
           (property ([x gen:value+two])
             (define-values (v a b) (values (first x) (text-change (second x)) (text-change (third x))))
             (define one (value-after (change-rebase b a) (value-after a v)))   ; never raises, whatever they are
             (define two (value-after (change-rebase a b) (value-after b v)))
             (when (apart? (second x) (third x)) (check-equal? (text-value-string one) (text-value-string two)))))

(check-law "a merged change does both, and so does a sequence" many
           (property ([x (gen:let ([v gen:text-value] [a (gen:edits (text-value-length v))]
                                   [b (gen:edits (text-value-length (value-after (text-change a) v)))]) (list v (text-change a) (text-change b)))])
             (define-values (v a b) (apply values x))
             (define both (value-after b (value-after a v)))
             (define merged (change-merge a b))   ; #f when b is away from what a changed
             (when merged (check-equal? (value-after merged v) both))
             (define s (change-sequence (list a b)))
             (define r (applied-both s v))
             (check-equal? (car r) both)
             (check-equal? (value-after (cdr r) (car r)) v)))

(check-law "equal values have equal hash codes" many
           (property ([v gen:text-value])
             (define same (value-after (text-change (list (list 0 0 "a"))) v))
             (define other (make-text-value (string-append "a" (text-value-string v))))
             (check-equal? same other)
             (check-equal? (equal-hash-code same) (equal-hash-code other))))

(test-case "an effect moves with the edits it is rebased over"
  (define c (text-change '() #:effects (list (set-field 'marks (decoration-set (list (decoration-mark 1 2 (hasheq))))))))
  (define moved (change-rebase c (text-change '((0 0 "xx")))))
  (check-equal? (decoration-from (first (decoration-set->list (text-value-field (value-after moved (make-text-value "xxabc")) 'marks)))) 3))

;; ---- transactions ---------------------------------------------------------------------------------

;; Versions and the next docref only grow; the rest must be as it was.
(define (visible w)
  (list (for/hash ([(ref r) (in-hash (workspace-documents w))])
          (values ref (list (document-record-kind r) (document-record-value r) (document-record-source r) (document-record-saved-version r) (document-record-modes r))))
        (workspace-order w) (workspace-layout w) (workspace-focus w) (workspace-views w) (workspace-messages w)))

(check-law "a transaction and its inverse give an equal workspace" many
           (property ([w+c (gen:bind gen:document-workspace (lambda (w) (gen:map (gen:workspace-change w) (lambda (c) (cons w c)))))])
             (define w (car w+c))
             (define-values (after inverse) (apply-transaction w (make-transaction 'workspace (cdr w+c) #:base (workspace-version w))))
             (define-values (back _again) (apply-transaction after inverse))
             (check-equal? (visible back) (visible w))))

(test-case "a transaction against another version is refused"
  (define w (current-workspace))
  (check-exn exn:fail:kernel:stale? (lambda () (apply-transaction w (make-transaction 'workspace (focus-change #f) #:base (add1 (workspace-version w)))))))

(test-case "the origin is read, never given, and neither it nor a transaction can be taken apart"
  (define tx (make-transaction 'workspace (focus-change #f) #:base 0))
  (check-equal? (owner-id (origin-owner (transaction-origin tx))) 'kernel)
  (for ([v (list tx (transaction-origin tx))])
    (define-values (type hidden?) (struct-info v))
    (check-false type))
  (check-exn #rx"sealed" (lambda () (struct forged origin ()) (forged person-owner 'person #f #f)))
  (check-exn #rx"sealed" (lambda () (struct forged transaction ()) forged)))

(test-case "a confined owner's message is its own, and nothing passes for one"
  (define (commit-messages o-id make)
    (define-values (o status) (with-owner o-id 'confined (lambda () (task-commit! (make-transaction 'workspace (make) #:base (workspace-version (current-workspace)))) (void))))
    (define refused? (for/or ([r (reports-about o-id)]) (eq? (report-level r) 'refused)))
    (unless (pair? status) (unload o))
    refused?)
  (check-false (commit-messages 'talks (lambda () (message-change (make-message "mine")))))
  (define theirs (make-message "the kernel's"))
  (check-true (commit-messages 'pretends (lambda () (message-change theirs))))
  (define-values (type _s) (struct-info (message-change theirs)))
  (check-exn #rx"sealed" (lambda () (make-struct-type 'disguised type 0 0))))

(test-case "the settings document stays open; a document's kind must exist and accept the value"
  (define (try c) (task-commit! (make-transaction 'workspace c #:base (workspace-version (current-workspace)))))
  (check-equal? (try (close-change settings-docref)) 'stale)
  (check-exn exn:fail:kernel:unknown? (lambda () (try (open-change 'nothing 1 #f))))
  (check-exn #rx"value of the document's kind" (lambda () (try (open-change 'text "a string" #f)))))

;; ---- the store ------------------------------------------------------------------------------------

(test-case "a list commits all or nothing"
  (define ref (open! "x"))
  (check-equal? (task-commit! (list (insert ref 0 "a") (insert ref 0 "b" #:base 99))) 'stale)
  (check-equal? (text-now ref) "x")
  (check-equal? (task-commit! (list (insert ref 0 "a") (insert ref 1 "b"))) 'committed)
  (check-equal? (text-now ref) "axb"))

(test-case "every view's caret moves with the text"
  (define ref (open! "hello"))
  (open-view! ref 'left #:selection (selection-cursor 2))
  (open-view! ref 'right #:selection (selection-cursor 5))
  (task-commit! (insert ref 3 "XX"))
  (define (caret id) (sel-range-head (selection-main (view-state-selection (hash-ref (workspace-views (current-workspace)) id)))))
  (check-equal? (list (caret 'left) (caret 'right)) '(2 7)))

(test-case "the store's event: at once when behind, else at the next commit"
  (define ref (open! "x"))
  (define version (workspace-version (current-workspace)))
  (check-pred workspace? (sync/timeout 0 (store-evt (sub1 version))))
  (check-false (sync/timeout 0 (store-evt version)))
  (define waiting (thread (lambda () (sync (store-evt version)))))
  (task-commit! (insert ref 0 "a"))
  (check-not-false (sync/timeout 2 waiting)))

;; ---- undo -----------------------------------------------------------------------------------------

(define-command (edit [edits-of value-type]) #:title "Edit" #:help "Applies edits, each group a commit."
  (for ([edits (in-list edits-of)])
    (define record (context-record (context-refresh ctx)))
    (commit! (make-transaction (context-document ctx) (text-change edits) #:base (document-record-version record)))))

;; A model of undo: the texts one can go back to, now, and the ones one can go forward to.
(check-law "undo and redo go through the texts between the runs, whatever is derived in between" (make-config #:tests 120)
           (property ([ops (gen:list (gen:choice (gen:const 'undo) (gen:const 'redo) (gen:const 'derive) (gen:const 'close)
                                                 (gen:list gen:natural #:max-length 3)) #:max-length 14)])
             (define ref (open! "start of it"))
             (define ctx (context-on ref))
             (define (do! tx) (when tx (check-equal? (task-commit! tx) 'committed)))
             (for/fold ([past '()] [now "start of it"] [future '()] #:result (void)) ([op (in-list ops)])
               (define-values (p n f)
                 (case op
                   [(undo) (do! (undo-transaction (current-workspace) ref)) (if (null? past) (values past now future) (values (cdr past) (car past) (cons now future)))]
                   [(redo) (do! (redo-transaction (current-workspace) ref)) (if (null? future) (values past now future) (values (cons now past) (car future) (cdr future)))]
                   [(derive) (do! (make-transaction ref (text-change '() #:effects (list (set-field 'n (length past)))) #:base (root-version (current-workspace) ref) #:undoable? #f))
                             (values past now future)]
                   ;; Closed and reopened by the workspace's undo, a document has its history still.
                   [(close) (do! (make-transaction 'workspace (close-change ref) #:base (workspace-version (current-workspace))))
                            (do! (undo-transaction (current-workspace) 'workspace))
                            (values past now future)]
                   [else
                    (define groups (for/list ([n (in-list op)]) (list (list 0 (min n (string-length now) 1) (format "~a" n)))))
                    (run-command 'edit ctx #:arguments (list groups))
                    (define after (text-now ref))
                    (if (null? groups) (values past now future) (values (cons now past) after '()))]))
               (check-equal? (text-now ref) n)
               (values p n f))
             ;; and out of the workspace's own undo again
             (do! (make-transaction 'workspace (close-change ref) #:base (workspace-version (current-workspace)) #:undoable? #f))))

;; A kind that is no text at all goes through the same functions (#879, #880).
(struct tally (count)
  #:transparent
  #:methods gen:document [(define (document-encode t) (string->bytes/utf-8 (number->string (tally-count t)))) (define (document-summary t) "A tally")]
  #:methods gen:presentable [(define (present-text t) (number->string (tally-count t)))])
(struct count-up (by)
  #:transparent
  #:methods gen:change [(define (change-apply c t) (values (tally (+ (tally-count t) (count-up-by c))) (count-up (- (count-up-by c)))))
                        (define (change-rebase c over) c)])
(define tally-kind
  (make-document-kind 'tally #:value/c tally? #:decode (lambda (bytes #:source [source #f]) (tally (string->number (bytes->string/utf-8 bytes))))
                      #:empty (lambda () (tally 0)) #:examples (list (tally 0) (tally -5)) #:doc "A number."))
(register! 'document-kind 'tally tally-kind)

(define gen:tally (gen:map (gen:integer-in -1000 1000) tally))
(check-law "decode after encode gives the value back: text, and a kind that is no text" many
           (property ([t gen:tally] [v gen:text-value])
             (check-equal? ((document-kind-decode tally-kind) (document-encode t)) t)
             (check-equal? ((document-kind-decode text-kind) (document-encode v)) v)))
(check-law "undo and redo of a kind that is no text" (make-config #:tests 40)
           (property ([start gen:tally] [steps (gen:list (gen:integer-in -9 9) #:max-length 6)])
             (define ref (open! start #:kind 'tally))
             (define (now) (workspace-ref (current-workspace) ref))
             (define seen
               (for/fold ([seen (list start)]) ([by (in-list steps)])
                 (task-commit! (make-transaction ref (count-up by) #:base (root-version (current-workspace) ref)))
                 (cons (now) seen)))
             (for ([was (in-list (cdr seen))])
               (task-commit! (undo-transaction (current-workspace) ref))
               (check-equal? (now) was))
             (check-false (undo-transaction (current-workspace) ref))
             (for ([was (in-list (cdr (reverse seen)))])
               (task-commit! (redo-transaction (current-workspace) ref))
               (check-equal? (now) was))
             (check-false (redo-transaction (current-workspace) ref))))

(test-case "a compare-and-set that fails for no reason is tried again; a second writer still fails loudly (#924)"
  ;; On an ARM processor about one in ten million does here, with nobody else writing; hence so many (some 2 s). The loop
  ;; is idle.
  (define last
    (for/fold ([s (current-kstate)]) ([_ (in-range 100000000)]) (kstate-replace! s)))
  (check-eq? (current-kstate) last)
  (define read-too-early (current-kstate))
  (kstate-replace! read-too-early)
  (check-exn #rx"from two places at once" (lambda () (kstate-replace! read-too-early))))

(test-case "a refused group leaves the text, its marks and every caret as they were"
  (define ref (open! "hello"))
  (open-view! ref 'refused #:selection (selection-cursor 4))
  (task-commit! (make-transaction ref (text-change '() #:effects (list (set-field 'marks (decoration-set (list (decoration-mark 1 3 (hasheq)))))))
                                  #:base (root-version (current-workspace) ref) #:undoable? #f))
  (define before (current-workspace))
  (define-values (guard _) (with-owner 'no-z 'trusted (lambda () (register! 'commit-filter 'no-z (lambda (tx w) (and (not (equal? (transaction-label tx) "z")) tx)) #:scope (in-document ref)))))
  (check-equal? (task-commit! (list (insert ref 0 "a") (insert ref 1 "z" #:label "z"))) 'stale)
  (check-eq? (current-workspace) before)
  (unload guard))

(test-case "undo passes over a change that is not a step, moving with it"
  (define ref (open! "abc"))
  (task-commit! (insert ref 3 "d"))
  (task-commit! (insert ref 0 ">>" #:undoable? #f))
  (task-commit! (undo-transaction (current-workspace) ref))
  (check-equal? (text-now ref) ">>abc")
  (task-commit! (redo-transaction (current-workspace) ref))
  (check-equal? (text-now ref) ">>abcd"))

(test-case "typing is joined within the pause and not beyond it, nor across another command"
  (define now (box 0))
  (define-values (o _)
    (with-owner 'test-clock 'service (lambda () (register! 'service 'clock (provider 'test (lambda () (unbox now)) "Test")))))
  (define (choose! v) (task-commit! (make-transaction settings-docref (setting-change 'services.clock v) #:base (root-version (current-workspace) settings-docref))))
  (choose! 'test)
  (define ref (open! ""))
  (define (type! s at) (set-box! now at) (run-command 'edit (context-on ref #:source 'key) #:arguments (list (list (list (list 0 0 s))))))
  (type! "a" 1000) (type! "b" 1400) (type! "c" 1800) (type! "d" 2400)
  (define (steps) (let-values ([(undo _) (history-labels (current-workspace) ref)]) (length undo)))
  (check-equal? (steps) 2)
  (type! "e" 2500)
  (check-equal? (steps) 2)
  (run-command 'edit (context-on ref) #:arguments '(()))
  (type! "f" 2600)
  (check-equal? (steps) 3)
  (choose! 'default)
  (unload o))

(test-case "a document is modified by a change, not by derived data, and saved by a mark"
  (define ref (open! "x" #:source (string->path "/tmp/x.txt")))
  (define (modified?) (document-modified? (workspace-document (current-workspace) ref)))
  (check-false (modified?))
  (task-commit! (make-transaction ref (text-change '() #:effects (list (set-field 'n 1))) #:base 0 #:undoable? #f))
  (check-false (modified?))
  (task-commit! (insert ref 0 "a"))
  (check-true (modified?))
  (task-commit! (make-transaction 'workspace (saved-change ref (root-version (current-workspace) ref)) #:base (workspace-version (current-workspace))))
  (check-false (modified?)))
