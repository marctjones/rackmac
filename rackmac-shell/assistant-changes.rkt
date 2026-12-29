#lang racket/base
;; What the assistant's last request changed in the open documents (rackmac #969, docs/ASSISTANT.md): marked in the text, and taken back in one step, without
;; what the person typed meanwhile or since. For each document this keeps one change: the one that would take back what the assistant did from the text as it is
;; now. A change of the assistant's is put before it, and past everyone else's it is moved, as Rally moves a step of undo past those of others. Where it takes
;; something out is what the assistant wrote, and what it puts back is what was there.
;;
;; The marks are no part of the document: they are not saved, printed or copied, and go with the next request, Keep or Undo.
(require racket/contract/base racket/list
         (only-in "../rally/rally/editor.rkt" decoration-set decoration-set? style-range text-style virtual-text)
         (only-in "../rally/rally/main.rkt" call-soon)
         (only-in "../rally/rally/text.rkt" change-rebase changes changes-compose changes-replacements sel-range-to selection-main selection-single)
         "../rackmac-kernel/main.rkt" "../rackmac-kernel/part/documents.rkt" (only-in "../rackmac-kernel/part/text.rkt" [document? text?] document-change-edits document-text rope-length rope-ref-string text-change)
         "commands.rkt" "entries.rkt" "menus.rkt" "workspace.rkt")
(provide assistant-change assistant-undo-changes assistant-keep-changes assistant-next-change
 (contract-out
  [begin-request! (-> void?)]                       ; what the one before changed counts as kept
  [request-note (-> hash?)]
  [changed-documents (-> (listof (cons/c exact-positive-integer? exact-positive-integer?)))]    ; with how many places each
  [on-marks-changed! (-> (-> any) void?)]           ; called on any thread
  [before-undo! (-> (-> any) void?)]))              ; called by the command, on its thread, before it looks at what there is to take back

(define label "Assistant\u2019s Change")

;; back: the change of the text at `version` that takes the assistant's out. ours: the versions that its changes made.
(struct tracked (version back ours))
;; request: the number of the one that the marks are of. all: document -> tracked
(struct state (request all))
(define now (box (state 0 (hasheqv))))
(define (update! f)
  (define old (unbox now))
  (define new (f old))
  (cond [(eq? old new) (void)]
        [(box-cas! now old new) (void)]
        [else (update! f)]))

(define tell-of-marks (box void))
(define (on-marks-changed! proc) (set-box! tell-of-marks proc))
(define (marks-changed!) (call-soon show-marks!) (void ((unbox tell-of-marks))))
;; The marks are computed for every document that is changed, so their entry is there only while there are some: otherwise each key would pay for it.
(define shown #f)      ; the entry's registration; only the window's thread uses it
(define (show-marks!)
  (define any? (positive? (hash-count (state-all (unbox now)))))
  (cond [(and any? shown) (derive-again! 'assistant-changes)]
        [any? (set! shown (register! 'derived 'assistant-changes (derived marks 0 #:of 'record #:paper? #f) #:doc "Marks for what the assistant's last request changed."))]
        [shown (unregister! shown) (set! shown #f)]))
(define do-before-undo (box void))
(define (before-undo! proc) (set-box! do-before-undo proc))

(define (begin-request!)
  (update! (lambda (s) (state (add1 (state-request s)) (hasheqv))))
  (marks-changed!))

;; ---- following the documents ---------------------------------------------------------------------------

(define (note-of c key) (hash-ref (commit-note c) key #f))
(define (text-at value) (document-text value))
;; A kind may change more than the text, such as a property; only the text matters here.
(define (as-changes change value) (changes (rope-length (text-at value)) (document-change-edits change)))
(define (nothing-to-do t) (null? (changes-replacements (tracked-back t))))

;; Its own changes, and those that Undo and Redo make of them: these go by the label of the step. And the kernel's, when it takes back a command of its that was stopped.
(define (assistants? c t)
  (define takes (and (eq? (commit-by c) 'kernel) (note-of c 'takes-back)))
  (or (equal? (note-of c 'label) label) (and t takes (memv (cdr takes) (tracked-ours t)) #t)))

;; t after the commit that follows it.
(define (after t c)
  (define v (commit-version c))
  (define value (commit-after c))
  (cond
    [(assistants? c t)
     (define back (changes-compose (as-changes (commit-inverse c) value) (tracked-back t)))
     (tracked v (without-same back (text-at value)) (cons v (tracked-ours t)))]
    [else
     (define-values (back _) (change-rebase (tracked-back t) (as-changes (commit-change c) (commit-before c))))
     (tracked v back (tracked-ours t))]))
;; What would put back the very words that are there is no change any more.
(define (without-same back text)
  (define all (changes-replacements back))
  (define others (filter (lambda (r) (not (equal? (rope-ref-string text (first r) (second r)) (third r)))) all))
  (if (= (length all) (length others)) back (changes (rope-length text) others)))

(define (hear c)
  (define number (commit-document c))
  (define marks? #f)      ; whether they are others than the text's own movement makes of them
  (update!
   (lambda (s)
     (define t (hash-ref (state-all s) number #f))
     (define (with t) (state (state-request s) (if (and t (not (nothing-to-do t))) (hash-set (state-all s) number t) (hash-remove (state-all s) number))))
     (set! marks? #f)
     (cond
       [(not (commit-after c)) (if t (with #f) s)]                                     ; it was closed
       [t
        (define missed (if (= (commit-version c) (add1 (tracked-version t))) (list c) (call-service 'documents 'since number (tracked-version t))))
        (define new (and missed (for/fold ([t t]) ([c (in-list missed)] #:when (> (commit-version c) (tracked-version t))) (after t c))))
        (set! marks? (or (not new) (nothing-to-do new) (not (eq? (tracked-ours new) (tracked-ours t)))))
        (if (> (commit-version c) (tracked-version t)) (with new) s)]
       [(equal? (note-of c 'group) (group-of (state-request s)))
        (define before (commit-before c))
        (set! marks? #t)
        (with (after (tracked (sub1 (commit-version c)) (changes (rope-length (text-at before)) '()) '()) c))]
       [else s])))
  (when marks? (marks-changed!)))
(void (register! 'change-listener 'assistant-changes hear))

(define (group-of request) (list 'assistant request))

;; ---- the marks -------------------------------------------------------------------------------------------

;; As tracked changes in a Word document look, on a light and on a dark ground, and not by colour alone.
(define added (text-style #:color "#2a9d4a" #:underline 'line))
(define removed (text-style #:color "#d9453d" #:strike 'line))
(define most-shown 80)
(define (what-went s)
  (define line (regexp-replace* #px"\\s*\n\\s*" s " \u21b5 "))
  (if (> (string-length line) most-shown) (string-append (substring line 0 most-shown) "\u2026") line))

(define (marks record)
  (define t (hash-ref (state-all (unbox now)) (document-record-ref record) #f))
  (cond
    [(not t) #f]
    ;; it is on its way: until then those that are there have moved with the text
    [(not (= (tracked-version t) (document-record-version record))) (hash-ref (document-record-derived record) 'assistant-changes #f)]
    [else
     (decoration-set
      (append*
       (for/list ([r (in-list (changes-replacements (tracked-back t)))])
         (define-values (from to was) (apply values r))
         (append (if (string=? was "") '() (list (virtual-text from (what-went was) #:style removed #:joins 'after)))
                 (if (< from to) (list (style-range from to added #:priority 2)) '())))))]))
(void
 (register! 'selection-decorations 'assistant-changes
            (lambda (record _selection) (let ([its (hash-ref (document-record-derived record) 'assistant-changes #f)]) (if (decoration-set? its) (list its) '())))))

(define (changed-documents)
  (sort (for/list ([(number t) (in-hash (state-all (unbox now)))]) (cons number (length (changes-replacements (tracked-back t))))) < #:key car))

;; ---- the commands ----------------------------------------------------------------------------------------

;; Those of one request are one step of Undo, as long as nothing else was done between them.
(define-command (assistant-change [edits text-edits-type] [version number-type])
  #:title label #:help "Makes a change to the text that the assistant offered."
  #:applies (lambda (ctx) (text? (context-value ctx))) #:repeatable? #f
  (edit-document! ctx edits #:base version #:label label #:group (group-of (state-request (unbox now))) #:author "Assistant"))

;; What goes with a change of the last request that is made by another command, such as one of a table's cells.
(define (request-note) (hasheq 'label label 'author "Assistant" 'group (group-of (state-request (unbox now)))))

(define (any? _ctx) (pair? (hash-keys (state-all (unbox now)))))

(define-command (assistant-undo-changes)
  #:title "&Undo the Assistant\u2019s Changes" #:help "Takes back all that the assistant\u2019s last request changed, and leaves what you typed yourself." #:applies any? #:repeatable? #f
  (begin
    ((unbox do-before-undo))
    (for ([number (in-list (map car (changed-documents)))]) (take-back! number 5))))
(define (take-back! number tries)
  (define t (hash-ref (state-all (unbox now)) number #f))
  (when t
    (define s (call-service 'documents 'read number))
    (define done?
      (and (= (snapshot-version s) (tracked-version t))
           (begin
             ;; gone first, so that this change is not followed as somebody's
             (update! (lambda (s) (state (state-request s) (hash-remove (state-all s) number))))
             (call-service 'documents 'commit-one number (snapshot-version s) (text-change (snapshot-value s) (changes-replacements (tracked-back t)))
                           (hasheq 'label "Undo Assistant\u2019s Changes")))))
    (cond [done? (marks-changed!)]
          [(zero? tries)
           (update! (lambda (s) (state (state-request s) (hash-set (state-all s) number t))))
           (raise-user-error "The changes could not be taken back here.")]
          [else (update! (lambda (s) (if (hash-has-key? (state-all s) number) s (state (state-request s) (hash-set (state-all s) number t)))))
                (sleep 0.02)
                (take-back! number (sub1 tries))])))

(define-command (assistant-keep-changes)
  #:title "&Keep the Assistant\u2019s Changes" #:help "Takes away the marks and leaves the text as it is." #:applies any? #:repeatable? #f
  (begin (update! (lambda (s) (state (state-request s) (hasheqv)))) (marks-changed!)))

(define (its-places ctx)
  (define t (and (context-document ctx) (hash-ref (state-all (unbox now)) (context-document ctx) #f)))
  (if t (changes-replacements (tracked-back t)) '()))
(define-command (assistant-next-change)
  #:title "Show Ne&xt Change of the Assistant\u2019s" #:help "Selects the next place in this document that the assistant\u2019s last request changed." #:repeatable? #f
  #:applies (lambda (ctx) (and (context-view ctx) (pair? (its-places ctx))))
  (let* ([all (its-places ctx)]
         [selection (view-state-selection (view-of (context-workspace ctx) (context-view ctx)))]
         [after (if selection (sel-range-to (selection-main selection)) -1)]
         [next (or (findf (lambda (r) (> (first r) after)) all) (first all))])
    (arrange! (view-change (context-view ctx) (with-view (view-of (context-workspace ctx) (context-view ctx)) #:selection (selection-single (first next) (second next)))))))

;; In the Edit menu too, since the change is in the document; the part `assistant` has the menu of its own.
(void (register! 'menu-item 'edit-assistant-undo-changes (menu-item '(when-it-applies assistant-undo-changes) 'edit 10 30)))
