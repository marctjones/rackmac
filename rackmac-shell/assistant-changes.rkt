#lang racket/base
;; What the assistant changed in the open documents (rackmac #969, docs/ASSISTANT.md): the queue of the requests of this conversation, each undone and redone
;; as one, and marks in the text for what the last one changed.
;;
;; Undo is the history part's, which has each request's steps under a source of their own (rackmac/undo). So the Undo key and this queue have one record, and what
;; the person typed stays. Here is only which request changed which document, as the commits tell.
;;
;; For the marks this keeps, for each document, the change that would take back what the last request did from the text as it is now. A change of the assistant's is
;; put before it, and past everyone else's it is moved. Where it takes something out is what the assistant wrote, and what it puts back is what was there.
;; The marks are no part of the document: they are not saved, printed or copied, and go with the next request, Keep or Undo.
(require racket/contract/base racket/list racket/match
         (only-in "../rally/rally/editor.rkt" decoration-set decoration-set? style-range text-style virtual-text)
         (only-in "../rally/rally/main.rkt" call-soon)
         (only-in "../rally/rally/text.rkt" change-compose sel-range-to selection-main selection-single)
         "../rackmac-kernel/main.rkt" "../rackmac-kernel/part/documents.rkt" "../rackmac-kernel/part/undo.rkt"
         (only-in "../rackmac-kernel/part/text.rkt" [document? text?] change-places change-rebase document-change? document-change-edits document-text rope-ref-string)
         (only-in "../rackmac-kernel/private/part-kind.rkt" kind-change? kind-change-data)
         "commands.rkt" (only-in "document-pane.rkt" show-place!) "entries.rkt" "late.rkt" "menus.rkt" (except-in "workspace.rkt" kind-change))
(require-late "../rackmac-sheets/main.rkt" workbook? workbook-cells-between)
(provide assistant-change assistant-undo-changes assistant-redo-changes assistant-undo-from assistant-redo-to assistant-keep-changes assistant-next-change
 asked-number asked-words asked-documents asked-state
 (contract-out
  [begin-request! (-> string? void?)]               ; the person's words; the marks of the one before go
  [request-note (-> hash?)]
  [begin-queue! (-> void?)]                         ; for another conversation
  [requests (-> (listof asked?))]                 ; those that changed something, newest first
  [changed-documents (-> (listof (cons/c exact-positive-integer? exact-nonnegative-integer?)))]    ; with how many marked places each
  [on-changes! (-> (-> any) void?)]                 ; called on any thread when the marks or the queue are others
  [on-words-kept! (-> (-> string? any) void?)]      ; called with what to tell the person, when undoing left words of theirs in what was changed
  [before-undo! (-> (-> any) void?)]))              ; called by the command, on its thread, before it looks at what there is to take back

(define label "Assistant\u2019s Change")

;; One request: its number, the person's words, and each document that it changed -> 'done, 'undone, or 'gone when it is undone and a later request changed something.
(struct asked (number words documents) #:transparent)
(define (asked-state r)
  (define all (hash-values (asked-documents r)))
  (for/or ([s (in-list '(done undone gone))]) (and (memq s all) s)))
;; back: the change of the document at `version` that takes the last request's out. ours: the versions that its changes made.
(struct tracked (version back ours))
;; last: the number of the last request, whichever conversation it was of. queue: the requests of this one, newest first. all: document -> tracked
(struct state (last queue all))
(define now (box (state 0 '() (hasheqv))))
(define (update! f)
  (define old (unbox now))
  (define new (f old))
  (cond [(eq? old new) (void)]
        [(box-cas! now old new) (void)]
        [else (update! f)]))
(define (requests) (filter asked-state (state-queue (unbox now))))
(define (marks-gone s) (struct-copy state s [all (hasheqv)]))

(define tell-of-changes (box void))
(define (on-changes! proc) (set-box! tell-of-changes proc))
(define tell-of-words (box void))
(define (on-words-kept! proc) (set-box! tell-of-words proc))
(define (marks-changed!) (call-soon show-marks!) (void ((unbox tell-of-changes))))
;; The marks are computed for every document that is changed, so their entry is there only while there are some: otherwise each key would pay for it.
(define shown #f)      ; the entry's registration; only the window's thread uses it
(define (show-marks!)
  (define any? (positive? (hash-count (state-all (unbox now)))))
  (cond [(and any? shown) (derive-again! 'assistant-changes)]
        [any? (set! shown (register! 'derived 'assistant-changes (derived marks 0 #:of 'record #:paper? #f) #:doc "Marks for what the assistant's last request changed."))]
        [shown (unregister! shown) (set! shown #f)]))
(define do-before-undo (box void))
(define (before-undo! proc) (set-box! do-before-undo proc))

(define (begin-request! words)
  (update! (lambda (s) (let ([n (add1 (state-last s))]) (state n (cons (asked n words (hasheqv)) (state-queue s)) (hasheqv)))))
  (marks-changed!))
(define (begin-queue!)
  (update! (lambda (s) (state (state-last s) '() (hasheqv))))
  (marks-changed!))

;; ---- following the documents ---------------------------------------------------------------------------

(define (note-of c key [otherwise #f]) (hash-ref (commit-note c) key otherwise))
;; The number of the request that made this change, or whose change it undoes or does again; #f for everyone else's.
(define (request-of c)
  (match (or (note-of c 'source) (note-of c 'moves))
    [(? assistant-source? (list _ n)) n]
    [_ #f]))

;; The queue after a commit that is of request n.
(define (queue-after queue c n)
  (define purpose (note-of c 'purpose 'edit))
  (define changed (hash 'edit 'done 'redo 'done 'undo 'undone))
  (for/list ([r (in-list queue)])
    (cond [(= (asked-number r) n) (with-document r (commit-document c) (hash-ref changed purpose 'done))]
          ;; what was undone before it is not done again after it
          [(eq? purpose 'edit) (struct-copy asked r [documents (for/hasheqv ([(d s) (in-hash (asked-documents r))]) (values d (if (eq? s 'undone) 'gone s)))])]
          [else r])))
(define (with-document r number state) (struct-copy asked r [documents (hash-set (asked-documents r) number state)]))
(define (without-document r number) (struct-copy asked r [documents (hash-remove (asked-documents r) number)]))

;; t after the commit that follows it, or #f when there are no marks any more: it was all undone, or its kind of change cannot say.
(define (after t c last)
  (define v (commit-version c))
  (define takes (and (eq? (commit-by c) 'kernel) (note-of c 'takes-back)))      ; the kernel's, for a command of the assistant's that was stopped
  (define ours? (eqv? (request-of c) last))
  (cond
    [(and ours? (eq? (note-of c 'purpose) 'undo)) #f]
    [(or ours? (and takes (memv (cdr takes) (tracked-ours t))))
     (define back (change-compose (commit-inverse c) (tracked-back t)))
     (and back (tracked v back (cons v (tracked-ours t))))]
    [else
     (define-values (back _) (change-rebase (tracked-back t) (commit-change c)))
     (and back (tracked v back (tracked-ours t)))]))
(define (begun c) (tracked (commit-version c) (commit-inverse c) (list (commit-version c))))

(define (hear c)
  (define number (commit-document c))
  (define n (request-of c))
  (define tell? #f)      ; whether there is more to show than the text's own movement makes of it
  (update!
   (lambda (s)
     (define t (hash-ref (state-all s) number #f))
     (define queue (cond [(not (commit-after c)) (for/list ([r (in-list (state-queue s))]) (without-document r number))]       ; it was closed
                         [n (queue-after (state-queue s) c n)]
                         [else (state-queue s)]))
     (define (with t) (state (state-last s) queue (if t (hash-set (state-all s) number t) (hash-remove (state-all s) number))))
     (define next
       (cond
         [(not (commit-after c)) #f]
         [(and t (<= (commit-version c) (tracked-version t))) t]
         [t
          (define missed (if (= (commit-version c) (add1 (tracked-version t))) (list c) (call-service 'documents 'since number (tracked-version t))))
          (and missed (for/fold ([t t]) ([c (in-list missed)] #:break (not t) #:when (> (commit-version c) (tracked-version t))) (after t c (state-last s))))]
         [(and (eqv? n (state-last s)) (not (eq? (note-of c 'purpose) 'undo))) (begun c)]
         [else #f]))
     (set! tell? (or (and n #t) (not (commit-after c)) (not (eq? (and t #t) (and next #t))) (and t next (not (eq? (tracked-ours next) (tracked-ours t))))))
     (if (or t next n (not (commit-after c))) (with next) s)))
  (when tell? (marks-changed!)))
(void (register! 'change-listener 'assistant-changes hear))

;; ---- the marks -------------------------------------------------------------------------------------------

;; As tracked changes in a Word document look, on a light and on a dark ground, and not by colour alone.
(define added (text-style #:color "#2a9d4a" #:underline 'line))
(define removed (text-style #:color "#d9453d" #:strike 'line))
(define most-shown 80)
(define (what-went s)
  (define line (regexp-replace* #px"\\s*\n\\s*" s " \u21b5 "))
  (if (> (string-length line) most-shown) (string-append (substring line 0 most-shown) "\u2026") line))

;; A workbook's change has the one of before and the one of after: (list sheet row column) for each cell that is another, which the sheets part marks. None
;; when rows or columns moved, since its cells have other places then.
(define (cells-between change)
  (match (kind-change-data change)
    [(cons (? workbook? before) (? workbook? after)) (or (workbook-cells-between before after) '())]
    [_ '()]))
;; value: the document's as t knows it, or #f. What back puts in and takes out: (list from to was). What changes no text, such as a word that Track Changes strikes out, has no words of its own to show.
(define (places t value)
  (define back (tracked-back t))
  (cond
    [(kind-change? back) (cells-between back)]
    [(not (document-change? back)) '()]
    [else
     (define text (and value (document-text value)))
     ;; what would put back the very words that are there is no change any more
     (define edits (filter (lambda (e) (not (and text (equal? (rope-ref-string text (first e) (second e)) (third e))))) (document-change-edits back)))
     (define others
       (for/list ([p (in-list (change-places back))]
                  #:unless (= (car p) (cdr p))
                  #:unless (for/or ([e (in-list (document-change-edits back))]) (and (<= (first e) (cdr p)) (<= (car p) (second e)))))
         (list (car p) (cdr p) "")))
     (sort (append edits others) < #:key first)]))

(define (marks record)
  (define t (hash-ref (state-all (unbox now)) (document-record-ref record) #f))
  (cond
    [(not t) #f]
    ;; it is on its way: until then those that are there have moved with the text
    [(not (= (tracked-version t) (document-record-version record))) (hash-ref (document-record-derived record) 'assistant-changes #f)]
    [(kind-change? (tracked-back t)) (cells-between (tracked-back t))]
    [else
     (decoration-set
      (append*
       (for/list ([p (in-list (places t (document-record-value record)))])
         (match-define (list from to was) p)
         (append (if (string=? was "") '() (list (virtual-text from (what-went was) #:style removed #:joins 'after)))
                 (if (< from to) (list (style-range from to added #:priority 2)) '())))))]))
(void
 (register! 'selection-decorations 'assistant-changes
            (lambda (record _selection) (let ([its (hash-ref (document-record-derived record) 'assistant-changes #f)]) (if (decoration-set? its) (list its) '())))))

(define (changed-documents)
  (sort (for*/list ([(number t) (in-hash (state-all (unbox now)))] [its (in-value (places-now number t))] #:when its) (cons number (length its))) < #:key car))
;; #f when the document was closed, or has nothing of it left.
(define (places-now number t)
  (define s (with-handlers ([exn:fail? (lambda (_) #f)]) (call-service 'documents 'read number)))
  (define its (and s (places t (and (= (snapshot-version s) (tracked-version t)) (snapshot-value s)))))
  (and its (or (pair? its) (not (text? (snapshot-value s)))) its))

;; ---- the commands ----------------------------------------------------------------------------------------

;; All of one request is one step of Undo.
(define-command (assistant-change [edits text-edits-type] [version number-type])
  #:title label #:help "Makes a change to the text that the assistant offered."
  #:applies (lambda (ctx) (text? (context-value ctx))) #:repeatable? #f
  (edit-document! ctx edits #:base version #:label label #:source (assistant-source (state-last (unbox now))) #:author "Assistant"))

;; What goes with a change of the last request that another command makes, such as one of a table's cells.
(define (request-note) (hasheq 'label label 'author "Assistant" 'source (assistant-source (state-last (unbox now)))))

(define ((any-that-is? wanted) _ctx) (and (next-to wanted) #t))
;; The last request that is done, or the first that Redo would do again; #f for none.
(define (next-to wanted)
  (define its (filter (lambda (r) (eq? (asked-state r) wanted)) (requests)))
  (and (pair? its) (asked-number (if (eq? wanted 'done) (first its) (last its)))))

(define-command (assistant-undo-changes)
  #:title "&Undo the Assistant\u2019s Changes" #:help "Takes back all that your last request to the assistant changed, and leaves what you typed yourself. Again takes back the request before it."
  #:applies (any-that-is? 'done) #:repeatable? #f
  (begin
    ((unbox do-before-undo))      ; more may come until then
    (let ([n (next-to 'done)]) (when n (undo-from! n)))))
(define-command (assistant-undo-from [request number-type])
  #:title "Undo from a Request to the Assistant" #:help "Takes back what the assistant changed for one of your requests and for all after it." #:repeatable? #f #:applies (any-that-is? 'done)
  (begin ((unbox do-before-undo)) (undo-from! request)))
(define-command (assistant-redo-to [request number-type])
  #:title "Redo up to a Request to the Assistant" #:help "Does again what you had taken back, up to one of your requests to the assistant." #:repeatable? #f #:applies (any-that-is? 'undone)
  (redo-to! request))
(define-command (assistant-redo-changes)
  #:title "&Redo the Assistant\u2019s Changes" #:help "Does again what the assistant had changed for the request that you took back last." #:applies (any-that-is? 'undone) #:repeatable? #f
  (let ([n (next-to 'undone)]) (when n (redo-to! n))))

(define (undo-from! n)
  (move! (filter (lambda (r) (>= (asked-number r) n)) (requests)) 'done 'undo-of 'undone))
(define (redo-to! n)
  (move! (reverse (filter (lambda (r) (<= (asked-number r) n)) (requests))) 'undone 'redo-of 'done))

;; Each request in turn, in every document where it stands as wanted; the commits tell the queue.
(define (move! its wanted operation to)
  (for* ([r (in-list its)] [number (in-list (sort (hash-keys (asked-documents r)) <))] #:when (eq? (hash-ref (asked-documents r) number) wanted))
    (case (try-to-move number operation (assistant-source (asked-number r)) 5)
      [(beside) ((unbox tell-of-words) (format "You had changed some of the same words in ~a. What you wrote there was left." (or (title-of number) "a document")))]
      [(stuck) (raise-user-error (format "This could not be done in ~a, because the same place was changed again since. Undo goes back step by step." (or (title-of number) "a document")))]
      [(busy) (raise-user-error (format "This could not be done in ~a, which is being changed or can only be read." (or (title-of number) "a document")))]
      [else (void)])
    ;; when nothing was left of it to undo, there was no commit
    (update! (lambda (s) (struct-copy state s [queue (for/list ([q (in-list (state-queue s))])
                                                       (if (and (= (asked-number q) (asked-number r)) (hash-has-key? (asked-documents q) number)) (with-document q number to) q))]))))
  (marks-changed!))
(define (title-of number) (let ([r (workspace-document (current-workspace) number)]) (and r (document-name r))))
(define (try-to-move number operation source tries)
  (define answer (call-service 'history operation number source))
  (cond [(and (eq? answer 'busy) (positive? tries)) (sleep 0.02) (try-to-move number operation source (sub1 tries))]
        [else answer]))

(define-command (assistant-keep-changes)
  #:title "&Keep the Assistant\u2019s Changes" #:help "Takes away the marks and leaves the text as it is. You can still undo the request." #:repeatable? #f
  #:applies (lambda (_ctx) (positive? (hash-count (state-all (unbox now)))))
  (begin (update! marks-gone) (marks-changed!)))

(define (its-places ctx)
  (define t (and (context-document ctx) (hash-ref (state-all (unbox now)) (context-document ctx) #f)))
  (or (and t (places-now (context-document ctx) t)) '()))
(define last-cell (box #f))        ; the cell of a sheet that was shown last: a sheet's view has no selection that is known here
(define-command (assistant-next-change)
  #:title "Show Ne&xt Change of the Assistant\u2019s" #:help "Selects the next place in this document that the assistant\u2019s last request changed." #:repeatable? #f
  #:applies (lambda (ctx) (and (context-view ctx) (pair? (its-places ctx))))
  (let* ([all (its-places ctx)]
         [selection (view-state-selection (view-of (context-workspace ctx) (context-view ctx)))]
         [after (if selection (sel-range-to (selection-main selection)) -1)]
         [next (if (string? (first (first all)))
                   (cond [(member (unbox last-cell) all) => (lambda (rest) (if (null? (cdr rest)) (first all) (cadr rest)))] [else (first all)])
                   (or (findf (lambda (r) (> (first r) after)) all) (first all)))])
    (cond [(string? (first next)) (set-box! last-cell next) (let ([view (context-view ctx)]) (call-soon (lambda () (show-place! view next))))]
          [else (arrange! (view-change (context-view ctx) (with-view (view-of (context-workspace ctx) (context-view ctx)) #:selection (selection-single (first next) (second next)))))])))

;; In the Edit menu too, since the change is in the document; the part `assistant` has the menu of its own.
(void (register! 'menu-item 'edit-assistant-undo-changes (menu-item '(when-it-applies assistant-undo-changes) 'edit 10 30)))
(void (register! 'menu-item 'edit-assistant-redo-changes (menu-item '(when-it-applies assistant-redo-changes) 'edit 10 31)))
