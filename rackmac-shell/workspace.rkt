#lang racket/base
;; What is open in the window, as one immutable workspace and as one Rally signal of it. Everything the window shows is computed
;; from the signal, so nothing here has to be told to redraw.
;;
;; The documents are the documents service's. The tabs, the views with their carets, the focus and the messages are kept here,
;; with what the window knows of each document: its file, what was saved, its modes, and what was computed from it. All of that
;; follows a document by the commits in its log that it has not seen yet, whenever it is asked for. So it does not matter who
;; changed the document, or in which order anybody is told.
;;
;; A command, which runs on the kernel's loop, changes the window with arrange!; everything else here runs on Rally's interface
;; thread. That thread waits for the loop to answer, for a moment (run-from-window!). What is typed while a command holds the loop is
;; kept beside the workspace until its turn comes (waiting.rkt, typing.rkt), and the texts are shown with it: shown-signal. The loop
;; waits for the interface thread in one case only, a recording that is played (ask-window!), and the window then answers while it waits.
(require racket/async-channel racket/contract/base racket/list racket/treelist
         (only-in "../rally/rally/main.rkt" call-after call-soon signal signal? signal-map signal-observe! signal-peek signal-post! signal-set! with-transaction)
         (only-in "../rally/rally/dock.rkt" dock-layout dock-layout? dock-panes dock-selected? dock-tabs)
         (only-in "../rally/rally/transfer.rkt" request-clipboard)
         (only-in "../rally/rally/editor.rkt" caret change-map-selection changes changes-map-pos make-selection sel-range-empty? sel-range-from sel-range-head sel-range-to
                  selection-main-index selection-ranges
                  decoration-set-map decoration-set? selection-cursor)
         "../rackmac-kernel/main.rkt" "../rackmac-kernel/part/documents.rkt"
         (only-in "../rackmac-kernel/part/text.rkt" change? change-apply document-change? document-change-edits document-text document? rope-length)
         (only-in "chosen.rkt" on-tell-person!) "waiting.rkt")
(provide
 (contract-out
  [workspace-signal signal?]
  ;; The same, with what waits for its turn made already in the texts, and in the carets and decorations of their views. For what shows a text, and
  ;; for the copies of unsaved work. Commands and their positions are for the workspace itself.
  [shown-signal signal?]
  [subject-signal signal?]
  [chosen-subject (-> (listof presented?) subject?)]
  [run! (->* ((or/c #f view-id?) symbol?) (#:source symbol? #:subject subject?) #:rest list? any)]
  [run-from-window! (->* ((or/c #f view-id?) symbol?) (#:source symbol? #:subject subject?) #:rest list? any)]
  ;; For typing.rkt. A change is for the text that the window shows; #f when that is no longer what it was. waiting-change!, for the loop: this one's turn has
  ;; come, in this run. The change is then for the version that comes with it; two #f when there is none any more.
  [add-waiting! (-> view-id? exact-positive-integer? change? (or/c #f document-number?))]
  [waiting-change! (-> document-number? exact-positive-integer? any/c (values (or/c #f change?) (or/c #f exact-nonnegative-integer?)))]
  [drop-waiting! (-> document-number? exact-positive-integer? void?)]     ; one that was answered, if it is still there
  ;; The same workspace for the menus and the toolbar, which ask of every command whether it applies there. While a person types it is an older one, so that a letter does
  ;; not wait for that; a tenth of a second after the last one it is this one again. A command that is run asks for itself, so a key is never refused by the older one.
  [settled-signal signal?]
  [show-latest! (->* () (#:typed? boolean? #:from-others? boolean?) void?)]
  ;; What is typed in a field of a view and is not in its document yet, such as in a cell of a table, goes there. Whether it did, or there was none.
  [finish-typing! (-> view-id? boolean?)]
  [finish-typing-with! (-> (-> view-id? any/c) void?)]
  ;; Before a view closes: what is typed is in its document, and no command that may still change it is running. Otherwise the person is told.
  [ready-to-close? (-> view-id? boolean?)]
  [tell-of-news! (-> any/c void?)]                                      ; for other threads: the window shows the latest soon
  [wait-answering (-> evt? (or/c #f real?) any)]
  [ask-window! (-> (-> any/c) any)]          ; for a command: what thunk gives on the interface thread
  [focus-commands (-> (hash/c symbol? procedure? #:immutable #t) void?)]
  [focus-does? (-> (or/c 'copy 'cut 'paste) signal?)]
  [paster-in-focus (-> (or/c #f (-> string? any)))]                  ; on the window's thread, as what it gives
  [do-in-focus! (-> (or/c 'copy 'cut 'paste) boolean?)]               ; whether it did
  [run-in-focus! (->* ((or/c #f view-id?) symbol?) (#:source symbol? #:subject subject?) #:rest list? any)]
  ;; Each step is one of those below. change-workspace! shows them at once; arrange! is for a command and for work in the background.
  [change-workspace! (-> step/c ... void?)]
  [arrange! (-> step/c ... void?)]
  [failure-told (-> exn? step/c)]                                     ; the message that says why a command failed
  [open-change (->* (document-number? (or/c #f path?)) (#:origin (or/c #f origin?)) step/c)]   ; a tab's worth of a document that the service has opened
  [close-change (-> document-number? step/c)]                         ; with its views; the service closes it after
  [view-change (-> view-id? view-state? step/c)]
  [focus-change (-> (or/c #f view-id?) step/c)]
  [layout-change (-> dock-layout? step/c)]
  [message-change (-> message? step/c)]
  [saved-change (-> document-number? (or/c #f exact-nonnegative-integer?) step/c)]
  [source-change (-> document-number? (or/c #f path?) step/c)]
  [kind-change (-> document-number? symbol? step/c)]                  ; what was computed from it as the kind it was is gone; the service is told before
  [mode-change (-> view-id? symbol? boolean? step/c)]
  [derived-change (-> document-number? exact-nonnegative-integer? symbol? any/c step/c)]   ; computed from this version of it; #f for none
  [update-view! (->* (view-id?) (#:selection any/c #:scroll any/c #:opens (listof exact-positive-integer?)) void?)]   ; opens: the ids of folds
  [with-view (->* (view-state?) (#:selection any/c #:scroll any/c #:modes (listof symbol?) #:folds (listof fold?)) view-state?)]
  [struct fold ([id exact-positive-integer?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])]
  [view-of (-> workspace? view-id? (or/c #f view-state?))]
  [view-record (-> workspace? view-id? (or/c #f document-record?))]
  [shown-layout (-> workspace? dock-layout?)]
  [active-view (-> workspace? (or/c #f view-id?))]))

(define step/c (-> workspace? workspace?))

;; ---- what is kept ---------------------------------------------------------------------------------

;; table: the documents service's, up to which the workspace has followed. queues: document -> what waits for its turn there, if something does.
;; runs: document -> the run that changed it last, and where the carets were before (begun).
;; since: document -> what changed in the text that a person sees there since the window last showed it, newest first, or #f when that is not known.
(struct kept (table workspace queues since runs) #:authentic)
;; version: of the run's first commit. value: the document before it. selections: view -> selection, of those that the person has not moved since.
(struct begun (run version value selections) #:authentic)
(define the-kept (box (kept (open-documents) empty-workspace (hasheqv) (hasheqv) (hasheqv))))

;; f: from what is kept, which has followed the documents, to what is to be. It runs again when another change came first. Every workspace that differs
;; has a number of its own.
(define (update-kept! f)
  (define old (unbox the-kept))
  (define made (of-open-documents (f (follow old (open-documents)))))
  (define-values (before after) (values (kept-workspace old) (kept-workspace made)))
  (define new (if (eq? after before) made (struct-copy kept made [workspace (struct-copy workspace after [version (add1 (workspace-version before))])])))
  (cond [(eq? new old) old]
        [(box-cas! the-kept old new) new]
        [else (update-kept! f)]))
;; A tab goes before the service closes its document, so follow does not see that one go. What is left of it here would keep its content in memory.
(define (of-open-documents k)
  (define open (workspace-documents (kept-workspace k)))
  (define (of-open h) (for/fold ([h h]) ([number (in-list (hash-keys h))] #:unless (hash-has-key? open number)) (hash-remove h number)))
  (define-values (queues since runs) (values (of-open (kept-queues k)) (of-open (kept-since k)) (of-open (kept-runs k))))
  (if (and (eq? queues (kept-queues k)) (eq? since (kept-since k)) (eq? runs (kept-runs k)))
      k
      (struct-copy kept k [queues queues] [since since] [runs runs])))
(define (update! f) (kept-workspace (update-kept! (lambda (k) (struct-copy kept k [workspace (f (kept-workspace k))])))))
(define (kept-now)
  (define k (unbox the-kept))
  (if (eq? (kept-table k) (open-documents)) k (update-kept! values)))
(define (workspace-now) (kept-workspace (kept-now)))
(void (register! 'workspace-source 'window workspace-now))

;; ---- following the documents ------------------------------------------------------------------------

(define (follow k table)
  (if (eq? (kept-table k) table)
      k
      (for/fold ([k (struct-copy kept k [table table])]) ([(number r) (in-hash (workspace-documents (kept-workspace k)))])
        (define its (hash-ref table number #f))
        (cond [(not its)
               (kept table ((close-change number) (kept-workspace k)) (hash-remove (kept-queues k) number) (hash-remove (kept-since k) number) (hash-remove (kept-runs k) number))]
              [(and (eq? (record-value its) (document-record-value r)) (= (record-version its) (document-record-version r))) k]
              [else (follow-document k r its)]))))

(define (follow-document k r its)
  (define missed (commits-after r its))
  (define number (document-record-ref r))
  (define w (kept-workspace k))
  (define record
    (struct-copy document-record (if missed (for/fold ([r r]) ([c (in-list missed)]) (after-commit r c)) (struct-copy document-record r [derived (hasheq)]))
                 [value (record-value its)] [version (record-version its)]
                 [content-version (content-version-of its (and missed (document-record-content-version r)) (document-record-saved-version r))]))
  (define with-its (struct-copy kept k [workspace (struct-copy workspace w [documents (hash-set (workspace-documents w) number record)])]))
  (if missed
      (for/fold ([k with-its]) ([c (in-list missed)])
        (define moved (carets-back (select-in (run-begun k number c) number (lambda (selection) (moved-selection selection c)) (lambda (folds selection) (moved-folds folds (commit-change c) (commit-before c) selection))) number c))
        (define q (queue-of k number))
        (if (queue-empty? q)
            (seen-change moved number (list (commit-change c)))
            (let-values ([(next overs) (queue-past q c)]) (with-queue (saved-as-made moved number q c) number next overs))))
      ;; The value of before was put back, or too much happened: what stood in places of the text is worked out again.
      (let ([k (select-in with-its number (lambda (selection) (and selection (selection-cursor 0))) (lambda (_folds _selection) '()))])
        (if (queue-empty? (queue-of k number)) (seen-change k number #f) (with-queue k number #f #f)))))

;; move: from the selection of each view of the document to the next one; move-folds: from what it folds, with that selection.
(define (select-in k number move move-folds)
  (define w (kept-workspace k))
  (struct-copy kept k
               [workspace (struct-copy workspace w
                                       [views (for/hash ([(id v) (in-hash (workspace-views w))])
                                                (values id (if (= (view-state-ref v) number) (with-view v #:selection (move (view-state-selection v)) #:folds (move-folds (view-state-folds v) (view-state-selection v))) v)))])]))

;; A command that is stopped or fails is changed back, commit by commit. Once the document is what it was before the first, so are the carets that nobody
;; moved meanwhile. What the command did to tabs, panels and messages stays.
(define (takes-back c) (and (eq? (commit-by c) 'kernel) (hash-ref (commit-note c) 'takes-back #f)))   ; (cons run version), and nobody else's note counts
(define (run-begun k number c)
  (define known (hash-ref (kept-runs k) number #f))
  (define run (commit-run c))
  (if (or (not run) (takes-back c) (and known (eqv? run (begun-run known))))
      k
      (struct-copy kept k [runs (hash-set (kept-runs k) number
                                          (begun run (commit-version c) (commit-before c)
                                                 (for/hash ([(id v) (in-hash (workspace-views (kept-workspace k)))] #:when (= (view-state-ref v) number))
                                                   (values id (view-state-selection v)))))])))
(define (carets-back k number c)
  (define its (takes-back c))
  (define known (and its (hash-ref (kept-runs k) number #f)))
  (if (and known (equal? its (cons (begun-run known) (begun-version known))) (same-value? (commit-after c) (begun-value known)))
      (let ([w (kept-workspace k)])
        (struct-copy kept k [runs (hash-remove (kept-runs k) number)]
                     [workspace (struct-copy workspace w
                                             [views (for/fold ([views (workspace-views w)]) ([(id selection) (in-hash (begun-selections known))])
                                                      (define v (hash-ref views id #f))
                                                      (if v (hash-set views id (with-view v #:selection selection)) views))])]))
      k))
(define (moved-by-the-person k number view)
  (define known (hash-ref (kept-runs k) number #f))
  (if known
      (struct-copy kept k [runs (hash-set (kept-runs k) number (struct-copy begun known [selections (hash-remove (begun-selections known) view)]))])
      k))

;; What was saved while it waited is in the document now, under a version of its own.
(define (saved-as-made k number q c)
  (define w (kept-workspace k))
  (define r (workspace-document w number))
  (define saved (document-record-saved-version r))
  (if (and saved (eqv? saved (queue-number-of q c)))
      (struct-copy kept k [workspace (with-record w (struct-copy document-record r [saved-version (commit-version c)]))])
      k))

(define (queue-of k number) (hash-ref (kept-queues k) number no-queue))
(define (seen-change k number overs)
  (struct-copy kept k [since (let ([before (hash-ref (kept-since k) number '())])
                               (hash-set (kept-since k) number (and before overs (append (reverse overs) before))))]))
;; next, overs: as waiting.rkt gives them, or #f when what waits no longer fits, which the person is told.
(define (with-queue k number next overs)
  (define w (kept-workspace k))
  (define seen (seen-change k number overs))
  (cond
    [(not next)
     (struct-copy kept seen [queues (hash-remove (kept-queues k) number)]
                  [workspace ((message-change (make-message "The document was changed meanwhile, and what you typed last is not in it." #:level 'error)) w)])]
    ;; The last one's turn is over, and what the person sees is the document again.
    [(queue-empty? next)
     (struct-copy kept seen [queues (hash-remove (kept-queues k) number)]
                  [workspace (struct-copy workspace w
                                          [views (for/fold ([views (workspace-views w)]) ([(id selection) (in-hash (queue-selections next))])
                                                   (define v (hash-ref views id #f))
                                                   (if v (hash-set views id (with-view v #:selection selection)) views))])])]
    [else (struct-copy kept seen [queues (hash-set (kept-queues k) number next)])]))

;; The commits that lead from r's value to that of now, oldest first, or #f when the log does not have them.
(define (commits-after r its)
  (define n (- (record-version its) (document-record-version r)))
  (and (< 0 n) (<= n (record-logged its))
       (let ([found (reverse (take (record-log its) n))])
         (and (eq? (commit-before (first found)) (document-record-value r)) found))))

(define (purpose-of c) (hash-ref (commit-note c) 'purpose 'edit))
(define (after-commit r c)
  (struct-copy document-record r
               [derived (for/hasheq ([(name v) (in-hash (document-record-derived r))]) (values name (moved-derived v (commit-change c) (commit-before c))))]))
;; The version of the newest commit that is somebody's work and still stands. When the log does not say, it is the one that was
;; known, or without one the version of now. Undo and Redo that come to what was saved give the version that was saved.
(define (content-version-of its known saved)
  (let loop ([log (record-log its)] [taken '()])
    (cond
      [(null? log) (cond [(= (record-logged its) (record-version its)) 0] [else (or known (record-version its))])]
      [else
       (define c (first log))
       (define takes (takes-back c))
       (cond [takes (loop (rest log) (cons (cdr takes) taken))]
             [(or (eq? (purpose-of c) 'background) (memv (commit-version c) taken)) (loop (rest log) taken)]
             [(and saved (memq (purpose-of c) '(undo redo)) (same-value? (commit-after c) (value-at its saved))) saved]
             [else (commit-version c)])])))
;; What the document was at a version, or #f when the log does not say.
(define (value-at its version)
  (define since (- (record-version its) version))
  (cond [(< -1 since (record-logged its)) (commit-after (list-ref (record-log its) since))]
        [(and (< 0 since) (= since (record-logged its))) (commit-before (list-ref (record-log its) (sub1 since)))]
        [else #f]))
(define (moved-derived v change before)
  (if (and (decoration-set? v) (document-change? change) (pair? (document-change-edits change)))
      (decoration-set-map v (changes (rope-length (document-text before)) (document-change-edits change)))
      v))

;; A caret moves with the text round it, and goes to where Undo or Redo changed something.
(define (moved-selection selection c)
  (define change (commit-change c))
  (define edits (if (document-change? change) (document-change-edits change) '()))
  (cond [(not selection) #f]
        [(and (memq (purpose-of c) '(undo redo)) (pair? edits)) (selection-cursor (end-of edits))]
        [else (change-map-selection change selection)]))
;; What a command puts in place of what is selected is selected then, but what a person types there leaves the caret after it.
(define (selection-after-typing change selection)
  (define edits (document-change-edits change))
  (define (replaced? r)
    (and (not (sel-range-empty? r)) (for/or ([e (in-list edits)]) (<= (first e) (sel-range-from r) (sel-range-to r) (second e)))))
  (change-map-selection change (make-selection (for/list ([r (in-list (selection-ranges selection))]) (if (replaced? r) (caret (sel-range-to r)) r))
                                               (selection-main-index selection))))
;; Where the last of the edits ends in the text they give.
(define (end-of edits)
  (for/fold ([place 0] [shift 0] #:result place) ([e (in-list edits)])
    (define end (+ (first e) shift (string-length (third e))))
    (values end (- end (second e)))))

;; ---- the steps --------------------------------------------------------------------------------------

(define (the-record who w number)
  (or (workspace-document w number) (raise-arguments-error who "the document has no tab" "document" number)))
(define (with-record w r) (struct-copy workspace w [documents (hash-set (workspace-documents w) (document-record-ref r) r)]))

(define ((open-change number source #:origin [origin #f]) w)
  (define r (hash-ref (open-documents) number (lambda () (raise-arguments-error 'open-change "the document is not open" "document" number))))
  (struct-copy workspace (with-record w (new-document-record number (record-kind r) (record-value r) source #:version (record-version r) #:origin origin))
               [order (treelist-add (workspace-order w) number)]))
(define ((close-change number) w)
  (define left (for/hash ([(id v) (in-hash (workspace-views w))] #:unless (= (view-state-ref v) number)) (values id v)))
  (struct-copy workspace w
               [documents (hash-remove (workspace-documents w) number)]
               [order (treelist-filter (lambda (n) (not (= n number))) (workspace-order w))]
               [views left]
               [focus (and (hash-has-key? left (workspace-focus w)) (workspace-focus w))]))
(define ((view-change id v) w)
  (the-record 'view-change w (view-state-ref v))
  (struct-copy workspace w [views (hash-set (workspace-views w) id v)]))
(define ((focus-change id) w)
  (when (and id (not (view-of w id))) (raise-arguments-error 'focus-change "there is no such view" "view" id))
  (struct-copy workspace w [focus id]))
(define ((layout-change layout) w) (struct-copy workspace w [layout layout]))
(define ((message-change m) w)
  (define all (treelist-add (workspace-messages w) m))
  (struct-copy workspace w [messages (treelist-drop all (max 0 (- (treelist-length all) message-limit)))]))
(on-tell-person! (lambda (words level) (call-soon (lambda () (change-workspace! (message-change (make-message words #:level level)))))))
(define ((saved-change number version) w)
  (with-record w (struct-copy document-record (the-record 'saved-change w number) [saved-version version])))
(define ((source-change number source) w)
  (with-record w (struct-copy document-record (the-record 'source-change w number) [source source])))
(define ((kind-change number kind) w)
  (with-record w (struct-copy document-record (the-record 'kind-change w number) [kind kind] [derived (hasheq)])))
;; A mode that is turned on goes in front of the others, where the scope chain looks first.
(define ((mode-change id mode on?) w)
  (define v (or (view-of w id) (raise-arguments-error 'mode-change "there is no such view" "view" id)))
  (define others (remq mode (view-state-modes v)))
  (struct-copy workspace w
               [views (hash-set (workspace-views w) id (with-view v #:modes (if on? (cons mode others) others)))]))
;; Moved past what was changed since; left out when the document is closed or no longer knows that.
(define ((derived-change number version name value) w)
  (define r (workspace-document w number))
  (define its (hash-ref (open-documents) number #f))
  (define behind (and r (- (document-record-version r) version)))
  ;; the log may already have commits that this workspace has not followed
  (define ahead (and r its (- (record-version its) (document-record-version r))))
  (cond
    [(and r its (>= behind 0) (>= ahead 0) (<= (+ behind ahead) (record-logged its)))
     (define missed (reverse (take (drop (record-log its) ahead) behind)))
     (define moved (for/fold ([v value]) ([c (in-list missed)]) (moved-derived v (commit-change c) (commit-before c))))
     (with-record w (struct-copy document-record r [derived (if moved (hash-set (document-record-derived r) name moved) (hash-remove (document-record-derived r) name))]))]
    [else w]))

;; ---- the signal -------------------------------------------------------------------------------------

(define workspace-signal (signal (workspace-now) #:equal? eq?))
(define shown-signal (signal (workspace-now) #:equal? eq?))
(define settled-signal (signal (workspace-now) #:equal? eq?))
(define settle-ms 100)
(define stop-settling #f)      ; while it is to come
(define (settle!)
  (settle-not-yet!)
  (void (signal-set! settled-signal (signal-peek workspace-signal))))
(define (settle-not-yet!)
  (when stop-settling (stop-settling))
  (set! stop-settling #f))
;; again?: from now, though it was to come sooner
(define (settle-soon! again?)
  (when again? (settle-not-yet!))
  (unless stop-settling (set! stop-settling (call-after settle-ms settle!))))
;; What follows the change, such as the menus, does so at once, or for a while after the last letter when it was typed. What comes from others, such as what is worked
;; out after an opening, comes in pieces, which it follows together.
(define (show-latest! #:typed? [typed? #f] #:from-others? [from-others? #f])
  (define old (kept-now))
  ;; What the window shows from now on is where the next change of the person's begins.
  (define k (if (hash-empty? (kept-since old)) old (update-kept! (lambda (k) (struct-copy kept k [since (hasheqv)])))))
  (define news? (not (eq? (kept-workspace k) (signal-peek workspace-signal))))
  (with-transaction
    (void (signal-set! workspace-signal (kept-workspace k))
          (signal-set! shown-signal (shown k)))
    (when (and news? (not typed?) (not from-others?)) (settle!)))
  ;; Outside the transaction: a timer that is set in one runs in it, after its end, and nobody hears of what it changes (Rally 0.71).
  (when (and news? (or typed? from-others?)) (settle-soon! typed?)))

;; A command that asks the window (ask-window!) is about the document as it is, and not with what comes after the command. So what waits is not
;; shown while the window finds the answer, and what is selected then is the command's.
(define for-a-command? #f)       ; only the window's thread uses it
(define (as-a-command-has-it thunk)
  (define (show-so! v) (set! for-a-command? v) (show-latest!))
  (if (hash-empty? (kept-queues (kept-now)))
      (thunk)
      (dynamic-wind (lambda () (show-so! #t)) thunk (lambda () (show-so! #f)))))

;; The workspace with what waits made in it.
(define (shown k)
  (for/fold ([w (kept-workspace k)]) ([(number q) (in-hash (if for-a-command? (hasheqv) (kept-queues k)))])
    (define r (workspace-document w number))
    (define changes (queue-changes q))
    (define-values (value derived)
      (for/fold ([value (document-record-value r)] [derived (document-record-derived r)]) ([change (in-list changes)])
        (define-values (after _back) (change-apply change value))
        (values after (for/hasheq ([(name v) (in-hash derived)]) (values name (moved-derived v change value))))))
    (define (selection-of id v)
      (hash-ref (queue-selections q) id
                (lambda () (for/fold ([s (view-state-selection v)]) ([change (in-list changes)]) (and s (change-map-selection change s))))))
    (define (folds-of v)
      (for/fold ([folds (view-state-folds v)] [before (document-record-value r)] #:result folds) ([change (in-list changes)] #:break (null? folds))
        (define-values (after _back) (change-apply change before))
        (values (moved-folds folds change before) after)))
    (struct-copy workspace (with-record w (struct-copy document-record r [value value] [derived derived]
                                                       [content-version (queue-content-version q (document-record-version r))]))
                 [views (for/hash ([(id v) (in-hash (workspace-views w))])
                          (values id (if (= (view-state-ref v) number) (with-view v #:selection (selection-of id v) #:folds (folds-of v)) v)))])))

;; ---- what waits for its turn --------------------------------------------------------------------------

(define (add-waiting! view id change)
  (define w (signal-peek shown-signal))
  (define r (view-record w view))
  (define number (and r (document-record-ref r)))
  ;; The caret stays the person's, wherever a command that still runs has its own.
  (define selection (and r (let ([s (view-state-selection (view-of w view))]) (and s (selection-after-typing change s)))))
  (define k
    (and r (update-kept! (lambda (k)
                           (define overs (hash-ref (kept-since k) number '()))
                           (define its (and overs (workspace-document (kept-workspace k) number) (change-over change (reverse overs))))
                           (define q (and its (queue-add (queue-of k number) id its)))
                           (if q
                               (struct-copy kept k [queues (hash-set (kept-queues k) number (if selection (queue-select q view selection) q))])
                               k)))))
  (and k (queue-has? (queue-of k number) id) number))
(define (waiting-change! number id run)
  (define k
    (update-kept! (lambda (k)
                    (define its (without k number (sub1 id)))
                    (define q (queue-of its number))
                    (if (queue-has? q id) (struct-copy kept its [queues (hash-set (kept-queues its) number (queue-begin q id run))]) its))))
  (define q (queue-of k number))
  (if (queue-has? q id)
      (values (first (queue-changes q)) (document-record-version (workspace-document (kept-workspace k) number)))
      (values #f #f)))
(define (drop-waiting! number id) (void (update-kept! (lambda (k) (without k number id)))))
;; Without those up to this one.
(define (without k number id)
  (define q (queue-of k number))
  (define r (workspace-document (kept-workspace k) number))
  (define-values (next overs) (if (and r (positive? id)) (queue-without q id (document-record-value r)) (values q '())))
  (if (eq? next q) k (with-queue k number next overs)))
;; What others change, such as a task or a command that nobody waits for, is told on their threads. What is posted says only
;; that there is news, and the workspace is asked for then: so an old one never takes the place of a newer.
(define news (signal #f #:equal? eq?))
(void (signal-observe! news (lambda (_) (show-latest! #:from-others? #t)))
      (register! 'change-listener 'window (lambda (c) (signal-post! news c))))

(define (apply-steps steps) (update! (lambda (w) (for/fold ([w w]) ([step (in-list steps)]) (step w)))))
(define (change-workspace! . steps)
  (apply-steps steps)
  (show-latest!))
(define (arrange! . steps) (signal-post! news (apply-steps steps)))
(define (tell-of-news! v) (signal-post! news (list v)))

;; What is chosen in the panel that has the focus (panels.rkt), for the commands of the menus, the toolbar and the keys; nothing
;; while a document has it.
(define subject-signal (signal no-subject))
;; One value is what a command acts on; several are, for one that takes many.
(define (chosen-subject chosen) (subject (and (= (length chosen) 1) (first chosen)) chosen #f))

;; Before a document is saved or closed. The view knows how (document-pane.rkt).
(define finisher (lambda (_view) #t))
(define (finish-typing-with! proc) (set! finisher proc))
(define (finish-typing! view) (and (finisher view) #t))
;; Before the command begins, since a change is made only when no other command runs.
(define (finish-before! view name) (when (and view (eq? name 'save)) (finish-typing! view)))

;; Runs a command in a view, as a person's own act: 'done, or why not. view: #f while no document is open.
(define (run! view name #:source [source 'menu] #:subject [subject no-subject] . arguments)
  (finish-before! view name)
  (define ctx (make-context (workspace-now) #:view view #:source source #:subject subject))
  (begin0 (wait-answering (run-command-evt name ctx #:arguments arguments) #f)
          (show-latest!)))

;; A few things only the window knows, such as where the line below begins as it is drawn. A command that needs them asks: ask-window! has
;; the thunk run on the interface thread, and gives what it gave. That thread may be waiting for a command itself, and answers from there, so that
;; the two never wait for each other.
(define questions (make-async-channel))
(define longest-wait 5)   ; seconds
(define (ask-window! thunk)
  (define answer (make-async-channel))
  (define taken (make-semaphore 1))     ; by the window, or by a command that no longer waits
  (async-channel-put questions
                     (lambda ()
                       (when (semaphore-try-wait? taken)
                         (async-channel-put answer (with-handlers ([exn:fail? values]) (as-a-command-has-it thunk))))))
  (call-soon answer-questions!)
  (define given (dynamic-wind void (lambda () (sync/timeout longest-wait (wrap-evt answer list))) (lambda () (semaphore-try-wait? taken))))
  (cond [(not given) (raise-user-error "The window did not answer.")]
        [(exn? (car given)) (raise (car given))]
        [else (car given)]))
(define (answer-questions!)
  (define question (async-channel-try-get questions))
  (when question (question) (answer-questions!)))
;; What the event gives, or #f after so many seconds.
(define (wait-answering answer seconds)
  (define end (and seconds (+ (current-inexact-monotonic-milliseconds) (* 1000 seconds))))
  (let wait ()
    (sync/timeout (and end (max 0 (/ (- end (current-inexact-monotonic-milliseconds)) 1000)))
                  answer
                  (handle-evt questions (lambda (question) (question) (wait))))))

;; The same for a key or a click in a menu. After a while the window goes on without the answer, so that Stop can still be reached
;; (stop.rkt), and gives 'running. What the command changes is shown when it has. A failure is told as a message and gives 'failed: whoever calls
;; this is a callback of Rally's, where an exception would only be logged.
(define patience 0.25)   ; seconds
(define (run-from-window! view name #:source [source 'menu] #:subject [subject no-subject] . arguments)
  (finish-before! view name)
  (define ctx (make-context (workspace-now) #:view view #:source source #:subject subject))
  (define answer (run-command-evt name ctx #:arguments arguments))
  (define (failed-with told) (lambda (e) (told (failure-told e)) 'failed))
  (define outcome (with-handlers ([exn:fail? (failed-with change-workspace!)]) (wait-answering answer patience)))
  (unless outcome
    (define rest (thread (lambda () (signal-post! news (list (with-handlers ([exn:fail? (failed-with arrange!)]) (sync answer)))))))
    (set! under-way (cons (cons view rest) (still-under-way))))
  (show-latest!)
  (or outcome 'running))
;; The commands that the window no longer waits for: each one's view, and the thread that ends with it. For the window's thread.
(define under-way '())
(define (still-under-way) (filter (lambda (c) (not (thread-dead? (cdr c)))) under-way))
(define (ready-to-close? view)
  (define (ended? c) (or (not (eqv? (car c) view)) (and (wait-answering (cdr c) patience) #t)))
  (and (finish-typing! view)
       (or (andmap ended? (still-under-way))
           (begin
             (change-workspace! (message-change (make-message "A command is still at work here. Close this when it has ended, or stop it first." #:level 'warning)))
             #f))))
;; In the command's own words, without the name of its part.
(define (failure-told e)
  (define cause (and (exn:fail:kernel:owner? e) (exn:fail:kernel:owner-cause e)))
  (message-change (make-message (exn-message (if (exn? cause) cause e)) #:level 'error)))

;; For a menu or a key: what has the keyboard may do some commands itself, as a panel finds in its own rows. focus-commands says which,
;; by name, and takes the place of what was said before.
(define done-by-focus (signal (hasheq)))
(define (focus-commands its) (void (signal-set! done-by-focus its)))
;; Copy, Cut and Paste are Rally's and no commands; what has the keyboard may do them itself too. Paste is given the clipboard's text; where there is a
;; command 'paste-forms too, that says which forms are wanted, best first, and Paste is given the form that there is and what is in it.
(define (focus-does? name) (signal-map (lambda (its) (hash-has-key? its name)) done-by-focus))
(define (do-in-focus! name)
  (define own (hash-ref (signal-peek done-by-focus) name #f))
  (when own
    (if (eq? name 'paste)
        (let ([forms (hash-ref (signal-peek done-by-focus) 'paste-forms #f)])
          (request-clipboard (if forms (forms) '(text)) (lambda (form value) (when form (if forms (own form value) (own value))))))
        (own)))
  (and own #t))
;; The same with a text that is not the clipboard's: a procedure that is given it, or #f when what has the keyboard has no Paste of its own for one.
(define (paster-in-focus)
  (define its (signal-peek done-by-focus))
  (define-values (own forms) (values (hash-ref its 'paste #f) (hash-ref its 'paste-forms #f)))
  (cond [(not own) #f]
        [(not forms) own]
        [(memq 'text (forms)) (lambda (words) (own 'text words))]
        [else #f]))
(define run-in-focus!
  (make-keyword-procedure
   (lambda (keywords values view name . arguments)
     (define own (hash-ref (signal-peek done-by-focus) name #f))
     (if own (own) (keyword-apply run-from-window! keywords values view name arguments)))))

;; Text of the document that a view does not show (folding.rkt). The document knows nothing of it. id: the same however it moves.
(struct fold (id from to) #:transparent)
;; A fold moves with the text round it. What is put at its end belongs to it, and shows in a view that has its caret there: selection is that of before. A new
;; line at its start shows it too, as it would hang on that line and not on its heading.
(define (moved-folds folds change before [selection #f])
  (define (touched? f)
    (define caret? (and selection (for/or ([r (in-list (selection-ranges selection))]) (= (sel-range-head r) (fold-to f)))))
    (for/or ([e (in-list (document-change-edits change))])
      (or (and (= (second e) (fold-from f)) (regexp-match? #rx"\n" (third e)))
          (and caret? (< (fold-from f) (second e)) (<= (first e) (fold-to f))))))
  (cond [(null? folds) '()]
        [(and (document-change? change) (document? before))
         (define all (changes (rope-length (document-text before)) (document-change-edits change)))
         (for*/list ([f (in-list folds)] #:unless (touched? f)
                     [from (in-value (changes-map-pos all (fold-from f) #:side 'after))] [to (in-value (changes-map-pos all (fold-to f) #:side 'after))]
                     #:when (< from to))
           (fold (fold-id f) from to))]
        [else '()]))
;; Those that a caret or a selection does not begin or end in: whoever puts it there wants to see it.
(define (still-folded folds selection)
  (define (in? f place) (< (fold-from f) place (fold-to f)))
  (if (or (null? folds) (not selection))
      folds
      (filter (lambda (f) (not (for/or ([r (in-list (selection-ranges selection))]) (or (in? f (sel-range-from r)) (in? f (sel-range-to r)))))) folds)))

;; The view's state with another selection, scroll, modes or folds.
(define (with-view v #:selection [selection (view-state-selection v)] #:scroll [scroll (view-state-scroll v)] #:modes [modes (view-state-modes v)]
                   #:folds [folds (view-state-folds v)])
  (make-view-state (view-state-ref v) #:presentation (view-state-presentation v) #:selection selection #:scroll scroll
                   #:modes modes #:folds (still-folded folds selection)))
;; Records what a person did to the view itself. A view that has closed, or is so already, changes nothing.
;; While something waits, what is selected is in a text that only the window has, and is kept with that.
(define (update-view! view #:selection [selection #f] #:scroll [scroll #f] #:opens [opens '()])
  (update-kept!
   (lambda (k)
     (define now (view-of (kept-workspace k) view))
     (define q (if (and now (not for-a-command?)) (queue-of k (view-state-ref now)) no-queue))
     (define here (and selection (queue-empty? q) selection))
     (define new (and now (with-view now #:selection (or here (view-state-selection now)) #:scroll (or scroll (view-state-scroll now))
                                     #:folds (filter (lambda (f) (not (memv (fold-id f) opens))) (view-state-folds now)))))
     (define moved (if (and now selection (not (equal? selection (view-state-selection now)))) (moved-by-the-person k (view-state-ref now) view) k))
     (define updated (if (equal? new now) moved (struct-copy kept moved [workspace ((view-change view new) (kept-workspace k))])))
     (if (and selection (not here))
         (struct-copy kept updated [queues (hash-set (kept-queues updated) (view-state-ref now) (queue-select q view selection))])
         updated)))
  (show-latest!))

(define (view-of w view) (hash-ref (workspace-views w) view #f))
(define (view-record w view)
  (define v (view-of w view))
  (and v (workspace-document w (view-state-ref v))))

(define no-tabs (dock-layout (dock-tabs '())))
(define (shown-layout w) (or (workspace-layout w) no-tabs))

;; The view commands act on: the one that had the focus last, or while there is none a tab in front. A pane that is no view is a
;; panel's (panel.rkt).
(define (active-view w)
  (define layout (shown-layout w))
  (or (workspace-focus w) (findf (lambda (pane) (and (view-of w pane) (dock-selected? layout pane))) (dock-panes layout))))
