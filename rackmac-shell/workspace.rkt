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
;; thread. That thread waits for the loop to answer: an edit is made, or refused, before the key that made it is done. The loop
;; waits for the interface thread in one case only, a recording that is played (ask-window!), and the window then answers while it waits.
(require racket/async-channel racket/contract/base racket/list racket/treelist
         (only-in "../rally/rally/main.rkt" call-soon request-clipboard signal signal? signal-map signal-observe! signal-peek signal-post! signal-set!
                  dock-layout dock-layout? dock-panes dock-selected? dock-tabs)
         (only-in "../rally/rally/editor.rkt" change-map-selection changes decoration-set-map decoration-set? selection-cursor)
         "../rackmac-kernel/main.rkt" "../rackmac-kernel/part/documents.rkt"
         (only-in "../rackmac-kernel/part/text.rkt" document-change? document-change-edits document-text rope-length))
(provide
 (contract-out
  [workspace-signal signal?]
  [subject-signal signal?]
  [chosen-subject (-> (listof presented?) subject?)]
  [run! (->* ((or/c #f view-id?) symbol?) (#:source symbol? #:subject subject?) #:rest list? any)]
  [run-from-window! (->* ((or/c #f view-id?) symbol?) (#:source symbol? #:subject subject?) #:rest list? any)]
  [ask-window! (-> (-> any/c) any)]          ; for a command: what thunk gives on the interface thread
  [focus-commands (-> (hash/c symbol? procedure? #:immutable #t) void?)]
  [focus-does? (-> (or/c 'copy 'cut 'paste) signal?)]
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
  [mode-change (-> view-id? symbol? boolean? step/c)]
  [derived-change (-> document-number? exact-nonnegative-integer? symbol? any/c step/c)]   ; computed from this version of it; #f for none
  [update-view! (->* (view-id?) (#:selection any/c #:scroll any/c) void?)]
  [with-view (->* (view-state?) (#:selection any/c #:scroll any/c #:modes (listof symbol?)) view-state?)]
  [view-of (-> workspace? view-id? (or/c #f view-state?))]
  [view-record (-> workspace? view-id? (or/c #f document-record?))]
  [shown-layout (-> workspace? dock-layout?)]
  [active-view (-> workspace? (or/c #f view-id?))]))

(define step/c (-> workspace? workspace?))

;; ---- what is kept ---------------------------------------------------------------------------------

;; table: the documents service's, up to which the workspace has followed.
(struct kept (table workspace) #:authentic)
(define the-kept (box (kept (open-documents) empty-workspace)))

;; f runs again when another change came first. Every workspace that differs has a number of its own.
(define (update! f)
  (define old (unbox the-kept))
  (define table (open-documents))
  (define before (kept-workspace old))
  (define after (f (follow before table)))
  (define new (if (eq? after before) before (struct-copy workspace after [version (add1 (workspace-version before))])))
  (if (box-cas! the-kept old (kept table new)) new (update! f)))
(define (workspace-now)
  (define k (unbox the-kept))
  (if (eq? (kept-table k) (open-documents)) (kept-workspace k) (update! values)))
(void (register! 'workspace-source 'window workspace-now))

;; ---- following the documents ------------------------------------------------------------------------

(define (follow w table)
  (for/fold ([w w]) ([(number r) (in-hash (workspace-documents w))])
    (define its (hash-ref table number #f))
    (cond [(not its) ((close-change number) w)]
          [(and (eq? (record-value its) (document-record-value r)) (= (record-version its) (document-record-version r))) w]
          [else (follow-document w r its)])))

(define (follow-document w r its)
  (define missed (commits-after r its))
  (define number (document-record-ref r))
  (define (shows? v) (= (view-state-ref v) number))
  (define-values (record move)
    (if missed
        (values (for/fold ([r r]) ([c (in-list missed)]) (after-commit r c))
                (lambda (selection) (for/fold ([s selection]) ([c (in-list missed)]) (moved-selection s c))))
        ;; The value of before was put back, or too much happened: what stood in places of the text is worked out again.
        (values (struct-copy document-record r [derived (hasheq)])
                (lambda (selection) (and selection (selection-cursor 0))))))
  (struct-copy workspace w
               [documents (hash-set (workspace-documents w) number
                                    (struct-copy document-record record [value (record-value its)] [version (record-version its)]
                                                 [content-version (content-version-of its (and missed (document-record-content-version r)) (document-record-saved-version r))]))]
               [views (for/hash ([(id v) (in-hash (workspace-views w))])
                        (values id (if (shows? v) (with-view v #:selection (move (view-state-selection v))) v)))]))

;; The commits that lead from r's value to that of now, oldest first, or #f when the log does not have them.
(define (commits-after r its)
  (define n (- (record-version its) (document-record-version r)))
  (and (< 0 n) (<= n (record-logged its))
       (let ([found (reverse (take (record-log its) n))])
         (and (eq? (commit-before (first found)) (document-record-value r)) found))))

(define (purpose-of c) (hash-ref (commit-note c) 'purpose 'edit))
(define (after-commit r c)
  (struct-copy document-record r
               [derived (for/hasheq ([(name v) (in-hash (document-record-derived r))]) (values name (moved-derived v c)))]))
;; The version of the newest commit that is somebody's work and still stands. When the log does not say, it is the one that was
;; known, or without one the version of now. Undo and Redo that come to what was saved give the version that was saved.
(define (content-version-of its known saved)
  (let loop ([log (record-log its)] [taken '()])
    (cond
      [(null? log) (cond [(= (record-logged its) (record-version its)) 0] [else (or known (record-version its))])]
      [else
       (define c (first log))
       (define takes (and (eq? (commit-by c) 'kernel) (hash-ref (commit-note c) 'takes-back #f)))   ; (cons run version), and nobody else's note counts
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
(define (moved-derived v c)
  (if (and (decoration-set? v) (document-change? (commit-change c)) (pair? (document-change-edits (commit-change c))))
      (decoration-set-map v (changes (rope-length (document-text (commit-before c))) (document-change-edits (commit-change c))))
      v))

;; A caret moves with the text round it, and goes to where Undo or Redo changed something.
(define (moved-selection selection c)
  (define change (commit-change c))
  (define edits (if (document-change? change) (document-change-edits change) '()))
  (cond [(not selection) #f]
        [(and (memq (purpose-of c) '(undo redo)) (pair? edits)) (selection-cursor (end-of edits))]
        [else (change-map-selection change selection)]))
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
(define ((saved-change number version) w)
  (with-record w (struct-copy document-record (the-record 'saved-change w number) [saved-version version])))
(define ((source-change number source) w)
  (with-record w (struct-copy document-record (the-record 'source-change w number) [source source])))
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
     (define moved (for/fold ([v value]) ([c (in-list missed)]) (moved-derived v c)))
     (with-record w (struct-copy document-record r [derived (if moved (hash-set (document-record-derived r) name moved) (hash-remove (document-record-derived r) name))]))]
    [else w]))

;; ---- the signal -------------------------------------------------------------------------------------

(define workspace-signal (signal (workspace-now) #:equal? eq?))
(define (show-latest!) (void (signal-set! workspace-signal (workspace-now))))
;; What others change, such as a task or a command that nobody waits for, is told on their threads. What is posted says only
;; that there is news, and the workspace is asked for then: so an old one never takes the place of a newer.
(define news (signal #f #:equal? eq?))
(void (signal-observe! news (lambda (_) (show-latest!)))
      (register! 'change-listener 'window (lambda (c) (signal-post! news c))))

(define (apply-steps steps) (update! (lambda (w) (for/fold ([w w]) ([step (in-list steps)]) (step w)))))
(define (change-workspace! . steps)
  (apply-steps steps)
  (show-latest!))
(define (arrange! . steps) (signal-post! news (apply-steps steps)))

;; What is chosen in the panel that has the focus (panels.rkt), for the commands of the menus, the toolbar and the keys; nothing
;; while a document has it.
(define subject-signal (signal no-subject))
;; One value is what a command acts on; several are, for one that takes many.
(define (chosen-subject chosen) (subject (and (= (length chosen) 1) (first chosen)) chosen #f))

;; Runs a command in a view, as a person's own act: 'done, or why not. view: #f while no document is open.
(define (run! view name #:source [source 'menu] #:subject [subject no-subject] . arguments)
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
                         (async-channel-put answer (with-handlers ([exn:fail? values]) (thunk))))))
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
  (define ctx (make-context (workspace-now) #:view view #:source source #:subject subject))
  (define answer (run-command-evt name ctx #:arguments arguments))
  (define (failed-with told) (lambda (e) (told (failure-told e)) 'failed))
  (define outcome (with-handlers ([exn:fail? (failed-with change-workspace!)]) (wait-answering answer patience)))
  (unless outcome
    (void (thread (lambda () (signal-post! news (list (with-handlers ([exn:fail? (failed-with arrange!)]) (sync answer))))))))
  (show-latest!)
  (or outcome 'running))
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
(define run-in-focus!
  (make-keyword-procedure
   (lambda (keywords values view name . arguments)
     (define own (hash-ref (signal-peek done-by-focus) name #f))
     (if own (own) (keyword-apply run-from-window! keywords values view name arguments)))))

;; The view's state with another selection, scroll or modes.
(define (with-view v #:selection [selection (view-state-selection v)] #:scroll [scroll (view-state-scroll v)] #:modes [modes (view-state-modes v)])
  (make-view-state (view-state-ref v) #:presentation (view-state-presentation v) #:selection selection #:scroll scroll
                   #:modes modes))
;; Records what a person did to the view itself. A view that has closed, or is so already, changes nothing.
(define (update-view! view #:selection [selection #f] #:scroll [scroll #f])
  (define (updated w)
    (define now (view-of w view))
    (define new (and now (with-view now #:selection (or selection (view-state-selection now)) #:scroll (or scroll (view-state-scroll now)))))
    (if (equal? new now) w ((view-change view new) w)))
  (change-workspace! updated))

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
