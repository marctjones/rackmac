#lang racket/base
;; The kernel's workspace as one Rally signal, and the two ways the window changes it: run a command, or commit a change of
;; the workspace itself. Everything the window shows is computed from the signal, so nothing here has to be told to redraw.
;;
;; Everything but the listener runs on Rally's interface thread. That thread waits for the kernel's loop to answer: an edit
;; is in the workspace, or refused, before the key that made it is done. The loop never waits for the interface thread.
(require racket/contract/base racket/list
         (only-in "../rally/main.rkt" signal signal? signal-post! signal-set!
                  dock-layout dock-layout? dock-panes dock-selected? dock-tabs)
         "../rackmac-kernel/main.rkt")
(provide
 (contract-out
  [workspace-signal signal?]
  [subject-signal signal?]
  [chosen-subject (-> (listof presented?) subject?)]
  [run! (->* ((or/c #f view-id?) symbol?) (#:source symbol? #:subject subject?) #:rest list? any)]
  [change-workspace! (-> change? ... void?)]
  [change-settings! (-> change? ... void?)]
  [update-view! (->* (view-id?) (#:selection any/c #:scroll any/c) void?)]
  [with-view (->* (view-state?) (#:selection any/c #:scroll any/c) view-state?)]
  [view-of (-> workspace? view-id? (or/c #f view-state?))]
  [view-record (-> workspace? view-id? (or/c #f document-record?))]
  [shown-layout (-> workspace? dock-layout?)]
  [active-view (-> workspace? (or/c #f view-id?))]))

(define workspace-signal (signal (current-workspace) #:equal? eq?))
(define (show-latest!) (signal-set! workspace-signal (current-workspace)))
;; Commits that others make, such as a task, arrive on the kernel's thread. Of several posted before a turn, the last counts.
(register! 'commit-listener 'shell (lambda (c) (signal-post! workspace-signal (commit-after c))))

;; What is chosen in the panel that has the focus (panels.rkt), for the commands of the menus, the toolbar and the keys; nothing
;; while a document has it.
(define subject-signal (signal no-subject))
;; One value is what a command acts on; several are, for one that takes many.
(define (chosen-subject chosen) (subject (and (= (length chosen) 1) (first chosen)) chosen #f))

;; Runs a command in a view, as a person's own act: 'done, or why not. view: #f while no document is open.
(define (run! view name #:source [source 'menu] #:subject [subject no-subject] . arguments)
  (begin0 (run-command name (make-context (current-workspace) #:view view #:source source #:subject subject) #:arguments arguments)
          (show-latest!)))

;; Commits the changes, of the workspace itself or of the person's settings, as one. None of them is a step of undo: Undo is the
;; document's, and nothing offers these yet.
(define (change-workspace! . changes) (commit-now! 'change-workspace! 'workspace changes))
(define (change-settings! . changes) (commit-now! 'change-settings! settings-docref changes))
(define (commit-now! who root changes)
  (define status
    (task-commit! (make-transaction root (change-sequence changes) #:base (root-version (current-workspace) root) #:undoable? #f)))
  (show-latest!)
  (unless (eq? status 'committed) (raise-arguments-error who "the change was not made" "status" status)))

;; The view's state with another selection or scroll.
(define (with-view v #:selection [selection (view-state-selection v)] #:scroll [scroll (view-state-scroll v)])
  (make-view-state (view-state-ref v) #:presentation (view-state-presentation v) #:selection selection #:scroll scroll
                   #:modes (view-state-modes v)))
;; Records what a person did to the view itself. A view that has closed, or is so already, changes nothing.
(define (update-view! view #:selection [selection #f] #:scroll [scroll #f])
  (define now (view-of (current-workspace) view))
  (when now
    (define new (with-view now #:selection (or selection (view-state-selection now)) #:scroll (or scroll (view-state-scroll now))))
    (unless (equal? new now) (change-workspace! (view-change view new)))))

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
