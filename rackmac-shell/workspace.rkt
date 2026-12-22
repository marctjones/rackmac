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
  [run! (->* (view-id? symbol?) (#:source symbol?) #:rest list? any)]
  [change-workspace! (-> change? ... void?)]
  [view-record (-> workspace? view-id? (or/c #f document-record?))]
  [shown-layout (-> workspace? dock-layout?)]
  [active-view (-> workspace? (or/c #f view-id?))]))

(define workspace-signal (signal (current-workspace) #:equal? eq?))
(define (show-latest!) (signal-set! workspace-signal (current-workspace)))
;; Commits that others make, such as a task, arrive on the kernel's thread. Of several posted before a turn, the last counts.
(register! 'commit-listener 'shell (lambda (c) (signal-post! workspace-signal (commit-after c))))

;; Runs a command in a view, as a person's own act: 'done, or why not.
(define (run! view name #:source [source 'menu] . arguments)
  (begin0 (run-command name (make-context (current-workspace) #:view view #:source source) #:arguments arguments)
          (show-latest!)))

;; Commits the changes as one. None of them is a step of undo: Undo is the document's, and nothing offers the workspace's yet.
(define (change-workspace! . changes)
  (define status
    (task-commit! (make-transaction 'workspace (change-sequence changes) #:base (workspace-version (current-workspace)) #:undoable? #f)))
  (show-latest!)
  (unless (eq? status 'committed) (raise-arguments-error 'change-workspace! "the change was not made" "status" status)))

(define (view-record w view)
  (define v (hash-ref (workspace-views w) view #f))
  (and v (workspace-document w (view-state-ref v))))

(define no-tabs (dock-layout (dock-tabs '())))
(define (shown-layout w) (or (workspace-layout w) no-tabs))

;; The view commands act on: the one that had the focus last, or while there is none a tab in front.
(define (active-view w)
  (define layout (shown-layout w))
  (or (workspace-focus w) (findf (lambda (view) (dock-selected? layout view)) (dock-panes layout))))
