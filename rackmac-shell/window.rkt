#lang racket/base
;; The window: a toolbar, a dock of the workspace's documents and panels (panels.rkt) and a status line, under the menu bar. All are
;; computed from the workspace; what the menu bar, the toolbar, the menus of a right click, the keys and the status line hold comes
;; from the registry (menus.rkt, keys.rkt, status.rkt).
(require racket/contract/base racket/list
         (only-in "../rally/main.rkt" action call-soon column dock dock-apply dock-close-edit-pane dock-close-edit? dock-focus-pane!
                  dock-select-edit-pane dock-select-edit? dock-tab document-set-action document-set-close! document-set-menu
                  document-set-tab-title document-set-leave! open-document-set-window quit-application! set-property! signal-map signal-observe! signal-peek
                  window-close! window-closed? window-to-front! window?)
         "../rackmac-kernel/main.rkt" (only-in "asker.rkt") "files.rkt" "keys.rkt" "look.rkt" "menus.rkt" (only-in "outline.rkt") "palette.rkt" "panel.rkt" "panels.rkt"
         "picker.rkt" "recovery.rkt" "session.rkt" "status.rkt" "stop.rkt" "text-pane.rkt" "views.rkt" "workspace.rkt")
(provide (contract-out [open-shell! (-> window?)]))

(define (workspace-now) (signal-peek workspace-signal))

;; A document's pane, with the menu of a right click and the keys of where it is.
(define (pane view)
  (define element (text-pane view))
  (set-property! element 'context-menu (lambda () (context-menu-for view)))
  (follow-keys! element (lambda (w) (and (view-of w view) view)))
  element)
(define (focused! pane)
  (panel-focused! (and (panel-pane? pane) pane))
  (unless (or (panel-pane? pane) (eqv? pane (workspace-focus (workspace-now)))) (change-workspace! (focus-change pane))))
(define the-dock
  (dock #:layout (signal-map shown-layout workspace-signal) #:grow 1
        #:tab (lambda (id) (dock-tab (if (panel-pane? id) (panel-title (panel-named id)) (document-set-tab-title files id))))
        #:pane (lambda (id) (if (panel-pane? id) (panel-pane id #:on-open (lambda (view) (dock-focus-pane! the-dock view))) (pane id)))
        #:on-edit (lambda (edit) (dock-edited! edit))
        #:on-focus-pane (lambda (id) (focused! id))))
(define (dock-edited! edit)
  (cond
    [(and (dock-close-edit? edit) (not (panel-pane? (dock-close-edit-pane edit)))) (document-set-close! files (dock-close-edit-pane edit))]
    [else
     (define layout (layout-change (dock-apply (shown-layout (workspace-now)) edit)))
     (if (and (dock-select-edit? edit) (not (panel-pane? (dock-select-edit-pane edit))))
         (change-workspace! layout (focus-change (dock-select-edit-pane edit)))
         (change-workspace! layout))]))
;; The focus is where the workspace says, whoever moved it there. At the loop's next turn, when the dock has the layout too.
(define (focus-document!)
  (call-soon (lambda ()
               (define view (workspace-focus (workspace-now)))
               (when view (dock-focus-pane! the-dock view)))))
(void (signal-observe! (signal-map workspace-focus workspace-signal) (lambda (_) (focus-document!))))

;; ---- the documents' actions -------------------------------------------------------------------------

(define new-markdown
  (action 'new-markdown "New &Markdown Note" #:keys '((meta shift #\n)) #:run (lambda () (new-file! 'markdown))))
;; New, Open, Save, Save As and Close, by name.
(define (document-action name) (document-set-action files name))
;; The set's own entries, with the note's after New.
(define (file-entries)
  (define entries (document-set-menu files))
  (list* (first entries) new-markdown (rest entries)))
(offer-actions! file-entries)

;; ---- the window ---------------------------------------------------------------------------------------

(define shell #f)

;; Once the person has saved or given up what is not saved.
(define (restart!)
  (document-set-leave! files (lambda ()
                               (start-again-after!)
                               (window-close! shell)
                               (quit-application!))))

;; Opens the window, or brings the open one to the front.
(define (open-shell!)
  (cond
    [(and shell (not (window-closed? shell))) (window-to-front! shell)]
    [else
     (keep-session!)
     (set! shell
           (open-document-set-window files (hear-stop! (tell-input-observers!
                                            (column (toolbar-view #:document-action document-action) (not-kept-bar focus-document!) the-dock (status-view)
                                                    (picker-layer))))
                                     #:title (if (safe-mode?) (string-append application-name " (Safe Mode)") application-name) #:follow-appearance window-theme
                                     #:width 900 #:height 700 #:placement (saved-placement) #:min-width 420 #:min-height 260
                                     ;; before the set takes the documents out of the workspace
                                     #:on-close (lambda () (end-session! shell))))
     (install-menus! #:documents (file-entries) #:always (list (ways-out-menu #:restart! restart!)))])
  shell)
