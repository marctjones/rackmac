#lang racket/base
;; The window: a toolbar, a dock of the workspace's documents and panels (panels.rkt) and a status line, under the menu bar. All are
;; computed from the workspace; what the menu bar, the toolbar, the menus of a right click, the keys and the status line hold comes
;; from the registry (menus.rkt, keys.rkt, status.rkt).
(require racket/contract/base racket/list
         (only-in "../rally/main.rkt" action choose-file column computed dock dock-apply dock-close-edit dock-close-edit-pane
                  dock-close-edit? dock-focus-pane! dock-panes dock-select-edit dock-select-edit-pane dock-select-edit? dock-selected? dock-tab document-check!
                  document-close! document-leave! document-path document-save! document-save-as! document-title document-unsaved
                  leave-documents! menu-separator open-window recent-files-menu set-property! signal-map signal-peek
                  signal-ref window-closed? window-request-close! window-to-front! window?)
         "../rackmac-kernel/main.rkt" "files.rkt" "keys.rkt" "menus.rkt" (only-in "outline.rkt") "panel.rkt" "panels.rkt" "session.rkt" "status.rkt" "text-pane.rkt" "workspace.rkt")
(provide (contract-out [open-shell! (-> window?)]
                       [show-view! (-> (or/c #f view-id?) void?)]))

(define (workspace-now) (signal-peek workspace-signal))

(define (title-of view)
  (define d (view-file view))
  (signal-map (lambda (title unsaved?) (if unsaved? (string-append title " \u2022") title)) (document-title d) (document-unsaved d)))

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
        #:tab (lambda (id) (dock-tab (if (panel-pane? id) (panel-title (panel-named id)) (title-of id))))
        #:pane (lambda (id) (if (panel-pane? id) (panel-pane id) (pane id)))
        #:on-edit (lambda (edit) (dock-edited! edit))
        #:on-focus-pane (lambda (id) (focused! id))))
(define (dock-edited! edit)
  (define (edited) (dock-apply (shown-layout (workspace-now)) edit))
  (cond
    [(and (dock-close-edit? edit) (not (panel-pane? (dock-close-edit-pane edit))))
     (define view (dock-close-edit-pane edit))
     (document-leave! (view-file view) (lambda () (close-view! view (edited))))]
    [(and (dock-select-edit? edit) (not (panel-pane? (dock-select-edit-pane edit))))
     (change-workspace! (layout-change (edited)) (focus-change (dock-select-edit-pane edit)))]
    [else (change-workspace! (layout-change (edited)))]))

;; ---- the documents' actions -------------------------------------------------------------------------

;; The front view's own signal, as select gives it, or otherwise while no document is open.
(define (of-active select otherwise)
  (computed (lambda ()
              (define view (active-view (signal-ref workspace-signal)))
              (define d (and view (view-file view)))
              (if d (signal-ref (select d)) otherwise))))
(define any-open? (signal-map (lambda (w) (and (active-view w) #t)) workspace-signal))

(define (file-action id title keys act!)
  (action id title #:keys keys #:enabled? any-open? #:run (lambda () (act! (active-view (workspace-now))))))

(define (open-path! path) (show-view! (open-file! path)))
;; New, New Markdown Note, Open, Save, Save As and Close, by name.
(define (choose-and-open!)
  (choose-file shell 'open (lambda (paths) (when paths (for-each open-path! paths)))))
(define document-actions
  (hasheq 'new (action 'new "&New" #:keys '((meta #\n)) #:run (lambda () (show-view! (new-file!))))
          'new-markdown (action 'new-markdown "New &Markdown Note" #:keys '((meta shift #\n))
                                #:run (lambda () (show-view! (new-file! 'markdown))))
          'open (action 'open "&Open\u2026" #:keys '((meta #\o)) #:run choose-and-open!)
          'save (file-action 'save "&Save" '((meta #\s)) (lambda (view) (document-save! (view-file view))))
          'save-as (file-action 'save-as "Save &As\u2026" '((meta shift #\s)) (lambda (view) (document-save-as! (view-file view))))
          'close (file-action 'close "&Close Tab" '((meta #\w)) (lambda (view) (dock-edited! (dock-close-edit view))))))
(define (document-action name) (hash-ref document-actions name))
(define (file-entries)
  (list (document-action 'new) (document-action 'new-markdown) (document-action 'open) (recent-files-menu open-path!) menu-separator
        (document-action 'save) (document-action 'save-as) menu-separator (document-action 'close)))

;; ---- the window ---------------------------------------------------------------------------------------

(define shell #f)

;; Opens the window, or brings the open one to the front.
(define (open-shell!)
  (cond
    [(and shell (not (window-closed? shell))) (window-to-front! shell)]
    [else
     (set! shell (open-window (column (toolbar-view #:document-action document-action) the-dock (status-view))
                              #:title (of-active document-title application-name)
                              #:edited? (of-active document-unsaved #f) #:file (of-active document-path #f)
                              #:width 900 #:height 700 #:placement (saved-placement) #:min-width 420 #:min-height 260
                              #:can-close? (lambda (close!) (leave-documents! (open-files) close!))
                              #:on-close (lambda () (keep-session! shell) (for-each document-close! (open-files)))
                              #:on-activate (lambda (active?) (when active? (for-each document-check! (open-files))))))
     (install-menus! #:documents (file-entries))])
  shell)

;; Brings a view's tab to the front and puts the focus in it; #f, for one that could not be opened, does nothing.
(define (show-view! view)
  (when view
    (unless (dock-selected? (shown-layout (workspace-now)) view) (dock-edited! (dock-select-edit view)))
    (void (dock-focus-pane! the-dock view))))
