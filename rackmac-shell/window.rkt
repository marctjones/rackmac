#lang racket/base
;; The window: a toolbar, a dock of the workspace's documents and panels (panels.rkt) and a status line, under the menu bar. All are
;; computed from the workspace; what the menu bar, the toolbar, the menus of a right click, the keys and the status line hold comes
;; from the registry (menus.rkt, keys.rkt, status.rkt).
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" action call-soon column dock dock-apply dock-close-edit-pane dock-close-edit? dock-focus-pane!
                  dock-select-edit-pane dock-select-edit? dock-tab document-set-action document-set-close! document-set-menu
                  open-document-set-window set-property! signal-map signal-observe! signal-peek
                  window-closed? window-to-front! window?)
         "../rackmac-kernel/main.rkt" (only-in "asker.rkt") "document-pane.rkt" "files.rkt" (only-in "folders.rkt") "keys.rkt" "links.rkt" "look.rkt" "menus.rkt" (only-in "note-rename.rkt") (only-in "note-search.rkt") (only-in "comments.rkt") (only-in "outline.rkt") "palette.rkt" "panel.rkt" "panels.rkt"
         "picker.rkt" "recovery.rkt" "session.rkt" "status.rkt" "stop.rkt" "text-pane.rkt" "views.rkt" "workspace.rkt")
(provide (contract-out [open-shell! (-> window?)]))

(define (workspace-now) (signal-peek workspace-signal))

;; A document's pane, with the menu of a right click and the keys of where it is.
(define (pane view)
  (define (attach element)
    (set-property! element 'context-menu (lambda () (context-menu-for view)))
    (follow-keys! element (lambda (w) (and (view-of w view) view))))
  (document-view-pane view #:attach attach #:text (lambda () (text-editor view attach))))
(define (text-editor view attach)
  (text-pane view #:attach attach
             #:link-at (lambda (position) (link-in-view (workspace-now) view position))
             #:follow (lambda (position) (follow-click! view position))))
(define (focused! pane)
  (panel-focused! (and (panel-pane? pane) pane))
  (document-focused! (and (not (panel-pane? pane)) pane))
  (unless (or (panel-pane? pane) (eqv? pane (workspace-focus (workspace-now)))) (change-workspace! (focus-change pane))))
;; A panel's part may have ended while it shows.
(define (panel-name id) (let ([p (panel-named id)]) (if p (panel-title p) (symbol->string id))))
;; Each window has its own, since an element is in one window for good.
(define the-dock #f)   ; the newest window's
(define (new-dock)
  (define its
    (dock #:layout (signal-map shown-layout workspace-signal) #:grow 1
          #:tab (lambda (id) (dock-tab (if (panel-pane? id) (panel-name id) (file-title id))))
          #:pane (lambda (id) (if (panel-pane? id) (panel-pane id #:on-open (lambda (view) (dock-focus-pane! its view))) (pane id)))
          #:on-edit dock-edited!
          #:on-focus-pane focused!))
  its)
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
               (when (and view the-dock) (dock-focus-pane! the-dock view)))))
(void (signal-observe! (signal-map workspace-focus workspace-signal) (lambda (_) (focus-document!))))
(on-panel-shown! (lambda (panel) (if panel (when the-dock (dock-focus-pane! the-dock panel)) (focus-document!))))

;; ---- the documents' actions -------------------------------------------------------------------------

(define new-markdown
  (action 'new-markdown "New &Markdown Note" #:keys '((meta shift #\n)) #:run (lambda () (new-file! 'markdown))))
;; The kinds are of parts (rackmac-parts/word and sheets), which may be off.
(define (new-of-part name title kind what)
  (action name title
          #:run (lambda ()
                  (if (registry-lookup 'document-kind kind)
                      (new-file! kind)
                      (arrange! (message-change (make-message (string-append what " are not available: the part for them is off or did not start.") #:level 'warning)))))))
(define new-word (new-of-part 'new-word "New &Word Document" 'word "Word documents"))
(define new-excel (new-of-part 'new-excel "New &Excel File" 'excel "Excel files"))
;; New, Open, Save, Save As and Close, by name.
(define (document-action name) (document-set-action files name))
;; The set's own entries, with the note's, the Word document's and the Excel file's after New.
(define (file-entries)
  (define entries (document-set-menu files))
  (list* (first entries) new-markdown new-word new-excel (rest entries)))
(offer-actions! (lambda () (append (file-entries) (actions-to-find the-dock))))

;; ---- the window ---------------------------------------------------------------------------------------

(define shell #f)

;; Opens the window, or brings the open one to the front.
(define (open-shell!)
  (cond
    [(and shell (not (window-closed? shell))) (window-to-front! shell)]
    [else
     (keep-session!)
     (set! the-dock (new-dock))
     (set! shell
           (open-document-set-window files (hear-stop! (tell-input-observers!
                                            (column (toolbar-view #:document-action document-action) (not-kept-bar focus-document!) the-dock (status-view)
                                                    (picker-layer))))
                                     #:title (if (safe-mode?) (string-append application-name " (Safe Mode)") application-name) #:follow-appearance window-theme
                                     #:width 900 #:height 700 #:placement (saved-placement) #:min-width 420 #:min-height 260
                                     ;; before the set takes the documents out of the workspace
                                     #:on-close (lambda () (end-session! shell))))
     (install-menus! #:documents (file-entries) #:always (list (ways-out-menu)))])
  shell)
