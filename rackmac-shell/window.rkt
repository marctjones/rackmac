#lang racket/base
;; The window: a dock of the workspace's panes and the menu bar. Both are computed from the workspace.
(require racket/contract/base racket/list
         (only-in "../rally/main.rkt" action bar-menu choose-file computed dock dock-apply dock-close-edit dock-close-edit-pane
                  dock-close-edit? dock-focus-pane! dock-panes dock-select-edit-pane dock-select-edit? dock-tab document-check!
                  document-close! document-leave! document-path document-save! document-save-as! document-title document-unsaved
                  edit-menu leave-documents! menu-bar menu-separator open-window recent-files-menu set-menu-bar! signal-map signal-peek
                  signal-ref window-closed? window-request-close! window-to-front! window?)
         "../rackmac-kernel/main.rkt" "commands.rkt" "files.rkt" "session.rkt" "text-pane.rkt" "workspace.rkt")
(provide (contract-out [open-shell! (-> window?)]
                       [show-view! (-> (or/c #f view-id?) void?)]))

(define (workspace-now) (signal-peek workspace-signal))

(define (title-of view)
  (define d (view-file view))
  (signal-map (lambda (title unsaved?) (if unsaved? (string-append title " \u2022") title)) (document-title d) (document-unsaved d)))

(define the-dock
  (dock #:layout (signal-map shown-layout workspace-signal) #:grow 1
        #:tab (lambda (view) (dock-tab (title-of view)))
        #:pane text-pane
        #:on-edit (lambda (edit) (dock-edited! edit))
        #:on-focus-pane (lambda (view) (unless (eqv? view (workspace-focus (workspace-now))) (change-workspace! (focus-change view))))))
(define (dock-edited! edit)
  (define (edited) (dock-apply (shown-layout (workspace-now)) edit))
  (cond
    [(dock-close-edit? edit)
     (define view (dock-close-edit-pane edit))
     (document-leave! (view-file view) (lambda () (close-view! view (edited))))]
    [(dock-select-edit? edit) (change-workspace! (layout-change (edited)) (focus-change (dock-select-edit-pane edit)))]
    [else (change-workspace! (layout-change (edited)))]))

;; ---- the menu bar -----------------------------------------------------------------------------------

;; The front view's own signal, as select gives it, or otherwise while no document is open.
(define (of-active select otherwise)
  (computed (lambda ()
              (define view (active-view (signal-ref workspace-signal)))
              (define d (and view (view-file view)))
              (if d (signal-ref (select d)) otherwise))))
(define any-open? (signal-map (lambda (w) (and (active-view w) #t)) workspace-signal))

(define (file-action id title keys act!)
  (action id title #:keys keys #:enabled? any-open? #:run (lambda () (act! (active-view (workspace-now))))))
;; Undo and Redo are the document's, unless a field with an undo of its own has the focus.
(define (history-action id title keys step)
  (define (possible? w)
    (define view (active-view w))
    (and view (step w (document-record-ref (view-record w view))) #t))
  (action id title #:keys keys #:edit id #:enabled? (signal-map possible? workspace-signal)
          #:run (lambda () (run! (active-view (workspace-now)) id))))

(define (open-path! path) (show-view! (open-file! path)))
(define (shell-menu-bar window)
  (menu-bar
   (bar-menu "&File"
             (action 'new "&New" #:keys '((meta #\n)) #:run (lambda () (show-view! (new-file!))))
             (action 'open "&Open\u2026" #:keys '((meta #\o))
                     #:run (lambda () (choose-file window 'open (lambda (paths) (when paths (for-each open-path! paths))))))
             (recent-files-menu open-path!)
             menu-separator
             (file-action 'save "&Save" '((meta #\s)) (lambda (view) (document-save! (view-file view))))
             (file-action 'save-as "Save &As\u2026" '((meta shift #\s)) (lambda (view) (document-save-as! (view-file view))))
             menu-separator
             (file-action 'close "&Close Tab" '((meta #\w)) (lambda (view) (dock-edited! (dock-close-edit view)))))
   (bar-menu "&Edit"
             (history-action 'undo "&Undo" '((meta #\z)) undo-transaction)
             (history-action 'redo "&Redo" '((meta shift #\z)) redo-transaction)
             menu-separator
             (edit-menu #:commands '(cut copy paste select-all)))))

;; ---- the window ---------------------------------------------------------------------------------------

(define shell #f)

;; Opens the window, or brings the open one to the front.
(define (open-shell!)
  (cond
    [(and shell (not (window-closed? shell))) (window-to-front! shell)]
    [else
     (set! shell (open-window the-dock #:title (of-active document-title application-name)
                              #:edited? (of-active document-unsaved #f) #:file (of-active document-path #f)
                              #:width 900 #:height 700 #:placement (saved-placement) #:min-width 420 #:min-height 260
                              #:can-close? (lambda (close!) (leave-documents! (open-files) close!))
                              #:on-close (lambda () (keep-session! shell) (for-each document-close! (open-files)))
                              #:on-activate (lambda (active?) (when active? (for-each document-check! (open-files))))))
     (set-menu-bar! (shell-menu-bar shell))])
  shell)

;; Puts the focus in a view that was just opened; #f, for one that could not be, does nothing.
(define (show-view! view) (when view (void (dock-focus-pane! the-dock view))))
