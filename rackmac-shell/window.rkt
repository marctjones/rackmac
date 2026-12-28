#lang racket/base
;; The window: a toolbar, a dock of the workspace's documents and panels (panels.rkt) and a status line, under the menu bar. All are
;; computed from the workspace; what the menu bar, the toolbar, the menus of a right click, the keys and the status line hold comes
;; from the registry (menus.rkt, keys.rkt, status.rkt).
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" action action-enabled? action-id action-title action? call-soon column computed dock dock-apply dock-close-edit-pane dock-close-edit? dock-focus-pane!
                  dock-find dock-layout-sides dock-panes dock-select-edit dock-select-edit-pane dock-select-edit? dock-selected? dock-side-open? dock-side-side dock-tab
                  drag-data-files drag-data-forms request-drag-data drop-event-actions drop-event-data drop-target document-set-action document-set-leave! document-set-menu
                  open-document-set-window set-property! signal-map signal-observe! signal-peek signal-ref
                  window-closed? window-to-front! window?)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" [document? text?]) (only-in "asker.rkt") (only-in "closed-tabs.rkt") (only-in "go-back.rkt") "document-pane.rkt" (only-in "error-place.rkt" bring-shell-with!) "files.rkt" "held.rkt" (only-in "help.rkt" get-started-action) (only-in "folders.rkt") "keys.rkt" "links.rkt" "look.rkt" "menus.rkt" (only-in "note-rename.rkt") (only-in "note-search.rkt") (only-in "note-tasks.rkt") (only-in "count-days.rkt") (only-in "day-note.rkt") (only-in "note-types.rkt") (only-in "note-timing.rkt") (only-in "blank-form.rkt") (only-in "passages.rkt") (only-in "month-panel.rkt") (only-in "note-conflicts.rkt") (only-in "note-reminders.rkt") (only-in "section-moves.rkt") (only-in "section-archive.rkt") (only-in "styled-paste.rkt") (only-in "comments.rkt") (only-in "outline.rkt") "palette.rkt" "panel.rkt" "panels.rkt"
         "part-off.rkt" "trouble-bar.rkt" "picker.rkt" "quick-open.rkt" "recovery.rkt" "session.rkt" "start-page.rkt" "status.rkt" "stop.rkt" "text-pane.rkt" (only-in "text-place.rkt") "views.rkt" "text-picture.rkt" "workspace.rkt")
(provide (contract-out [open-shell! (-> window?)]))

(define (workspace-now) (signal-peek workspace-signal))

;; A document's pane, with the menu of a right click and the keys of where it is.
(define (pane view)
  (define (attach element)
    (set-property! element 'context-menu (lambda () (context-menu-for view)))
    (follow-keys! element (lambda (w) (and (view-of w view) view))))
  (document-view-pane view #:attach attach
                      #:text (lambda ()
                               (define record (view-record (workspace-now) view))
                               ;; what is no text only its part can show
                               (if (and record (not (text? (document-record-value record))))
                                   (part-off-view view (lambda () shell) focus-document!)
                                   (text-editor view attach)))))
(define (text-editor view attach)
  (text-pane view #:attach attach
             #:link-at (lambda (position) (link-in-view (workspace-now) view position))
             #:follow (lambda (position) (follow-click! view position))))
(define front-pane #f)      ; the one that has the keyboard, or had it last
(define (focused! pane)
  (set! front-pane pane)
  (panel-focused! (and (panel-pane? pane) (not (eq? pane start-pane)) pane))
  (document-focused! (and (not (panel-pane? pane)) pane))
  (unless (or (panel-pane? pane) (eqv? pane (workspace-focus (workspace-now)))) (change-workspace! (focus-change pane))))
;; A panel's part may have ended while it shows.
(define (panel-name id) (let ([p (panel-named id)]) (if p (panel-title p) (symbol->string id))))
;; Each window has its own, since an element is in one window for good.
(define the-dock #f)   ; the newest window's
(define (new-dock)
  (define its
    (dock #:layout (signal-map layout-now workspace-signal) #:grow 1
          #:tab (lambda (id)
                  (cond [(eq? id start-pane) (dock-tab "Start" #:closable? #f)]
                        [(panel-pane? id) (dock-tab (panel-name id))]
                        [else (dock-tab (file-title id))]))
          #:pane (lambda (id)
                   (cond [(eq? id start-pane) (start-page new-markdown (document-action 'open) (get-started-action))]
                         [(panel-pane? id) (panel-pane id #:on-open (lambda (view) (dock-focus-pane! its view)))]
                         [else (pane id)]))
          #:on-edit dock-edited!
          #:on-focus-pane focused!))
  its)
;; What the dock shows: the workspace's layout, with the start screen while no document is open.
(define (layout-now w) (start-shown (shown-layout w)))
(define (dock-edited! edit)
  (cond
    [(and (dock-close-edit? edit) (not (panel-pane? (dock-close-edit-pane edit)))) (close-file! (dock-close-edit-pane edit))]
    [else
     (define layout (layout-change (start-left-out (dock-apply (layout-now (workspace-now)) edit))))
     (if (and (dock-select-edit? edit) (not (panel-pane? (dock-select-edit-pane edit))))
         (change-workspace! layout (focus-change (dock-select-edit-pane edit)))
         (change-workspace! layout))]))
;; The focus is where the workspace says, whoever moved it there. At the loop's next turn, when the dock has the layout too.
(define (focus-document!)
  (call-soon (lambda ()
               (define view (workspace-focus (workspace-now)))
               (when the-dock (dock-focus-pane! the-dock (or view start-pane))))))
(void (signal-observe! (signal-map workspace-focus workspace-signal) (lambda (_) (focus-document!))))
(on-panel-shown! (lambda (panel) (if panel (when the-dock (dock-focus-pane! the-dock panel)) (focus-document!))))

;; The open documents in the order of their tabs.
(define (tabs-in w) (filter (lambda (p) (not (panel-pane? p))) (dock-panes (shown-layout w))))
(define (several-open? ctx) (> (hash-count (workspace-documents (context-workspace ctx))) 1))
(define (show-tab! view)
  (when (and the-dock (view-of (workspace-now) view)) (dock-edited! (dock-select-edit view)) (focus-document!)))
(define (go-to-tab! step)
  (call-soon (lambda ()
               (define tabs (tabs-in (workspace-now)))
               (define at (index-of tabs (active-view (workspace-now))))
               (when at (show-tab! (list-ref tabs (modulo (+ at step) (length tabs))))))))
;; A line for each in the Window menu, the one in front checked.
(define tabs-signal (signal-map tabs-in workspace-signal #:equal? equal?))
(define tab-lines
  (computed (lambda ()
              (for/list ([view (in-list (signal-ref tabs-signal))])
                (action (string->symbol (format "tab-~a" view)) (signal-ref (file-title view))
                        #:checked? (signal-map (lambda (w) (eqv? (active-view w) view)) workspace-signal)
                        #:run (lambda () (show-tab! view)))))))

;; The panes that can be seen, in the order of the window, and the keyboard to the one after or before the one that has it.
(define (panes-in-view)
  (define layout (layout-now (workspace-now)))
  (define closed (for/list ([s (in-list (dock-layout-sides layout))] #:unless (dock-side-open? s)) (dock-side-side s)))
  (filter (lambda (p) (and (dock-selected? layout p) (not (memq (first (dock-find layout p)) closed)))) (dock-panes layout)))
(define (go-to-pane! step)
  (call-soon (lambda ()
               (define panes (panes-in-view))
               (define at (or (index-of panes front-pane) 0))
               (when (and the-dock (pair? panes)) (dock-focus-pane! the-dock (list-ref panes (modulo (+ at step) (length panes))))))))
(define-command (next-tab)
  #:title "Next Tab" #:help "Shows the next document that is open." #:repeatable? #f #:applies several-open?
  (go-to-tab! 1))
(define-command (previous-tab)
  #:title "Previous Tab" #:help "Shows the document before this one." #:repeatable? #f #:applies several-open?
  (go-to-tab! -1))
(define-command (next-pane)
  #:title "Next Pane" #:help "Goes to the next document or panel that shows beside this one." #:repeatable? #f
  (go-to-pane! 1))
(define-command (previous-pane)
  #:title "Previous Pane" #:help "Goes back to the document or panel before this one." #:repeatable? #f
  (go-to-pane! -1))
(void (register! 'key-binding (key-chord "Ctrl+Tab") (invocation-template 'next-tab '()))
      (register! 'key-binding (key-chord "Ctrl+Shift+Tab") (invocation-template 'previous-tab '()))
      (register! 'menu-item 'next-tab (menu-item 'next-tab 'window 10 10))
      (register! 'menu-item 'previous-tab (menu-item 'previous-tab 'window 10 20))
      (register! 'key-binding (key-chord "F6") (invocation-template 'next-pane '()))
      (register! 'key-binding (key-chord "Shift+F6") (invocation-template 'previous-pane '()))
      (register! 'menu-item 'next-pane (menu-item 'next-pane 'view 30 10))
      (register! 'menu-item 'previous-pane (menu-item 'previous-pane 'view 30 20)))

;; Files that nothing in the window takes, such as a note, which makes a link or a picture of them.
(define (downloads-folder)       ; #f: a temporary one
  (define its (build-path (find-system-path 'home-dir) "Downloads"))
  (and (directory-exists? its) its))
(define opens-files
  (drop-target #:over (lambda (e) (and (memq 'copy (drop-event-actions e)) (memq 'files (drag-data-forms (drop-event-data e))) 'copy))
               #:on-drop (lambda (e _action) (define d (drop-event-data e))
                             (define (open-all! files) (for ([p (in-list files)]) (open-file! p)))
                             ;; what Mail and Photos only promise is kept where a browser keeps what it fetches
                             (if (null? (drag-data-files d))
                                 (request-drag-data d '(files) (lambda (form files) (when form (open-all! files))) #:folder (downloads-folder))
                                 (open-all! (drag-data-files d))))))

;; ---- the documents' actions -------------------------------------------------------------------------

(define new-markdown
  (action 'new-markdown "New &Markdown Note" #:keys '((meta shift #\n)) #:run (lambda () (new-file! 'markdown))))
;; The kinds are of parts (rackmac-parts/wordprocessor and sheets), which may be off.
(define (new-of-part name title kind what)
  (action name title
          #:run (lambda ()
                  (if (registry-lookup 'document-kind kind)
                      (new-file! kind)
                      (arrange! (message-change (make-message (string-append what " are not available: the part for them is off or did not start.") #:level 'warning)))))))
(define new-docx-document (new-of-part 'new-docx-document "New .&docx Document" 'docx ".docx documents"))
(define new-xlsx-file (new-of-part 'new-xlsx-file "New .&xlsx File" 'xlsx ".xlsx files"))
(define new-drawing (new-of-part 'new-drawing "New &Drawing" 'picture "Drawings"))
;; New, Open, Save, Save As and Close, by name.
(define (document-action name) (if (eq? name 'close) close-action (document-set-action files name)))
;; Rally's own does not know of what is still being typed in a view.
(define close-action
  (let ([its (document-set-action files 'close)])
    (action 'close (action-title its) #:keys '((meta #\w)) #:enabled? (action-enabled? its)
            #:run (lambda () (define view (active-view (workspace-now))) (when view (close-file! view))))))
(define (all-ready-to-close?) (for/and ([view (in-list (tabs-in (workspace-now)))]) (ready-to-close? view)))
;; The set's own entries, with the note's, the .docx document's, the .xlsx file's and the drawing's after New.
(define (file-entries)
  (define entries (document-set-menu files))
  ;; Save is the command, so the menu and its key run that command (#1049).
  (define (save-entry e)
    (if (and (action? e) (eq? (action-id e) 'save))
        (action 'save "Save" #:keys '((meta #\s))
                #:enabled? (signal-map (lambda (w) (and (active-view w) #t)) workspace-signal)
                #:run (lambda () (run! (active-view (workspace-now)) 'save)))
        e))
  (define (entry e) (if (and (action? e) (eq? (action-id e) 'close)) close-action (save-entry e)))
  (define shown (map entry entries))
  (list* (first shown) new-markdown new-docx-document new-xlsx-file new-drawing (rest shown)))
(offer-actions! (lambda () (append (file-entries) (actions-to-find the-dock))))

;; ---- the window ---------------------------------------------------------------------------------------

(define shell #f)

(bring-shell-with! (lambda () (open-shell!)))
;; Opens the window, or brings the open one to the front.
(define (open-shell!)
  (cond
    [(and shell (not (window-closed? shell))) (window-to-front! shell)]
    [else
     (keep-session!)
     (set! the-dock (new-dock))
     (set! shell
           (open-document-set-window files (hear-stop! (tell-input-observers!
                                            (column #:drop opens-files (toolbar-view #:document-action document-action) (not-kept-bar focus-document!) (refused-bar) (part-off-bar (lambda () shell) focus-document!) (trouble-bar (lambda () shell) focus-document!) (held-bar) the-dock (status-view)
                                                    (picker-layer))))
                                     #:title (if (safe-mode?) (string-append application-name " (Safe Mode)") application-name) #:follow-appearance window-theme
                                     #:width 900 #:height 700 #:placement (saved-placement) #:min-width 420 #:min-height 340     ; the Find bar fits beside the folder panel, also with the taller controls of a Mac
                                     #:on-activate (lambda (on?) (when on? (pictures-again!)))
                                     ;; before the set takes the documents out of the workspace
                                     #:on-close (lambda () (end-session! shell))
                                     #:can-close? (lambda (close!) (when (all-ready-to-close?) (show-latest!) (document-set-leave! files close!)))))
     (install-menus! #:documents (file-entries) #:tabs tab-lines #:always (list (ways-out-menu)))])
  shell)
