#lang racket/base
;; A run of Rackmac for a test to kill, with the folders of the person that RACKMAC_TEST_PERSON names. It does what the first word of
;; RACKMAC_TEST_RUN says to the files that follow there, writes a line of data to its output when it has come so far, and then waits to be killed; it ends by
;; itself when its input is closed.
(module+ main
  (require "../support.rkt" (only-in rackunit current-check-handler) racket/file racket/list racket/port
           (only-in "../../../rally/rally/main.rkt" signal-peek window-closed?)
           (only-in "../../../rally/rally/documents.rkt" document-kept document-path document-save! offer-recovery! recoveries)
           (only-in "../../../rally/rally/platform/paths.rkt" app-dirs-config app-dirs-data)
           "../../../rackmac-kernel/main.rkt"
           (only-in "../../../rally/rally/test.rkt" click! find)
           "../../approvals.rkt" (only-in "../../assistant.rkt" assistant-now send!) "../../files.rkt" "../../launch.rkt" (only-in "../../own-command.rkt" copy-of-shipped!) (only-in "../../entries.rkt" panel-item-cells panel-item-children)
           "../../panel.rkt" "../../parts.rkt" (only-in "../../settings.rkt" set-setting! setting-now) "../../typing.rkt" "../../window.rkt" "../../workspace.rkt" (only-in "../../folders.rkt"))
  (current-check-handler raise)   ; waiting in vain ends the run, which the test then sees
  (define arguments (read (open-input-string (getenv "RACKMAC_TEST_RUN"))))
  (define-values (in out) (values (current-input-port) (current-output-port)))   ; a part that saves has others
  (define (ready! [what 'ready])
    (writeln what out)
    (flush-output out)
    (sync (read-line-evt in))
    (exit 0))
  (define (edit! path [change! (lambda (view) (type! view "new and "))])
    (define view (open-file! path))
    (change! view)
    (until "a recovery copy" (lambda () (signal-peek (document-kept (file-of view)))))
    view)
  ;; Saves until the disk is asked to keep what the predicate is true of: the content, or the folder once the file is in its place.
  (define (save-until! at? path)
    (define view (edit! path))
    (void (register! 'host-door 'flush-to-disk (lambda (what) (when (at? what) (ready!)))))
    (document-save! (file-of view)))
  (define (used id) (for/list ([o (in-list (loaded-owners))] #:when (eq? (owner-id o) id)) (owner-from o)))
  (define (file-names) (sort (for/list ([view (in-list (open-views))]) (path->string (signal-peek (document-path (file-of view))))) string<?))

  (case (first arguments)
    [("edit") (start-shell!) (for-each edit! (rest arguments)) (ready!)]
    ;; types while a command that does not end holds the kernel's loop
    [("held")
     (start-shell!)
     (define began (make-semaphore))
     (void (register! 'command 'hold (make-command 'hold (lambda (_ctx) (semaphore-post began) (sync never-evt)) #:title "Hold" #:help "Never ends.")))
     (void (run-command-evt 'hold (make-context (current-workspace) #:source 'menu)))
     (sync began)
     (void (edit! (second arguments) (lambda (view) (send-edits! view 'edit-text '((0 0 "new and "))))))
     (ready!)]
    [("turn") (start-shell!) (edit! (second arguments) (lambda (view) (run! view 'turn-picture-right))) (ready!)]     ; a picture
    [("save-content") (start-shell!) (save-until! output-port? (second arguments))]
    [("save-folder") (start-shell!) (save-until! path? (second arguments))]
    ;; the folder of a part that provides the documents, and a file
    [("trial")
     (start-shell!)
     (void (edit! (third arguments)))
     (void (load-approved! (string->path (second arguments))))
     (choose-provider! 'documents 'other-documents)
     (until "the copy from before" (lambda () (= (length (copies)) 2)))
     (ready!)]
    ;; as Rackmac itself starts: ends in the middle of it, or once the window is there and the session is on the disk
    [("half-started") (void (start! #:safe? #f)) (for-each edit! (rest arguments)) (ready!)]
    [("session")
     (void (start! #:safe? #f))
     (started! (open-shell!))
     (for-each open-file! (rest arguments))
     (define settings (build-path (app-dirs-config (folders)) "settings.rktd"))
     (until "the session on the disk"
            (lambda ()
              (and (not (file-exists? (build-path (app-dirs-data (folders)) "starting"))) (file-exists? settings)
                   (let ([kept (file->string settings)])
                     ;; the session is the only setting with places in it; the recent files are bytes
                     (for/and ([name (in-list (rest arguments))]) (regexp-match? (regexp-quote (format "~s" name)) (regexp-replace* #rx"#\"[^\"]*\"" kept "")))))))
     (ready!)]
    ;; adds a folder of notes, or says what is listed of those that a run before added
    [("add-notes")
     (void (start! #:safe? #f))
     (choosing (string->path (second arguments)) (run! #f 'add-notes-folder))
     (define settings (build-path (app-dirs-config (folders)) "settings.rktd"))
     (until "the folder on the disk"
            (lambda () (and (file-exists? settings) (regexp-match? (regexp-quote (second arguments)) (file->string settings)))))
     (ready!)]
    [("notes")
     (void (start! #:safe? #f))
     (define (rows)
       (let titles ([items ((panel-content (panel-named 'folders)) (make-context (current-workspace) #:source 'menu))])
         (append* (for/list ([i (in-list items)]) (append (panel-item-cells i) (titles (panel-item-children i)))))))
     (until "the notes" (lambda () (member "Folders" (rows))))
     (ready! (rows))]
    ;; starts in safe mode, or not, and says how the person's parts stand, and what was reported
    [("parts")
     (void (start! #:safe? (equal? (second arguments) "safe")))
     (ready! (list (safe-mode?)
                   (map own-part-state (own-parts))
                   (map report-message (filter (lambda (r) (memq (report-level r) '(error load-failed))) (recent-reports 200)))))]
    ;; sets a setting, or says what the next run has
    [("set-wrap")
     (void (start! #:safe? #f) (open-shell!))   ; what parts tell the window waits for one
     (set-setting! 'editor.wrap #f)
     (define settings (build-path (app-dirs-config (folders)) "settings.rktd"))
     (until "the setting on the disk" (lambda () (and (file-exists? settings) (regexp-match? #rx"editor.wrap" (file->string settings)))))
     (ready!)]
    [("wrap") (void (start! #:safe? #f)) (ready! (list (setting-now 'editor.wrap)))]
    ;; chooses Claude Code for the assistant; and in a run after that, asks about the file, and says the conversation, the text and which model is chosen
    [("choose-claude-code")
     (void (start! #:safe? #f) (open-shell!))
     (set-setting! 'assistant.service 'claude-code)
     (define settings (build-path (app-dirs-config (folders)) "settings.rktd"))
     (until "the setting on the disk" (lambda () (and (file-exists? settings) (regexp-match? #rx"claude-code" (file->string settings)))))
     (ready!)]
    [("ask-assistant")
     (void (start! #:safe? #f) (open-shell!))
     (define view (open-file! (second arguments)))
     (turns)
     (send! "Shorter, please")
     (until "the answer" (lambda () (not (hash-ref (assistant-now) 'busy?))))
     (ready! (list (hash-ref (assistant-now) 'lines) (text-in view) (setting-now 'assistant.service)))]
    ;; starts in safe mode and leaves it by the command, which closes the window
    [("restart-normally")
     (void (start! #:safe? #t))
     (define window (open-shell!))
     (turns)
     (define done (run! #f 'restart-normally))
     (until "the window to close" (lambda () (window-closed? window)))
     (ready! done)]
    ;; puts the part in the folder with the person's, and allows it
    [("allow-part")
     (void (start! #:safe? #f))
     (define its (build-path (parts-folder) "theirs"))
     (make-directory* (parts-folder))
     (copy-directory/files (second arguments) its)
     (started! (open-shell!))
     (load-with-approval! its #:owner (open-shell!))
     (until "the question" asking-window)
     (click! (find (asking-window) #:role 'button #:name "Allow and Turn On"))
     (until "it to be on" (lambda () (pair? (approvals-now))))
     (until "the start to be done" (lambda () (not (file-exists? (build-path (app-dirs-data (folders)) "starting")))))
     (ready!)]
    ;; has a copy of each of Rackmac's own parts named take its place; after "keep", keeps the one before it, which was on trial
    [("customize")
     (void (start! #:safe? #f))
     (define window (open-shell!))
     (started! window)
     (for/fold ([before #f]) ([name (in-list (rest arguments))])
       (define id (string->symbol name))
       (cond
         [(eq? id 'keep) (keep-choice! before)]
         [else
          (load-with-approval! (copy-of-shipped! id) #:owner window)
          (until "the question" asking-window)
          (click! (find (asking-window) #:role 'button #:name "Allow and Turn On"))
          (until (format "~a to be on" id) (lambda () (equal? (used id) '(person))))])
       id)
     (until "the start to be done" (lambda () (not (file-exists? (build-path (app-dirs-data (folders)) "starting")))))
     (ready!)]
    ;; starts in safe mode, or not, and says from whom the parts named are
    [("used")
     (void (start! #:safe? (equal? (second arguments) "safe")))
     (ready! (map used (map string->symbol (cddr arguments))))]
    ;; starts again, and says whether in safe mode, which files are open, and what is recovered
    [("again")
     (void (start! #:safe? #f))
     (define back (file-names))
     (answering "Recover" (offer-recovery! application-name recover-file!))
     (ready! (list (safe-mode?) back (map text-in (filter unsaved? (open-views)))))]))
