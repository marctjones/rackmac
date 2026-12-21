#lang racket/base
;; End-to-end workflows on the real main window (built, never shown), driven the way a person
;; drives it: synthetic key-event%s and mouse-event%s delivered to the editor canvas, menu items
;; and toolbar buttons fired as controls, modal pickers answered through a polling timer, and
;; dialogs answered through their parameters. Nothing calls a command by name except where a
;; test needs a known starting state. Every assertion is on an observable effect: document
;; text, files on disk, the recovery store, the selection, the sidebar's outline, the recorder.
;;
;; The one step this cannot cover is OS -> window: a real keystroke reaching the canvas. That
;; is tests/live/ (opt-in, RACKMAC_LIVE=1). Everything from the canvas's on-char/on-event down
;; -- key normalization, keymap layers, the command registry, the Markdown edits, the files --
;; is the same code the live window runs.
;;
;; The process has its own throwaway RACKMAC_HOME (isolated-home.rkt, required before any
;; rackmac module, so even settings read at load time never see ~/.config/rackmac).
(require "no-front.rkt")        ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/class racket/gui/base racket/file racket/string racket/list racket/path
         "timing.rkt"
         "../rackmac/ext/base/commands.rkt" "../rackmac/ext/base/toolbar-defaults.rkt" "../rackmac/ext/base/status-defaults.rkt"
         "../rackmac/ext/base/context-defaults.rkt"
         "../rackmac/command.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/ext/find/find-bar.rkt" "../rackmac/hook.rkt"
         "../rackmac/platform.rkt" "../rackmac/settings.rkt"
         "../rackmac/ext/library/recents.rkt" "../rackmac/ext/library/open-recent.rkt"
         "../rackmac/ext/library/folders.rkt" "../rackmac/ext/library/new-note.rkt"
         "../rackmac/ext/library/start-screen.rkt" "../rackmac/ext/library/sidebar.rkt"
         "../rackmac/recovery.rkt" "../rackmac/pasteboard.rkt"
         "../rackmac/ext/markdown/md-view.rkt" "../rackmac/ext/markdown/md-view-commands.rkt" "../rackmac/ext/markdown/md-format.rkt"
         "../rackmac/ext/markdown/md-lists.rkt" "../rackmac/ext/markdown/md-toolbar.rkt" "../rackmac/ext/markdown/md-tables.rkt"
         "../rackmac/ext/text-tools/record-actions.rkt" "../rackmac/ext/tables/paste-table.rkt"
         "../rackmac/ui/palette.rkt" "../rackmac/ext/library/ui/outline.rkt"
         (only-in "../rackmac/buffer-api.rkt" buffer-length)
         (only-in "../rackmac/buffer-caret.rkt" buffer-text buffer-selection-or-false text-model-document))

;; ---- the app, as app.rkt builds it (minus the threads: watcher, index, spell) -------------

(check-true (string-prefix? (path->string (settings-file-path)) (path->string isolated-home))
            "settings live in the throwaway home")
(check-equal? (setting-ref 'library-folders) '() "the throwaway home starts with no Library folders")

(define lib (build-path isolated-home "Notes"))
(make-directory* lib)
(add-library-folder-path! lib)
(setting-set! 'show-library #t)
(enable-recent-tracking!)
(enable-autosave-recovery!)
(setting-set! 'autosave-interval 0.2)

(define f (make-main-frame))     ; hidden: show is never called
(send f reflow-container)        ; geometry only, so the canvas has a client size for mouse events

;; ---- input, the way the OS delivers it to the canvas --------------------------------------

;; Where keys and the mouse go: a tab's document has its own view, sent the key directly; with no tab
;; (the start screen) the window's canvas.
;; The engine's view runs a key's command after the key's callback returns (queue-callback, as the
;; grid and the .docx view do), so the event loop is drained after such a key, as a person's next
;; keystroke comes after it. A typed character is inserted at once: no drain, so a burst of typing
;; stays one burst (the engine joins typing within 500 ms into one undo step).
(define (engine-view)
  (and (not (start-screen-shown?))
       (let ([d (text-model-document (current-buffer))])
         (and d (send d current-view)))))
(define (drain!) (let loop () (when (yield) (loop))))
(define (deliver-key! e)
  (define v (engine-view))
  (define code (send e get-key-code))
  (cond [v (send v on-char e)
           (unless (and (char? code) (not (memv code '(#\return #\tab)))
                        (not (or (send e get-meta-down) (send e get-control-down) (send e get-alt-down))))
             (drain!))]
        ;; no tab (the start screen): the window's own canvas takes the key, which is where the
        ;; global shortcuts (New, Open, the palette) are reached. G8 owns that canvas (frame.rkt).
        [else (send (main-canvas) on-char e)]))

;; One key, as racket/gui's Cocoa backend reports it: Command is meta-down, Option alt-down;
;; with Shift the key code is the shifted character and other-shift-key-code the plain one.
(define (press code #:cmd [cmd? #f] #:shift [shift? #f] #:alt [alt? #f] #:ctrl [ctrl? #f]
               #:shifted [shifted #f])
  (define shown (cond [shifted shifted]
                      [(and shift? (char? code) (char-alphabetic? code)) (char-upcase code)]
                      [else code]))
  (define e (new key-event% [key-code shown] [shift-down shift?] [alt-down alt?]
                 [meta-down (and cmd? (mac?))]
                 [control-down (or ctrl? (and cmd? (not (mac?))))]))
  (when (and shift? (char? code) (not (eqv? shown code))) (send e set-other-shift-key-code code))
  (deliver-key! e))

;; Typing: letters, punctuation, Return for a newline, Shift held for capitals.
(define (type! s)
  (for ([c (in-string s)])
    (cond [(char=? c #\newline) (press #\return)]
          [(char-upper-case? c) (press (char-downcase c) #:shift #t)]
          [else (press c)])))

;; A mouse event at the canvas pixel over document position `pos` (a little below the line top).
;; The engine's view maps only pixels to positions, so its pixel is found by asking it.
(define (xy-of b pos)
  ;; the frame is never shown, so nothing lays out a view placed in it later: do it here, as at the start
  (send f reflow-container)
  (define v (engine-view))
  (define xy (for*/first ([y (in-range 0 400 2)] [x (in-range 0 1200)]
                          #:when (eqv? (send v position-at x y) pos))
               (cons (+ x 1) y)))
  ;; when none is, say what the view looked like, so a failure on a CI machine can be read from its log
  (unless xy
    (define-values (w h) (send v get-client-size))
    (error 'xy-of "no pixel of the engine's view is over position ~a; view ~ax~a, text ~s, caret ~a, positions along y=20: ~a, along x=1: ~a; ~s"
           pos w h (text b) (send v get-caret)
           (for/list ([x (in-range 0 1200 100)]) (send v position-at x 20))
           (for/list ([y (in-range 0 120 6)]) (send v position-at 1 y))
           ;; where the view sits: is it the window's shown view, in the tabs, and how big is each container up
           (list 'shown? (eq? v (main-document-view)) 'start-screen? (start-screen-shown?)
                 'parents (let up ([w (send v get-parent)])
                            (if w
                                (cons (let-values ([(cw ch) (send w get-client-size)])
                                        (list (object-name w) cw ch (length (send w get-children))))
                                      (up (send w get-parent)))
                                '())))))
  (values (car xy) (cdr xy)))
(define (mouse! type x y #:left [left? #f] #:time [t 0])
  (define v (engine-view))
  (send (or v (main-canvas)) on-event (new mouse-event% [event-type type] [x x] [y y] [left-down left?] [time-stamp t]))
  (when v (drain!)))
(define (drag-select! b from to)
  (define-values (x1 y1) (xy-of b from))
  (define-values (x2 y2) (xy-of b to))
  (mouse! 'left-down x1 y1 #:left #t #:time 1000)
  (mouse! 'motion (quotient (+ x1 x2) 2) y1 #:left #t #:time 1020)
  (mouse! 'motion x2 y2 #:left #t #:time 1040)
  (mouse! 'left-up x2 y2 #:time 1060))

;; Controls fired the way the GUI fires them.
(define (fire ctl type) (send ctl command (new control-event% [event-type type])))
(define (menu-click! name) (send (menu-item-for name) command (new control-event% [event-type 'menu])))
(define (toolbar-click! name) (fire (send (main-toolbar) button-for name) 'button))

;; ---- modal pickers (the palette, Quick Open): poll for the dialog, script it, watchdog ------

(define (dialog) (for/first ([w (get-top-level-windows)] #:when (is-a? w dialog%)) w))
(define (run-dialog thunk script)
  (define done? #f)
  (define step
    (new timer% [interval 30]
         [notify-callback (lambda ()
                            (define d (dialog))
                            (when (and d (not done?) (send d is-shown?))
                              (set! done? #t)
                              (send step stop)
                              (script d)))]))
  (define watchdog (new timer% [notify-callback (lambda () (define d (dialog)) (when d (send d show #f)))]))
  (send watchdog start 8000 #t)
  (begin0 (thunk)
          (send step stop)
          (send watchdog stop)
          (check-true done? "the modal dialog appeared and was scripted")))
(define (tf-of d) (car (send d get-children)))
(define (lb-of d) (cadr (send d get-children)))
(define (footer-of d) (caddr (send d get-children)))
(define (dialog-type! d q)
  (send (tf-of d) set-value q)
  (fire (tf-of d) 'text-field))
(define (dialog-key! d code) (send d on-subwindow-char (tf-of d) (new key-event% [key-code code])))

;; ---- state helpers -------------------------------------------------------------------------

(define (text [b (current-buffer)]) (buffer-text b))
(define (close-all!) (for ([b (all-buffers)] #:unless (messages-buffer? b)) (kill-buffer! b)))
(define (names) (map (lambda (b) (send b get-name)) (visible-buffers)))
(define (sel [b (current-buffer)]) (buffer-selection-or-false b))

;; Which commands ran while `thunk` ran, in order (the before-command hook: a key that is
;; swallowed or unbound runs nothing, so this is how "the shortcut reached its command" is told).
(define (commands-run thunk)
  (define ran '())
  (define (spy n) (set! ran (cons n ran)))
  (add-hook! 'before-command spy)
  (dynamic-wind void thunk (lambda () (remove-hook! 'before-command spy)))
  (reverse ran))

;; Polls `pred` with the event loop running, up to `secs`; #t if it became true. Wall clock is
;; reported, never asserted beyond the deadline (tests/timing.rkt).
(define (wait-until pred #:secs [secs 5])
  (define deadline (+ (current-inexact-milliseconds) (budget (* secs 1000))))
  (let loop ()
    (cond [(pred) #t]
          [(> (current-inexact-milliseconds) deadline) #f]
          [else (sleep/yield 0.02) (loop)])))

;; Autosave timers of documents an earlier test closed may still be pending (the interval is
;; 200 ms here): let them fire, then start from an empty recovery store.
(define (settle-autosave!)
  (sleep/yield 0.5)
  (for ([s (list-snapshots)]) (delete-snapshot! (snapshot-id s))))

;; ---- 1. new note -> heading and list -> bold -> save -> close -> Quick Open ----------------

(test-case "workflow: ⌘N, type a heading and a list, ⌘B, ⌘S names the file, ⌘W, ⇧⌘O brings it back"
  (close-all!)
  (check-true (start-screen-shown?) "with nothing open, the start screen is up")
  (check-equal? (commands-run (lambda () (press #\n #:cmd #t))) '(new-note))
  (define b (current-buffer))
  (check-regexp-match #rx"^Untitled [0-9]+[.]md$" (send b get-name))
  (check-true (file-exists? (send b get-path)) "New Note made the file in the Library folder")
  (check-false (start-screen-shown?))
  (check-eq? (main-document-view) (send (text-model-document b) current-view) "the window shows the new note")
  (type! "# Client Meeting\n\n- first point\n")
  (check-true (string-suffix? (text b) "- first point\n- ") "Enter continued the bullet list")
  (type! "second point")
  (check-equal? (commands-run (lambda () (press #\b #:cmd #t))) '(toggle-bold))
  (check-equal? (text b) "# Client Meeting\n\n- first point\n- second **point**" "⌘B bolds the word at the caret")
  (check-true (send b is-modified?))
  ;; ⌘S: the note already has a file, so no save panel; its first save offers the heading as its name.
  (define asked #f)
  (parameterize ([confirm-rename-to-heading? (lambda (old new) (set! asked (cons old new)) #t)])
    (check-equal? (commands-run (lambda () (press #\s #:cmd #t))) '(save)))
  (check-equal? asked (cons "Untitled 1.md" "Client Meeting.md") "the rename offer names the heading")
  (define saved (build-path lib "Client Meeting.md"))
  (check-true (file-exists? saved))
  (check-equal? (file->string saved) "# Client Meeting\n\n- first point\n- second **point**")
  (check-false (send b is-modified?))
  (check-equal? (send f get-label) "Client Meeting.md — Rackmac" "the title bar follows the file")
  ;; ⌘W: nothing unsaved, so no question, and the start screen returns.
  (check-equal? (commands-run (lambda () (press #\w #:cmd #t))) '(close-tab))
  (check-equal? (names) '())
  (check-true (start-screen-shown?))
  ;; ⇧⌘O: Quick Open searches the Library by title; Enter opens the highlighted note.
  (run-dialog
   (lambda () (press #\o #:cmd #t #:shift #t))
   (lambda (d)
     (dialog-type! d "client meet")
     (check-equal? (send (lb-of d) get-string 0) "Client Meeting" "ranked by title, not file name")
     (dialog-key! d #\return)))
  (check-equal? (send (current-buffer) get-path) saved)
  (check-equal? (text) "# Client Meeting\n\n- first point\n- second **point**" "text intact after the round trip")
  (check-eq? (send (current-buffer) get-mode) 'markdown-mode))

;; ---- 2. the command palette by shortcut ----------------------------------------------------

(test-case "workflow: ⇧⌘P opens the palette; typing, arrows and Enter run the chosen command"
  (close-all!)
  (press #\n #:cmd #t)
  (define b (current-buffer))
  (type! "alpha beta")
  (press 'home)
  (check-equal? (sel b) '(0 . 0))
  (define ran
    (commands-run
     (lambda ()
       (run-dialog
        (lambda () (press #\p #:cmd #t #:shift #t))
        (lambda (d)
          (dialog-type! d "select al")
          (check-equal? (send (lb-of d) get-string 0) "Select All")
          (check-regexp-match #rx"Select the whole document" (send (footer-of d) get-label) "the help text")
          (check-regexp-match #rx"move.*run.*close" (send (footer-of d) get-label) "the key hint")
          (dialog-key! d 'down) (dialog-key! d 'up)          ; back on the first row
          (dialog-key! d #\return))))))
  (check-equal? ran '(command-palette select-all))
  (check-equal? (sel b) (cons 0 (buffer-length b)) "Select All ran on the document")
  (define item (findf (lambda (it) (eq? (caddr it) 'select-all)) (palette-items)))
  (check-equal? (cadr item) (if (mac?) "⌘A" "Ctrl+A") "the palette's Shortcut column shows the binding"))

;; ---- 3. autosave, lose the document, recover on the next launch ----------------------------

(test-case "workflow: type, autosave writes a backup, the document is lost, recover-on-launch brings it back"
  (close-all!)
  (settle-autosave!)
  (press #\n #:cmd #t)
  (define b (current-buffer))
  (define path (send b get-path))
  (type! "Notes typed and never saved")
  (define t0 (current-inexact-milliseconds))
  (check-true (wait-until (lambda () (buffer-recovery-id b))) "the autosave timer wrote a snapshot")
  ;; the engine's view runs the event loop between keys (see deliver-key!), so a backup may be
  ;; written mid-burst; the one after the last key must follow
  (wait-until (lambda () (equal? (map snapshot-text (list-snapshots)) '("Notes typed and never saved"))))
  (printf "autosave after a keystroke burst: ~a ms (interval 200 ms)\n"
          (inexact->exact (round (- (current-inexact-milliseconds) t0))))
  (check-equal? (length (list-snapshots)) 1)
  (check-equal? (snapshot-text (car (list-snapshots))) "Notes typed and never saved")
  ;; The process state goes away without Save or Don't Save (a crash, kill -9): the snapshot
  ;; stays (recovery.rkt's on-before-close keeps a modified document's backup).
  (kill-buffer! b)
  (check-equal? (names) '())
  (check-equal? (file->string path) "" "the file on disk never got the text")
  (check-equal? (length (list-snapshots)) 1 "the backup survived the loss")
  ;; Relaunch: the recovery question, answered Restore.
  (define offered '())
  (parameterize ([recovery-decide! (lambda (snaps)
                                     (set! offered (map snapshot-name snaps))
                                     (for/list ([s snaps]) (cons (snapshot-id s) 'restore)))])
    (recover-on-launch!))
  (check-equal? offered (list (path->string (file-name-from-path path))))
  (check-equal? (send (current-buffer) get-path) path "restored into the document it came from")
  (check-equal? (text) "Notes typed and never saved")
  (check-true (send (current-buffer) is-modified?) "still unsaved, so Save writes it")
  (press #\s #:cmd #t)
  (check-equal? (file->string path) "Notes typed and never saved")
  (check-equal? (list-snapshots) '() "Save drops the backup"))

;; Don't Save drops the backup (recovery.rkt's on-changes-discarded). The debounced autosave
;; timer started by the last keystroke used to stay pending, fire after the close, find the
;; document still marked modified and write a fresh snapshot -- so the next launch offered back a
;; document the person had chosen not to keep. Found as a stray second snapshot in the recovery
;; workflow above; on-changes-discarded now stops the timer.
(test-case "workflow: type, ⌘W, Don't Save -- no backup may come back after the autosave timer fires"
  (close-all!)
  (settle-autosave!)
  (press #\n #:cmd #t)
  (define b (current-buffer))
  (type! "discarded words")
  (parameterize ([confirm-save-changes (lambda (b) 'discard)])
    (press #\w #:cmd #t))
  (check-equal? (names) '())
  (check-equal? (list-snapshots) '() "Don't Save dropped the backup")
  (sleep/yield 0.5)                            ; the pending autosave (200 ms) has fired by now
  (check-equal? (map snapshot-text (list-snapshots)) '()
                "the discarded document's pending autosave must not write a backup after it was closed"))

;; ---- 4. find and replace all, then one undo -------------------------------------------------

(test-case "workflow: ⌥⌘F opens Find and Replace, Replace All rewrites, ⌘Z undoes it in one step"
  (close-all!)
  (press #\n #:cmd #t)
  (define b (current-buffer))
  (type! "cat dog cat\ncat")
  (check-equal? (commands-run (lambda () (press #\f #:cmd #t #:alt #t))) '(replace))
  (define fb (main-find-bar))
  (check-not-false (memq fb (send f get-children)) "the find bar is in the window")
  (check-true (send fb replace-shown?))
  (send (send fb get-find-field) set-value "cat") (fire (send fb get-find-field) 'text-field)
  (check-equal? (send fb count-text) "3 matches")
  (send (send fb get-replace-field) set-value "bird") (fire (send fb get-replace-field) 'text-field)
  (send fb replace-all!)                       ; the Replace All button's callback
  (check-equal? (text b) "bird dog bird\nbird")
  (press #\z #:cmd #t)
  (check-equal? (text b) "cat dog cat\ncat" "one undo step")
  (press #\z #:cmd #t #:shift #t)
  (check-equal? (text b) "bird dog bird\nbird" "⇧⌘Z redoes it")
  ;; Esc in the find field closes the bar and the editor gets focus back.
  (define field (send fb get-find-field))
  (send field on-subwindow-char field (new key-event% [key-code 'escape]))
  (check-false (memq fb (send f get-children))))

;; ---- 5. a spreadsheet range on the pasteboard pastes as a table ----------------------------

(test-case "workflow: ⌘V with a copied spreadsheet range makes a pipe table; ⌘Z removes it whole"
  (close-all!)
  (press #\n #:cmd #t)
  (define b (current-buffer))
  (type! "Hours\n")
  (define before (send the-clipboard get-clipboard-string 0))
  (dynamic-wind
   void
   (lambda ()
     (send the-clipboard set-clipboard-string "Matter\tHours\nSmith\t12.5\nJones\t3" 0)
     (define html "<html><body><table><tr><td>Matter</td><td>Hours</td></tr><tr><td>Smith</td><td>12.5</td></tr><tr><td>Jones</td><td>3</td></tr></table></body></html>")
     (parameterize ([current-pasteboard-reader
                     (lambda (type) (and (equal? type "public.html") (string->bytes/utf-8 html)))])
       (check-equal? (commands-run (lambda () (press #\v #:cmd #t))) '(paste))))
   (lambda () (send the-clipboard set-clipboard-string (or before "") 0)))
  (check-equal? (text b) "Hours\n\n| Matter | Hours |\n| --- | --- |\n| Smith | 12.5 |\n| Jones | 3 |\n")
  (press #\z #:cmd #t)
  (check-equal? (text b) "Hours\n" "the whole table is one undo step"))

;; ---- 6. a task: make it a checklist, mark it done from the keyboard, the outline follows ----

(test-case "workflow: ⇧⌘L makes a checklist item, ⇧⌘U checks it, the sidebar outline shows the headings"
  (close-all!)
  (press #\n #:cmd #t)
  (define b (current-buffer))
  (type! "# Agenda\n\n## Actions\n\nCall the client")
  (check-equal? (commands-run (lambda () (press #\l #:cmd #t #:shift #t))) '(toggle-checklist))
  (check-equal? (text b) "# Agenda\n\n## Actions\n\n- [ ] Call the client")
  (check-equal? (commands-run (lambda () (press #\u #:cmd #t #:shift #t))) '(mark-done))
  (check-equal? (text b) "# Agenda\n\n## Actions\n\n- [x] Call the client" "the task is done")
  (press #\u #:cmd #t #:shift #t)
  (check-equal? (text b) "# Agenda\n\n## Actions\n\n- [ ] Call the client" "and open again")
  (define outline (send (main-sidebar) get-outline-list))
  (check-equal? (map outline-row-label (send outline all-rows)) '("Agenda" "Actions")
                "the Library sidebar's outline lists the headings typed")
  (check-equal? (map outline-row-level (send outline all-rows)) '(1 2)))

;; ---- 7. tabs: switch by shortcut, close with the unsaved-changes question ------------------

(test-case "workflow: ⌘N twice, ⌘1/⌘2 switch, ⌘W asks about unsaved changes: Cancel keeps, Don't Save closes"
  (close-all!)
  (press #\n #:cmd #t)
  (define one (send (current-buffer) get-name))
  (type! "first note")
  (press #\n #:cmd #t)
  (define two (send (current-buffer) get-name))
  (type! "second note")
  (check-equal? (names) (list one two))
  (check-not-equal? one two)
  (check-equal? (commands-run (lambda () (press #\1 #:cmd #t))) '(go-to-tab-1))
  (check-equal? (send (current-buffer) get-name) one)
  (check-eq? (main-document-view) (send (text-model-document (current-buffer)) current-view) "the window switched with the tab")
  (check-equal? (send (main-tabs) get-selection) 0 "the tab strip follows")
  (press #\2 #:cmd #t)
  (check-equal? (send (current-buffer) get-name) two)
  (check-equal? (send f get-label) (format "• ~a — Rackmac" two) "the title marks it unsaved")
  (define asked '())
  (parameterize ([confirm-save-changes (lambda (b) (set! asked (cons (send b get-name) asked)) 'cancel)])
    (press #\w #:cmd #t))
  (check-equal? asked (list two) "⌘W on a modified note asks")
  (check-equal? (names) (list one two) "Cancel keeps it open")
  (check-equal? (text) "second note")
  (parameterize ([confirm-save-changes (lambda (b) 'discard)])
    (press #\w #:cmd #t))
  (check-equal? (names) (list one) "Don't Save closes it")
  (check-equal? (text) "first note" "the neighbour becomes current")
  (parameterize ([confirm-save-changes (lambda (b) 'save)])
    (press #\w #:cmd #t))
  (check-equal? (names) '())
  (check-equal? (file->string (build-path lib one)) "first note" "Save wrote it on the way out"))

;; ---- 8. the Format toolbar and the two Markdown views --------------------------------------

(test-case "workflow: a mouse drag selects words, the toolbar's Bold button wraps them, ⌥⌘U shows the source"
  (close-all!)
  (press #\n #:cmd #t)
  (define b (current-buffer))
  (type! "Plain words here")
  (drag-select! b 6 11)                        ; across "words"
  (check-equal? (sel b) '(6 . 11) "the drag selected the word")
  (check-not-false (send (main-toolbar) button-for 'toggle-bold) "a note shows the Format tools")
  (toolbar-click! 'toggle-bold)
  (check-equal? (text b) "Plain **words** here")
  (check-equal? (markdown-view b) 'formatted)
  (check-equal? (commands-run (lambda () (press #\u #:cmd #t #:alt #t))) '(toggle-markdown-view))
  (check-equal? (markdown-view b) 'source)
  (check-equal? (text b) "Plain **words** here" "the same text in the Source view")
  (check-equal? (selection-string b) "words" "the selection survives the view switch (the ** are visible now, so positions moved)")
  (press 'end)
  (type! "!")
  (check-equal? (text b) "Plain **words** here!" "typing works in the Source view too")
  (press #\u #:cmd #t #:alt #t)
  (check-equal? (markdown-view b) 'formatted)
  (check-equal? (text b) "Plain **words** here!")
  ;; a drag selection, then typing replaces it
  (drag-select! b 0 5)
  (check-equal? (sel b) '(0 . 5))
  (type! "Bold")
  (check-equal? (text b) "Bold **words** here!"))

;; ---- 9. Record Actions through the menu -----------------------------------------------------

(test-case "workflow: Tools > Start Recording, two shortcuts, Stop Recording keeps exactly those steps"
  (close-all!)
  (press #\n #:cmd #t)
  (define b (current-buffer))
  (type! "todo item")
  (check-not-false (menu-item-for 'start-recording))
  (menu-click! 'start-recording)
  (check-true (recording?))
  (press #\l #:cmd #t #:shift #t)              ; Checklist
  (press #\u #:cmd #t #:shift #t)              ; Mark Done
  (check-equal? (text b) "- [x] todo item")
  (menu-click! 'stop-recording)
  (check-false (recording?))
  (check-equal? (last-recording) '(toggle-checklist mark-done) "the keys' commands, in order, nothing else"))

;; ---- 10. menus carry no key equivalents of their own -----------------------------------------
;; frame.rkt's header: a key never fires twice, because the native menu items have no shortcuts.
;; So an OS keystroke can only reach a command through the focused canvas (see tests/live/).

(test-case "menu items carry no shortcut of their own; the shortcut text is part of the label"
  (define item (menu-item-for 'save))
  (check-not-false item)
  (check-false (send item get-shortcut) "no native key equivalent")
  (check-regexp-match #rx"^Save" (send item get-label))
  (check-regexp-match (regexp (regexp-quote (command-shortcut 'save))) (send item get-label)))

;; ---- 11. #398: key dispatch honors #:when ---------------------------------------------------
;; Toggle Comment is `#:when code-language?`, so its menu item is disabled and the palette dims
;; it in a note; its key binding must not run it there either (input.rkt consults
;; command-enabled? and treats the key as unbound). In a code file it still runs.

(test-case "#398: ⌘/ in a note does not run Toggle Comment, because its #:when says it does not apply"
  (close-all!)
  (press #\n #:cmd #t)
  (define b (current-buffer))
  (type! "a note line")
  (send (menu-for-title "Edit") on-demand)
  (check-false (send (menu-item-for 'toggle-comment) is-enabled?) "the menu item is disabled in a note")
  (check-false (command-enabled? (find-command 'toggle-comment)))
  (define ran (commands-run (lambda () (press #\/ #:cmd #t))))
  (check-equal? ran '() "the key ran nothing")
  (check-equal? (text b) "a note line" "and the note is unchanged (⌘ combos insert no stray characters)"))

;; The same rule for the other code-only Edit items (toolbar-menus audit, 2026-10-11): Duplicate
;; Line (⇧⌘D) and Delete Line (⇧⌘K) are dimmed in a note, so their keys run nothing there.
(test-case "⇧⌘D and ⇧⌘K in a note run nothing: Duplicate Line and Delete Line are code only"
  (close-all!)
  (press #\n #:cmd #t)
  (define b (current-buffer))
  (type! "keep this line")
  (check-false (command-enabled? (find-command 'duplicate-line)))
  (check-false (command-enabled? (find-command 'delete-line)))
  (check-equal? (commands-run (lambda () (press #\d #:cmd #t #:shift #t) (press #\k #:cmd #t #:shift #t))) '())
  (check-equal? (text b) "keep this line"))

;; ---- 12. key events exactly as macOS delivers them --------------------------------------------
;; Recorded by tests/live/ (RACKMAC_KEYLOG, 2026-10-11) from real System Events keystrokes into
;; the live window. With Command held, gui-lib fills the "other" key codes from a keyboard-layout
;; translation that yields ASCII control characters (⌘Z -> other-shift #\u001A), and Option+Cmd
;; makes the key code the Option character (⌥⌘S -> #\ß on a US layout). Before input.rkt
;; normalized these, every ⇧⌘ and ⌥⌘ shortcut was dead in the live window while the synthetic
;; tests (which carry letters in those slots) kept passing: issue #283's "no dispatch".

(define (os-key code #:cmd [cmd? #f] #:shift [shift? #f] #:alt [alt? #f] #:other [other #f])
  (define e (new key-event% [key-code code] [shift-down shift?] [alt-down alt?] [meta-down (and cmd? (mac?))]
                 [control-down (and cmd? (not (mac?)))]))
  (when other (send e set-other-shift-key-code other) (send e set-other-altgr-key-code other))
  (deliver-key! e))

(test-case "real macOS key events (from the live keylog): ⇧⌘Z, ⇧⌘P and ⌥⌘S reach their commands"
  (when (mac?)
    (close-all!)
    (press #\n #:cmd #t)
    (define b (current-buffer))
    (type! "ab")
    (check-equal? (commands-run (lambda () (os-key #\z #:cmd #t #:other #\u001A))) '(undo) "⌘Z as logged")
    (check-equal? (text b) "")
    (check-equal? (commands-run (lambda () (os-key #\z #:cmd #t #:shift #t #:other #\u001A))) '(redo) "⇧⌘Z as logged")
    (check-equal? (text b) "ab")
    (check-equal? (commands-run (lambda () (os-key #\ß #:cmd #t #:alt #t #:other #\u0013))) '(toggle-library)
                  "⌥⌘S as logged (the key code is Option+s's ß)")
    (os-key #\ß #:cmd #t #:alt #t #:other #\u0013)                       ; and back
    ;; ⇧⌘P opens the modal palette: Escape it, and the command is what ran.
    (check-equal? (commands-run (lambda () (run-dialog (lambda () (os-key #\p #:cmd #t #:shift #t #:other #\u0010))
                                                      (lambda (d) (dialog-key! d 'escape)))))
                  '(command-palette) "⇧⌘P as logged")
    (define moved (commands-run (lambda () (os-key (quote left) #:alt #t #:shift #t #:other #\u001C))))
    (unless (engine-view)                         ; the engine's view moves by word itself, no command
      (check-equal? moved '(word-left) "⌥⇧← as logged extends the selection"))
    (check-equal? (sel b) '(0 . 2))))

;; Without Command the other codes are ordinary characters (a real Shift+Tab carries #\tab in
;; other-shift); only Command turns them into control characters. A ⇧⌘[ / ⇧⌘] carries the Ctrl
;; codes of the brackets (#\u001B, #\u001D), per gui-lib's key-translate with the bit Command
;; lands on (tests/live/README.md, finding 1).
(test-case "real macOS key events: Shift+Tab outdents a list item; ⇧⌘[ and ⇧⌘] switch tabs"
  (when (mac?)
    (close-all!)
    (press #\n #:cmd #t)
    (define one (send (current-buffer) get-name))
    (press #\n #:cmd #t)
    (define b (current-buffer))
    (type! "- a\nb")                                                ; Enter continued the list: "- b"
    (check-equal? (text b) "- a\n- b")
    (os-key #\tab #:other #\tab)                                   ; Tab as logged: nests b under a
    (check-equal? (text b) "- a\n  - b" "Tab with other-shift #\\tab still indents")
    (check-equal? (commands-run (lambda () (os-key #\tab #:shift #t #:other #\tab))) '(markdown-outdent)
                  "Shift+Tab as macOS delivers it, through the list-item region")
    (check-equal? (text b) "- a\n- b" "and it outdented")
    (check-equal? (commands-run (lambda () (os-key #\[ #:cmd #t #:shift #t #:other #\u001B))) '(previous-tab) "⇧⌘[")
    (check-equal? (send (current-buffer) get-name) one)
    (check-equal? (commands-run (lambda () (os-key #\] #:cmd #t #:shift #t #:other #\u001D))) '(next-tab) "⇧⌘]")
    (check-eq? (current-buffer) b)))
