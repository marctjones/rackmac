#lang racket/base
;; The real thing: launches the REAL Rackmac (`racket main.rkt`, or a built Rackmac.app) with a
;; throwaway config dir, then drives it with REAL macOS input -- keystrokes and clicks sent
;; through System Events, the clipboard through pbcopy -- and verifies every step by its effect:
;; the file ⌘S wrote, the RACKMAC_KEYLOG lines the app printed ("KEY ..." for every key the
;; editor received, "CMD <name>" for every command that ran), the window title System Events
;; reports, and a region screenshot for a person to look at afterwards. Nothing is asserted
;; from pixels. This is the one layer that covers OS -> window -> canvas (issue #283); every
;; other test delivers key-event%s to the canvas directly.
;;
;; OPT-IN ONLY. It takes over the keyboard and mouse for about a minute, so it never runs from
;; `raco test`: without RACKMAC_LIVE=1 the `test` submodule prints one line and returns.
;;
;;     RACKMAC_LIVE=1 racket tests/live/live-driver.rkt            # the checkout's main.rkt
;;     RACKMAC_LIVE=1 RACKMAC_LIVE_APP=dist/Rackmac.app racket tests/live/live-driver.rkt
;;
;; Safety rules, all enforced here (tests/live/README.md explains each):
;;   1. Before EVERY keystroke or click, the frontmost process must be the Rackmac this run
;;      launched (by pid). Anything else aborts the whole run at once: no key is ever typed
;;      into another app.
;;   2. The only process this touches is the one it launched; it is killed by pid on exit,
;;      including on failure and Ctrl-C.
;;   3. Throwaway RACKMAC_HOME and temp files only; the clipboard's text is put back.
;;   4. The run announces itself, counts down 5 seconds before the first input, and is short.
;;   5. Missing Accessibility permission is detected and explained, never worked around.
(require racket/system racket/port racket/file racket/string racket/list racket/runtime-path racket/os)
(provide run-live!)

(define-runtime-path checkout "../..")
(define (checkout-path . parts) (apply build-path (simplify-path checkout) parts))

;; ---- small utilities --------------------------------------------------------------------------

(define (now-ms) (current-inexact-milliseconds))
(define (say fmt . args) (apply printf fmt args) (newline) (flush-output))

;; Polls `pred` every 50 ms for up to `secs`; the first true value, or #f.
(define (wait-until pred #:secs [secs 10])
  (define deadline (+ (now-ms) (* 1000 secs)))
  (let loop ()
    (define v (pred))
    (cond [v v]
          [(> (now-ms) deadline) #f]
          [else (sleep 0.05) (loop)])))

;; Runs a program, returns (values exit-code stdout stderr).
(define (run exe . args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define code
    (parameterize ([current-output-port out] [current-error-port err] [current-input-port (open-input-string "")])
      (apply system*/exit-code exe args)))
  (values code (string-trim (get-output-string out)) (string-trim (get-output-string err))))

;; ---- osascript / System Events -------------------------------------------------------------

(define osascript "/usr/bin/osascript")

;; Did an osascript failure mean "this host app has no Accessibility permission"?
(define (assistive-access-error? err)
  (regexp-match? #rx"assistive access|[(]1002[)]|-1719|-25211|not allowed to send keystrokes" err))

(struct exn:live exn:fail (kind) #:transparent)   ; kind: 'abort 'accessibility 'osascript

;; Each string is one `-e` line of the same script.
(define (apple . lines)
  (define-values (code out err) (apply run osascript (append* (for/list ([l lines]) (list "-e" l)))))
  (cond [(zero? code) out]
        [(assistive-access-error? err) (raise (exn:live err (current-continuation-marks) 'accessibility))]
        [else (raise (exn:live (format "osascript failed: ~a\n  script: ~a" err (string-join lines " / "))
                               (current-continuation-marks) 'osascript))]))

(define (frontmost-pid)
  (define s (with-handlers ([exn:live? (lambda (e) "")])
              (apple "tell application \"System Events\" to get unix id of first process whose frontmost is true")))
  (string->number s))

(define (frontmost-name)
  (with-handlers ([exn:live? (lambda (e) "?")])
    (apple "tell application \"System Events\" to get name of first process whose frontmost is true")))

(define (process-clause pid) (format "(first process whose unix id is ~a)" pid))

(define (app-process-exists? pid)
  (equal? "true"
          (with-handlers ([exn:live? (lambda (e) "false")])
            (apple (format "tell application \"System Events\" to exists ~a" (process-clause pid))))))

(define (activate! pid)
  (apple (format "tell application \"System Events\" to set frontmost of ~a to true" (process-clause pid))))

(define (window-count pid)
  (string->number
   (with-handlers ([exn:live? (lambda (e) "0")])
     (apple (format "tell application \"System Events\" to tell ~a to count windows" (process-clause pid))))))

(define (window-title pid [n 1])
  (with-handlers ([exn:live? (lambda (e) #f)])
    (apple (format "tell application \"System Events\" to tell ~a to get name of window ~a" (process-clause pid) n))))

(define (window-titles pid)
  (with-handlers ([exn:live? (lambda (e) '())])
    (define s (apple (format "tell application \"System Events\" to tell ~a to get name of every window" (process-clause pid))))
    (map string-trim (string-split s ","))))

;; (list x y w h) of window 1, in screen points.
(define (window-frame pid)
  (define s (apple (format "tell application \"System Events\" to tell ~a to get {position, size} of window 1" (process-clause pid))))
  (map (lambda (t) (string->number (string-trim t))) (string-split s ",")))

;; A dialog% with a parent (the palette, Settings, Save changes?) is a sheet of the main
;; window on macOS: not in `every window`, but under `sheet 1 of window 1`.
(define (sheet-count pid)
  (string->number
   (with-handlers ([exn:live? (lambda (e) "0")])
     (apple (format "tell application \"System Events\" to tell ~a to count sheets of window 1" (process-clause pid))))))
(define (sheet-buttons pid)
  (with-handlers ([exn:live? (lambda (e) '())])
    (map string-trim (string-split (apple (format "tell application \"System Events\" to tell ~a to get name of every button of sheet 1 of window 1" (process-clause pid))) ","))))
(define (click-sheet-button! pid label)
  (ensure-front! pid)
  (apple (format "tell application \"System Events\" to tell ~a to click button ~s of sheet 1 of window 1" (process-clause pid) label)))
;; A modal is up: a sheet on the main window (Settings, Save changes?) or a second top-level
;; window (the palette places itself, so it is a window of its own: "Command Palette").
(define (modal-up? pid) (or (positive? (sheet-count pid)) (>= (window-count pid) 2)))

;; Anything modal left open by a failed step must not swallow the next scenario's keys.
(define (dismiss-sheets! pid)
  (let loop ([n 0])
    (when (and (< n 3) (modal-up? pid))
      (key! pid 'escape)
      (sleep 0.4)
      (when (positive? (sheet-count pid))
        (with-handlers ([exn:live? void]) (click-sheet-button! pid "Close"))
        (sleep 0.4))
      (loop (add1 n)))))

(define (menu-item-names pid menu)
  (define s (apple (format "tell application \"System Events\" to tell ~a to get name of every menu item of menu ~s of menu bar 1"
                           (process-clause pid) menu)))
  (map string-trim (string-split s ",")))

;; ---- the guarded input primitives ----------------------------------------------------------
;; Every one of these re-checks the frontmost process first (rule 1). One retry: a window of
;; ours may have just opened or closed, so activate once and look again; still wrong -> abort.

(define (abort! fmt . args) (raise (exn:live (apply format fmt args) (current-continuation-marks) 'abort)))

(define (ensure-front! pid)
  (define front (frontmost-pid))
  (unless (eqv? front pid)
    (with-handlers ([exn:live? void]) (activate! pid))
    (sleep 0.3)
    (define again (frontmost-pid))
    (unless (eqv? again pid)
      (abort! "ABORT: the frontmost app is ~s (pid ~a), not the Rackmac this run launched (pid ~a). No input was sent."
              (frontmost-name) again pid))))

(define (mods->applescript mods)
  (if (null? mods) ""
      (format " using {~a}" (string-join (for/list ([m mods]) (format "~a down" m)) ", "))))

;; `text` is typed as a string: letters, digits, punctuation (no AppleScript quotes inside).
(define (keystroke! pid text [mods '()])
  (ensure-front! pid)
  (apple (format "tell application \"System Events\" to keystroke ~s~a" text (mods->applescript mods))))

(define key-codes (hash 'return 36 'escape 53 'tab 48 'left 123 'right 124 'down 125 'up 126 'home 115 'end 119))
(define (key! pid name [mods '()])
  (ensure-front! pid)
  (apple (format "tell application \"System Events\" to key code ~a~a" (hash-ref key-codes name) (mods->applescript mods))))

(define (click-at! pid x y)
  (ensure-front! pid)
  (apple (format "tell application \"System Events\" to click at {~a, ~a}" x y)))

(define (click-menu! pid menu item-name)
  (ensure-front! pid)
  (apple (format "tell application \"System Events\" to tell ~a to click menu item ~s of menu ~s of menu bar 1"
                 (process-clause pid) item-name menu)))

(define (click-button! pid window-title label)
  (ensure-front! pid)
  (apple (format "tell application \"System Events\" to tell ~a to click button ~s of window ~s"
                 (process-clause pid) label window-title)))

;; ---- the clipboard, saved and restored (text flavor only) ----------------------------------

(define (pbpaste) (let-values ([(c out err) (run "/usr/bin/pbpaste")]) (and (zero? c) out)))
(define (pbcopy! s)
  (define-values (sp out in err) (subprocess #f #f #f "/usr/bin/pbcopy"))
  (write-string s in) (close-output-port in)
  (subprocess-wait sp) (close-input-port out) (close-input-port err))

;; ---- the app under test ----------------------------------------------------------------------

(define racket-exe (or (find-executable-path "racket") (error 'live "no racket on PATH")))

;; The keylog is the app's stderr, written to a file so it survives the app and can be polled.
(struct app (sp pid log-path home) #:transparent)

(define (keylog a) (if (file-exists? (app-log-path a)) (file->string (app-log-path a)) ""))
(define (commands-ran a) (map cadr (regexp-match* #px"(?m:^CMD (\\S+)$)" (keylog a) #:match-select values)))
(define (keys-received a)          ; key-down events only: a release is logged too, as code=release
  (length (regexp-match* #px"(?m:^KEY code=(?!release))" (keylog a))))
(define (ran? a name) (and (member (symbol->string name) (commands-ran a)) #t))
(define (wait-for-command a name #:secs [secs 6] #:after [after 0])
  (wait-until (lambda () (> (count (lambda (c) (equal? c (symbol->string name))) (commands-ran a)) after)) #:secs secs))

;; A throwaway RACKMAC_HOME, pre-seeded (the same preferences-file shape rackmac/store.rkt
;; writes) with one Library folder so ⌘N makes a note without asking, and no autosave so the
;; recovery store stays empty. `note` is the document opened on the command line: a real path,
;; so ⌘S never needs the save panel.
(define (make-home!)
  (define home (make-temporary-file "rackmac-live-home~a" 'directory))
  (define lib (build-path home "Notes"))
  (make-directory* lib)
  (with-output-to-file (build-path home "settings.rktd")
    (lambda () (write `((library-folders (,(path->string lib))) (show-library #t) (autosave-interval #f)))))
  (values home lib))

(define (launch! home note)
  (define log-path (build-path home "keylog.txt"))
  (define log (open-output-file log-path #:exists 'truncate))
  (define envs (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! envs #"RACKMAC_HOME" (path->bytes home))
  (environment-variables-set! envs #"RACKMAC_KEYLOG" #"1")
  (environment-variables-set! envs #"RACKMAC_NO_FRONT" #f)     ; it MUST take focus: that is the point
  (environment-variables-set! envs #"RACKMAC_SMOKE" #f)
  (define bundle (getenv "RACKMAC_LIVE_APP"))
  (define-values (sp out in err)
    (parameterize ([current-environment-variables envs])
      (if bundle
          (subprocess #f #f log (build-path bundle "Contents" "MacOS" "Rackmac") (path->string note))
          (subprocess #f #f log racket-exe (path->string (checkout-path "main.rkt")) (path->string note)))))
  (close-output-port in)
  (thread (lambda () (copy-port out (open-output-nowhere))))   ; drain stdout
  (app sp (subprocess-pid sp) log-path home))

(define (kill-app! a)
  (when (and a (eq? (subprocess-status (app-sp a)) 'running))
    (subprocess-kill (app-sp a) #t)
    (subprocess-wait (app-sp a))))

;; ---- results -------------------------------------------------------------------------------

(define results '())   ; (list name status note), newest first
(define (record! name status note) (set! results (cons (list name status note) results)) (say "  [~a] ~a~a" status name (if (string=? note "") "" (string-append " -- " note))))
(define (pass! name [note ""]) (record! name 'PASS note))
(define (fail! name note) (record! name 'FAIL note))
(define (skip! name note) (record! name 'SKIP note))
(define (check! name ok? [note ""]) (if ok? (pass! name note) (fail! name (if (string=? note "") "see above" note))))

;; A scenario that throws (an osascript failure, a timeout) records a FAIL and the run goes on;
;; an abort or a missing permission stops everything.
(define current-pid #f)
(define (scenario name thunk)
  (with-handlers ([(lambda (e) (and (exn:live? e) (memq (exn:live-kind e) '(abort accessibility)))) raise]
                  [exn:fail? (lambda (e) (fail! name (exn-message e)))])
    (thunk))
  (when current-pid (dismiss-sheets! current-pid)))

(define (screenshot! a dir name)
  (with-handlers ([exn:fail? (lambda (e) (say "  (screenshot skipped: ~a)" (exn-message e)))])
    (define fr (window-frame (app-pid a)))
    (define file (build-path dir (string-append name ".png")))
    (run "/usr/sbin/screencapture" "-x" "-R" (format "~a,~a,~a,~a" (first fr) (second fr) (third fr) (fourth fr))
         (path->string file))
    (say "  screenshot: ~a" file)))

;; ---- the run -------------------------------------------------------------------------------

(define (host-app-names)
  ;; The .app bundles up this process's parent chain: the one to allow under Accessibility.
  (let loop ([pid (getpid)] [seen '()] [n 0])
    (define-values (c out err) (run "/bin/ps" "-o" "ppid=,comm=" "-p" (number->string pid)))
    (define m (regexp-match #px"^\\s*(\\d+)\\s+(.*)$" out))
    (cond
      [(or (not m) (> n 12)) (reverse seen)]
      [else
       (define comm (caddr m))
       (define appm (regexp-match #rx"/([^/]+)[.]app/" comm))
       (loop (string->number (cadr m)) (if (and appm (not (member (cadr appm) seen))) (cons (cadr appm) seen) seen) (add1 n))])))

(define (accessibility-instructions)
  (define hosts (host-app-names))
  (string-append
   "\nSystem Events refused to send keystrokes: this process has no Accessibility permission.\n"
   "Nothing was typed. To allow it (a person must do this; the driver never changes security settings):\n"
   "  System Settings > Privacy & Security > Accessibility > enable "
   (if (null? hosts) "the terminal app running this command" (string-join (map (lambda (h) (format "\"~a\"" h)) hosts) " (or its parent) "))
   "\n  then run again. Everything that needs no input (launch, window, title, keylog, screenshot) still ran above.\n"))

(define (run-live!)
  (define out-dir (let ([d (or (getenv "RACKMAC_LIVE_OUT") (path->string (make-temporary-file "rackmac-live-out~a" 'directory)))])
                    (make-directory* d) d))
  (define-values (home lib) (make-home!))
  (define note (build-path lib "live.md"))
  (display-to-file "" note)
  (define clipboard-before (pbpaste))
  (define a #f)
  (define started (now-ms))
  (define accessibility-failed? #f)
  (say "==================================================================================")
  (say "Rackmac live test: this will LAUNCH the real app and TAKE OVER the keyboard and mouse")
  (say "for about 60 seconds. Do not type or click until it says it is done. Press Ctrl-C to abort.")
  (say "Config: ~a   Output: ~a" home out-dir)
  (say "==================================================================================")
  (dynamic-wind
   void
   (lambda ()
     (with-handlers ([exn:break? (lambda (e) (say "\nInterrupted: quitting the app.") (void))]
                     [(lambda (e) (and (exn:live? e) (eq? (exn:live-kind e) 'accessibility)))
                      (lambda (e) (set! accessibility-failed? #t) (say "~a" (accessibility-instructions)))]
                     [(lambda (e) (and (exn:live? e) (eq? (exn:live-kind e) 'abort)))
                      (lambda (e) (say "\n~a" (exn-message e)) (fail! "safety: frontmost app" (exn-message e)))])
       ;; -- launch, no input yet --------------------------------------------------------------
       (set! a (launch! home note))
       (set! current-pid (app-pid a))
       (say "Launched pid ~a (~a) with ~a" (app-pid a) (if (getenv "RACKMAC_LIVE_APP") "Rackmac.app" "racket main.rkt") note)
       (define t0 (now-ms))
       (define up? (wait-until (lambda () (and (app-process-exists? (app-pid a)) (positive? (window-count (app-pid a))))) #:secs 40))
       (check! "launch: a window appears" up? (format "~a ms" (round (- (now-ms) t0))))
       (unless up? (abort! "the app never showed a window; stderr so far:\n~a" (keylog a)))
       (define title (wait-until (lambda () (let ([t (window-title (app-pid a))]) (and t (regexp-match? #rx"live[.]md" t) t))) #:secs 10))
       (check! "launch: the title names the document" (and title #t) (or title (format "title was ~s" (window-title (app-pid a)))))
       (say "Countdown: hands off the keyboard in 5...")
       (for ([i (in-range 5 0 -1)]) (say "  ~a" i) (sleep 1))
       (activate! (app-pid a))
       (define front (wait-until (lambda () (eqv? (frontmost-pid) (app-pid a))) #:secs 5))
       (check! "focus: Rackmac is frontmost after activate" front (format "frontmost is ~s" (frontmost-name)))
       (unless front (abort! "could not bring Rackmac to the front (~s is frontmost); not sending any input" (frontmost-name)))
       (screenshot! a out-dir "01-launched")

       ;; -- 1. typing reaches the editor; ⌘S writes it ------------------------------------------
       (scenario "type text, ⌘S writes the file"
         (lambda ()
           (define keys-before (keys-received a))
           (keystroke! (app-pid a) "Hello from the OS")
           (define got (wait-until (lambda () (>= (- (keys-received a) keys-before) 17)) #:secs 5))
           (check! "keys: the editor logged each keystroke (OS -> window -> canvas)" got
                   (format "~a KEY lines" (- (keys-received a) keys-before)))
           (keystroke! (app-pid a) "s" '(command))
           (define saved (wait-until (lambda () (regexp-match? #rx"Hello from the OS" (file->string note))) #:secs 5))
           (check! "⌘S saved the typed text to disk" saved (format "file: ~s" (file->string note)))
           (check! "⌘S ran the Save command (CMD save in the keylog)" (wait-for-command a 'save))))

       ;; -- 2. select a word, ⌘B --------------------------------------------------------------
       (scenario "⌥⇧← selects the word, ⌘B makes it bold"
         (lambda ()
           (key! (app-pid a) 'left '(option shift))        ; Word Left + Shift extends the selection
           (keystroke! (app-pid a) "b" '(command))
           (define ok (wait-for-command a 'toggle-bold))
           (keystroke! (app-pid a) "s" '(command))
           (define bold (wait-until (lambda () (regexp-match? #rx"[*][*]OS[*][*]" (file->string note))) #:secs 5))
           (check! "⌘B toggled bold on the selected word (file has **OS**)" (and ok bold) (format "file: ~s" (file->string note)))))

       ;; -- 3. ⌘Z / ⇧⌘Z -----------------------------------------------------------------------
       (scenario "⌘Z undoes, ⇧⌘Z redoes"
         (lambda ()
           (keystroke! (app-pid a) "z" '(command))
           (define undone (wait-for-command a 'undo))
           (keystroke! (app-pid a) "s" '(command))
           (define plain (wait-until (lambda () (not (regexp-match? #rx"[*][*]" (file->string note)))) #:secs 5))
           (check! "⌘Z removed the bold (file saved without **)" (and undone plain) (format "file: ~s" (file->string note)))
           (keystroke! (app-pid a) "z" '(command shift))
           (define redone (wait-for-command a 'redo))
           (keystroke! (app-pid a) "s" '(command))
           (define bold (wait-until (lambda () (regexp-match? #rx"[*][*]OS[*][*]" (file->string note))) #:secs 5))
           (check! "⇧⌘Z brought it back (file saved with **)" (and redone bold) (format "file: ~s" (file->string note)))))

       ;; -- 4. the palette ---------------------------------------------------------------------
       (scenario "⇧⌘P opens the palette; typing and Return run a command"
         (lambda ()
           ;; "CMD command-palette" is only logged once the modal palette closes (after-command),
           ;; so the open is told by the second window, the pick by the command it ran.
           (keystroke! (app-pid a) "p" '(command shift))
           (define dialog (wait-until (lambda () (modal-up? (app-pid a))) #:secs 5))
           (check! "⇧⌘P opened the palette (a Command Palette window is up)"
                   (and dialog (member "Command Palette" (window-titles (app-pid a))) #t)
                   (format "windows: ~a" (window-titles (app-pid a))))
           (screenshot! a out-dir "02-palette")
           (keystroke! (app-pid a) "zoom in")
           (sleep 0.3)
           (key! (app-pid a) 'return)
           (define ran (wait-for-command a 'zoom-in))
           (check! "the palette ran the chosen command (Zoom In)" (and ran (ran? a 'command-palette)))
           (unless ran (key! (app-pid a) 'escape))))

       ;; -- 5. ⌘F ------------------------------------------------------------------------------
       (scenario "⌘F opens Find, Escape closes it"
         (lambda ()
           (keystroke! (app-pid a) "f" '(command))
           (check! "⌘F ran Find" (wait-for-command a 'find))
           (screenshot! a out-dir "03-find")
           (key! (app-pid a) 'escape)
           (sleep 0.3)))

       ;; -- 6. ⌘N / ⌘W -------------------------------------------------------------------------
       (scenario "⌘N opens a new note tab, ⌘W closes it"
         (lambda ()
           (keystroke! (app-pid a) "n" '(command))
           (define made (wait-for-command a 'new-note))
           (define titled (wait-until (lambda () (let ([t (window-title (app-pid a))]) (and t (regexp-match? #rx"Untitled" t) t))) #:secs 5))
           (check! "⌘N made a new note (title shows Untitled N.md)" (and made titled) (format "title: ~s" (window-title (app-pid a))))
           (keystroke! (app-pid a) "w" '(command))
           (define closed (wait-for-command a 'close-tab))
           (define back (wait-until (lambda () (let ([t (window-title (app-pid a))]) (and t (regexp-match? #rx"live[.]md" t) t))) #:secs 5))
           (check! "⌘W closed it (title back to live.md)" (and closed back) (format "title: ~s" (window-title (app-pid a))))))

       ;; -- 7. a menu item by click -------------------------------------------------------------
       (scenario "clicking View > Zoom Out in the menu bar runs it"
         (lambda ()
           (define names (menu-item-names (app-pid a) "View"))
           (define item (findf (lambda (n) (regexp-match? #rx"^Zoom Out" n)) names))
           (check! "the View menu lists Zoom Out" (and item #t) (format "items: ~a" names))
           (when item
             (click-menu! (app-pid a) "View" item)
             (check! "the menu click ran Zoom Out" (wait-for-command a 'zoom-out)))))

       ;; -- 8. ⌘, settings ----------------------------------------------------------------------
       ;; The dialog is drawn by Rally, whose buttons are not native views and have no accessibility
       ;; bridge on macOS yet (rally#13), so the script closes it with Escape rather than clicking Close.
       (scenario "⌘, opens Settings; Escape closes it"
         (lambda ()
           (keystroke! (app-pid a) "," '(command))
           (define dlg (wait-until (lambda () (positive? (sheet-count (app-pid a)))) #:secs 5))
           (check! "⌘, opened the Settings dialog (a sheet)" (and dlg #t))
           (screenshot! a out-dir "04-settings")
           (when dlg
             (key! (app-pid a) 'escape)
             (check! "Escape dismissed it (and the command is logged once it closed)"
                     (and (wait-until (lambda () (zero? (sheet-count (app-pid a)))) #:secs 5)
                          (wait-for-command a 'open-settings #:secs 2))))))

       ;; -- 9. the Library sidebar -------------------------------------------------------------
       (scenario "the Library sidebar"
         (lambda ()
           (keystroke! (app-pid a) "s" '(command option))
           (check! "⌥⌘S toggled the Library" (wait-for-command a 'toggle-library))
           (keystroke! (app-pid a) "s" '(command option))
           (wait-for-command a 'toggle-library #:after 1)
           ;; Showing the Library moves keyboard focus to its filter field (library/sidebar.rkt):
           ;; from there ⌘-keys still dispatch (its on-subwindow-char), but plain keys and arrows
           ;; go to the field -- run 4 lost End/⌘↓/⌥→ exactly here. Escape hands focus back.
           (key! (app-pid a) 'escape)
           (sleep 0.3)
           (skip! "click a Library item" "the sidebar lists are painted canvases with no accessibility rows to target; a blind click at coordinates cannot be verified")))

       ;; -- 10. a drag selection ---------------------------------------------------------------
       (skip! "mouse drag selection, then typing replaces it"
              "System Events has no mouse drag (only `click at`); needs cliclick or a CGEvent helper, neither installed. Covered in-process by tests/workflow-test.rkt")

       ;; -- 10b. navigation keys: which of them the editor receives at all --------------------
       ;; Runs 3 and 4 (2026-10-11): after ⌥⌘S showed the Library, End, ⌘→, ⌘↓ and ⌥→ produced
       ;; no KEY line while ⌘-letters still did -- focus was in the sidebar's filter field (see
       ;; the Escape above). The probe stays: it also proves Escape gave the document focus back.
       (scenario "navigation keys reach the editor (focus back from the sidebar)"
         (lambda ()
           (define (probe label thunk name)
             (define before (count (lambda (c) (equal? c (symbol->string name))) (commands-ran a)))
             (thunk)
             (check! (format "~a ran ~a" label name) (wait-for-command a name #:secs 2 #:after before)))
           (probe "End" (lambda () (key! (app-pid a) 'end)) 'line-end)
           (probe "⌘→" (lambda () (key! (app-pid a) 'right '(command))) 'line-end)
           (probe "⌘↓" (lambda () (key! (app-pid a) 'down '(command))) 'doc-end)
           (probe "⌥→" (lambda () (key! (app-pid a) 'right '(option))) 'word-right)))

       ;; -- 11. paste from the real pasteboard -------------------------------------------------
       (scenario "⌘V pastes what pbcopy put on the system clipboard"
         (lambda ()
           (key! (app-pid a) 'end)                           ; Line End: the caret, not the selection
           (pbcopy! " PASTED-FROM-PBCOPY")
           (keystroke! (app-pid a) "v" '(command))
           (define pasted (wait-for-command a 'paste))
           (keystroke! (app-pid a) "s" '(command))
           (define on-disk (wait-until (lambda () (regexp-match? #rx"PASTED-FROM-PBCOPY" (file->string note))) #:secs 5))
           (check! "⌘V pasted the system clipboard (file has the text)" (and pasted on-disk) (format "file: ~s" (file->string note)))))

       (screenshot! a out-dir "05-end")))
   (lambda ()
     ;; Cleanup, on every path: the app we launched (and only that), and the clipboard text.
     (kill-app! a)
     (when clipboard-before (pbcopy! clipboard-before))
     (say "----------------------------------------------------------------------------------")
     (say "Rackmac live test done in ~a s; the app (pid ~a) was quit and your clipboard text restored."
          (round (/ (- (now-ms) started) 1000)) (and a (app-pid a)))
     (when a (say "Keylog: ~a" (app-log-path a)))
     (for ([r (reverse results)]) (say "  ~a  ~a~a" (second r) (first r) (if (string=? (third r) "") "" (string-append "  -- " (third r)))))
     (define fails (count (lambda (r) (eq? (second r) 'FAIL)) results))
     (say "~a passed, ~a failed, ~a skipped~a"
          (count (lambda (r) (eq? (second r) 'PASS)) results) fails
          (count (lambda (r) (eq? (second r) 'SKIP)) results)
          (if accessibility-failed? " -- STOPPED: no Accessibility permission (see above)" ""))
     (exit (cond [accessibility-failed? 3] [(positive? fails) 1] [else 0])))))

(module+ main
  (unless (equal? (system-type 'os) 'macosx) (error 'live "macOS only"))
  (unless (getenv "RACKMAC_LIVE")
    (say "tests/live: refusing to run without RACKMAC_LIVE=1 (it takes over the keyboard and mouse).")
    (exit 2))
  (run-live!))

;; `raco test tests` recurses into this directory: stay inert unless explicitly asked.
(module+ test
  (if (getenv "RACKMAC_LIVE")
      (run-live!)
      (printf "tests/live/live-driver.rkt: skipped (set RACKMAC_LIVE=1 to drive the real app with real input)\n")))
