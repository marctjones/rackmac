#lang racket/base
;; What runs a program that is open (rackmac #904). Run is for Racket: the text in the window runs as a block of a note does, apart from Rackmac and without reach to
;; files or the network, and what it prints shows in a window as it comes. Run in Terminal is for Racket and Python: the saved file runs in the system's terminal, with the person's
;; own rights. Both ask before they run a text for the first time, and a yes to one is no yes to the other.
(require racket/contract/base racket/file racket/path racket/string
         (only-in "../rally/rally/main.rkt" button call-soon column computed open-window row signal signal-map signal-peek signal-ref signal-set! text window-close!
                  window-closed? window?)
         (only-in "../rally/rally/editor.rkt" editor-state-length rope->string text-document text-style text-view text-view-position-rect text-view-scroll-to!)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (only-in "code-question.rkt" ask-to-run) (only-in "code-runner.rkt" line-in-output clean-output code-runner language-name program-in-terminal) (only-in "entries.rkt" menu-item) (only-in "files.rkt" bytes-to-save show-view!)
         (only-in "folders.rkt" all-notes-folders) (only-in "code-language.rkt" language-of) "look.rkt" (only-in "menus.rkt") "stop.rkt" (only-in "terminal.rkt" run-in-terminal!) "window.rkt" "workspace.rkt" (only-in "../rackmac-elements/owners.rkt" while-attached!))
(provide run-program run-program-in-terminal (contract-out [output-window (-> (or/c #f window?))]))

(define here (in-kind 'code))
;; "racket" or "python", as the runner calls them, or #f.
(define (language-here ctx)
  (define record (context-record ctx))
  (define language (and (context-view ctx) record (eq? (document-record-kind record) 'code) (language-of record)))
  (and (memq language '(racket python)) (symbol->string language)))
(define (tell! words) (change-workspace! (message-change (make-message words #:level 'warning))))
(define (name-in record) (let ([source (document-record-source record)]) (if (path? source) (path->string (file-name-from-path source)) "This program")))

(define-command (run-program)
  #:title "&Run" #:repeatable? #f #:applies (lambda (ctx) (equal? (language-here ctx) "racket")) #:scope here
  #:help "Runs this Racket program and shows what it prints while it runs. Stop ends it. Rackmac asks before it runs a program for the first time. The program cannot reach your files or the network; for one that has to, choose Run in Terminal."
  (let ([code (string->immutable-string (rope->string (document-text (context-value ctx))))] [name (name-in (context-record ctx))] [view (context-view ctx)])
    (when (string=? "" (string-trim code)) (raise-user-error "There is nothing to run."))
    (call-soon
     (lambda ()
       (ask-to-run 'apart "racket" code #:where "its tab"
                   #:means (string-append "It runs apart from Rackmac. It cannot read or change your files, not even those beside it, use the network or start other programs. "
                                          "What it prints is shown in a window.")
                   (lambda () (show-run! name code view)))))))

(define-command (run-program-in-terminal)
  #:title "Run in &Terminal" #:repeatable? #f #:applies (lambda (ctx) (and (language-here ctx) #t)) #:scope here
  #:help "Runs this program in your computer\u2019s terminal, as it was last saved. Rackmac asks before it runs a program for the first time. The program can do whatever you can: read and change your files and use the network."
  (let* ([record (context-record ctx)] [language (language-here ctx)] [path (document-record-source record)])
    (define its (bytes-to-save record))
    (define (as-shown?) (and (path? path) (file-exists? path) (equal? (file->bytes path) its)))
    (unless (as-shown?) (raise-user-error "Save the program first. The terminal runs the saved file."))
    (call-soon
     (lambda ()
       (ask-to-run 'terminal language (bytes->string/utf-8 its #\uFFFD) #:where "its tab"
                   #:means "It runs with all your rights: it can read, change and delete your files and use the network. Run it only if you know what it does or trust who wrote it."
                   (lambda ()
                     (define-values (program arguments) (program-in-terminal language))
                     (cond
                       ;; what was allowed is what runs, also when the answer took a while
                       [(not (as-shown?)) (tell! "The program was not run, since its file was changed meanwhile.")]
                       [(not program) (tell! (format "~a was not found on this computer." (language-name language)))]
                       [else
                        (with-handlers ([exn:fail? (lambda (e) (tell! (format "The program was not run: ~a" (exn-message e))))])
                          (run-in-terminal! program (append arguments (list path)) (path-only path)))])))))))

(void (register! 'menu-item 'run-program (menu-item 'run-program 'format 5 10) #:scope here)
      (register! 'menu-item 'run-program-in-terminal (menu-item 'run-program-in-terminal 'format 5 20) #:scope here)
      (register! 'key-binding (key-chord "Mod+Enter") (invocation-template 'run-program '()) #:scope here))

;; ---- what it prints ---------------------------------------------------------------------------------

(define shown #f)
(define stop-shown void)      ; ends the program whose output that window shows, and does nothing when it has ended
(also-stops! (lambda () (stop-shown)) #:by-escape? #f)
(define (output-window) (and shown (not (window-closed? shown)) shown))
;; To the line in the program, which the person may have changed since, or closed.
(define (go-to! view line)
  (when (view-of (signal-peek workspace-signal) view)
    (show-view! view)
    (void (open-shell!))
    (call-soon (lambda () (void (run-from-window! view 'go-to-line line))))))
;; One at a time: running again closes the window of the run before, which ends that. view: where the program is.
(define (show-run! name code view)
  (when (output-window) (window-close! shown))
  (define ended (signal #f))                      ; #f while it runs, then in words how it ended
  (define printed (signal (text-document "")))
  (define wrong-at (signal #f))                   ; the line that an error is at, when the program has ended
  (define output (text-view printed #:grow 1 #:name "What it printed" #:read-only? #t #:font (text-style #:family 'code)))
  ;; The end stays in view as more comes, until the person scrolls away from it. What is selected stays selected.
  (define (show! its)
    (define before (editor-state-length (signal-peek printed)))
    (define at-end? (or (zero? before) (text-view-position-rect output before)))
    (signal-set! printed (text-document its))
    (when at-end? (text-view-scroll-to! output (string-length its))))
  (define (as-shown words) (clean-output words #:lines 20000 #:characters 1000000))
  (define stop
    ((code-runner) "racket" code #:private (all-notes-folders)
                   #:on-output (lambda (words) (define its (as-shown words)) (call-soon (lambda () (show! its))))
                   #:on-end (lambda (words why)
                              (define its (as-shown words))
                              (call-soon (lambda ()
                                           (show! its)
                                           (signal-set! wrong-at (line-in-output its))
                                           (signal-set! ended (or why (if (string=? its "") "Ended. Nothing was printed." "Ended."))))))))
  (define page
    (column #:align 'stretch
            output
            (row #:padding 12 #:gap 8 #:align 'center
                 (text (computed (lambda () (or (signal-ref ended) "Running\u2026"))) #:live 'polite #:grow 1)
                 (button (computed (lambda () (format "Go to Line ~a" (or (signal-ref wrong-at) "")))) #:visible? (signal-map (lambda (n) (and n #t)) wrong-at)
                         #:action (lambda () (let ([n (signal-peek wrong-at)]) (when n (go-to! view n)))))
                 (button "Stop" #:enabled? (signal-map not ended) #:action (lambda () (stop)))
                 (button "Close" #:action (lambda () (window-close! shown))))))
  (while-attached! page (lambda () (lambda () (stop))))       ; with the window the program ends too
  (set! stop-shown stop)
  (set! shown (open-window (hear-stop! page) #:title (string-append "Output of " name) #:width 680 #:height 420 #:min-width 360 #:min-height 200
                           #:menu-bar? #f #:follow-appearance window-theme #:owner (open-shell!))))
