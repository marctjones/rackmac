#lang racket/base
;; How a run of Rackmac begins, and how it is started again (docs/REDESIGN.md §3.7). In safe mode only Rackmac's own parts are loaded, and none that
;; the person approved or chose. It is entered with --safe, with the command Restart in Safe Mode, or by itself after a start that did not
;; finish: a part that stops the window from opening leaves no other way back.
(require racket/contract/base racket/file
         (only-in "../rally/rally/main.rkt" action ask-choice call-after call-soon keep-settings!
                  quit-application! signal-peek window-close! window?)
         (only-in "../rally/rally/documents.rkt" document-close! document-set-ids document-set-leave! document-set-ref)
         (only-in "../rally/rally/platform/paths.rkt" app-dirs-cache app-dirs-config app-dirs-data)
         "../rackmac-kernel/main.rkt" (only-in "workspace.rkt" finish-typing! show-latest!) "files.rkt" "late.rkt" "menus.rkt" "parts.rkt" (only-in "program.rkt" application-folder program-and-arguments) "recovery.rkt" "session.rkt" "settings.rkt" "start.rkt" "stop.rkt" (only-in "trouble.rkt") (only-in "version-commands.rkt") "versions.rkt" "window.rkt")
(provide restart-in-safe-mode restart-normally
         (contract-out
          ;; On the interface thread, as everything that sets a signal. Gives what is to be asked about the person's parts.
          [start! (-> #:safe? boolean? (listof question?))]
          [started! (-> window? void?)]                   ; the window is open
          [ended! (-> void?)]))                           ; the application has ended: starts it again when that was asked

;; There while a start goes on, so one that finds it knows that the last did not finish.
(define (mark) (build-path (app-dirs-data (folders)) "starting"))
(define (finished!) (delete-directory/files (mark) #:must-exist? #f))
(define unfinished? #f)

(define (start! #:safe? asked?)
  (set! unfinished? (file-exists? (mark)))
  (make-parent-directory* (mark))
  (call-with-output-file (mark) void #:exists 'truncate)
  (define dirs (folders))
  (keep-settings! application-name)
  (define questions
    (start-parts! #:file (build-path (app-dirs-config dirs) "kernel.rktd") #:kept-in (build-path (app-dirs-cache dirs) "parts")
                  #:person (parts-in (parts-folder)) #:never (list* (app-dirs-config dirs) (app-dirs-data dirs) (cond [(application-folder) => list] [else '()]))     ; its compiled files run as Rackmac's own code
                  #:safe? (or asked? unfinished?)))
  (load-settings!)
  (discard-old-copies!)
  (thin-out-versions!)
  (restore-session!)
  questions)

(define settled 2000)   ; ms after the window opened: what a part draws has been drawn by then
;; What reads the formats that the last run used is loaded now, so that the first file of one opens as fast as the next.
(define (used-file) (build-path (app-dirs-cache (folders)) "used.rktd"))
(define (used-before)
  (define names (with-handlers ([exn:fail? (lambda (_) '())]) (file->value (used-file))))
  (if (and (list? names) (andmap string? names)) names '()))
(define (keep-used!)
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: what was used is not kept: ~a" (exn-message e)))])
    (make-parent-directory* (used-file))
    (write-to-file (late-used) (used-file) #:exists 'truncate/replace)))
(define (started! window)
  (void (call-after settled (lambda () (finished!) (void (load-late-soon! (used-before))))))
  (when unfinished?
    (ask-choice window "Rackmac is in safe mode." '("OK") void #:default 0
                #:detail "The last start did not finish, so your own parts are off for now. Tools > Parts shows them, and Help > Restart Normally turns them on again."))
  (void))

;; ---- starting again ---------------------------------------------------------------------------------

(define next-run #f)    ; the arguments of the run to start when this one has ended, or #f

;; As when the window is closed, but that what is asked about unsaved work is asked before anything is given up.
(define (restart! . arguments)
  (define window (open-shell!))
  (for ([view (in-list (signal-peek (document-set-ids files)))]) (finish-typing! view))
  (show-latest!)
  (document-set-leave! files
                       (lambda ()
                         (end-session! window)
                         (for ([id (in-list (signal-peek (document-set-ids files)))]) (document-close! (document-set-ref files id)))
                         (set! next-run arguments)
                         (window-close! window)
                         (quit-application!))))

(define (ended!)
  (finished!)
  (keep-used!)
  (finish-keeping!)      ; what was saved as it closed
  (drop-copies-from-before!)
  (when next-run
    (define (given port) (and (file-stream-port? port) port))
    (define-values (_program out in errors)
      (apply subprocess (given (current-output-port)) (given (current-input-port)) (given (current-error-port)) (append (program-and-arguments) next-run)))
    (when out (close-input-port out))
    (when in (close-output-port in))
    (when errors (close-input-port errors))))

(define-command (restart-in-safe-mode)
  #:title "Restart in &Safe Mode" #:help "Starts Rackmac again with only its own parts, to find out whether one of yours is the trouble." #:repeatable? #f
  #:applies (lambda (_ctx) (not (safe-mode?)))
  (call-soon (lambda () (restart! "--safe"))))
(define-command (restart-normally)
  #:title "Restart &Normally" #:help "Leaves safe mode: starts Rackmac again with your own parts." #:repeatable? #f
  #:applies (lambda (_ctx) (safe-mode?))
  (call-soon (lambda () (restart!))))
(void (register! 'menu 'tools (menu-title "&Tools" 80)))
;; In the menu that no part arranges, and not through the command, so that it is there whatever a part broke.
(add-way-out! (lambda ()
                (if (safe-mode?)
                    (action 'restart "Restart &Normally" #:run (lambda () (restart!)))
                    (action 'restart "Restart in &Safe Mode" #:run (lambda () (restart! "--safe"))))))
