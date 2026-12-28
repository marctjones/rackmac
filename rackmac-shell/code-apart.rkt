#lang racket/base
;; Running a piece of code apart from Rackmac, for whoever shows it, such as a note with a block of code (rackmac #770). What is run may come from anybody, so nothing here happens by itself:
;; run-code-apart asks before it runs a text that the person has not allowed yet, and the text that is shown, allowed and run is one string.
(require (only-in "../rally/rally/main.rkt" call-soon signal signal-peek signal-ref signal-set!)
         "../rackmac-kernel/main.rkt" (only-in "code-approvals.rkt" forget-allowed-code!) (only-in "code-question.rkt" ask-to-run) "code-runner.rkt" (only-in "folders.rkt" all-notes-folders) "workspace.rkt")
(provide run-code-apart stop-code-block forget-allowed-code)

(define running (signal #f))      ; what stops the code that runs, or #f. One at a time
(define (tell! words #:level [level 'warning]) (change-workspace! (message-change (make-message words #:level level))))

;; then: the command that is run in the view when the code has ended, if it ran. It is given `data`, what the code printed, without what a text could hide or steer with, and why it ended
;; early, or #f. data: what that command knows the code by.
(define-command (run-code-apart [language string-type] [code string-type] [then symbol-type] [data value-type])
  #:title "Run Code Apart" #:help "Runs a code where it cannot reach your files or the network, after asking, and hands on what it prints." #:repeatable? #f
  (let ([view (context-view ctx)] [code (string->immutable-string code)])
    (unless (member language code-languages) (raise-argument-error 'run-code-apart "a language that can be run" language))
    (when (signal-peek running) (raise-user-error "Other code is still running. Choose Stop Code first."))
    (define (start!)
      (cond
        [(signal-peek running) (tell! "Other code is still running.")]
        [else
         (signal-set! running void)
         (define stop ((code-runner) language code #:private (all-notes-folders)
                       #:on-end (lambda (printed why)
                                  (call-soon (lambda ()
                                               (signal-set! running #f)
                                               (void (apply run-from-window! view then data (clean-output printed) (if why (list why) '())))
                                               (when why (tell! why)))))))
         (when (signal-peek running) (signal-set! running stop))
         (tell! #:level 'info (format "The ~a code is running." (language-name language)))]))
    (call-soon
     (lambda ()
       (ask-to-run 'apart language code #:where "the note"
                   #:means (string-append "It runs apart from Rackmac. It cannot read or change your files, use the network or start other programs. "
                                          "What it prints goes into the note.")
                   start!)))
    (void)))

(define-command (stop-code-block)
  #:title "Stop C&ode" #:help "Ends the code from a note that is running." #:repeatable? #f #:applies (lambda (_ctx) (and (signal-ref running) #t))
  (call-soon (lambda () (let ([stop (signal-peek running)]) (when stop (stop))))))
(define-command (forget-allowed-code)
  #:title "Ask Again Before Running Code" #:help "Forgets which code in your notes you allowed to run, so that Rackmac asks for each again." #:repeatable? #f
  (call-soon (lambda () (forget-allowed-code!) (tell! #:level 'info "Rackmac asks again before it runs code from a note."))))
