#lang racket/base
;; What the shell's tests share: Rackmac started without a window, on Rally's headless host; a person who answers what is asked; and
;; parts that provide a service badly. isolated.rkt comes first.
(require "isolated.rkt" rackunit compiler/find-exe racket/file racket/list racket/path racket/port racket/runtime-path racket/treelist
         (only-in "../../rally/rally/main.rkt" keep-settings! screens signal-peek)
         (only-in "../../rally/rally/documents.rkt" document-set-close! document-set-ids document-set-ref document-unsaved)
         (only-in "../../rally/rally/test.rkt" current-choice-answer current-file-choice run-host-step!)
         (only-in "../../rally/rally/editor.rkt" sel-range-head selection-main)
         (only-in "../../rally/rally/platform/files.rkt" current-files-backend)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-text rope->string)
         "../files.rkt" (only-in "../program.rkt" packaged-racket) "../settings.rkt" "../start.rkt" (only-in "../terminal.rkt" run-in-terminal-with!) "../workspace.rkt"
         ;; what main.rkt requires, so that every part finds what it adds to
         (only-in "../host.rkt") (only-in "../assistant.rkt") (only-in "../claude-code.rkt") (only-in "../copied.rkt") (only-in "../launch.rkt") (only-in "../own-command.rkt") (only-in "../parts-window.rkt") (only-in "../shortcuts.rkt")
         (only-in "../settings-window.rkt") (only-in "../what-does-this.rkt") (only-in "../command-group.rkt") (only-in "../window.rkt"))
(provide person test-temp-dir folder file put! until turns answering choosing asked
         hold! let-go! refusing type! text-in line-in unsaved? file-of close-all! open-views messages copies
         part-folder load-approved! with-provider start-shell! run-until-ready)

;; ---- Rackmac ----------------------------------------------------------------------------------------

;; Once in a process, since the kernel has one home.
(define (start-shell! #:safe? [safe? #f])
  (void (screens))   ; starts the headless host: until then what other threads tell the window waits
  (keep-settings! application-name)
  (void (start-parts! #:file (build-path person "kernel.rktd") #:kept-in (build-path person "kept") #:safe? safe?))
  (load-settings!)
  ;; A command runs on another thread, with the stand-in for the system that was there when the kernel loaded (isolated.rkt).
  (define seen #f)
  (define probe
    (register! 'command 'which-system
               (make-command 'which-system (lambda (_ctx) (set! seen (current-files-backend))) #:title "Which" #:help "Says what stands for the system.")))
  (run! #f 'which-system)
  (unregister! probe)
  (unless (and seen (eq? seen (current-files-backend))) (error "a command would reach the real system: see isolated.rkt")))

;; The name of the button that refuses, in a window of refusal.rkt's: on a Mac the question's words are part of it.
(define (refusing shown) (regexp (string-append "^" (regexp-quote shown) "([.]|$)")))

;; ---- the person's files -----------------------------------------------------------------------------

(define folder (make-temporary-directory "notes-~a"))
(define (file name) (build-path folder name))
;; Writes a file as another program would. Gives its path.
(define (put! name content)
  (call-with-output-file (file name) #:exists 'truncate
    (lambda (out) (write-bytes (if (string? content) (string->bytes/utf-8 content) content) out)))
  (file name))

;; ---- the person -------------------------------------------------------------------------------------

(define (turns [n 12]) (for ([_ (in-range n)]) (run-host-step!)))
;; Turns the loop until ok? gives something, which it returns. The minute is for a machine that hangs, not a limit on speed.
(define (until what ok?)
  (define end (+ (current-inexact-monotonic-milliseconds) 60000))
  (let loop ()
    (run-host-step! #:timeout 0.01)
    (cond [(ok?)]
          [(> (current-inexact-monotonic-milliseconds) end) (fail (format "waited in vain for ~a" what))]
          [else (loop)])))

(define asked '())   ; what was asked since the last `answering` began, the newest first
;; Every question in body is answered with the button of this name.
(define-syntax-rule (answering answer body ...) (call-answering answer (lambda () body ...)))
(define (call-answering answer thunk)
  (set! asked '())
  (parameterize ([current-choice-answer (lambda (message buttons) (set! asked (cons message asked)) (index-of buttons answer))])
    (begin0 (thunk) (turns))))
;; No test opens a terminal on the person's screen. One that is about it puts a stand-in of its own.
(run-in-terminal-with! (lambda _ (error "a test asked for the system's terminal")))
;; path: a path, or #f for Cancel.
(define-syntax-rule (choosing path body ...)
  (parameterize ([current-file-choice (lambda _ (and path (list (path->string path))))]) (begin0 (let () body ...) (turns))))

;; A command that holds the kernel's loop from hold! until let-go!.
(define-values (began let-go) (values (make-semaphore) (make-semaphore)))
(define-command (hold) #:title "Hold" #:help "Waits to be let go." (begin (semaphore-post began) (void (sync/timeout 20 let-go))))
(define (hold! view)
  (void (run-command-evt 'hold (make-context (current-workspace) #:view view)))
  (sync began))
(define (let-go!) (semaphore-post let-go))

;; ---- the open documents -----------------------------------------------------------------------------

(define (file-of view) (document-set-ref files view))
(define (open-views) (signal-peek (document-set-ids files)))
(define (unsaved? view) (signal-peek (document-unsaved (file-of view))))
(define (text-in view) (rope->string (document-text (document-record-value (view-record (current-workspace) view)))))
;; The line that the caret is in, from 1.
(define (line-in view)
  (define at (sel-range-head (selection-main (view-state-selection (view-of (current-workspace) view)))))
  (add1 (for/sum ([c (in-string (substring (text-in view) 0 at))]) (if (char=? c #\newline) 1 0))))
(define (type! view s [at 0]) (check-equal? (run! view 'edit-text (list (list at at s))) 'done))
(define (close-all!) (for ([view (in-list (open-views))]) (answering "Don\u2019t Save" (document-set-close! files view))))
(define (messages) (for/list ([m (in-treelist (workspace-messages (current-workspace)))]) (message-text m)))

;; What the recovery copies on the disk hold.
(define (copies)
  (if (directory-exists? person)
      (for/list ([p (in-list (find-files (lambda (p) (regexp-match? #rx"^copy[.]" (path->string (file-name-from-path p)))) person))]) (file->string p))
      '()))

;; ---- another run of Rackmac ---------------------------------------------------------------------------

;; Starts child/run.rkt for the person whose folder this is, waits until it says it is ready, kills it, and gives what it said.
;; The two minutes are for a machine that hangs, not a limit on speed. A packaged application's own program takes files and no arguments, so these go in a variable.
(define-runtime-path run.rkt "child/run.rkt")
(define (run-until-ready whose . arguments)
  (define variables (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! variables #"RACKMAC_TEST_PERSON" (path->bytes whose))
  (environment-variables-set! variables #"RACKMAC_TEST_RUN" (string->bytes/utf-8 (format "~s" arguments)))
  (define-values (child out in _errors)
    (parameterize ([current-environment-variables variables] [current-subprocess-custodian-mode 'kill])
      (apply subprocess #f #f (current-error-port) (append (or (packaged-racket) (list (find-exe))) (list run.rkt)))))
  (define said (sync/timeout 120 (read-line-evt out)))
  (subprocess-kill child #t)
  (sync child)
  (close-input-port out)
  (close-output-port in)
  (unless (string? said) (error 'run-until-ready "~a: ~a" arguments (if said "it ended before it was ready" "it was not ready in two minutes")))
  (read (open-input-string said)))

;; ---- parts ------------------------------------------------------------------------------------------

;; A part's folder: what else its manifest says, and the forms of its one module.
(define (part-folder id fields . forms)
  (define at (build-path test-temp-dir "parts" (symbol->string id)))
  (make-directory* at)
  (with-output-to-file (build-path at "part.rktd") #:exists 'truncate (lambda () (write `(part 1 (id ,id) ,@fields))))
  (with-output-to-file (build-path at "main.rkt") #:exists 'truncate
    (lambda () (write-string "#lang rackmac/part\n") (for ([f (in-list forms)]) (writeln f))))
  at)
;; Loads the part, allowed all it asks for. The code of one that never ends is ended soon.
(define (load-approved! at #:callback-ms [callback-ms 400])
  (define-values (manifest hash) (read-part-manifest at))
  (define asks (append (for/list ([p (in-list (part-manifest-provides manifest))]) (list 'provide (second p))) (part-manifest-needs manifest)))
  (load-part! at #:limits (limits (* 64 1024 1024) callback-ms 400 5000) #:approval (make-approval hash (part-manifest-id manifest) asks)))

;; Runs thunk while a part of the person's provides the service: operations is what provide-service! is given after its name.
(define (with-provider service id operations thunk #:before [before '()] #:needs [needs '()])
  (define p
    (load-approved! (apply part-folder id `((provides (service ,service)) (needs ,@needs))
                           `(,@before (provide start) (define (start grants) (provide-service! ',service ,@operations))))))
  (define choice (string->symbol (format "services.~a" service)))
  (dynamic-wind
   (lambda () (set-setting! choice id))
   thunk
   (lambda () (reset-settings! (list choice)) (end-part! p))))
