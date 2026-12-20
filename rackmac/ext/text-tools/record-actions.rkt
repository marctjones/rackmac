#lang racket/base
;; Record Actions (#121, E7.M2): Tools > Start Recording and Stop Recording capture the
;; commands a person runs, from the keyboard, a menu, the toolbar or the palette, as a list
;; of command names. Recording is by command, not by key, so a recording still does the same
;; thing after its keys are rebound. Playing (#122), saving as a named command (#123) and the
;; Record/Stop/Play buttons (#124) build on what this module exports.
;;
;; A recording is a list of steps, oldest first. A step is `read`/`write`-able, so #123 can
;; store it in a settings file:
;;   'name                           run the command `name`
;;   (list 'run 'name v ...)          run it with the values it asked for (docs/COMMAND-ARGS-DESIGN.md §6):
;;                                    strings, symbols, numbers, #t; the selection is never stored
;;   (list 'extend-selection step)    either of those with Shift held: a motion that extends the selection
;;   (list 'key "Tab")                a command a region's key ran (docs/REGION-KEYMAP-DESIGN.md §7): the
;;                                    key, resolved again at the caret when replayed, so Tab in a list
;;                                    replayed elsewhere does what Tab does there (a table's next cell,
;;                                    an indent), as before regions. The only steps kept by key.
;; To replay one step (#122): (replay-step! s). It asks for nothing and re-reads the selection.
;;
;; What is not recorded, and why:
;; - Start and Stop Recording themselves.
;; - The Command Palette and Keyboard Shortcuts dialogs: the command picked in them is
;;   recorded instead, so a replay runs it without opening the dialog.
;; - Undo and Redo. Typed text is not a command and is not recorded, so on replay Undo would
;;   undo whatever edit happens to be last, not the one it undid while recording. The cost:
;;   a command undone while recording stays in the recording.
;; - Commands that another command runs (Markdown Enter runs Newline): replaying the outer
;;   command runs them again.
;; - Commands that fail: replaying them would fail too.
;; - Repeat: the command it runs is recorded instead, with its values, as the palette's pick is.
;; Other extensions (the Play command of #122) exclude their own commands with
;; `exclude-from-recording!`.
;;
;; Limitations: typing is not recorded (a recording is commands only). A command that declares
;; what it asks for (Set Matter) is recorded with its answers; one that still opens a prompt from
;; its body (Go to Line, Set Language, Find, until ARGS-SWEEP) is recorded by name and asks again on
;; replay. Commands an init file or extension runs while recording are recorded like any other.
;;
;; Repeat (Edit > Repeat; F4, and Cmd-Y on the Mac; Windows keeps Ctrl-Y for Redo) runs again
;; the last command that changed the document, among those Record Actions would record, with
;; the values it was given, as a step: it asks nothing and re-reads the selection. So:
;; - "Changed the document": the document current when the command started has a new
;;   edit-version when it returns. Motions, Save, a tab switch, a setting, a comment or a matter
;;   do not move it, so they are never the step: Bold, then Shift-Option-Right, then Repeat is Bold.
;; - "Would record": the outermost command that is not excluded below. The command picked in the
;;   palette or the Keyboard Shortcuts list is the step, never the dialog; a command another
;;   command runs is not; one that is cancelled or fails keeps nothing. Undo, Redo and Repeat are
;;   excluded, so they are never the step: Repeat's own run makes the command it ran the step again,
;;   with the document it changed.
;; - Repeat applies until that document has another edit: typing (not a command, and never
;;   repeated), Undo, a paste with the mouse. In another document it still applies while that
;;   one is unchanged. It is also off while the step's command is gone (its extension unloaded)
;;   or does not apply now (its own #:when); its body then says why and changes nothing.
;; Limits: a command an extension excludes with exclude-from-recording! is never repeated, but the
;; commands it runs are, as for recording. A Play command (#122, not built) that is excluded and
;; replays its steps from its body leaves as the step its last step that changed the document.
;;
;; How: the recorder below is installed once, when this module loads, and removed only when its extension unloads;
;; recording is `session` alone. command.rkt asks it about every top-level command it does not
;; decline, and runs its commit only when that command returns normally (the step goes to the
;; recording, if one is on, and is kept for Repeat if the document moved).
(require racket/class "../../command.rkt" "../../hook.rkt" "../../owner.rkt" "../../editor.rkt" "../../document-view.rkt"
         (only-in "../../keymap.rkt" parse-key key->string)
         (only-in "../../buffer.rkt" region-key call-with-region-key))
(provide recording? recording-steps last-recording
         step-command step-values step-extends-selection? replay-step!
         exclude-from-recording! excluded-from-recording?
         repeat-step steps-recorder)

(define excluded
  (make-hasheq (map (lambda (n) (cons n #t))
                    '(start-recording stop-recording command-palette show-cheat-sheet undo redo repeat))))

(define (exclude-from-recording! name)
  (define was (hash-ref excluded name #f))
  (hash-set! excluded name #t)
  (register-undo! 'record-exclusion (lambda () (unless was (hash-remove! excluded name)))))

(define (excluded-from-recording? name) (hash-ref excluded name #f))

(define (step-extends-selection? s) (and (pair? s) (eq? (car s) 'extend-selection)))
(define (step-base s) (if (step-extends-selection? s) (cadr s) s))
(define (key-step? s) (and (pair? s) (eq? (car s) 'key)))
;; A key step's command is the one its key runs now, in the current tab: #f when none.
(define (step-command s)
  (cond
    [(key-step? s) (key-step-command s)]
    [else (let ([b (step-base s)]) (if (symbol? b) b (cadr b)))]))
(define (step-values s) (let ([b (step-base s)]) (if (or (symbol? b) (key-step? b)) '() (cddr b))))

(define (key-step-command s)
  (and (document-now)
       (let ([b (current-buffer)] [k (with-handlers ([exn:fail? (lambda (e) #f)]) (parse-key (cadr s)))])
         (and k (object-method-arity-includes? b 'key-binding 1)
              (let-values ([(name region?) (send b key-binding k)]) name)))))

;; The key as a person reads it (⇥ on the Mac, Tab elsewhere).
(define (key-step-label s)
  (with-handlers ([exn:fail? (lambda (e) (cadr s))]) (key->string (parse-key (cadr s)))))

;; A key step runs, by name, the command its key runs here, kept again as the key (region-key) so the
;; next Repeat resolves it again too; one whose key runs nothing here says so.
(define (replay-step! s)
  (cond
    [(key-step? s)
     (define name (key-step-command s))
     (if name
         (call-with-region-key (cons (cadr s) name) (lambda () (run-command name)))
         (message "~a does nothing here" (key-step-label s)))]
    [else
     (parameterize ([extending-selection? (step-extends-selection? s)])
       (apply run-command (step-command s) (step-values s)))]))

;; The recording in progress: its steps, newest first. A fresh box per recording, so a step
;; that commits after Stop (a command that stopped the recording itself) cannot land in it.
(define session #f)
(define last-steps '())

(define (recording?) (and session #t))
(define (recording-steps) (if session (reverse (unbox session)) '()))
(define (last-recording) last-steps)

;; Repeat's step: a step, the document it changed (held weakly, so a closed tab is not kept) and
;; that document's edit-version just after. #f before any.
(struct repeat-mark (step doc version))
(define kept #f)
(define (repeat-step) (and kept (repeat-mark-step kept)))

;; The current document, if one is open; #f otherwise (every document has edit-version: document.rkt's
;; document<%>). With no document open,
;; current-buffer would make the hidden placeholder, so it is not called. (Not no-document-open?: it
;; lists every shown tab, about 0.7 µs with 20 tabs, on every command; this stops at the first.)
(define (document-now)
  (and (for/or ([b (in-list (all-buffers))]) (send b is-shown?))
       (let ([d (buffer-document (current-buffer))])
         (and (object? d) d))))

(define (steps-recorder name asked)
  (and (not (excluded-from-recording? name))
       (let*-values ([(base) (if (null? asked) name (list* 'run name asked))]
                     [(step) (cond
                               [(and (region-key) (eq? (cdr (region-key)) name) (null? asked) (not (extending-selection?)))
                                (list 'key (car (region-key)))]
                               [(extending-selection?) (list 'extend-selection base)]
                               [else base])]
                     [(this) session]
                     ;; a failure here is reported, never raised into the command about to run
                     [(d v) (with-handlers ([exn:fail? (lambda (e) (report-error! 'repeat e) (values #f #f))])
                              (let ([d (document-now)]) (values d (and d (send d edit-version)))))])
         (lambda ()
           (when (and this (eq? session this))
             (set-box! this (cons step (unbox this)))
             (run-hook 'recording-changed))
           ;; d answered edit-version just before the body, so it is not guarded again (BUDGET: under 1 µs)
           (when d
             (define now (send d edit-version))
             (unless (eqv? now v)
               (set! kept (repeat-mark step (make-weak-box d) now))))))))
(set-command-recorder! steps-recorder)
;; The slot is single (fast-path rule 8): as an extension, unloading takes the recorder out again.
(register-undo! 'recorder (lambda () (set-command-recorder! #f)))

;; #f when Repeat applies now, else why not, for its message.
(define (repeat-refusal)
  (define m kept)
  (define d (and m (weak-box-value (repeat-mark-doc m))))
  (define c (and m (let ([name (step-command (repeat-mark-step m))]) (and name (find-command name)))))
  (cond
    [(not m) "Nothing to repeat yet"]
    [(and (key-step? (repeat-mark-step m)) (not c)) (format "~a does nothing here" (key-step-label (repeat-mark-step m)))]
    ;; a document that is gone (its tab closed and collected) had no other edit
    [(and d (not (eqv? (send d edit-version) (repeat-mark-version m))))
     "Nothing to repeat: the document changed after the last command"]
    [(not c) "Nothing to repeat: the last command is no longer available"]
    [(not (command-enabled? c)) (format "~a does not apply here" (command-title c))]
    [else #f]))

(define-command (repeat)
  #:icon "run-all"
  #:aliases ("do again" "again" "repeat last action")
  #:help "Run the last command that changed the document again, with the same choices."
  #:title "Repeat" #:menu "Edit" #:menu-order 12
  #:keys ("F4") #:keys/mac ("Mod-y")
  #:when (lambda () (not (repeat-refusal)))
  (define why (repeat-refusal))
  (if why (message "~a" why) (replay-step! (repeat-mark-step kept))))

(define-command (start-recording)
  #:icon "history"   ; the drawn set has no record/stop glyphs yet (#124 adds buttons)
  #:aliases ("record actions" "record macro" "start macro")
  #:help "Remember the commands you run from now on, to repeat them later."
  #:title "Start Recording" #:menu "Tools" #:menu-order 40 #:category "Tools"
  #:when (lambda () (not (recording?)))
  (cond
    [(recording?) (message "Already recording")]
    [else
     (define this (box '()))
     (set! session this)
     (message "Recording: run the commands to repeat, then choose Stop Recording")
     (run-hook 'recording-changed)]))

(define-command (stop-recording)
  #:icon "close"
  #:aliases ("stop macro" "end recording" "finish recording")
  #:help "Stop remembering commands and keep what was recorded."
  #:title "Stop Recording" #:menu "Tools" #:menu-order 41 #:category "Tools"
  #:when recording?
  (cond
    [(not (recording?)) (message "Not recording")]
    [else
     (define steps (recording-steps))
     (set! session #f)
     ;; An empty recording (Stop right after Start) keeps the previous one.
     (cond [(null? steps) (message "Nothing was recorded")]
           [else (set! last-steps steps)
                 (message "Recorded ~a command~a" (length steps) (if (= (length steps) 1) "" "s"))])
     (run-hook 'recording-changed)]))

;; The hooks this module runs, in the table extensions read (hardening item 2: a feature's hooks are its own).
(require (only-in "../../hook-names.rkt" declare-hook!))
(declare-hook! 'recording-changed '() "Record Actions started or stopped" #:public? #f)
