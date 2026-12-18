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
;; Other extensions (the Play command of #122) exclude their own commands with
;; `exclude-from-recording!`.
;;
;; Limitations: typing is not recorded (a recording is commands only). A command that declares
;; what it asks for (Set Matter) is recorded with its answers; one that still opens a prompt from
;; its body (Go to Line, Set Language, Find, until ARGS-SWEEP) is recorded by name and asks again on
;; replay. Commands an init file or extension runs while recording are recorded like any other.
(require "command.rkt" "hook.rkt" "owner.rkt" "editor.rkt")
(provide recording? recording-steps last-recording
         step-command step-values step-extends-selection? replay-step!
         exclude-from-recording! excluded-from-recording?)

(define excluded
  (make-hasheq (map (lambda (n) (cons n #t))
                    '(start-recording stop-recording command-palette show-cheat-sheet undo redo))))

(define (exclude-from-recording! name)
  (define was (hash-ref excluded name #f))
  (hash-set! excluded name #t)
  (register-undo! 'record-exclusion (lambda () (unless was (hash-remove! excluded name)))))

(define (excluded-from-recording? name) (hash-ref excluded name #f))

(define (step-extends-selection? s) (and (pair? s) (eq? (car s) 'extend-selection)))
(define (step-base s) (if (step-extends-selection? s) (cadr s) s))
(define (step-command s) (let ([b (step-base s)]) (if (symbol? b) b (cadr b))))
(define (step-values s) (let ([b (step-base s)]) (if (symbol? b) '() (cddr b))))

(define (replay-step! s)
  (parameterize ([extending-selection? (step-extends-selection? s)])
    (apply run-command (step-command s) (step-values s))))

;; The recording in progress: its steps, newest first. A fresh box per recording, so a step
;; that commits after Stop (a command that stopped the recording itself) cannot land in it.
(define session #f)
(define last-steps '())

(define (recording?) (and session #t))
(define (recording-steps) (if session (reverse (unbox session)) '()))
(define (last-recording) last-steps)

(define ((recorder this) name asked)
  (and (not (excluded-from-recording? name))
       (let* ([base (if (null? asked) name (list* 'run name asked))]
              [step (if (extending-selection?) (list 'extend-selection base) base)])
         (lambda ()
           (when (eq? session this)
             (set-box! this (cons step (unbox this)))
             (run-hook 'recording-changed))))))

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
     (set-command-recorder! (recorder this))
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
     (set-command-recorder! #f)
     ;; An empty recording (Stop right after Start) keeps the previous one.
     (cond [(null? steps) (message "Nothing was recorded")]
           [else (set! last-steps steps)
                 (message "Recorded ~a command~a" (length steps) (if (= (length steps) 1) "" "s"))])
     (run-hook 'recording-changed)]))
