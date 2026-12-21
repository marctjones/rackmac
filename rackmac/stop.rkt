#lang racket/base
;; Stop (A3, #615; Emacs's C-g, done properly). A command that runs past `stop-after-ms` gets a small Stop
;; window. The window has its own event loop (eventspace): the main window's is the one the command holds up, so a
;; key pressed there would wait behind it. Stop, Escape or Mod-. there breaks the command's thread
;; (command.rkt's request-stop!), and the document the command started in goes back to how it was before it ran:
;; an edit group left open is dropped, and what it committed is undone, step by step (the steps stay redoable).
;; The window closes by itself when the command ends.
(require racket/class racket/gui/base
         "command.rkt" "editor.rkt" "hook.rkt" "platform.rkt"
         (only-in "document-view.rkt" buffer-document))
(provide stop-after-ms stop-window-shown?)

(define stop-after-ms 1000)
(define (set-stop-after-ms! ms) (set! stop-after-ms ms))
(module+ for-tests (provide set-stop-after-ms!))   ; a test waits 100 ms, not a second

;; The mark of the document the outermost run started in: (vector run document mark), or #f. before-command runs
;; for a nested command too; only the first one in a run (the outermost, before its body) takes the mark.
(define mark #f)
(add-hook! 'before-command
           (lambda (name)
             (define run (running-command-run))
             (unless (and mark run (eq? (vector-ref mark 0) run))
               (define doc (with-handlers ([exn:fail? (lambda (e) #f)]) (buffer-document (current-buffer))))
               (set! mark (and run doc (object? doc) (object-method-arity-includes? doc 'edit-mark 0)
                               (vector run doc (send doc edit-mark)))))))
(add-hook! 'command-stopped
           (lambda (name)
             (define m mark)       ; the stopped run's: command.rkt runs this hook once that run has unwound
             (set! mark #f)
             (define back? (and m (send (vector-ref m 1) roll-back-to! (vector-ref m 2))))
             (define c (find-command name))
             (message "Stopped ~a~a" (if c (command-title c) name)
                      (cond [(not m) "."]
                            [back? "; the document is as it was before it ran."]
                            [else "; some of its edits could not be undone (Edit > Undo may take more)."]))))

;; ---- the Stop window ----------------------------------------------------------------------------------------
(define stop-space #f)
(define stop-frame #f)
(define shown-for #f)          ; the running vector's name it is shown for
(define (stop-window-shown?) (and stop-frame (send stop-frame is-shown?) #t))

(define stop-frame%
  (class frame%
    (super-new)
    (define/override (on-subwindow-char r e)
      (define code (send e get-key-code))
      (cond [(or (eq? code 'escape)
                 (and (eqv? code #\.) (if (mac?) (send e get-meta-down) (send e get-control-down))))
             (request-stop!) #t]
            [else (super on-subwindow-char r e)]))))

(define (show-stop-window! name)
  (unless stop-space (set! stop-space (make-eventspace)))
  (parameterize ([current-eventspace stop-space])
    (queue-callback
     (lambda ()
       (unless stop-frame
         (set! stop-frame (new stop-frame% [label "Rackmac"] [style '(float no-resize-border)]))
         (define p (new vertical-panel% [parent stop-frame] [border 12] [spacing 8] [alignment '(center center)]))
         (new message% [parent p] [label "A command is taking a while."] [auto-resize #t])
         (new button% [parent p] [label "Stop"] [style '(border)] [callback (lambda (b e) (request-stop!))]))
       (send stop-frame set-label (format "Stop ~a" name))
       (send stop-frame center 'both)
       (send stop-frame show #t)))))

(define (hide-stop-window!)
  (when stop-space
    (parameterize ([current-eventspace stop-space])
      (queue-callback (lambda () (when stop-frame (send stop-frame show #f)))))))

;; Looks four times a second: a command running past the limit gets the window, and the window goes when it ends.
(define watcher
  (thread
   (lambda ()
     (let loop ()
       (sleep 0.25)
       (define name (running-command))
       (define ms (running-command-ms))
       (cond
         [(and name ms (>= ms stop-after-ms) (not (eq? shown-for name)))
          (set! shown-for name)
          (define c (find-command name))
          (with-handlers ([exn:fail? void]) (show-stop-window! (if c (command-title c) name)))]
         [(and (not name) shown-for)
          (set! shown-for #f)
          (with-handlers ([exn:fail? void]) (hide-stop-window!))])
       (loop)))))
