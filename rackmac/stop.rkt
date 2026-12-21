#lang racket/base
;; Stop (A3, #615; Emacs's C-g, done properly): command.rkt's request-stop! breaks a running command's thread,
;; and the document the command started in goes back to how it was before it ran: an edit group left open is
;; dropped, and what it committed is undone, step by step (the steps stay redoable). The Stop window that asked for
;; it went with racket/gui; on Rally it needs an event loop the command doesn't hold up (#821).
(require racket/class
         "command.rkt" "editor.rkt" "hook.rkt"
         (only-in "document-view.rkt" buffer-document))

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
