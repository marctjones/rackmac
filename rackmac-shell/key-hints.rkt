#lang racket/base
;; After a command that has a shortcut was run from Find a Command or the toolbar, the status line says its keys, so that one learns them by the way (rackmac #968). Once for each
;; command until Rackmac is started again, and never in place of what the command itself said. Not for the menus: the keys stand in them, and a menu runs its command
;; also when those are pressed.
(require racket/contract/base racket/string racket/treelist
         (only-in "../rally/rally/main.rkt" shortcut->string) (only-in "../rally/rally/element.rkt" menu-label-text)
         "../rackmac-kernel/main.rkt" "entries.rkt" "keys.rkt" "settings.rkt" "workspace.rkt")
(provide (contract-out [forget-hints! (-> void?)]))      ; as at the start

(define remind? 'keys.remind)
(void (register! 'setting remind? (make-setting-spec remind? boolean? #t #:doc "Whether the status line says the shortcut of a command that was run without it." #:scopes '(everywhere)))
      (register! 'settings-item remind?
                 (settings-item "Remind me of shortcuts" "After you run a command from Find a Command or the toolbar, the status line says its shortcut. Once for each command." "Window" 19 'switch)))

(define said (hasheq))          ; only the thread of the loop, where the hook runs, changes it
(define (forget-hints!) (set! said (hasheq)))
(define (newest w) (let ([all (workspace-messages w)]) (and (not (treelist-empty? all)) (treelist-last all))))

(add-hook! 'after-command
           (lambda (r)
             (define inv (run-invocation r))
             (define ctx (invocation-context inv))
             (define name (invocation-command inv))
             (when (and (memq (context-source ctx) '(palette toolbar)) (not (hash-ref said name #f)) (setting-now remind?))
               (define keys (hash-ref (bound-chords (context-scope ctx)) name '()))
               (define entry (resolve 'command name (context-scope ctx)))
               (when (and (pair? keys) entry)
                 (set! said (hash-set said name #t))
                 (define words (format "The shortcut for \u201C~a\u201D is ~a." (string-trim (menu-label-text (command-title (entry-value entry))) "\u2026" #:left? #f)
                                       (shortcut->string (chord->shortcut (car keys)))))
                 (define before (newest (context-workspace ctx)))
                 (arrange! (lambda (w) (if (eq? (newest w) before) ((message-change (make-message words #:level 'info)) w) w)))))))
