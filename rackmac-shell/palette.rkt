#lang racket/base
;; Find a Command: every command that can be run where the person is, and what no command does: the documents' own actions, cut, copy and paste, and
;; each panel. Found by typing.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" action? action-keys action-title call-soon shortcut->string signal-peek)
         (only-in "../rally/rally/element.rkt" action-offered? menu-label-text)
         "../rackmac-kernel/main.rkt" "asker.rkt" "entries.rkt" "keys.rkt" "menus.rkt" "picker.rkt" "workspace.rkt")
(provide find-command
         (contract-out [offer-actions! (-> (-> list?) void?)]))   ; what gives a menu's entries that are Rally's actions, such as Save

(define more-actions (lambda () '()))
(define (offer-actions! entries) (set! more-actions entries))

(define-command (find-command)
  #:title "Find a &Command\u2026" #:help "Finds a command by its name and runs it." #:repeatable? #f
  (let ([view (context-view ctx)]) (call-soon (lambda () (offer-commands view)))))
(void (register! 'menu-item 'find-command (menu-item 'find-command 'view 1 10))
      (register! 'key-binding (key-chord "Mod+Shift+P") (invocation-template 'find-command '())))

;; title: what a person reads. help: what it does, or #f. run: a thunk.
(struct choice (title keys help run) #:authentic)

(define (offer-commands view)
  (define commands (command-choices view))
  ;; the Activity Log has a command of its own beside its panel's action
  (define more (filter-not (lambda (a) (member (choice-title a) (map choice-title commands))) (action-choices)))
  (define choices (sort (append commands more) string-ci<? #:key choice-title))
  (pick! (pick-request "Commands" "Find a command" #f
                       (for/list ([c (in-list choices)] [i (in-naturals)]) (candidate i (choice-title c) (choice-keys c) (choice-help c)))
                       #f "")
         (lambda (answer) (when answer ((choice-run (list-ref choices (candidate-key answer))))))))

(define (command-choices view)
  (define w (signal-peek workspace-signal))
  (define subject (signal-peek subject-signal))
  (define ctx (make-context w #:view (and view (view-of w view) view) #:source 'palette #:subject subject))
  (define chain (context-scope ctx))
  (define chords (bound-chords chain))
  (for*/list ([e (in-list (remove-duplicates (resolve-every 'command chain) #:key entry-key))]
              [c (in-value (entry-value e))]
              #:unless (eq? (command-name c) 'find-command)
              #:when (and (runs-from-here? c ctx) (applies? c ctx)))
    (define keys (hash-ref chords (command-name c) '()))
    (choice (menu-label-text (command-title c)) (and (pair? keys) (shortcut->string (chord->shortcut (first keys))))
            (command-help c)
            (lambda () (run-in-focus! view (command-name c) #:source 'palette #:subject subject)))))
;; A condition that fails has been reported by the kernel.
(define (applies? c ctx) (with-handlers ([exn:fail? (lambda (_) #f)]) (and ((command-applies c) ctx) #t)))

;; Whether all that is left can be asked for. A command that needs something else, such as the one that types, is for the program.
(define (runs-from-here? c ctx)
  (define acted-on (let ([s (context-subject ctx)]) (filter values (cons (subject-focus s) (subject-selection s)))))
  (define (filled? a)
    (define type (argument-type a))
    (or (argument-optional? a)
        (and (eq? (presentation-type-name type) 'document-handle) (context-document ctx))
        (and (argument-from-subject? a) (for/or ([p (in-list acted-on)]) (presentation-type-accepts? type (presented-value p))))))
  (andmap can-ask-for? (filter-not filled? (command-arguments c))))

(define (action-choices)
  (for/list ([a (in-list (more-actions))] #:when (and (action? a) (action-offered? a)))
    (choice (menu-label-text (action-title a)) (let ([keys (action-keys a)]) (and (pair? keys) (shortcut->string (first keys)))) #f a)))
