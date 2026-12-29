#lang racket/base
;; Find a Command: every command that can be run where the person is, and what no command does: the documents' own actions, cut, copy and paste, and
;; each panel. Found by typing. The menu of a command's row adds it to the toolbar (toolbar-choice.rkt).
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" action? action-keys action-title call-soon shortcut->string signal-peek)
         (only-in "../rally/rally/element.rkt" action-offered? menu-label-text)
         "../rackmac-kernel/main.rkt" "asker.rkt" "entries.rkt" "keys.rkt" "menus.rkt" "picker.rkt" "toolbar-choice.rkt" "workspace.rkt")
(provide find-command add-to-toolbar
         command-by-name-type
         (contract-out
          ;; A command as a value: name, or #f for what is an action of Rally's. keys and where: what a person reads of them.
          [struct named-command ([name (or/c #f symbol?)] [title string?] [keys string?] [where string?])]
          [where-words (-> (listof scope?) string?)]
          [scopes-of (-> symbol? (listof scope?))]     ; of a command
          [offer-actions! (-> (-> list?) void?)]     ; what gives a menu's entries that are Rally's actions, such as Save
          [all-actions (-> list?)]))

(define more-actions (lambda () '()))
(define (offer-actions! entries) (set! more-actions entries))
(define (all-actions) (more-actions))

(define-command (find-command)
  #:title "Find a &Command\u2026" #:help "Finds a command by its name and runs it." #:repeatable? #f
  (let ([view (context-view ctx)]) (call-soon (lambda () (offer-commands view)))))
(void (register! 'menu-item 'find-command (menu-item 'find-command 'view 1 10))
      (register! 'key-binding (key-chord "Mod+Shift+P") (invocation-template 'find-command '())))

(struct named-command (name title keys where) #:transparent
  #:methods gen:presentable
  [(define (present-title c) (named-command-title c))
   (define (present-text c) (string-append (named-command-title c) (if (string=? (named-command-keys c) "") "" (string-append "\t" (named-command-keys c)))))
   (define (present-key c) (or (named-command-name c) (named-command-title c)))
   (define (present-cells c) (list (named-command-title c) (named-command-keys c) (named-command-where c)))])
;; In which documents a command can be used: it may be there for several kinds.
(define kinds-in-words (hasheq 'markdown "Notes" 'text "Text files" 'picture "Pictures" 'docling "Docling documents" 'mail "Saved messages"))
(define (where-words scopes)
  (define (kind-words name)
    (define e (registry-lookup 'document-kind name))
    (define files (if e (document-kind-files (entry-value e)) '()))
    (or (hash-ref kinds-in-words name #f)
        (if (pair? files) (string-append (string-trim (first files) "*" #:right? #f) " files") (symbol->string name))))
  (define (words s)
    (define kind (if (eq? (scope-level s) 'kind) (scope-value s) (scope-kind s)))
    (cond [kind (kind-words kind)] [(eq? (scope-level s) 'everywhere) "Everywhere"] [else "In places"]))
  (string-join (sort (remove-duplicates (map words scopes)) string-ci<?) ", "))
(define (scopes-of name) (map entry-scope (registry-entries 'command name)))

(define-presentation-type command-by-name
  #:contract named-command? #:noun "command" #:examples (list (named-command 'undo "Undo" "" "")) #:default 'change-shortcut
  #:candidates (lambda (ctx) (map named (command-choices (context-view ctx))))
  #:doc "A command that can be run here, by its title.")
(define (named c)
  (named-command (choice-name c) (choice-title c) (or (choice-keys c) "") (where-words (scopes-of (choice-name c)))))
(define-command (add-to-toolbar [command command-by-name-type #:from-subject #:prompt "Which command"])
  #:title "Add to Toolbar\u2026" #:help "Gives a command a button in the toolbar." #:repeatable? #f
  (let ([name (named-command-name command)]) (call-soon (lambda () (add-to-toolbar! name)))))

;; name: a command's, or #f for what is none. title: what a person reads. help: what it does, or #f. run: a thunk.
(struct choice (name title keys help run) #:authentic)

(define (offer-commands view)
  (define commands (command-choices view))
  ;; the Activity Log has a command of its own beside its panel's action
  (define more (filter-not (lambda (a) (member (choice-title a) (map choice-title commands))) (action-choices)))
  (define choices (sort (append commands more) string-ci<? #:key choice-title))
  (pick! (pick-request "Commands" "Find a command" #f
                       (for/list ([c (in-list choices)] [i (in-naturals)]) (candidate i (choice-title c) (choice-keys c) (choice-help c)))
                       #f "")
         #:values (for/list ([c (in-list choices)] [i (in-naturals)])
                    (and (choice-name c)
                         (presented (named c) (address 'workspace (list 'picker i)) (workspace-version (signal-peek workspace-signal)) 'command-by-name)))
         (lambda (answer) (when answer ((choice-run (list-ref choices (candidate-key answer))))))))

(define (command-choices view)
  (define w (signal-peek workspace-signal))
  (define subject (signal-peek subject-signal))
  (define ctx (make-context w #:view (and view (view-of w view) view) #:source 'palette #:subject subject))
  (define chain (context-scope ctx))
  (define chords (bound-chords chain))
  (define applies? (commands-apply ctx))
  (define limit (limits-at ctx))
  (for*/list ([e (in-list (remove-duplicates (resolve-every 'command chain) #:key entry-key))]
              [c (in-value (entry-value e))]
              #:unless (eq? (command-name c) 'find-command)
              #:when (runs-from-here? c ctx)
              [its-limit (in-value (limit (command-name c)))]
              ;; one that this kind of file has no place for is there all the same, and says so
              #:when (or its-limit (applies? c)))
    (define keys (hash-ref chords (command-name c) '()))
    (choice (command-name c) (menu-label-text (command-title c))
            (if its-limit (command-limit-note its-limit) (and (pair? keys) (shortcut->string (chord->shortcut (first keys)))))
            (if its-limit (command-limit-why its-limit) (command-help c))
            (lambda () (run-in-focus! view (command-name c) #:source 'palette #:subject subject)))))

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
    (choice #f (menu-label-text (action-title a)) (let ([keys (action-keys a)]) (and (pair? keys) (shortcut->string (first keys)))) #f a)))
