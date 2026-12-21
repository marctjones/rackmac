#lang racket/base
;; The command registry: the spine of the editor. Menus, the palette, keymaps and
;; help all read from it. Pure (no GUI).
(require (for-syntax racket/base syntax/parse "keymap.rkt")
         racket/list racket/string syntax/location
         "keymap.rkt" "hook.rkt" "platform.rkt" "owner.rkt" "definition-site.rkt"
         (only-in "extension-budget.rkt" report-extension-problem! transaction-budget-ms monotonic-ms))
(provide text-prompt set-text-prompt! confirm-prompt set-confirm-prompt!
         (struct-out command) define-command register-command!
         register-command-role! role-command run-role-command!
         running-command running-command-ms running-command-run request-stop!
         find-command all-commands run-command run-command/safe command-owner-name
         default-title command-shortcut extending-selection?
         command-enabled? command-checked? command-search-text command-search-fields command-category-label recent-commands
         default-key-strings command-menu-label
         set-command-recorder! command-recorder-set?
         ;; the tab a command started in (CONTEXT, docs/COMMAND-CONTEXT-DESIGN.md)
         set-command-context-capturer! current-command-context command-contexts
         add-start-capturer! started-value earlier-answer answers-so-far
         call-with-command-context call-outside-command
         ;; changing a command (WRAP, docs/PLAN-2026-12-18-BEYOND-EMACS.md §10)
         wrap-command!* command-wraps
         ;; arguments (docs/COMMAND-ARGS-DESIGN.md)
         arg-spec? arg-spec-kind arg-spec-prompt arg-spec-description arg-spec-option arg-spec-items
         ask-text ask-number ask-choice ask-file ask-note the-selection
         command-asks-for command-asked-arguments arg-check arg-parse-typed
         current-answers take-answer! call-with-answers
         command-cancelled? cancel-command!
         set-argument-asker! set-selection-reader!
         last-command-run)

;; title is the name users see; name is the stable symbol used by keymaps and scripts.
;; aliases are extra search terms (plain words people might type); help is one plain sentence;
;; icon names a toolbar/menu icon; when is a thunk saying whether the command applies now.
;; menu is a string ("File") or #f; menu-order groups items (a new tens digit adds a separator).
;; checked: #f or a thunk saying whether the command's state is on (a checkable menu item,
;; #333); checked-title / checked-icon: what a toolbar button shows instead while it is on
;; (button% has no pressed state, so a swapped label is the native way to show a toggle).
;; arguments: the command's argument specs, in order ('() for a command that takes none).
(struct command (name title doc category menu menu-order proc aliases help icon when
                 checked checked-title checked-icon arguments))

(define registry (make-hasheq))
;; name -> (list keys keys/mac keys/windows), as declared, so the defaults for EITHER
;; platform can be listed (cheat sheets, tests) regardless of which one we are running on.
(define key-specs (make-hasheq))
(define definition-order (make-hasheq))
(define counter 0)

;; Set by the key dispatcher when Shift was held on a motion key and the unshifted
;; binding is a command that can extend the selection (e.g. Shift+Alt+Left).
(define extending-selection? (make-parameter #f))

(define (default-title name)
  (string-titlecase (string-replace (symbol->string name) "-" " ")))

(define (register-command! name proc
                           #:title [title (default-title name)]
                           #:doc [doc ""]
                           #:category [category #f]
                           #:menu [menu #f]
                           #:menu-order [menu-order #f]
                           #:keys [keys '()]
                           #:keys/mac [keys/mac '()]
                           #:keys/windows [keys/windows '()]
                           #:key-keymap [key-keymap #f]   ; bind #:keys here instead of globally
                           #:aliases [aliases '()]
                           #:help [help ""]
                           #:icon [icon #f]
                           #:when [when-thunk #f]
                           #:checked [checked #f]
                           #:checked-title [checked-title #f]
                           #:checked-icon [checked-icon #f]
                           #:arguments [arguments '()]  ; argument specs, in order (define-command's [id spec])
                           #:site [site #f])         ; where it was defined (define-command records it)
  (for ([a (in-list arguments)])
    (unless (arg-spec? a)
      (raise-argument-error 'define-command "an argument spec (ask-text, ask-number, ask-choice, ask-file, ask-note or the-selection)" a)))
  (unless (hash-has-key? definition-order name)
    (set! counter (add1 counter))
    (hash-set! definition-order name counter))
  (define old (hash-ref registry name #f))
  (hash-set! registry name
             (command name title doc category menu
                      (or menu-order (* 1000 (hash-ref definition-order name)))
                      proc aliases help icon when-thunk checked checked-title checked-icon arguments))
  (define old-owner (hash-ref owners name #f))
  (hash-set! owners name (current-extension))
  (refresh-composed! name)
  (define old-site (set-site! 'command name site))
  (register-undo! 'command
                  (lambda ()
                    (restore-site! 'command name old-site)
                    (if old (hash-set! registry name old) (hash-remove! registry name))
                    (hash-set! owners name old-owner)
                    (refresh-composed! name)
                    (run-hook 'command-registered name)))
  ;; The declared keys are always recorded for display (cheat sheet, README, the palette's
  ;; shortcut column) even when #:key-keymap sends the real binding somewhere other than
  ;; global-keymap (run-code-only, #288: Run Selection/Document are only live in a code
  ;; Language's keymap, but still documented as ⌘Return everywhere else).
  (hash-set! key-specs name (list keys keys/mac keys/windows))
  (for ([k (in-list (append keys (if (mac?) keys/mac keys/windows)))])
    (keymap-bind! (or key-keymap global-keymap) k name))
  (run-hook 'command-registered name))

;; Key strings are checked when the module is compiled, so a typo is a syntax error at
;; the offending string instead of a failure at startup.
(begin-for-syntax
  ;; The first argument that is not [id spec], or #f.
  (define (bad-argument args)
    (for/first ([x (in-list args)]
                #:unless (let ([l (syntax->list x)]) (and l (= (length l) 2) (identifier? (car l)))))
      x))
  (define (check-key-strings! stxs)
    (when stxs
      (for ([s (in-list (syntax->list stxs))])
        (define v (syntax-e s))
        (unless (string? v)
          (raise-syntax-error 'define-command "key binding must be a string literal" s))
        (with-handlers ([exn:fail:user? (lambda (e) (raise-syntax-error 'define-command (exn-message e) s))])
          (parse-key-sequence v))))))

(define-syntax (define-command stx)
  (syntax-parse stx
    [(_ (name:id a ...) . _)
     #:when (bad-argument (syntax->list #'(a ...)))
     (raise-syntax-error 'define-command
                         "each argument needs a spec, as in [n (ask-number \"Line\")]"
                         stx (bad-argument (syntax->list #'(a ...))))]
    [(_ (name:id [arg:id spec:expr] ...)
        (~or (~optional (~seq #:title title:expr))
             (~optional (~seq #:doc doc:expr))
             (~optional (~seq #:category cat:expr))
             (~optional (~seq #:keys keys:expr))
             (~optional (~seq #:keys/mac keys/mac:expr))
             (~optional (~seq #:keys/windows keys/win:expr))
             (~optional (~seq #:key-keymap key-keymap:expr))
             (~optional (~seq #:menu menu:expr))
             (~optional (~seq #:menu-order order:expr))
             (~optional (~seq #:aliases aliases:expr))
             (~optional (~seq #:help help:expr))
             (~optional (~seq #:icon icon:expr))
             (~optional (~seq #:when when:expr))
             (~optional (~seq #:checked checked:expr))
             (~optional (~seq #:checked-title checked-title:expr))
             (~optional (~seq #:checked-icon checked-icon:expr)))
        ...
        body:expr ...+)
     #:do [(check-key-strings! (attribute keys))
           (check-key-strings! (attribute keys/mac))
           (check-key-strings! (attribute keys/win))]
     ;; The body is registered under a fresh name; `name` itself runs whatever the registry holds
     ;; for 'name now, its wraps included (WRAP), so a command redefined by an extension or in live
     ;; code changes for direct callers too. With no entry (its extension unloaded) it runs its own
     ;; body. Registering `name` itself would call itself forever.
     #:with (own) (generate-temporaries #'(name))
     #:with own-lambda (syntax-property #'(lambda (arg ...) body ...) 'inferred-name (syntax-e #'name))
     #`(begin
         (define own own-lambda)
         (define (name arg ...)
           (let ([f (hash-ref composed 'name #f)]) (if f (f arg ...) (own arg ...))))
         (register-command! 'name own
                            #:arguments (list spec ...)
                            #:site (quote-srcloc #,stx)
                            #:title (~? title (default-title 'name))
                            #:doc (~? doc "")
                            #:category (~? cat #f)
                            #:menu (~? menu #f)
                            #:menu-order (~? order #f)
                            #:keys (~? 'keys '())
                            #:keys/mac (~? 'keys/mac '())
                            #:keys/windows (~? 'keys/win '())
                            #:key-keymap (~? key-keymap #f)
                            #:aliases (~? 'aliases '())
                            #:help (~? help "")
                            #:icon (~? icon #f)
                            #:when (~? when #f)
                            #:checked (~? checked #f)
                            #:checked-title (~? checked-title #f)
                            #:checked-icon (~? checked-icon #f)))]))

(define (find-command name) (hash-ref registry name #f))

(define (all-commands)
  (sort (hash-values registry) string<? #:key command-title))

(define recent '())
(define (recent-commands) recent)
;; The last command run, in a recorded step's shape (record-actions.rkt): 'name, or
;; (list 'run 'name v ...) with the values it asked for, either wrapped in (list 'extend-selection _)
;; when Shift extended a motion. The selection is never kept; Repeat re-reads it. #f before any.
(define last-run #f)
(define (last-command-run) last-run)
(define (note-recent! name asked)
  (unless (eq? name (role-command 'palette))        ; the palette launching itself is not "recent"
    (set! recent (take-up-to (cons name (remq name recent)) 8))
    (set! last-run (let ([base (if (null? asked) name (list* 'run name asked))])
                     (if (extending-selection?) (list 'extend-selection base) base)))))
(define (take-up-to l n) (if (> (length l) n) (take l n) l))

;; #121 Record Actions: the one place every command passes through, so the recorder
;; (record-actions.rkt) watches here. record-actions.rkt installs it when it loads, and keeps it
;; for good (Repeat reads every top-level command); #f only where that module is not loaded.
;; It is (name asked-values -> (or/c #f (-> any))): given a command about to run at
;; the top level and the values it asked for, it returns #f (not recorded) or a thunk that commits
;; the step. The step is
;; committed only if the command returns normally, and the commands a recorded command runs
;; itself (Markdown Enter running Newline, say) are not recorded again, since replaying the
;; outer one repeats them. A command the recorder declines (the palette) does not hide its
;; inner calls, which is how the command picked in the palette is the one recorded.
(define command-recorder #f)
(define (set-command-recorder! r) (set! command-recorder r))
(define (command-recorder-set?) (and command-recorder #t))   ; read-only, for F6 (a single slot cleared on unload)
(define inside-recorded-command? (make-parameter #f))

;; (run-command name v ...): the values fill the arguments that are asked for (every spec but
;; the-selection), in order; the-selection is read; the rest are asked, from current-answers or the
;; palette (docs/COMMAND-ARGS-DESIGN.md §4). The asking comes first: a command cancelled while asked
;; for runs no hook, records nothing and is not recent. A cancel raised later, by a command its body
;; runs, stops the whole command; the outermost run-command catches it and, since that body may
;; already have changed the document, still runs 'after-command for it (frame.rkt refreshes on it).
;; inside-command? is bound around the body only, never around the asking.
(define inside-command? (make-parameter #f))

(define (run-command name . given)
  (define c (find-command name))
  (unless c (error 'run-command "unknown command: ~a" name))
  (if (live-context)
      (run-command/in-context c name given)
      (call-with-command-context (and context-capturer (context-capturer))
                                 (lambda ()
                                   (parameterize ([started-values (capture-started-values)])
                                     (run-command/in-context c name given))))))

;; Besides its tab, what else a command reads from where it started (A7): the Library's chosen item, say. Each
;; capturer is called as a top-level run-command starts, before any argument is asked, so a refresh while the
;; palette is up cannot change what the body (or an argument's #:initial) sees. started-value reads the value
;; captured for this run, or, outside a command, calls the capturer now. Capturers are a registry (owner.rkt).
(define start-capturers (make-registry 'start-capturer))
(define (add-start-capturer! key thunk) (registry-set! start-capturers key thunk))
(define started-values (make-parameter #f))   ; key -> value, for the command running; #f outside one
(define (capture-started-values)
  (for/hasheq ([kv (in-list (registry->list start-capturers))]) (values (car kv) ((cdr kv)))))
(define (started-value key)
  (define h (started-values))
  (cond [(and h (hash-has-key? h key)) (hash-ref h key)]
        [(registry-ref start-capturers key) => (lambda (f) (f))]
        [else (raise-arguments-error 'started-value "no start capturer for this key" "key" key)]))

;; Stop (A3, #615; Emacs's C-g): the outermost command running, as (vector thread name started-ms stopping?),
;; or #f. request-stop! breaks its thread; the command's run catches that break (and only that one), runs
;; 'command-stopped so the document it started in goes back to how it was (stop.rkt), and returns as a cancel
;; does. Pure: stop.rkt shows the Stop window, since the window's own event loop is the one that is busy.
(define running #f)
(define (running-command) (let ([r running]) (and r (vector-ref r 1))))
;; The outermost run itself, an opaque value that is eq? only to itself: one run of a command, not its name.
(define (running-command-run) running)
(define (running-command-ms) (let ([r running]) (and r (- (monotonic-ms) (vector-ref r 2)))))
(define (request-stop!)
  (define r running)
  (and r (not (vector-ref r 3))
       (begin (vector-set! r 3 #t) (break-thread (vector-ref r 0)) #t)))

(define (run-command/in-context c name given)
  (cond
    [(inside-command?) (run-command* c name given #f)]
    [else
     (define started (box #f))
     (define r (vector (current-thread) name (monotonic-ms) #f))
     (define outer running)
     (with-handlers ([command-cancelled?
                      (lambda (_) (when (unbox started) (run-hook 'after-command name)) (void))]
                     [(lambda (e) (and (exn:break? e) (vector-ref r 3)))
                      (lambda (_)
                        (run-hook 'command-stopped name)
                        (when (unbox started) (run-hook 'after-command name))
                        (void))])
       (dynamic-wind (lambda () (set! running r))
                     (lambda () (run-command* c name given started))
                     (lambda () (set! running outer))))]))

;; ---- the tab a command started in (CONTEXT, docs/COMMAND-CONTEXT-DESIGN.md) ----------------
;; A command edits the tab it started in, even when focus moves while it waits on a dialog. The
;; context is a box, opaque here: editor.rkt's current-buffer reads it, set-current-buffer! fills
;; it, and kill-buffer! moves it off a tab it closes (through command-contexts). A run-command with
;; no context bound makes one, holding what the capturer returns (editor.rkt: the focused tab, raw),
;; before it asks, so the palette's pick gets the tab from before the palette opened; a nested
;; command, or one under call-with-command-context, uses the one bound. The box is emptied when
;; the command returns (or fails, or is cancelled), so a thread it made reads the focus from then on.
;; Pure: no GUI; frame.rkt makes the event loop step out (call-outside-command).
(define command-context (make-parameter #f))
;; The bound box, if its command is still running. A thread made in a command inherits the parameter
;; and outlives the command: its box is then dead (emptied, and out of live-contexts), and counts as
;; none, so set-current-buffer! there cannot refill it and run-command there makes a fresh one.
(define (live-context)
  (define c (command-context))
  (and c (memq c live-contexts) c))
(define (current-command-context) (live-context))
(define context-capturer #f)
(define (set-command-context-capturer! f) (set! context-capturer f))
;; The boxes bound now, innermost first: one per command running, and one per
;; call-with-command-context.
(define live-contexts '())
(define (command-contexts) live-contexts)

;; Runs thunk with a fresh context holding v (a tab, or #f for "the focus"), emptied afterwards.
(define (call-with-command-context v thunk)
  (define bx (box v))
  (dynamic-wind
   (lambda () (set! live-contexts (cons bx live-contexts)))
   (lambda () (parameterize ([command-context bx]) (thunk)))
   (lambda () (set-box! bx #f) (set! live-contexts (remq bx live-contexts)))))

;; Runs thunk as no command's: no context (current-buffer is the focus), not inside any command
;; (a command it runs is a top-level one: its own hooks, cancel and recording), and no test's
;; answers. frame.rkt runs every event the event loop dispatches under it, so what arrives while a
;; command waits on a dialog or a yield (a tab click, a timer, a callback) is not that command's.
;; started-values is bound only inside a top-level command's context, so command-context covers it: not read here,
;; since this runs for every event (tests/command-context-test.rkt holds the dispatcher under 1 µs an event).
(define (call-outside-command thunk)
  (if (or (command-context) (inside-command?) (inside-recorded-command?) (current-answers))
      (parameterize ([command-context #f] [inside-command? #f] [inside-recorded-command? #f]
                     [current-answers #f] [started-values #f])
        (thunk))
      (thunk)))            ; nothing to step out of: every event while no command runs (each keystroke)

(define (run-command* c name given started)
  (define-values (args asked) (fill-arguments c given))
  (run-hook 'before-command name)
  (define commit (and command-recorder (not (inside-recorded-command?)) (command-recorder name asked)))
  (when started (set-box! started #t))
  ;; The wraps run inside the body: after the asking and before-command, under inside-command?,
  ;; so a wrap's own run-command calls are nested ones, as a body's are.
  (define proc (or (hash-ref composed name #f) (command-proc c)))
  (parameterize ([inside-command? #t])
    (cond [commit (parameterize ([inside-recorded-command? #t]) (apply proc args))
                  (commit)]
          [else (apply proc args)]))
  (note-recent! name asked)
  (run-hook 'after-command name))

;; Does the command apply right now? A predicate that raises is reported (Activity log)
;; and counts as enabled, so a buggy extension cannot hide a command.
(define (command-enabled? c)
  (define w (command-when c))
  (or (not w)
      (with-handlers ([exn:fail? (lambda (e) (report-error! (command-name c) e) #t)])
        (and (w) #t))))

;; #333: #f for a command with no on/off state, otherwise whether it is on now. A failing
;; thunk is reported and reads as off.
(define (command-checked? c)
  (define k (command-checked c))
  (and k (with-handlers ([exn:fail? (lambda (e) (report-error! (command-name c) e) #f)])
           (and (k) #t))))

;; Extra fields the palette matches besides the title: the internal name and the aliases.
(define (command-search-fields c) (cons (symbol->string (command-name c)) (command-aliases c)))

;; The palette's Category column: the command's own #:category, else its menu, else "General"
;; (docs/UI-DESIGN.md §2; RM-030).
(define (command-category-label c) (or (command-category c) (command-menu c) "General"))

;; The same as one string (kept for callers that want a single blob).
(define (command-search-text c)
  (string-join (list* (command-title c) (symbol->string (command-name c)) (command-aliases c)) " "))

;; For UI entry points (keys, menus, palette): report errors, don't propagate.
(define (run-command/safe name . given)
  (with-handlers ([exn:fail? (lambda (e) (report-error! name e))])
    (apply run-command name given)))

;; The key strings a command gets by default on `platform` ('mac or 'windows).
(define (default-key-strings name platform)
  (define spec (hash-ref key-specs name #f))
  (if spec (append (car spec) (if (eq? platform 'mac) (cadr spec) (caddr spec))) '()))

;; First global binding for a command as display text ("⌘S"), or #f.
(define (command-shortcut name)
  (define ks (keymap-keys-for global-keymap name))
  (and (pair? ks) (key-sequence->string (car (sort ks < #:key length)))))

;; A menu label with its shortcut appended the way each platform expects (a tab on Windows;
;; Cocoa ignores "\t", so macOS gets inline spaces instead). Shared by the menu bar
;; (frame.rkt) and the context-menu popups (rackmac/ui/context-menu.rkt).
(define (command-menu-label name)
  (define c (find-command name))
  (define title (if c (command-title c) (symbol->string name)))
  (define s (command-shortcut name))
  (cond [(not s) title]
        [(mac?) (string-append title "    " s)]
        [else (string-append title "\t" s)]))

;; ---- arguments (docs/COMMAND-ARGS-DESIGN.md) ------------------------------------------------------
;; A spec is data: help and the palette read it ("Asks for: a line number"). It is made once, when
;; the command is registered, so what changes over time (a choice's items, a number's bounds, an
;; initial text) is a thunk the spec calls each time it asks.

(struct arg-spec (kind prompt description options))   ; kind: text number choice file note selection

(define (resolve v) (if (procedure? v) (v) v))
(define (arg-spec-option s key [default #f]) (resolve (hash-ref (arg-spec-options s) key default)))

;; A text asked for in the middle of a command, now: (text-prompt title label initial) -> a string, or
;; #f when cancelled. The host installs its dialog (gui-host.rkt: racket/gui's get-text-from-user); with
;; none it answers #f. A command should declare its text as an argument (ask-text) instead: the few
;; that still ask in their middle are rackmac#758's.
(define the-text-prompt (lambda (title label initial) #f))
(define (text-prompt title label initial) (the-text-prompt title label initial))
(define (set-text-prompt! ask) (set! the-text-prompt ask))
;; A yes-or-no asked in the middle of a command, now: (confirm-prompt title message yes no) -> #t for
;; yes. Installed by the host as text-prompt is; with none it answers #f (no). Same debt (rackmac#758).
(define the-confirm-prompt (lambda (title message yes no) #f))
(define (confirm-prompt title message yes no) (the-confirm-prompt title message yes no))
(define (set-confirm-prompt! ask) (set! the-confirm-prompt ask))

(define (ask-text prompt #:initial [initial ""] #:allow-empty? [allow-empty? #f] #:describe [d "text"])
  (arg-spec 'text prompt d (hasheq 'initial initial 'allow-empty? allow-empty?)))
(define (ask-number prompt #:min [mn #f] #:max [mx #f] #:integer? [int? #t] #:initial [initial #f]
                    #:describe [d (if int? "a whole number" "a number")])
  (arg-spec 'number prompt d (hasheq 'min mn 'max mx 'integer? int? 'initial initial)))
;; #:detail-heading names the rows' second column; #:rank, (query rows -> rows), orders and filters them as the person
;; types (Quick Open ranks by title, then path), in place of the picker's fuzzy match.
;; #:empty: what the list says when it has no rows (a string, or a thunk).
(define (ask-choice prompt items #:allow-new? [new? #f] #:describe [d "a choice"]
                    #:detail-heading [heading ""] #:rank [rank #f] #:empty [empty #f])
  (arg-spec 'choice prompt d (hasheq 'items items 'allow-new? new? 'detail-heading heading 'rank (and rank (lambda () rank))
                                     'empty empty)))

;; The answers given so far in this run, in order, while a later argument's items, bounds or initial text are read:
;; New from Template's title starts as the chosen template's name. (earlier-answer 0) is the first.
(define answers-so-far (make-parameter '()))
(define (earlier-answer i)
  (define as (answers-so-far))
  (unless (< i (length as))
    (raise-arguments-error 'earlier-answer "no such answer yet" "index" i "answers" as))
  (list-ref as i))
;; #:extension ("docx"): the Open panel offers only such files, and an answer must end in it.
(define (ask-file prompt #:describe [d "a file"] #:extension [ext #f]) (arg-spec 'file prompt d (hasheq 'extension ext)))
(define (ask-note prompt #:describe [d "a note"]) (arg-spec 'note prompt d (hasheq)))
(define (the-selection) (arg-spec 'selection "Selection" "the selection" (hasheq)))

;; A choice's items now, each as pick takes it: (list label detail value).
;; A value must be one a recording can `write` and read back, and not #f, which means cancel: the
;; API's contract says so too, but built-in commands come here without it.
(define (arg-value? v) (or (string? v) (symbol? v) (real? v) (eq? v #t)))
(define (arg-spec-items s)
  (for/list ([it (in-list (or (arg-spec-option s 'items) '()))])
    (define row (cond [(string? it) (list it "" it)]
                      [(and (list? it) (= (length it) 2)) (list (car it) "" (cadr it))]
                      [else it]))
    (unless (arg-value? (caddr row))
      (raise-arguments-error 'ask-choice "an item's value must be a string, symbol, number or #t"
                             "prompt" (arg-spec-prompt s) "item" it))
    row))

(define (asked-spec? s) (not (eq? (arg-spec-kind s) 'selection)))
(define (command-asked-arguments c) (filter asked-spec? (command-arguments c)))

;; "a line number, a matter", or "" for a command that asks for nothing.
(define (command-asks-for c)
  (string-join (map arg-spec-description (command-asked-arguments c)) ", "))

;; #t when v answers s, else a sentence saying what is wanted.
(define (arg-check s v)
  (define (number-wanted)
    (define mn (arg-spec-option s 'min)) (define mx (arg-spec-option s 'max))
    (define what (if (arg-spec-option s 'integer? #t) "a whole number" "a number"))
    (cond [(and mn mx) (format "Type ~a from ~a to ~a" what mn mx)]
          [mn (format "Type ~a from ~a up" what mn)]
          [mx (format "Type ~a up to ~a" what mx)]
          [else (format "Type ~a" what)]))
  (case (arg-spec-kind s)
    [(text) (cond [(not (string? v)) "Type some text"]
                  [(and (string=? v "") (not (arg-spec-option s 'allow-empty?))) "Type some text"]
                  [else #t])]
    [(number) (define mn (arg-spec-option s 'min)) (define mx (arg-spec-option s 'max))
              (if (and (real? v)
                       (or (not (arg-spec-option s 'integer? #t)) (exact-integer? v))
                       (or (not mn) (>= v mn)) (or (not mx) (<= v mx)))
                  #t
                  (number-wanted))]
    [(choice) (cond [(member v (map caddr (arg-spec-items s))) #t]
                    [(and (arg-spec-option s 'allow-new?) (string? v) (not (string=? (string-trim v) ""))) #t]
                    [else "Choose one of the rows"])]
    [(file) (define ext (arg-spec-option s 'extension))
            (cond [(not (string? v)) (format "Give ~a as a string" (arg-spec-description s))]
                  [(and ext (not (regexp-match? (regexp (string-append "(?i:[.]" (regexp-quote ext) ")$")) v)))
                   (format "Choose a .~a file" ext)]
                  [else #t])]
    [(note selection) (if (string? v) #t (format "Give ~a as a string" (arg-spec-description s)))]
    [else #t]))

;; What text typed in the palette's field answers (the text, number and new-choice stages):
;; (list 'ok value) or (list 'bad sentence).
(define (arg-parse-typed s str)
  (define v (case (arg-spec-kind s)
              [(number) (or (string->number (string-trim str) 10) str)]
              [(choice) (string-trim str)]
              [else str]))
  (define ok (arg-check s v))
  (if (eq? ok #t) (list 'ok v) (list 'bad ok)))

;; Escape: a value raised that is not an exn, so (exn:fail? handlers) never log it as an error.
(struct command-cancelled ())
(define (cancel-command!) (raise (command-cancelled) #t))

;; #f: ask a person. A list: the answers, used in order by every ask and every `pick` (picker.rkt)
;; inside it, so a test runs a command that asks with no dialog. An answer is a value (12, not "12");
;; #f is Escape. Running out raises, never falls back to a dialog.
(define current-answers (make-parameter #f))

(define (take-answer! what)
  (define as (current-answers))
  (when (null? as) (error 'current-answers "no answer left for ~a" what))
  (current-answers (cdr as))
  (car as))

;; Runs thunk with these answers and fails if any is left over (a test helper).
(define (call-with-answers answers thunk)
  (parameterize ([current-answers answers])
    (begin0 (thunk)
            (unless (null? (current-answers))
              (error 'call-with-answers "answers left over: ~s" (current-answers))))))

;; Set by ui/palette.rkt: (command specs) -> (or/c #f (listof value)), #f when the person cancelled.
(define argument-asker #f)
(define (set-argument-asker! f) (set! argument-asker f))
;; Set by ui/palette.rkt: (-> string?), the main selection's text.
(define selection-reader #f)
(define (set-selection-reader! f) (set! selection-reader f))

(define (check-value! c s v)
  (define ok (arg-check s v))
  (unless (eq? ok #t)
    (error (command-name c) "~s does not answer ~a (~a): ~a" v (arg-spec-prompt s) (arg-spec-description s) ok)))

;; -> (values every-argument asked-values), or a cancel raised.
(define (fill-arguments c given)
  (define specs (command-arguments c))
  (cond
    [(and (null? specs) (null? given)) (values '() '())]
    [else
     (define asked-specs (filter asked-spec? specs))
     (when (> (length given) (length asked-specs))
       (error 'run-command "~a takes ~a value~a, given ~a" (command-name c) (length asked-specs)
              (if (= 1 (length asked-specs)) "" "s") (length given)))
     (for ([v (in-list given)] [s (in-list asked-specs)] [i (in-naturals)])
       (parameterize ([answers-so-far (take given i)]) (check-value! c s v)))
     (define remaining (list-tail asked-specs (length given)))
     (define more
       (cond
         [(null? remaining) '()]
         [(list? (current-answers))
          (let loop ([ss remaining] [so-far given] [acc '()])
            (cond
              [(null? ss) (reverse acc)]
              [else
               (define s (car ss))
               (define v (take-answer! (arg-spec-prompt s)))
               (unless v (cancel-command!))
               (parameterize ([answers-so-far so-far]) (check-value! c s v))
               (loop (cdr ss) (append so-far (list v)) (cons v acc))]))]
         [argument-asker
          (define vs (parameterize ([answers-so-far given]) (argument-asker c remaining)))
          (unless vs (cancel-command!))
          (for ([v (in-list vs)] [s (in-list remaining)] [i (in-naturals)])
            (parameterize ([answers-so-far (append given (take vs i))]) (check-value! c s v)))
          vs]
         [else (error (command-name c) "~a asks for ~a, and nothing here can ask: set current-answers"
                      (command-title c) (command-asks-for c))]))
     (define asked (append given more))
     (values (let loop ([ss specs] [as asked])
               (cond [(null? ss) '()]
                     [(asked-spec? (car ss)) (cons (car as) (loop (cdr ss) (cdr as)))]
                     [else (cons (if selection-reader
                                     (selection-reader)
                                     (error (command-name c) "~a uses the selection, and there is no document here"
                                            (command-title c)))
                                 (loop (cdr ss) as))]))
             asked)]))

;; ---- changing a command (WRAP, docs/PLAN-2026-12-18-BEYOND-EMACS.md §10) ------------------------------
;; (wrap-command!* 'save (lambda (next . args) ... (apply next args) ...)): the wrap runs around the
;; command, with every filled argument (the-selection's included), and may call next with other ones
;; (not checked again, as a direct call's are not) or not at all, which stops the command. Only commands
;; can be changed this way: edits have filters and listeners.
;;
;; Wraps live in their own table, keyed by the command's name, never in the `command` struct: a wrap
;; survives the command's redefinition and its redefiner's unload, and may be added before the command
;; exists (extensions load in no promised order); it applies once the command is registered.
;; `composed` holds, per registered command, the one function run-command* and a direct call (the
;; trampoline define-command binds) both run, so the two cannot drift. With no wraps it is the body
;; itself, so a direct call costs one table lookup more than the body.

;; ext: the extension loading when the wrap was added, or #f (live code, or Rackmac's own).
;; name: the #:name symbol or #f. seq: the order added (kept when a wrap is replaced). site: a srcloc or #f.
(struct wrap-entry (proc priority seq ext name site))
(define wraps (make-hasheq))      ; command name -> list of wrap-entry, outermost first
(define composed (make-hasheq))   ; command name -> procedure, for registered commands only
(define wrap-counter 0)

(define owners (make-hasheq))     ; command name -> the extension that registered it, or #f
;; The body runs as its owner, each wrap as its extension (call-as-extension; hardening 10).
(define (refresh-composed! name)
  (define c (hash-ref registry name #f))
  (define-values (owner p) (values (hash-ref owners name #f) (and c (command-proc c))))
  (define body (if owner (lambda args (call-as-extension owner (lambda () (apply p args)))) p))
  (if c
      (hash-set! composed name
                 (for/fold ([f body]) ([w (in-list (reverse (hash-ref wraps name '())))])
                   (wrap-layer name w f)))
      (hash-remove! composed name)))

(define (set-wraps! name ws)
  (if (null? ws)
      (hash-remove! wraps name)
      (hash-set! wraps name (sort ws (lambda (a b)
                                       (or (> (wrap-entry-priority a) (wrap-entry-priority b))
                                           (and (= (wrap-entry-priority a) (wrap-entry-priority b))
                                                (> (wrap-entry-seq a) (wrap-entry-seq b))))))))
  (refresh-composed! name))

;; A wrap is known by its command, its extension and its #:name; with no #:name, by its procedure (eq?),
;; as hooks are. Wrapping again with the same ones replaces the old wrap in place (its order is kept).
(define (wrap-command!* name proc #:priority [priority 0] #:name [wname #f] #:site [site #f])
  (define ext (current-extension))
  (define loc (let ([s (or site (extension-site))]) (and s (srcloc-source s) s)))   ; a typed form has no source
  (define (same? w)
    (and (eq? (wrap-entry-ext w) ext)
         (if wname
             (eq? (wrap-entry-name w) wname)
             (and (not (wrap-entry-name w)) (eq? (wrap-entry-proc w) proc)))))
  (define ws (hash-ref wraps name '()))
  (define old (findf same? ws))
  (define seq (if old (wrap-entry-seq old) (begin (set! wrap-counter (add1 wrap-counter)) wrap-counter)))
  (define entry (wrap-entry proc priority seq ext wname loc))
  (set-wraps! name (cons entry (remq old ws)))
  (register-undo! 'wrap (lambda () (set-wraps! name (remq entry (hash-ref wraps name '())))))
  (void))

;; For help, outermost first: (list extension-name priority site) for each wrap; the name is the one
;; the extension declared (extension-info), else its file's, else #f (no extension); read now, since
;; extension-info may run after the wrap was added.
(define (command-wraps name)
  (for/list ([w (in-list (hash-ref wraps name '()))])
    (define e (wrap-entry-ext w))
    (list (and e (let ([n (hash-ref (extension-meta e) 'name #f)]) (if n (format "~a" n) (extension-who e))))
          (wrap-entry-priority w)
          (wrap-entry-site w))))

(define (extension-who e) (let ([n (extension-name e)]) (if (string? n) n (format "~a" n))))
;; The extension that registered command NAME, by the name it declared (as command-wraps names), or #f: Rackmac's
;; own, or no such command.
(define (command-owner-name name)
  (define e (hash-ref owners name #f))
  (and e (let ([n (hash-ref (extension-meta e) 'name #f)]) (if n (format "~a" n) (extension-who e)))))

(define (command-title-of name)
  (define c (hash-ref registry name #f))
  (if c (command-title c) (symbol->string name)))

;; One wrap around `inner`. A failure of the wrap's own code (an exn:fail) is reported and skipped:
;; raised before it called next, the rest runs with the arguments it was given; raised after next
;; returned, next's result is the result. A failure inside next (the body's, or an inner wrap's) passes
;; through untouched, even when the wrap catches and re-raises it, or raises something else after it,
;; and the wrap is not blamed. A cancel is not an exn and passes through every wrap. An extension's wrap
;; is timed by its own work (its time minus the time inside next) and named when over the budget.
(define (wrap-layer cmd w inner)
  (define proc (wrap-entry-proc w))
  (define ext (wrap-entry-ext w))
  (define who (and ext (extension-who ext)))
  (lambda args
    (define t0 (and who (monotonic-ms)))
    (define inner-ms 0.0)
    (define raised-inside '())   ; every value next let escape
    (define last-next #f)        ; #f (not called), 'returned or 'raised
    (define results '())         ; what next last returned
    (define (next . as)
      (define t1 (and who (monotonic-ms)))
      (define (done!) (when t1 (set! inner-ms (+ inner-ms (- (monotonic-ms) t1)))))
      (call-with-values
       (lambda ()
         (with-handlers ([(lambda (v) (not (exn:break? v)))
                          (lambda (v) (done!) (set! last-next 'raised) (set! raised-inside (cons v raised-inside)) (raise v))])
           (apply inner as)))
       (lambda vs (done!) (set! last-next 'returned) (set! results vs) (apply values vs))))
    (define (own-time) (- (monotonic-ms) t0 inner-ms))
    (define outcome   ; (cons 'ok values), (cons 'raise v), (cons 'skip #f)
      (with-handlers ([exn:fail?
                       (lambda (e)
                         (cond
                           [(memq e raised-inside) (cons 'raise e)]                  ; re-raised from next
                           [(eq? last-next 'raised) (cons 'raise (car raised-inside))] ; next failed: that wins
                           [else (report-wrap-failure! cmd who e) (cons 'skip #f)]))])
        (call-with-values (lambda () (call-as-extension ext (lambda () (apply proc next args))))
                          (lambda vs (cons 'ok vs)))))
    (when who (report-slow-wrap! cmd who (own-time)))
    (case (car outcome)
      [(ok) (apply values (cdr outcome))]
      [(raise) (raise (cdr outcome))]
      [else (if (eq? last-next 'returned) (apply values results) (apply inner args))])))

(define (report-wrap-failure! cmd who e)
  (if who
      (report-extension-problem!
       'error who (format "wrap ~a" cmd)
       (format "~a: its change to ~a failed and was skipped: ~a" who (command-title-of cmd) (exn-message e)))
      (report-error! cmd e)))

(define (report-slow-wrap! cmd who ms)
  (when (> ms (transaction-budget-ms))
    (report-extension-problem!
     #:ms ms 'slow who (format "wrap ~a" cmd)
     (format "~a: its change to ~a took ~a ms (the budget is ~a ms), so Rackmac waits for it."
             who (command-title-of cmd) (real->decimal-string ms 1)
             (real->decimal-string (transaction-budget-ms) 1)))))

;; ---- roles: the places the app itself offers a command (hardening item 7) -----------------------------------------
;; Some places belong to the app, not to a feature: the system's About menu item, the tab strip's "+", the palette,
;; the Settings dialog's "Edit as Code" button. The core names the role; an extension says which of its commands fills
;; it, so the core names no feature's command. A role with no command does nothing. Roles:
;;   app-about      the application menu's About item          tab-strip-new  the tab strip's "+"
;;   palette        the command palette (not kept as recent)   edit-settings  the Settings dialog's Edit as Code
(define roles (make-registry 'command-role))   ; role -> command name
(define (register-command-role! role name) (registry-set! roles role name))
(define (role-command role) (registry-ref roles role))
;; Runs the role's command; #f when no command fills it (or it is not registered now).
(define (run-role-command! role)
  (define n (role-command role))
  (and n (find-command n) (begin (run-command/safe n) #t)))
