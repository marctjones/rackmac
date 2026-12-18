#lang racket/base
;; The command registry: the spine of the editor. Menus, the palette, keymaps and
;; help all read from it. Pure (no GUI).
(require (for-syntax racket/base syntax/parse "keymap.rkt")
         racket/list racket/string syntax/location
         "keymap.rkt" "hook.rkt" "platform.rkt" "owner.rkt" "definition-site.rkt")
(provide (struct-out command) define-command register-command!
         find-command all-commands run-command run-command/safe
         default-title command-shortcut extending-selection?
         command-enabled? command-checked? command-search-text command-search-fields command-category-label recent-commands
         default-key-strings command-menu-label
         set-command-recorder!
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
  (define old-site (set-site! 'command name site))
  (register-undo! 'command
                  (lambda ()
                    (restore-site! 'command name old-site)
                    (if old (hash-set! registry name old) (hash-remove! registry name))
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
     #`(begin
         (define (name arg ...) body ...)
         (register-command! 'name name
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
  (unless (eq? name 'command-palette)               ; the palette launching itself is not "recent"
    (set! recent (take-up-to (cons name (remq name recent)) 8))
    (set! last-run (let ([base (if (null? asked) name (list* 'run name asked))])
                     (if (extending-selection?) (list 'extend-selection base) base)))))
(define (take-up-to l n) (if (> (length l) n) (take l n) l))

;; #121 Record Actions: the one place every command passes through, so the recorder
;; (record-actions.rkt) watches here. `command-recorder` is #f unless a recording is on, so
;; the idle cost is one variable read; nothing is allocated and no parameter is consulted.
;; While recording it is (name asked-values -> (or/c #f (-> any))): given a command about to run at
;; the top level and the values it asked for, it returns #f (not recorded) or a thunk that commits
;; the step. The step is
;; committed only if the command returns normally, and the commands a recorded command runs
;; itself (Markdown Enter running Newline, say) are not recorded again, since replaying the
;; outer one repeats them. A command the recorder declines (the palette) does not hide its
;; inner calls, which is how the command picked in the palette is the one recorded.
(define command-recorder #f)
(define (set-command-recorder! r) (set! command-recorder r))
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
  (cond
    [(inside-command?) (run-command* c name given #f)]
    [else
     (define started (box #f))
     (with-handlers ([command-cancelled?
                      (lambda (_) (when (unbox started) (run-hook 'after-command name)) (void))])
       (run-command* c name given started))]))

(define (run-command* c name given started)
  (define-values (args asked) (fill-arguments c given))
  (run-hook 'before-command name)
  (define commit (and command-recorder (not (inside-recorded-command?)) (command-recorder name asked)))
  (when started (set-box! started #t))
  (parameterize ([inside-command? #t])
    (cond [commit (parameterize ([inside-recorded-command? #t]) (apply (command-proc c) args))
                  (commit)]
          [else (apply (command-proc c) args)]))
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

(define (ask-text prompt #:initial [initial ""] #:allow-empty? [allow-empty? #f] #:describe [d "text"])
  (arg-spec 'text prompt d (hasheq 'initial initial 'allow-empty? allow-empty?)))
(define (ask-number prompt #:min [mn #f] #:max [mx #f] #:integer? [int? #t] #:initial [initial #f]
                    #:describe [d (if int? "a whole number" "a number")])
  (arg-spec 'number prompt d (hasheq 'min mn 'max mx 'integer? int? 'initial initial)))
(define (ask-choice prompt items #:allow-new? [new? #f] #:describe [d "a choice"])
  (arg-spec 'choice prompt d (hasheq 'items items 'allow-new? new?)))
(define (ask-file prompt #:describe [d "a file"]) (arg-spec 'file prompt d (hasheq)))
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
    [(file note selection) (if (string? v) #t (format "Give ~a as a string" (arg-spec-description s)))]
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
     (for ([v (in-list given)] [s (in-list asked-specs)]) (check-value! c s v))
     (define remaining (list-tail asked-specs (length given)))
     (define more
       (cond
         [(null? remaining) '()]
         [(list? (current-answers))
          (for/list ([s (in-list remaining)])
            (define v (take-answer! (arg-spec-prompt s)))
            (unless v (cancel-command!))
            (check-value! c s v)
            v)]
         [argument-asker
          (define vs (argument-asker c remaining))
          (unless vs (cancel-command!))
          (for ([v (in-list vs)] [s (in-list remaining)]) (check-value! c s v))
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
