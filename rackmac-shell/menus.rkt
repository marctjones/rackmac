#lang racket/base
;; The menu bar, the menus of a right click and the toolbar, from the kernel's registry (docs/SERVICES.md §7.4, §7.5; rackmac #892, #942).
;;
;; A part adds to them by registering entries (their structs are in entries.rkt), with the scope they apply in:
;;
;;   (register! 'menu 'format (menu-title "F&ormat" 30))
;;   (register! 'menu-item 'sort-lines (menu-item 'sort-lines 'edit 30 10) #:scope (in-kind 'markdown))
;;   (register! 'toolbar-item 'sort-lines (toolbar-item 'sort-lines 'arrow-sort 30 10))
;;
;; The command says its title and whether it applies; the keys service (keys.rkt) says its keys. An item runs its command with the
;; person's power, as a key does, so a part adds its own commands, and another's only when it was given that one to call.
;;
;; How the entries are arranged is said by the services 'menus and 'toolbar, a part (rackmac-parts/menus). It is told what there is,
;; as data, and gives an arrangement as data (entries.rkt), when what there is changes and not at each key. The menus are made here, so a part that arranges a command
;; needs no grant for it. Without that part everything is there, in its order and without lines between the groups.
;;
;; New, Open, Save As and Close belong to the documents, not to the registry: the window gives them in. Save is a command (#1049).
;;
;; A command that takes a value takes what is chosen in the panel with the focus (subject-signal), and Copy copies it.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" action action-edit action-enabled? action-id action-keys action-title action? bar-menu button? call-soon computed edit-menu
                  menu-bar menu-separator off-because set-menu-bar! set-property! signal signal? signal-map signal-observe! signal-peek signal-ref signal-view submenu toolbar)
         (only-in "../rally/rally/transfer.rkt" as-text clip set-clipboard!)
         (only-in "../rally/rally/element.rkt" action-ready? element-descendants element-root-of element? root-edits root-perform!) "../rally/rally/draw.rkt"
         "../rackmac-kernel/main.rkt" "entries.rkt" "keys.rkt" "panel.rkt" "registry-changes.rkt" "toolbar-choice.rkt" "workspace.rkt")

(provide
 (struct-out menu-title) (struct-out menu-item) (struct-out toolbar-item)
 (contract-out
  ;; tabs: a signal of an entry for each open document. always: menus that come last, whatever the service gives.
  [install-menus! (->* (#:documents (-> list?)) (#:tabs (or/c #f signal?) #:always (listof any/c)) void?)]
  [toolbar-view (-> #:document-action (-> symbol? procedure?) any/c)]
  [context-menu-for (-> view-id? list?)]
  [value-menu (->* ((listof presented?)) (#:more (listof list?) #:standard (listof symbol?)) list?)]
  [commands-apply (-> context? (-> command? boolean?))]
  [actions-to-find (-> element? list?)]))   ; Rally's editing commands, and showing each panel, for Find a Command

;; Only a command by name can be another's. The rest is the window's own, under its own titles.
(define ((access-by what) r e)
  (define name (command-in (what (entry-value e))))
  (if name (access-to-run r (list name) (entry-owner e)) 'anyone))
(define (command-in what)
  (cond [(symbol? what) what]
        [(memq (first what) '(choices when-it-applies)) (second what)]
        [else #f]))
(define-registry-kind menu #:key symbol? #:value menu-title? #:doc "A menu of the menu bar.")
(define-registry-kind menu-item #:key symbol? #:value menu-item? #:access (access-by menu-item-what) #:doc "Something a menu shows.")
(define-registry-kind toolbar-item 
  #:key symbol? #:value (struct/c toolbar-item any/c (or/c #f icon-name?) any/c any/c)   ; Rally draws no toolbar with a picture that it does not have
  #:access (access-by toolbar-item-what) #:doc "A button of the toolbar.")

;; ---- the services -----------------------------------------------------------------------------------

;; What an arrangement may hold: what was offered, lines, and menus where there may be some.
(define ((arranges? offers menus?) v)
  (define keys (map offered-key offers))
  (let ok? ([v v])
    (and (list? v)
         (for/and ([e (in-list v)])
           (or (eq? e 'separator) (memv e keys) (and menus? (menu-section? e) (ok? (menu-section-entries e)))))
         #t)))
(define (arrangement/c offers menus?) (flat-named-contract 'arrangement-of-what-was-offered (arranges? offers menus?)))
(define (sections/c offers) (and/c (listof menu-section?) (arrangement/c offers #t)))

(define (plain-menu-bar menus offers)
  (for*/list ([m (in-list menus)]
              [its (in-value (filter (lambda (o) (eq? (offered-menu o) (menu-heading-name m))) offers))]
              #:when (pair? its))
    (menu-section (menu-heading-title m) (map offered-key its))))
(define (plain-list offers) (map offered-key offers))

(define (declare-slot! name contract default doc)
  (register! 'service-slot name (make-service-slot name contract default #:deadline 100 #:doc doc) #:doc doc)
  (define setting (string->symbol (format "services.~a" name)))
  (void (register! 'setting setting (make-setting-spec setting symbol? 'default #:doc (format "Which provider the service ~a uses." name)))))
(declare-slot! 'menus
               (and/c (flat-named-contract 'both-operations (lambda (h) (and (hash? h) (equal? (sort (hash-keys h) symbol<?) '(context-menu menu-bar)))))
                      (hash/dc [operation symbol?]
                               [_ (operation)
                                  (if (eq? operation 'menu-bar)
                                      (->i ([menus (listof menu-heading?)] [offers (listof offered?)]) [result (offers) (sections/c offers)])
                                      (->i ([offers (listof offered?)]) [result (offers) (arrangement/c offers #t)]))]
                               #:immutable #t #:kind 'impersonator))
               (hasheq 'menu-bar plain-menu-bar 'context-menu plain-list)
               "Arranges the menu bar and the menus of a right click.")
(declare-slot! 'toolbar (->i ([offers (listof offered?)]) [result (offers) (arrangement/c offers #f)]) plain-list "Arranges the toolbar.")

;; ---- what there is here -----------------------------------------------------------------------------

;; The entries of a kind that apply, one for each key: where scopes give two, the narrowest.
(define (applying kind chain) (remove-duplicates (resolve-every kind chain) #:key entry-key))

;; What an offer stands for: one of these, or an entry of a Rally menu that the window gave. All are plain data or stay the same, so that a
;; menu is made again only when what it shows changes.
(struct shown (name title chords) #:transparent)    ; a command
(struct shown-panel (name title) #:transparent)
(struct standard (command title) #:transparent)     ; an editing command of Rally's
(struct tool (what icon) #:transparent)             ; one of these with its picture, or #f, for the toolbar

(define (shown-command name chain chords)
  (define found (resolve 'command name chain))
  (define note (always-limited name chain))
  (define title (and found (command-title (entry-value found))))
  (and found (shown name (if note (string-append title " (" note ")") title) (hash-ref chords name '()))))
;; Why a command can do nothing in documents of this kind, in a word or two, or #f. One that depends on more is not said here: the menus are not made again while somebody types.
(define (always-limited name chain)
  (for/or ([e (in-list (resolve-all 'command-limit name chain))]) (and (not (command-limit-when (entry-value e))) (command-limit-note (entry-value e)))))
(define (shown-panels chain)
  (sort (for/list ([e (in-list (applying 'panel chain))]) (shown-panel (entry-key e) (panel-title (entry-value e))))
        string-ci<? #:key shown-panel-title))
(define (standard-groups commands)
  (for/list ([group (in-list (between-lines (edit-menu #:commands commands)))])
    (for/list ([a (in-list group)]) (standard (action-edit a) (action-title a)))))
;; A Rally menu's entries, cut where it has a line.
(define (between-lines entries)
  (define-values (group rest) (splitf-at entries (lambda (e) (not (eq? e menu-separator)))))
  (if (null? rest) (list group) (cons group (between-lines (cdr rest)))))

;; Everything offered, with what each stands for: things is a hash from the offer's key.
(struct plan (menus offers things provider) #:transparent)

;; found: a list of (list menu group order thing). Those that go equally keep their order.
(define (make-plan menus found provider)
  (define in-order (sort (sort found < #:key third) < #:key second))
  (define-values (offers things)
    (for/lists (offers things) ([f (in-list in-order)] [key (in-naturals)])
      (define thing (fourth f))
      (define-values (kind name title) (facts-of (if (tool? thing) (tool-what thing) thing)))
      (values (offered key kind name title (first f) (second f)) thing)))
  (plan menus offers (for/hasheqv ([thing (in-list things)] [key (in-naturals)]) (values key thing)) provider))
(define (facts-of thing)
  (cond [(shown? thing) (values 'command (shown-name thing) (shown-title thing))]
        [(shown-panel? thing) (values 'panel (shown-panel-name thing) (shown-panel-title thing))]
        [(standard? thing) (values 'edit (standard-command thing) (standard-title thing))]
        [(action? thing) (values 'document (action-id thing) (action-title thing))]
        [(chosen-value? thing) (values 'command (chosen-value-command thing) (chosen-value-title thing))]
        [else (values 'document 'more "")]))   ; a menu that changes by itself, such as that of the recent files

(define (menu-offers entries documents tabs chain chords [at-click #f])
  (for*/list ([e (in-list (sort entries symbol<? #:key entry-key))]
              [item (in-value (entry-value e))]
              [(group part) (in-indexed (things-of (menu-item-what item) documents tabs chain chords at-click))]
              [thing (in-list group)])
    ;; the lines in the window's own entries make groups inside the item's
    (list (menu-item-menu item) (+ (menu-item-group item) (/ part 100)) (menu-item-order item) thing)))
;; at-click: the context of a right click, or #f for a menu that is always there.
(define (things-of what documents tabs chain chords at-click)
  (cond [(symbol? what) (list (filter values (list (shown-command what chain chords))))]
        [(equal? what '(panels)) (list (shown-panels chain))]
        [(equal? what '(documents)) (between-lines documents)]
        [(equal? what '(open-documents)) (if tabs (list (list tabs)) '())]
        [(eq? (first what) 'standard) (standard-groups (cdr what))]
        ;; a menu that is always there keeps its items where they are, grey when they do not apply
        [(and (not at-click) (eq? (first what) 'when-it-applies)) (things-of (second what) documents tabs chain chords at-click)]
        [(not at-click) '()]
        [else
         (define found (resolve 'command (second what) chain))
         (define c (and found (entry-value found)))
         (cond [(not (and c ((commands-apply at-click) c))) '()]
               [(eq? (first what) 'choices) (list (chosen-values c at-click))]
               [else (list (list (shown-command (second what) chain chords)))])]))
;; The command with each value that its first argument could have here, the first few.
(struct chosen-value (command place title value) #:transparent)
(define most-choices 6)
(define (chosen-values c ctx)
  (define candidates (and (pair? (command-arguments c)) (presentation-type-candidates (argument-type (first (command-arguments c))))))
  ;; a part's that fails has been reported by the kernel, and the rest of the menu is still there
  (define all (with-handlers ([exn:fail? (lambda (_) '())]) (for/list ([v (if candidates (candidates ctx) '())] [_ (in-range most-choices)]) v)))
  (for/list ([given (in-list all)] [place (in-naturals)])
    (define v (if (presented? given) (presented-value given) given))
    (chosen-value (command-name c) place (present-title v) v)))

(define (menu-plan chain documents tabs)
  (define titles (sort (applying 'menu chain) < #:key (lambda (e) (menu-title-order (entry-value e)))))
  (define names (map entry-key titles))
  (define offers (menu-offers (applying 'menu-item chain) documents tabs chain (bound-chords chain)))
  (define (place menu) (index-of names menu))
  (make-plan (for/list ([e (in-list titles)]) (menu-heading (entry-key e) (menu-title-label (entry-value e))))
             (filter (lambda (o) (place (first o))) offers)
             (provider-of 'menus chain)))

(define (toolbar-plan chain document-action)
  (define chords (bound-chords chain))
  (define usual
    (for*/list ([e (in-list (sort (applying 'toolbar-item chain) symbol<? #:key entry-key))]
                [item (in-value (entry-value e))]
                [what (in-value (toolbar-item-what item))]
                [thing (in-value (if (symbol? what) (shown-command what chain chords) (document-action (cadr what))))]
                #:when thing)
      (list #f (toolbar-item-group item) (toolbar-item-order item) (tool thing (toolbar-item-icon item)))))
  (define (name-of f) (tool-name (fourth f)))
  (define added
    (for*/list ([name (in-list (added-to-toolbar chain))]
                #:unless (memq name (map name-of usual))
                [thing (in-value (shown-command name chain chords))]
                #:when thing)
      (list #f added-group 0 (tool thing (picture-of name)))))
  (define off (taken-off-toolbar chain))
  (define all (filter-not (lambda (f) (memq (name-of f) off)) (append usual added)))
  (define places (sort (sort all < #:key third) < #:key second))
  ;; each takes the group and the order of the place it comes to
  (define arranged (for/list ([place (in-list places)] [f (in-list (in-persons-order chain places name-of))]) (list #f (second place) (third place) (fourth f))))
  (make-plan '() arranged (provider-of 'toolbar chain)))
(define added-group 1000)      ; after every part's
(define (tool-name t) (let-values ([(_kind name _title) (facts-of (tool-what t))]) name))
;; A command that some part has a button for, over another kind of document, has that one's picture.
(define (picture-of command)
  (for/first ([e (in-list (registry-entries 'toolbar-item))] #:when (eq? (toolbar-item-what (entry-value e)) command)) (toolbar-item-icon (entry-value e))))

;; ---- as Rally's actions -----------------------------------------------------------------------------

;; Tells of a command whether it applies there: #t, #f, or the limit that it has there. Commands with the same condition are asked once.
(define (commands-answer ctx)
  (define answers (make-hash))     ; condition -> boolean
  (define limit (limits-at ctx))
  (lambda (c)
    ;; a condition that fails has been reported by the kernel; its command does not apply
    (or (limit (command-name c))
        (hash-ref! answers (command-condition c) (lambda () (with-handlers ([exn:fail? (lambda (_) #f)]) (and ((command-applies c) ctx) #t)))))))
(define (commands-apply ctx) (let ([answer (commands-answer ctx)]) (lambda (c) (eq? (answer c) #t))))
;; Which commands apply as things are now: for all the items of one menu bar, toolbar or menu. Every letter that is typed asks this of every command in the menu bar and the
;; toolbar, and nearly always each answers as before. So the answers are one signal's value, and what an item shows is worked out again only when one of them is another.
;; An answer is #t, #f, or an off-because with what the command's limit says, which Rally shows and says to assistive technology.
;; names: name -> #t, of the items. one: asks about one name, as answers do. at-once: a signal of whether a command applies that does not wait until the person stops typing.
(struct applying-commands (names answers one at-once))
(define (applying-now #:target [target front-view] #:subject [subject subject-signal])
  (define names (make-hasheq))
  ;; what is set is in the registry too, and a command can apply by it
  (define (which) (which-apply (signal-ref settled-signal) (target) (signal-ref subject) (signal-ref (registry-signal))))
  (applying-commands names
                     (computed (lambda () (let ([applies? (which)]) (for/hasheq ([name (in-list (hash-keys names))]) (values name (applies? name))))))
                     (lambda (name) ((which) name))
                     (lambda (name) (computed (lambda () (signal-ref (registry-signal)) ((which-apply-at (signal-ref workspace-signal) (target) (signal-ref subject)) name))))))
(define (applies-signal now name)
  (hash-set! (applying-commands-names now) name #t)
  ;; an item that came after the answers were given is asked about by itself
  (signal-map (lambda (answers) (hash-ref answers name (lambda () ((applying-commands-one now) name)))) (applying-commands-answers now)))
;; Name -> the answer, each asked once. The last one is kept, since the menu bar and the toolbar ask about the same place. Only the window's thread uses it.
(define last-asked (list #f #f #f #f #f))
(define (which-apply w view subject generation)
  (define asked (list w view subject generation))
  (unless (andmap eqv? asked (cdr last-asked)) (set! last-asked (cons (which-apply-at w view subject) asked)))
  (car last-asked))
(define (which-apply-at w view subject)
  (define ctx (make-context w #:view (and view (view-of w view) view) #:source 'menu #:subject subject))
  (define answer-of (commands-answer ctx))
  (define answers (make-hasheq))
  (define (answer name)
    (define found (resolve 'command name (context-scope ctx)))
    (define its (and found (answer-of (entry-value found))))
    (if (command-limit? its) (off-because (command-limit-why its)) its))
  (lambda (name) (hash-ref! answers name (lambda () (answer name)))))

(define (front-view) (active-view (signal-peek workspace-signal)))
;; now: as applying-now gives it, for the same target and subject. target: which view it runs in, asked when it runs. subject: a signal of what it acts on there.
(define (command-action command source now #:icon [icon #f] #:target [target front-view] #:subject [subject subject-signal])
  (define name (shown-name command))
  (define edit (and (memq name '(undo redo)) name))
  (action name (shown-title command)
          #:keys (map chord->shortcut (shown-chords command))
          ;; Rally hears the key of an editing command here and nowhere after, so one that did not apply before the last letter was lost
          #:enabled? (if edit ((applying-commands-at-once now) name) (applies-signal now name))
          ;; the standard editing commands of those names, which a focused field takes first
          #:edit edit
          #:icon icon
          #:run (lambda () (run-in-focus! (target) name #:source source #:subject (signal-peek subject)))))

;; Shows a panel or hides it; checked while a person sees it.
(define (panel-action p source)
  (define name (shown-panel-name p))
  (action name (shown-panel-title p)
          #:checked? (signal-map (lambda (w) (panel-in-front? (shown-layout w) name)) workspace-signal)
          #:run (lambda () (run-from-window! (front-view) 'show-panel #:source source name))))

;; One of Rally's editing commands. A text has Copy for itself; what is chosen in a panel is copied here.
(define (standard-action s #:subject [subject subject-signal])
  (define a (first (edit-menu #:commands (list (standard-command s)))))
  (define name (action-edit a))
  (define (with enabled? run) (action name (action-title a) #:edit name #:keys (action-keys a) #:enabled? enabled? #:run run))
  (case name
    [(copy)
     (with (signal-map (lambda (s) (pair? (subject-values s))) subject)
           (lambda () (unless (and (eq? subject subject-signal) (do-in-focus! 'copy)) (set-clipboard! (clip (as-text (subject-text (signal-peek subject))))))))]
    [(cut paste) (with (focus-does? name) (lambda () (void (do-in-focus! name))))]
    [else a]))
(define (subject-values s)
  (if (null? (subject-selection s)) (filter values (list (subject-focus s))) (subject-selection s)))
;; Their text, one line a row. A part of another that is chosen too is in that one's text (docs/PRESENTATIONS.md §7.1).
(define (subject-text s)
  (define chosen (subject-values s))
  (define places (for/hash ([p (in-list chosen)]) (values (presented-address p) #t)))
  (define (inside-another? p)
    (define where (presented-address p))
    (define path (address-path where))
    (for/or ([n (in-range (length path))]) (hash-ref places (address (address-root where) (take path n)) #f)))
  (parts->text (map presented-value (filter-not inside-another? chosen))))

;; What a menu or the toolbar shows for a thing.
(define (drawn thing source now #:target [target front-view] #:subject [subject subject-signal])
  (cond [(shown? thing) (command-action thing source now #:target target #:subject subject)]
        [(shown-panel? thing) (panel-action thing source)]
        [(standard? thing) (standard-action thing #:subject subject)]
        [(chosen-value? thing)
         (action (string->symbol (format "~a-~a" (chosen-value-command thing) (chosen-value-place thing))) (chosen-value-title thing)
                 #:run (lambda () (run-in-focus! (target) (chosen-value-command thing) #:source source #:subject (signal-peek subject) (chosen-value-value thing))))]
        [(tool? thing)
         (define what (tool-what thing))
         (if (shown? what)
             (command-action what source now #:icon (tool-icon thing))
             (action (action-id what) (action-title what) #:enabled? (action-enabled? what) #:icon (tool-icon thing) #:run what))]
        [else thing]))

;; An arrangement of the service's as entries of a Rally menu. draw: from a thing to its entry.
(define (as-entries arrangement things draw)
  (let entries ([arrangement arrangement])
    (for/list ([e (in-list arrangement)])
      (cond [(eq? e 'separator) menu-separator]
            [(menu-section? e) (submenu (menu-section-title e) (entries (menu-section-entries e)))]
            [else (draw (hash-ref things e))]))))

(define (front-chain) (chain-at (signal-peek workspace-signal) (front-view)))

(define stop-menus void)
;; Sets the application's menu bar, and sets it again when what it shows changes. documents: gives the File entries of the
;; documents, which are the same ones for as long as nothing about them changed.
(define (install-menus! #:documents documents #:tabs [tabs #f] #:always [always '()])
  (define now (following (lambda (chain) (menu-plan chain (documents) tabs)) active-view))
  (define (show! p)
    (define-values (things applies) (values (plan-things p) (applying-now)))
    (define sections ((hash-ref (service-ref 'menus (front-chain)) 'menu-bar) (plan-menus p) (plan-offers p)))
    (set-menu-bar!
     (apply menu-bar
            (append (for/list ([s (in-list sections)])
                      (bar-menu (menu-section-title s) (as-entries (menu-section-entries s) things (lambda (t) (drawn t 'menu applies)))))
                    always))))
  (stop-menus)
  (show! (signal-peek now))
  ;; at the loop's next turn: the change may be told in the middle of a command
  (set! stop-menus (signal-observe! now (lambda (p) (call-soon (lambda () (show! p)))))))

;; The toolbar as an element of the window.
(define (toolbar-view #:document-action document-action)
  (signal-view (following (lambda (chain) (toolbar-plan chain document-action)) active-view)
               (lambda (p)
                 (define arrangement ((service-ref 'toolbar (front-chain)) (plan-offers p)))
                 (define applies (applying-now))
                 (define names (for/list ([e (in-list arrangement)] #:unless (eq? e 'separator)) (tool-name (hash-ref (plan-things p) e))))
                 (define bar
                   (toolbar (as-entries arrangement (plan-things p) (lambda (t) (drawn t 'toolbar applies))) #:name "Main"
                            #:context-menu (lambda () (list (add-action) (usual-action)))))
                 ;; Rally makes a button of each action, in this order; what has no room goes in a menu, with no menu of its own.
                 (for ([el (in-list (filter button? (element-descendants bar)))] [name (in-list names)])
                   (set-property! el 'context-menu (lambda () (button-menu name names))))
                 bar)))
(define (button-menu name names)
  (define at (index-of names name))
  (list (action 'toolbar-left "Move Left" #:enabled? (positive? at) #:run (lambda () (move-in-toolbar! name -1 names)))
        (action 'toolbar-right "Move Right" #:enabled? (< at (sub1 (length names))) #:run (lambda () (move-in-toolbar! name 1 names)))
        (action 'toolbar-off "Take Off Toolbar" #:run (lambda () (take-off-toolbar! name)))
        menu-separator (add-action) (usual-action)))
(define (add-action) (action 'toolbar-add "Add to Toolbar\u2026" #:run (lambda () (void (run-from-window! (front-view) 'add-to-toolbar)))))
(define (usual-action) (action 'toolbar-usual "Usual Buttons" #:enabled? (toolbar-changed?) #:run usual-toolbar!))

;; What a right click in a view offers, asked at the click: the items of the menu 'context where the view is.
(define (context-menu-for view)
  (define chain (chain-at (signal-peek workspace-signal) view))
  (define items (filter (lambda (e) (eq? (menu-item-menu (entry-value e)) 'context)) (applying 'menu-item chain)))
  (define (target) view)
  (define applies (applying-now #:target target))
  (context-entries chain (menu-offers items '() #f chain (bound-chords chain) (make-context (signal-peek workspace-signal) #:view view #:source 'context-menu))
                   (lambda (t) (drawn t 'context-menu applies #:target target))))
(define (context-entries chain found draw)
  (define p (make-plan '() found #f))
  (as-entries ((hash-ref (service-ref 'menus chain) 'context-menu) (plan-offers p)) (plan-things p) draw))

;; What a right click on values in a panel offers: the commands that take them, the default first, then Copy and Select All.
;; more: the panel's own groups, after those.
(define (value-menu chosen #:more [more '()] #:standard [standard '(copy select-all)])
  (define acts-on (chosen-subject chosen))
  (define ctx (make-context (signal-peek workspace-signal) #:view (front-view) #:source 'context-menu #:subject acts-on))
  (define chain (context-scope ctx))
  (define chords (bound-chords chain))
  (define commands (if (null? chosen) '() (commands-for ctx chosen)))
  (define groups
    (append (list (filter values (for/list ([c (in-list commands)]) (shown-command (command-name c) chain chords))))
            (standard-groups standard)
            more))
  (define found (for*/list ([(group n) (in-indexed groups)] [(thing place) (in-indexed group)]) (list 'context n place thing)))
  (define subject (signal acts-on))
  (define applies (applying-now #:subject subject))
  (context-entries chain found (lambda (t) (drawn t 'context-menu applies #:subject subject))))

;; What can be done now that no command of the registry is. An editing command goes to what has the keyboard, once that has it again.
(define (actions-to-find in-window)
  (define root (element-root-of in-window))
  (define edits (root-edits root))
  (append
   (for*/list ([s (in-list (append* (standard-groups '(cut copy paste select-all))))]
               [a (in-value (standard-action s))]
               #:when (action-ready? a edits))
     (action (action-id a) (action-title a) #:keys (action-keys a) #:run (lambda () (root-perform! root a))))
   (for/list ([p (in-list (shown-panels (front-chain)))])
     (define shows? (panel-in-front? (shown-layout (signal-peek workspace-signal)) (shown-panel-name p)))
     (action (shown-panel-name p) (string-append (if shows? "Hide " "Show ") (shown-panel-title p)) #:run (panel-action p 'palette)))))

;; ---- the shell's own entries ------------------------------------------------------------------------

(register! 'menu 'file (menu-title "&File" 10))
(register! 'menu 'edit (menu-title "&Edit" 20))
(register! 'menu 'view (menu-title "&View" 30))
(register! 'menu-item 'documents (menu-item '(documents) 'file 10 10))
(register! 'menu-item 'undo (menu-item 'undo 'edit 10 10))
(register! 'menu-item 'redo (menu-item 'redo 'edit 10 20))
(register! 'menu-item 'clipboard (menu-item '(standard cut copy paste select-all) 'edit 20 10))
(register! 'menu-item 'show-markdown-source (menu-item 'show-markdown-source 'view 10 10))
(register! 'menu-item 'panels (menu-item '(panels) 'view 20 10))
(register! 'menu 'window (menu-title "&Window" 85))
(register! 'menu-item 'open-documents (menu-item '(open-documents) 'window 20 10))
(register! 'menu-item 'context-undo (menu-item 'undo 'context 10 10))
(register! 'menu-item 'context-redo (menu-item 'redo 'context 10 20))
(register! 'menu-item 'context-clipboard (menu-item '(standard cut copy paste select-all) 'context 20 10))
(register! 'toolbar-item 'new (toolbar-item '(document new) 'document-add 10 10))
(register! 'toolbar-item 'open (toolbar-item '(document open) 'folder-open 10 20))
(register! 'toolbar-item 'save (toolbar-item 'save 'save 10 30))
(register! 'toolbar-item 'undo (toolbar-item 'undo 'arrow-undo 20 10))
(register! 'toolbar-item 'redo (toolbar-item 'redo 'arrow-redo 20 20))
