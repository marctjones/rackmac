#lang racket/base
;; The menu bar and the toolbar, built from the kernel's registry (docs/SERVICES.md §7.4, §7.5; rackmac #892).
;;
;; An extension adds to them by registering entries, with the scope they apply in:
;;
;;   (register! 'menu 'format (menu-title "F&ormat" 30))
;;   (register! 'menu-item 'sort-lines (menu-item 'sort-lines 'edit 30 10) #:scope (in-kind 'markdown))
;;   (register! 'toolbar-item 'sort-lines (toolbar-item 'sort-lines 'arrow-sort 30 10))
;;
;; The command says its title and whether it applies; the keys service (keys.rkt) says its keys. What is drawn from them is a replaceable
;; service, 'menus (the menu bar and context menus) and 'toolbar: a provider changes how the entries are drawn and nothing else.
;;
;; New, Open, Save and Close belong to the documents, not to the registry: the window gives them in.
;;
;; A command that takes a value takes what is chosen in the panel with the focus (subject-signal), and Copy copies it.
(require racket/contract/base racket/list
         (only-in "../rally/main.rkt" action action-edit action-enabled? action-keys action-title as-text bar-menu call-soon clip computed edit-menu menu-bar
                  menu-separator set-clipboard! set-menu-bar! signal signal-map signal-observe! signal-peek signal-ref signal-view toolbar)
         "../rackmac-kernel/main.rkt" "keys.rkt" "panel.rkt" "registry-changes.rkt" "workspace.rkt")

(define standard-command/c (or/c 'cut 'copy 'paste 'select-all))
;; What a menu item shows: a command by name, the documents' own entries, every panel, or editing commands that Rally has.
(define menu-content/c (or/c symbol? (list/c 'documents) (list/c 'panels) (cons/c 'standard (listof standard-command/c))))
;; A toolbar button: a command by name, or one of the documents' actions.
(define toolbar-content/c (or/c symbol? (list/c 'document (or/c 'new 'open 'save 'save-as 'close))))

(provide
 (contract-out
  [struct menu-title ([label string?] [order exact-integer?])]
  [struct menu-item ([what menu-content/c] [menu symbol?] [group exact-integer?] [order exact-integer?])]
  [struct toolbar-item ([what toolbar-content/c] [icon symbol?] [group exact-integer?] [order exact-integer?])]
  [struct menu-section ([title string?] [groups (listof list?)])]
  [install-menus! (-> #:documents list? void?)]
  [toolbar-view (-> #:document-action (-> symbol? procedure?) any/c)]
  [context-menu-for (-> view-id? list?)]
  [value-menu (-> (listof presented?) #:more (listof list?) list?)]))

(struct menu-title (label order) #:transparent)
(struct menu-item (what menu group order) #:transparent)
(struct toolbar-item (what icon group order) #:transparent)
;; What the 'menus service is given: a menu's title and its entries, which it draws as it likes. An entry is whatever a Rally
;; menu takes.
(struct menu-section (title groups) #:transparent)

(define-registry-kind menu #:key symbol? #:value menu-title? #:doc "A menu of the menu bar.")
(define-registry-kind menu-item #:key symbol? #:value menu-item? #:doc "Something a menu shows.")
(define-registry-kind toolbar-item #:key symbol? #:value toolbar-item? #:doc "A button of the toolbar.")

;; ---- the services -----------------------------------------------------------------------------------

(define (default-menu-bar sections)
  (apply menu-bar
         (for/list ([section (in-list sections)])
           (bar-menu (menu-section-title section) (with-separators (menu-section-groups section))))))
(define (default-toolbar groups) (with-separators groups))
(define (with-separators groups) (flatten (add-between groups menu-separator)))

(define (declare-slot! name contract default doc)
  (register! 'service-slot name (service-slot name contract default 20 '(everywhere) doc) #:doc doc)
  (define setting (string->symbol (format "services.~a" name)))
  (void (register! 'setting setting (make-setting-spec setting symbol? 'default #:doc (format "Which provider the service ~a uses." name)))))
(define (default-context-menu groups) (with-separators groups))
(declare-slot! 'menus (hash/c symbol? procedure? #:immutable #t)
               (hasheq 'menu-bar default-menu-bar 'context-menu default-context-menu)
               "Draws the menu bar and context menus from their entries.")
(declare-slot! 'toolbar (-> (listof list?) list?) default-toolbar "Draws the toolbar from its groups of buttons.")

;; ---- what the registry says here --------------------------------------------------------------------

;; The entries of a kind that apply, one for each key: where scopes give two, the narrowest.
(define (applying kind chain) (remove-duplicates (resolve-every kind chain) #:key entry-key))

;; Entries' values, sorted and cut into their groups.
(define (grouped entries group order)
  (define sorted
    (sort (sort entries symbol<? #:key entry-key)
          (lambda (a b) (or (< (group a) (group b)) (and (= (group a) (group b)) (< (order a) (order b)))))
          #:key entry-value))
  (map (lambda (es) (map entry-value es)) (group-by (lambda (e) (group (entry-value e))) sorted)))

;; command -> the single chords bound to it here, without arguments: what a menu can show.
(define (bound-chords chain)
  (for/fold ([chords (hasheq)]) ([(keys bound) (in-hash (bindings chain))]
                                 #:when (and (null? (cdr keys)) (null? (invocation-template-arguments bound))))
    (hash-update chords (invocation-template-command bound)
                 (lambda (so-far) (sort (cons (car keys) so-far) string<? #:key key-chord->string))
                 '())))

;; A command as it is to be shown. Plain data, so that the bar is drawn again only when what it shows changes.
(struct shown (name title chords) #:transparent)
(define (shown-command name chain chords)
  (define found (resolve 'command name chain))
  (and found (shown name (command-title (entry-value found)) (hash-ref chords name '()))))

;; The groups of the menu of a name.
(define (menu-groups name items chain chords)
  (define its (filter (lambda (e) (eq? (menu-item-menu (entry-value e)) name)) items))
  (for*/list ([group (in-list (grouped its menu-item-group menu-item-order))]
              [shown (in-value (shown-items group chain chords))]
              #:when (pair? shown))
    shown))
(define (shown-items group chain chords)
  (append*
   (for/list ([item (in-list group)])
     (define what (menu-item-what item))
     (cond [(symbol? what) (let ([command (shown-command what chain chords)]) (if command (list command) '()))]
           [(equal? what '(panels)) (shown-panels chain)]
           [else (list what)]))))
;; Every panel there is here, by title.
(struct shown-panel (name title) #:transparent)
(define (shown-panels chain)
  (sort (for/list ([e (in-list (applying 'panel chain))]) (shown-panel (entry-key e) (panel-title (entry-value e))))
        string-ci<? #:key shown-panel-title))

;; A list of (title . groups); an item of a group is a shown command or a menu item's own content.
(define (menu-plan chain)
  (define chords (bound-chords chain))
  (define items (applying 'menu-item chain))
  (define menus
    (sort (applying 'menu chain) < #:key (lambda (e) (menu-title-order (entry-value e)))))
  ;; a menu that nothing is in is not shown
  (for*/list ([m (in-list menus)]
              [groups (in-value (menu-groups (entry-key m) items chain chords))]
              #:when (pair? groups))
    (cons (menu-title-label (entry-value m)) groups)))

(define (toolbar-plan chain)
  (define chords (bound-chords chain))
  (for/list ([group (in-list (grouped (applying 'toolbar-item chain) toolbar-item-group toolbar-item-order))])
    (filter values
            (for/list ([item (in-list group)])
              (define what (toolbar-item-what item))
              (define button (if (symbol? what) (shown-command what chain chords) what))
              (and button (cons button (toolbar-item-icon item)))))))

;; ---- as Rally's actions -----------------------------------------------------------------------------

(define (context-of w) (make-context w #:view (active-view w) #:source 'menu))

;; plan of the scope chain at the front view, again after a change of the workspace or the registry.
(define (following plan)
  (define changes (registry-signal))
  (computed (lambda ()
              (signal-ref changes)
              (plan (context-scope (context-of (signal-ref workspace-signal)))))
            #:equal? equal?))

(define (applies? w view name subject)
  (define ctx (make-context w #:view (and view (view-of w view) view) #:source 'menu #:subject subject))
  (define found (resolve 'command name (context-scope ctx)))
  ;; a condition that fails has been reported by the kernel; its command stays dimmed
  (and found
       (with-handlers ([exn:fail? (lambda (_) #f)]) ((command-applies (entry-value found)) ctx))
       #t))

(define (front-view) (active-view (signal-peek workspace-signal)))
;; target: which view it runs in, asked when it runs. subject: a signal of what it acts on there.
(define (command-action command source #:icon [icon #f] #:target [target front-view] #:subject [subject subject-signal])
  (define name (shown-name command))
  (action name (shown-title command)
          #:keys (map chord->shortcut (shown-chords command))
          #:enabled? (signal-map (lambda (w s) (applies? w (target) name s)) workspace-signal subject)
          ;; the standard editing commands of those names, which a focused field takes first
          #:edit (and (memq name '(undo redo)) name)
          #:icon icon
          #:run (lambda () (run! (target) name #:source source #:subject (signal-peek subject)))))

;; Shows a panel or hides it; checked while a person sees it.
(define (panel-action p source)
  (define name (shown-panel-name p))
  (action name (shown-panel-title p)
          #:checked? (signal-map (lambda (w) (panel-in-front? (shown-layout w) name)) workspace-signal)
          #:run (lambda () (run! (front-view) 'show-panel #:source source name))))

;; Rally's editing commands. A text has Copy for itself; what is chosen in a panel is copied here.
(define (standard-actions commands #:subject [subject subject-signal])
  (for/list ([a (in-list (edit-menu #:commands commands))])
    (if (and (not (eq? a menu-separator)) (eq? (action-edit a) 'copy))
        (action 'copy (action-title a) #:edit 'copy #:keys (action-keys a)
                #:enabled? (signal-map (lambda (s) (pair? (subject-values s))) subject)
                #:run (lambda () (set-clipboard! (clip (as-text (subject-text (signal-peek subject)))))))
        a)))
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

(define (entries-of-group group documents source #:target [target front-view])
  (flatten
   (for/list ([item (in-list group)])
     (cond [(shown? item) (command-action item source #:target target)]
           [(shown-panel? item) (panel-action item source)]
           [(equal? item '(documents)) documents]
           [else (standard-actions (cdr item))]))))

(define (menu-sections plan documents)
  (for/list ([menu (in-list plan)])
    (menu-section (car menu) (for/list ([group (in-list (cdr menu))]) (entries-of-group group documents 'menu)))))

(define (toolbar-groups plan document-action)
  (for/list ([group (in-list plan)])
    (for/list ([button (in-list group)])
      (define what (car button))
      (cond [(shown? what) (command-action what 'toolbar #:icon (cdr button))]
            [else
             (define it (document-action (cadr what)))
             (action (cadr what) (action-title it) #:enabled? (action-enabled? it) #:icon (cdr button) #:run it)]))))

(define (provider service)
  (service-ref service (context-scope (context-of (signal-peek workspace-signal)))))

(define stop-menus void)
;; Sets the application's menu bar, and sets it again when what it shows changes. documents: the File entries of the
;; documents.
(define (install-menus! #:documents documents)
  (define plan (following menu-plan))
  (define (show! now) (set-menu-bar! ((hash-ref (provider 'menus) 'menu-bar) (menu-sections now documents))))
  (stop-menus)
  (show! (signal-peek plan))
  ;; at the loop's next turn: the change may be told in the middle of a command
  (set! stop-menus (signal-observe! plan (lambda (now) (call-soon (lambda () (show! now)))))))

;; The toolbar as an element of the window.
(define (toolbar-view #:document-action document-action)
  (signal-view (following toolbar-plan)
               (lambda (plan) (toolbar ((provider 'toolbar) (toolbar-groups plan document-action)) #:name "Main"))))

;; What a right click in a view offers, asked at the click: the items of the menu 'context where the view is.
(define (context-menu-for view)
  (define chain (context-scope (make-context (signal-peek workspace-signal) #:view view #:source 'context-menu)))
  (define groups (menu-groups 'context (applying 'menu-item chain) chain (bound-chords chain)))
  ((hash-ref (service-ref 'menus chain) 'context-menu)
   (for/list ([group (in-list groups)])
     (entries-of-group group '() 'context-menu #:target (lambda () view)))))

;; What a right click on values in a panel offers: the commands that take them, the default first, then Copy and Select All.
;; more: the panel's own groups, after those.
(define (value-menu chosen #:more more)
  (define acts-on (chosen-subject chosen))
  (define ctx (make-context (signal-peek workspace-signal) #:view (front-view) #:source 'context-menu #:subject acts-on))
  (define chain (context-scope ctx))
  (define chords (bound-chords chain))
  (define commands (if (null? chosen) '() (commands-for ctx chosen)))
  (define groups
    (list* (for/list ([c (in-list commands)])
             (command-action (shown-command (command-name c) chain chords) 'context-menu #:subject (signal acts-on)))
           (standard-actions '(copy select-all) #:subject (signal acts-on))
           more))
  ((hash-ref (service-ref 'menus chain) 'context-menu) (filter pair? groups)))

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
(register! 'menu-item 'context-undo (menu-item 'undo 'context 10 10))
(register! 'menu-item 'context-redo (menu-item 'redo 'context 10 20))
(register! 'menu-item 'context-clipboard (menu-item '(standard cut copy paste select-all) 'context 20 10))
(register! 'toolbar-item 'new (toolbar-item '(document new) 'document-add 10 10))
(register! 'toolbar-item 'open (toolbar-item '(document open) 'folder-open 10 20))
(register! 'toolbar-item 'save (toolbar-item '(document save) 'save 10 30))
(register! 'toolbar-item 'undo (toolbar-item 'undo 'arrow-undo 20 10))
(register! 'toolbar-item 'redo (toolbar-item 'redo 'arrow-redo 20 20))
