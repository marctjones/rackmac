#lang racket/base
;; The menu bar and the toolbar, built from the kernel's registry (docs/SERVICES.md §7.4, §7.5; rackmac #892).
;;
;; An extension adds to them by registering entries, with the scope they apply in:
;;
;;   (register! 'menu 'format (menu-title "F&ormat" 30))
;;   (register! 'menu-item 'sort-lines (menu-item 'sort-lines 'edit 30 10) #:scope (in-kind 'markdown))
;;   (register! 'toolbar-item 'sort-lines (toolbar-item 'sort-lines 'arrow-sort 30 10))
;;   (register! 'key-binding (key-chord "Mod+Shift+L") (invocation-template 'sort-lines '()))
;;
;; The command says its title and whether it applies; a key-binding says its keys. What is drawn from them is a replaceable
;; service, 'menus and 'toolbar: a provider changes how the entries are drawn and nothing else.
;;
;; New, Open, Save and Close belong to the documents, not to the registry: the window gives them in.
(require racket/contract/base racket/list
         (only-in "../rally/main.rkt" action action-enabled? action-title bar-menu call-soon computed edit-menu menu-bar
                  menu-separator set-menu-bar! signal signal-map signal-observe! signal-peek signal-post! signal-ref signal-view
                  toolbar)
         "../rackmac-kernel/main.rkt" "workspace.rkt")

(define standard-command/c (or/c 'cut 'copy 'paste 'select-all))
;; What a menu item shows: a command by name, the documents' own entries, or editing commands that Rally has.
(define menu-content/c (or/c symbol? (list/c 'documents) (cons/c 'standard (listof standard-command/c))))
;; A toolbar button: a command by name, or one of the documents' actions.
(define toolbar-content/c (or/c symbol? (list/c 'document (or/c 'new 'open 'save 'save-as 'close))))

(provide
 (contract-out
  [struct menu-title ([label string?] [order exact-integer?])]
  [struct menu-item ([what menu-content/c] [menu symbol?] [group exact-integer?] [order exact-integer?])]
  [struct toolbar-item ([what toolbar-content/c] [icon symbol?] [group exact-integer?] [order exact-integer?])]
  [struct menu-section ([title string?] [groups (listof list?)])]
  [install-menus! (-> #:documents list? void?)]
  [toolbar-view (-> #:document-action (-> symbol? procedure?) any/c)]))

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
(declare-slot! 'menus (-> (listof menu-section?) any/c) default-menu-bar "Draws the menu bar from its entries.")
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

;; command -> the chords bound to it here, without arguments.
(define (bound-chords chain)
  (for/fold ([chords (hasheq)]) ([e (in-list (applying 'key-binding chain))])
    (define bound (entry-value e))
    (if (null? (invocation-template-arguments bound))
        (hash-update chords (invocation-template-command bound) (lambda (so-far) (append so-far (list (entry-key e)))) '())
        chords)))

;; A command as it is to be shown. Plain data, so that the bar is drawn again only when what it shows changes.
(struct shown (name title chords) #:transparent)
(define (shown-command name chain chords)
  (define found (resolve 'command name chain))
  (and found (shown name (command-title (entry-value found)) (hash-ref chords name '()))))

;; A list of (title . groups); an item of a group is a shown command or a menu item's own content.
(define (menu-plan chain)
  (define chords (bound-chords chain))
  (define items (applying 'menu-item chain))
  (define menus
    (sort (applying 'menu chain) < #:key (lambda (e) (menu-title-order (entry-value e)))))
  ;; a menu that nothing is in is not shown
  (for*/list ([m (in-list menus)]
              [its (in-value (filter (lambda (e) (eq? (menu-item-menu (entry-value e)) (entry-key m))) items))]
              #:when (pair? its))
    (cons (menu-title-label (entry-value m))
          (for/list ([group (in-list (grouped its menu-item-group menu-item-order))])
            (filter values
                    (for/list ([item (in-list group)])
                      (define what (menu-item-what item))
                      (if (symbol? what) (shown-command what chain chords) what)))))))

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

;; The signal that changes when an entry is added or taken away.
(define registry-changes #f)
(define (registry-signal)
  (unless registry-changes
    (define generation (registry-generation (current-registry)))
    (define changes (signal generation))
    (set! registry-changes changes)
    (void (thread (lambda ()
                    (let loop ([seen generation])
                      (define now (registry-generation (sync (registry-evt seen))))
                      (signal-post! changes now)
                      (loop now))))))
  registry-changes)

;; plan of the scope chain at the front view, again after a change of the workspace or the registry.
(define (following plan)
  (define changes (registry-signal))
  (computed (lambda ()
              (signal-ref changes)
              (plan (context-scope (context-of (signal-ref workspace-signal)))))
            #:equal? equal?))

(define (applies? w name)
  (define ctx (context-of w))
  (define found (resolve 'command name (context-scope ctx)))
  ;; a condition that fails has been reported by the kernel; its command stays dimmed
  (and found
       (with-handlers ([exn:fail? (lambda (_) #f)]) ((command-applies (entry-value found)) ctx))
       #t))

(define (chord->shortcut chord)
  (define name (key-chord-key chord))
  (define key
    (case name
      [("Space") #\space]
      [("Plus") #\+]
      [("PageUp") 'page-up]
      [("PageDown") 'page-down]
      [else (if (= (string-length name) 1)
                (char-downcase (string-ref name 0))
                (string->symbol (string-downcase name)))]))
  ;; Rally takes a sign without Shift, which is what types it on some keyboards
  (define sign? (and (char? key) (not (char-alphabetic? key)) (not (char-whitespace? key))))
  (append (for/list ([m (in-list (key-chord-modifiers chord))] #:unless (and sign? (equal? m "Shift")))
            (case m [("Mod") 'meta] [("Ctrl") 'control] [("Alt") 'alt] [("Shift") 'shift]))
          (list key)))

(define (command-action command source #:icon [icon #f])
  (define name (shown-name command))
  (action name (shown-title command)
          #:keys (map chord->shortcut (shown-chords command))
          #:enabled? (signal-map (lambda (w) (applies? w name)) workspace-signal)
          ;; the standard editing commands of those names, which a focused field takes first
          #:edit (and (memq name '(undo redo)) name)
          #:icon icon
          #:run (lambda ()
                  (define view (active-view (signal-peek workspace-signal)))
                  (when view (run! view name #:source source)))))

(define (menu-sections plan documents)
  (for/list ([menu (in-list plan)])
    (menu-section
     (car menu)
     (for/list ([group (in-list (cdr menu))])
       (flatten
        (for/list ([item (in-list group)])
          (cond [(shown? item) (command-action item 'menu)]
                [(equal? item '(documents)) documents]
                [else (edit-menu #:commands (cdr item))])))))))

(define (toolbar-groups plan document-action)
  (for/list ([group (in-list plan)])
    (for/list ([button (in-list group)])
      (define what (car button))
      (cond [(shown? what) (command-action what 'toolbar #:icon (cdr button))]
            [else
             (define it (document-action (cadr what)))
             (action (cadr what) (action-title it) #:enabled? (action-enabled? it) #:icon (cdr button) #:run it)]))))

(define (draw service content)
  ((service-ref service (context-scope (context-of (signal-peek workspace-signal)))) content))

(define stop-menus void)
;; Sets the application's menu bar, and sets it again when what it shows changes. documents: the File entries of the
;; documents.
(define (install-menus! #:documents documents)
  (define plan (following menu-plan))
  (define (show! now) (set-menu-bar! (draw 'menus (menu-sections now documents))))
  (stop-menus)
  (show! (signal-peek plan))
  ;; at the loop's next turn: the change may be told in the middle of a command
  (set! stop-menus (signal-observe! plan (lambda (now) (call-soon (lambda () (show! now)))))))

;; The toolbar as an element of the window.
(define (toolbar-view #:document-action document-action)
  (signal-view (following toolbar-plan)
               (lambda (plan) (toolbar (draw 'toolbar (toolbar-groups plan document-action)) #:name "Main"))))

;; ---- the shell's own entries ------------------------------------------------------------------------

(register! 'menu 'file (menu-title "&File" 10))
(register! 'menu 'edit (menu-title "&Edit" 20))
(register! 'menu 'view (menu-title "&View" 30))
(register! 'menu-item 'documents (menu-item '(documents) 'file 10 10))
(register! 'menu-item 'undo (menu-item 'undo 'edit 10 10))
(register! 'menu-item 'redo (menu-item 'redo 'edit 10 20))
(register! 'menu-item 'clipboard (menu-item '(standard cut copy paste select-all) 'edit 20 10))
(register! 'menu-item 'show-markdown-source (menu-item 'show-markdown-source 'view 10 10))
(register! 'toolbar-item 'new (toolbar-item '(document new) 'document-add 10 10))
(register! 'toolbar-item 'open (toolbar-item '(document open) 'folder-open 10 20))
(register! 'toolbar-item 'save (toolbar-item '(document save) 'save 10 30))
(register! 'toolbar-item 'undo (toolbar-item 'undo 'arrow-undo 20 10))
(register! 'toolbar-item 'redo (toolbar-item 'redo 'arrow-redo 20 20))
(register! 'key-binding (key-chord "Mod+Z") (invocation-template 'undo '()))
(register! 'key-binding (key-chord "Mod+Shift+Z") (invocation-template 'redo '()))
(register! 'key-binding (key-chord "Mod+Alt+U") (invocation-template 'show-markdown-source '()))
