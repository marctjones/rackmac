#lang racket/base
;; The Library sidebar on Rally (#273, #782; the old UI design §2.1 (git history)): beside the documents, top to
;; bottom, the "Find a note" row (Quick Open), Recent, Folders, the sections of extensions' 'sidebar
;; panels (PLATFORM-DESIGN §10.2, G2: Tags...), the Outline of the open document (#298) and the notes
;; Linked From it (#305). Each section has a header that collapses it (the `library-collapsed-sections`
;; setting); Folders and the Outline share what height is left.
;;
;; Rally elements over signals, one way: the lists show the signals' values, report clicks, keys and
;; opened branches through callbacks, and this module stores what changed. A refresh only sets signals.
;; It is registered with the window shell's side-panel slot (rackmac/sidebar-slot.rkt), so the shell
;; (rally-app.rkt) places it without knowing it is the Library's.
;;
;;   Recent    the last 10 files still on disk; one click opens
;;   Folders   the Library folders as a tree, filled as branches open; one click opens a file or opens
;;             and closes a folder; right-click (or Shift-F10) for New Note Here, New Folder, Rename,
;;             Move to Trash, Reveal and Copy Path (the context registry's `library` group, sidebar.rkt)
;;   Outline   the current document's headings, nested by level; a click moves the caret there, and
;;             the selection follows the caret's section
;;   Linked From, and extension sections: short lists that scroll; a click runs the row's action
;;
;; Escape returns the keyboard to the document. Refresh: on 'library-changed (watch.rkt and our own
;; file actions), after saves, on settings that change the tree, and as documents open, change and
;; close; the Outline on 'headings-changed; Linked From and sections on 'library-index-changed.
;;
;;   (make-library-sidebar) -> library-sidebar     the element and its state (tests read it)
(require racket/class racket/list racket/string racket/contract/base
         "../sidebar.rkt" "../folders.rkt" "../recents.rkt" "../outline.rkt" "../linked-from.rkt" "../rows.rkt"
         (only-in "../../../panel.rkt" panels-for-place panel-name panel-title panel-view panel-actions
                  view-kind view-rows view-empty view-refresh-on row-key row-cells row-children
                  panel-action-default? panel-action-enabled? panel-action-proc)
         "../../../command.rkt" "../../../editor.rkt" "../../../hook.rkt" "../../../settings.rkt"
         "../../../context-menu.rkt" "../../../buffer-caret.rkt"
         (only-in "../../../owner.rkt" register-undo!)
         (only-in "../../../sidebar-slot.rkt" register-sidebar! set-sidebar-shown!)
         (only-in "../../../../rally/element.rkt" element? property)
         (only-in "../../../../rally/layout.rkt" column [row hrow])
         "../../../../rally/signal.rkt"
         "../../../../rally/item-source.rkt"
         (only-in "../../../../rally/elements/text.rkt" text)
         (only-in "../../../../rally/elements/button.rkt" button)
         (only-in "../../../../rally/elements/image.rkt" image)
         (only-in "../../../../rally/elements/signal-view.rkt" signal-view)
         (only-in "../../../../rally/elements/list-view.rkt" list-view list-view-expand! list-view-scroll-to!)
         (only-in "../../../../rally/controls/menu.rkt" menu menu-item menu-separator))
(provide (contract-out
          [make-library-sidebar (-> library-sidebar?)]
          [current-library-sidebar (-> (or/c #f library-sidebar?))]
          [struct library-sidebar ([element element?] [recent signal?] [folders signal?] [expanded signal?]
                                   [outline signal?] [linked signal?] [sections signal?]
                                   [refresh! (-> any)] [lists (-> symbol? (or/c #f element?))])]
          [library-folder-node? (-> any/c boolean?)]
          [library-folder-node-kind (-> library-folder-node? symbol?)]
          [library-folder-node-path (-> library-folder-node? (or/c #f string?))]
          [folder-tree-source (-> (listof string?) item-source?)]
          [nest-outline-rows (-> (listof outline-row?) list?)]
          [section-rows (-> any/c list?)]))

;; ---- the folder tree, as items ----------------------------------------------------------------------

;; kind: 'root (a Library folder), 'missing (one not found), 'folder, 'file, 'empty (no folders yet:
;; the hint) and 'add-folder (its button row). path: a string, #f for the last two.
(struct library-folder-node (kind path) #:transparent)

(define (node-key n)
  (define p (library-folder-node-path n))
  (if p (path-key p) (library-folder-node-kind n)))

(define (node-children n)
  (case (library-folder-node-kind n)
    [(root folder)
     (define-values (dirs files) (folder-children (library-folder-node-path n)))
     (append (for/list ([d (in-list dirs)]) (library-folder-node 'folder (path->string d)))
             (for/list ([f (in-list files)]) (library-folder-node 'file (path->string f))))]
    [else '()]))

(define (node-label n)
  (define p (library-folder-node-path n))
  (case (library-folder-node-kind n)
    [(root folder) (base-name p)]
    [(missing) (format "~a (not found)" (base-name p))]
    [(file) (library-row-label p)]
    [(empty) empty-library-text]
    [(add-folder) "Add Folder…"]))

(define (node-icon n)
  (case (library-folder-node-kind n)
    [(root folder) 'folder] [(missing) 'warning] [(file) 'document] [(add-folder) 'add] [else #f]))

;; The Folders tree over the Library folders `roots` (strings, in order).
(define (folder-tree-source roots)
  (tree-source (if (null? roots)
                   (list (library-folder-node 'empty #f) (library-folder-node 'add-folder #f))
                   (for/list ([r (in-list roots)])
                     (library-folder-node (if (directory-exists? r) 'root 'missing) r)))
               node-children
               #:label node-label #:icon node-icon #:key node-key
               #:leaf? (lambda (n) (not (memq (library-folder-node-kind n) '(root folder))))
               #:dimmed? (lambda (n) (eq? (library-folder-node-kind n) 'empty))))

;; ---- outline rows, nested by level ------------------------------------------------------------------

;; Flat rows (each with a level) -> a tree of (cons index row) nodes: each row under the nearest one
;; above it with a lower level. A node is (list index row children).
(define (nest-outline-rows rows)
  (define indexed (for/list ([r (in-list rows)] [i (in-naturals)]) (cons i r)))
  (define (level-of p) (max 1 (outline-row-level (cdr p))))
  (define (nest items level)
    (let loop ([items items] [acc '()])
      (cond
        [(or (null? items) (<= (level-of (car items)) level)) (values (reverse acc) items)]
        [else
         (define-values (kids rest) (nest (cdr items) (level-of (car items))))
         (loop rest (cons (list (caar items) (cdar items) kids) acc))])))
  (define-values (tree rest) (nest indexed 0))
  tree)

(define (outline-source rows)
  (tree-source (nest-outline-rows rows) caddr
               #:label (lambda (n) (outline-row-label (cadr n)))
               #:key car
               #:leaf? (lambda (n) (null? (caddr n)))
               #:enabled? (lambda (n) (outline-row-selectable? (cadr n)))))

;; Every branch of a nested tree open: headings show nested, and a person may still close one.
(define (all-open nodes)
  (for/fold ([h (hash)]) ([n (in-list nodes)] #:unless (null? (caddr n)))
    (hash-union* (hash-set h (car n) #t) (all-open (caddr n)))))
(define (hash-union* a b) (for/fold ([a a]) ([(k v) (in-hash b)]) (hash-set a k v)))

;; ---- extension sections ------------------------------------------------------------------------------

;; A 'sidebar panel's rows now, or an empty list when its rows procedure fails (which is reported).
(define (section-rows p)
  (with-handlers ([exn:fail? (lambda (e) (report-error! (panel-name p) e) '())])
    ((view-rows (panel-view p)))))

(define (section-source p rows)
  (if (null? rows)
      (list-source (list (view-empty (panel-view p))) #:enabled? (lambda (s) #f))
      (tree-source rows row-children
                   #:label (lambda (r) (string-join (row-cells r) "  "))
                   #:key row-key
                   #:leaf? (lambda (r) (null? (row-children r))))))

(define (run-default! p r)
  (define a (findf panel-action-default? (panel-actions p)))
  (when (and a ((panel-action-enabled? a) r))
    (with-handlers ([exn:fail? (lambda (e) (report-error! (panel-name p) e))])
      ((panel-action-proc a) r))))

;; ---- the sidebar ------------------------------------------------------------------------------------

(struct library-sidebar (element recent folders expanded outline linked sections refresh! lists))
;; A section an extension's 'sidebar panel adds: its rows, its header and list, and the hooks it refreshes on.
(struct hosted (panel rows element hooks list))

(define recent-shown-count 10)
(define short-rows 4)            ; Linked From and an extension's section show this many rows, then scroll
(define row-h 24)

;; The right-click menu: the registry's `library` group, as Rally menu items, separated as Finder's is.
(define (library-menu)
  (and (library-target)
       (menu (append*
              (add-between
               (for*/list ([group (in-list (library-context-groups))]
                           [items (in-value (for*/list ([name (in-list group)] [c (in-value (find-command name))] #:when c)
                                              (menu-item (command-menu-label name) (lambda () (run-command/safe name))
                                                         #:enabled? (and (command-enabled? c) #t))))]
                           #:unless (null? items))
                 items)
               (list menu-separator))))))

(define (make-library-sidebar)
  (define collapsed (signal (setting-ref 'library-collapsed-sections)))
  (define (open? name) (signal-map (lambda (c) (not (memq name c))) collapsed))
  (define (toggle-section! name)
    (define now (setting-ref 'library-collapsed-sections))
    (setting-set! 'library-collapsed-sections (if (memq name now) (remq name now) (cons name now)))
    (signal-set! collapsed (setting-ref 'library-collapsed-sections)))

  ;; a section's header: a chevron and its title; a click collapses or opens the section
  (define (header name title)
    (define o (open? name))
    (button #:style-class 'subtle #:name (string-append title " section") #:action (lambda () (toggle-section! name))
            ;; two chevrons, one shown: an image's look comes from the button, its parent
            (image 'chevron-down #:size 12 #:look-from 'parent #:visible? o)
            (image 'chevron-right #:size 12 #:look-from 'parent #:visible? (signal-map not o))
            (text title #:style-class 'caption)))

  (define (fixed-height rows-signal [cap #f])
    (signal-map (lambda (rs) (* row-h (max 1 (if cap (min cap (length rs)) (length rs))))) rows-signal))

  ;; ---- Recent ----
  (define recent (signal '()))              ; (list label path), the most recent first
  (define recent-selected (signal #f))
  (define (refresh-recent!)
    (define es (filter (lambda (e) (file-exists? (recent-entry-path e))) (recent-entries recent-shown-count)))
    (signal-set! recent (for/list ([e (in-list es)])
                          (define p (recent-entry-path e))
                          (list (string-append (if (modified-path? p) "• " "") (entry-label e es)) p))))
  (define recent-list
    (list-view #:name "Recent" #:role 'list-box #:row-height row-h
               #:source (signal-map (lambda (rs) (list-source rs #:label car #:key cadr)) recent)
               #:empty "Notes you open appear here."
               #:selected recent-selected
               #:height (fixed-height recent)
               #:visible? (open? 'recent)
               #:on-select (lambda (r) (signal-set! recent-selected (cadr r)) (set-library-target! (list 'file (cadr r))))
               #:on-activate (lambda (r) (open-path! (cadr r)))
               #:context-menu library-menu))

  ;; ---- Folders ----
  (define roots (signal (library-folder-paths)))
  (define folders (signal (folder-tree-source (signal-ref roots))))
  (define expanded (signal (for/hash ([r (in-list (signal-ref roots))]) (values (path-key r) #t))))
  (define folders-selected (signal #f))
  (define shown-roots (make-hash))    ; path-key -> #t for every Library folder shown so far
  (for ([r (in-list (signal-ref roots))]) (hash-set! shown-roots (path-key r) #t))
  (define (refresh-folders!)
    (define rs (library-folder-paths))
    ;; a Library folder starts open the first time it appears; after that it stays as the person left it
    (define fresh (for/list ([r (in-list rs)] #:unless (hash-ref shown-roots (path-key r) #f)) r))
    (for ([k (in-list (hash-keys shown-roots))] #:unless (member k (map path-key rs))) (hash-remove! shown-roots k))
    (for ([r (in-list fresh)]) (hash-set! shown-roots (path-key r) #t))
    (with-transaction
      (signal-set! roots rs)
      (signal-update! expanded (lambda (ex) (for/fold ([ex ex]) ([r (in-list fresh)]) (hash-set ex (path-key r) #t))))
      (signal-set! folders (folder-tree-source rs))))
  (define folders-list
    (list-view #:name "Folders" #:role 'tree #:activate-on 'click #:row-height row-h #:grow 1
               #:source folders #:expanded expanded #:selected folders-selected
               #:visible? (open? 'folders)
               #:on-select (lambda (n)
                             (signal-set! folders-selected (node-key n))
                             (set-library-target!
                              (and (memq (library-folder-node-kind n) '(file folder root))
                                   (list (library-folder-node-kind n) (library-folder-node-path n)))))
               #:on-expand (lambda (n open?)
                             (signal-update! expanded (lambda (ex) (if open? (hash-set ex (node-key n) #t) (hash-remove ex (node-key n))))))
               #:on-activate (lambda (n) (activate-node! n))
               #:context-menu library-menu))
  (define (activate-node! n)
    (define p (library-folder-node-path n))
    (case (library-folder-node-kind n)
      [(file) (if (file-exists? p) (open-path! p) (begin (message "~a is no longer there." (base-name p)) (refresh-all!)))]
      [(root folder) (list-view-expand! folders-list (node-key n) (not (hash-ref (signal-ref expanded) (node-key n) #f)))]
      [(add-folder) (run-command/safe 'add-library-folder)]
      [(missing) (message "~a was not found. Check that it is connected, or remove it with Remove Folder…." p)]
      [else (void)]))

  ;; ---- Outline ----
  (define outline (signal '()))
  (define outline-selected (signal #f))
  (define outline-expanded (signal (hash)))
  (define (refresh-outline!)
    (define b (current-buffer))
    (define rows (if b (outline-rows-for b) (list (empty-outline-row empty-outline-text))))
    (with-transaction
      (signal-set! outline rows)
      (signal-set! outline-expanded (all-open (nest-outline-rows rows))))
    (follow-caret!))
  ;; the selection follows the caret's section, from the rows already made: it runs on every caret move
  (define (follow-caret!)
    (define b (current-buffer))
    (define pos (let ([sel (and b (buffer-selection-or-false b))]) (if sel (car sel) 0)))
    (define r (row-at-caret (signal-ref outline) pos))
    (define i (and r (index-of (signal-ref outline) r eq?)))
    (unless (equal? i (signal-ref outline-selected)) (signal-set! outline-selected i)))
  (define outline-list
    (list-view #:name "Outline" #:role 'tree #:activate-on 'click #:row-height row-h #:grow 1
               #:source (signal-map outline-source outline) #:expanded outline-expanded #:selected outline-selected
               #:visible? (open? 'outline)
               #:on-select (lambda (n) (signal-set! outline-selected (car n)))
               #:on-expand (lambda (n open?)
                             (signal-update! outline-expanded (lambda (ex) (if open? (hash-set ex (car n) #t) (hash-remove ex (car n))))))
               #:on-activate (lambda (n)
                               (define h (outline-row-data (cadr n)))
                               (define b (current-buffer))
                               (when (and h b) (jump-to-heading! b h)))))

  ;; ---- Linked From ----
  (define linked (signal '()))
  (define linked-expanded (signal (hash)))
  (define (refresh-linked!)
    (define b (current-buffer))
    (define p (and b (send b get-path)))
    (define rows (if p (linked-from-rows (path-key p)) (list (empty-outline-row "Not saved yet."))))
    (with-transaction
      (signal-set! linked rows)
      (signal-set! linked-expanded (all-open (nest-outline-rows rows)))))
  (define linked-list
    (list-view #:name "Linked From" #:role 'tree #:activate-on 'click #:row-height row-h
               #:source (signal-map outline-source linked) #:expanded linked-expanded
               #:height (fixed-height linked short-rows)
               #:visible? (open? 'linked-from)
               #:on-activate (lambda (n) (define d (outline-row-data (cadr n))) (when d (open-linked! d)))))

  ;; ---- sections from 'sidebar panels ----
  ;; hosted sections, in registration order
  (define sections (signal '()))
  (define (make-section p)
    (define rows (signal (section-rows p)))
    (define lv
      (list-view #:name (panel-title p) #:role 'tree #:activate-on 'click #:row-height row-h
                  #:source (signal-map (lambda (rs) (section-source p rs)) rows)
                  #:expanded (signal-map (lambda (rs) (for/hash ([d+r (in-list (flatten-keys rs))]) (values d+r #t))) rows)
                  #:height (fixed-height rows short-rows)
                  #:visible? (open? (panel-name p))
                  #:on-activate (lambda (r) (unless (string? r) (run-default! p r)))))
    (define el (column (header (panel-name p) (panel-title p)) lv))
    (define hooks (for/list ([h (in-list (view-refresh-on (panel-view p)))])
                    (define proc (lambda _ (signal-set! rows (section-rows p))))
                    (add-hook! h proc)
                    (cons h proc)))
    (hosted p rows el hooks lv))
  (define (drop-section! s) (for ([h+p (in-list (hosted-hooks s))]) (remove-hook! (car h+p) (cdr h+p))))
  (define (sync-sections!)
    (define wanted (filter (lambda (p) (eq? (view-kind (panel-view p)) 'list)) (panels-for-place 'sidebar)))
    (define now (signal-ref sections))
    (define keep (for/list ([p (in-list wanted)]) (or (findf (lambda (s) (eq? (hosted-panel s) p)) now) (make-section p))))
    (for ([s (in-list now)] #:unless (memq s keep)) (drop-section! s))
    (signal-set! sections keep))
  (define (refresh-sections!)
    (for ([s (in-list (signal-ref sections))]) (signal-set! (hosted-rows s) (section-rows (hosted-panel s)))))

  ;; ---- the whole ----
  (define (refresh-modified!) (signal-set! folders (folder-tree-source (signal-ref roots))) (refresh-recent!))
  (define (follow-current!)
    (define b (current-buffer))
    (define p (and b (send b get-path)))
    (define key (and p (path-key p)))
    (signal-set! recent-selected (and key (for/first ([r (in-list (signal-ref recent))] #:when (equal? (path-key (cadr r)) key)) (cadr r))))
    (when key (signal-set! folders-selected key)))
  (define (refresh-all!)
    (refresh-folders!) (refresh-recent!) (refresh-outline!) (refresh-linked!) (refresh-sections!) (follow-current!))

  (define filter-row
    (button #:style-class 'subtle #:name "Find a note" #:action (lambda () (run-command/safe 'quick-open))
            (image 'search #:size 14 #:look-from 'parent)
            (text "Find a note" #:grow 1)
            (text (or (command-shortcut 'quick-open) "") #:style-class 'caption)))

  (define element
    (column #:padding 6 #:gap 2 #:name "Library"
            #:keys (hash 'escape (lambda () (run-hook 'focus-editor)))
            filter-row
            (header 'recent "Recent") recent-list
            (header 'folders "Folders") folders-list
            (signal-view sections hosted-element #:key hosted-panel #:gap 2)
            (header 'outline "Outline") outline-list
            (header 'linked-from "Linked From") linked-list))

  ;; the hooks it listens to, removed when the Library unloads (fast path: registrations take owner undo)
  (define hooks
    (list (cons 'library-changed (lambda () (refresh-all!)))
          (cons 'window-activated (lambda () (refresh-all!)))
          (cons 'after-save (lambda (b) (refresh-all!)))
          (cons 'after-open-file (lambda (b) (refresh-recent!)))
          (cons 'buffers-changed (lambda () (refresh-modified!)))
          (cons 'buffer-modified-changed (lambda (b) (refresh-modified!)))
          (cons 'current-buffer-changed (lambda (b) (refresh-outline!) (refresh-linked!) (follow-current!)))
          (cons 'headings-changed (lambda (b) (when (eq? b (current-buffer)) (refresh-outline!))))
          (cons 'library-index-changed (lambda (paths) (refresh-linked!) (refresh-sections!)))
          (cons 'panels-changed (lambda () (sync-sections!)))
          (cons 'status-changed (lambda () (follow-caret!)))
          (cons 'setting-changed (lambda (name)
                                   (case name
                                     [(library-folders library-show-all-files) (refresh-all!)]
                                     [(library-collapsed-sections) (signal-set! collapsed (setting-ref name))]
                                     [else (void)])))))
  (for ([h+p (in-list hooks)]) (add-hook! (car h+p) (cdr h+p) #:priority (if (memq (car h+p) '(after-save after-open-file)) -5 0)))
  (register-undo! 'library-sidebar
                  (lambda ()
                    (for ([h+p (in-list hooks)]) (remove-hook! (car h+p) (cdr h+p)))
                    (for-each drop-section! (signal-ref sections))))

  (sync-sections!)
  (refresh-all!)
  (library-sidebar element recent folders expanded outline linked sections refresh-all!
                   (lambda (name)
                     (case name
                       [(recent) recent-list] [(folders) folders-list] [(outline) outline-list]
                       [(linked-from) linked-list] [(filter) filter-row]
                       [else (for/first ([s (in-list (signal-ref sections))] #:when (eq? (panel-name (hosted-panel s)) name))
                               (hosted-list s))]))))

;; A section's rows' keys, every level (all of a section's branches start open).
(define (flatten-keys rs)
  (append* (for/list ([r (in-list rs)]) (cons (row-key r) (flatten-keys (row-children r))))))

(define (open-path! p)
  (define b (open-file! p))
  (when b (set-current-buffer! b)))

;; ---- registration with the window's side-panel slot ----------------------------------------------------

(define the-sidebar #f)            ; the one the window shell built, once it asked
(define (current-library-sidebar) the-sidebar)
(register-sidebar!
 (lambda () (set! the-sidebar (make-library-sidebar)) (library-sidebar-element the-sidebar))
 #:focus-target (lambda () (and the-sidebar ((library-sidebar-lists the-sidebar) 'filter)))
 #:width (setting-ref 'library-width)
 #:on-resize (lambda (w) (setting-set! 'library-width (max 160 (min 480 w)))))
(set-sidebar-shown! (setting-ref 'show-library))
