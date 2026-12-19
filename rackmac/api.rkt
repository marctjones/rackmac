#lang racket/base
;; The public API: what init files and live-evaluated code get with (require rackmac/api).
(require racket/class racket/contract (only-in racket/string string-join)
         "command.rkt" "keymap.rkt" "mode.rkt" "hook.rkt" "editor.rkt" "eval.rkt" "theme.rkt"
         "owner.rkt" "version.rkt" "toolbar.rkt" "status.rkt" "picker.rkt" "context-menu.rkt"
         (rename-in "settings.rkt" [setting-set! settings:setting-set!])
         "definition-site.rkt" "panel.rkt" "panels.rkt" "buffer-api.rkt"
         (only-in "document.rkt" document<%>)
         (only-in "document-kind.rkt" active-kind)
         (only-in "document-view.rkt" document-view<%> [attach-document! core:attach-document!]
                  [detach-document! core:detach-document!] [buffer-document core:buffer-document])
         (only-in "buffer.rkt" buffer% region-keymap region-keymap-ref)
         "basic-document.rkt"
         (only-in "hook-names.rkt" hook-names hook-description hook-public?)
         "library/index-api.rkt"
         (prefix-in cc: (only-in "code/colorers.rkt" register-code-colorer! lexer-colorer
                                 whole-text-colorer token-type-key)))
;; An answer a recording can `write` and read back; #f is refused, since an answer of #f means cancel.
(define arg-value/c (or/c string? symbol? real? #t))
(define arg-item/c (or/c string? (list/c string? arg-value/c) (list/c string? string? arg-value/c)))
(define arg-bound/c (or/c #f real? (-> (or/c #f real?))))

(provide (all-from-out racket/class)
         define-command
         define-mode register-mode!
         ;; the kind of document the current tab is (document-kind.rkt): 'start, a built-in kind ('markdown,
         ;; 'text, 'code, 'docx, 'table, 'docling, 'text-first), or the one its Language names with
         ;; `define-mode #:kind` (#560), for a command's #:when and a menu that belongs to that kind
         active-kind
         (rename-out [api-set-theme! set-theme!] [api-toggle-theme! toggle-theme!])
         bind-key! unbind-key!
         ;; changing what a command does, reversibly (below)
         wrap-command!
         declare-extension! (rename-out [api-version rackmac-api-version])
         ;; toolbar, status bar and UI helpers
         add-toolbar-item! add-status-segment! add-context-item!
         command-enabled? command-title command-icon command-help
         pick
         ;; settings (rackmac/settings.rkt): name/contract/default/doc/category/scope,
         ;; resolved document -> Language -> global; #:document and #:language are explicit
         ;; here (no default to current-buffer, so calling setting-ref for a global setting
         ;; never has the side effect of creating a Scratch Pad document).
         define-setting setting-set!
         ;; panels (rackmac/panel.rkt, docs/TEXT-FIRST-SURFACES-DESIGN.md §6): descriptions an
         ;; extension registers, drawn by Rackmac's native renderer; the view and row names carry
         ;; a panel- prefix so they never collide with an existing extension's own definitions
         define-panel register-panel! panel-action
         (rename-out [list-view panel-list-view] [table-view panel-table-view] [tree-view panel-tree-view]
                     [form-view panel-form-view] [document-view panel-document-view]
                     [row panel-row] [row-key panel-row-key] [row-cells panel-row-cells]
                     [row-data panel-row-data] [row-children panel-row-children])
         panel-field panel-shown?
         ;; the buffer functions (rackmac/buffer-api.rkt; docs/TEXT-ENGINE-DESIGN.md, Phase 0): read and
         ;; change a document's text by position, without any text% method. Of buffer%'s own methods,
         ;; only these are public and kept: get-name, get-path, get-mode, local-ref, local-set!,
         ;; read-only-reason, document-text and is-modified?. Anything else reached with `send` may
         ;; change when the text engine does.
         insert-text replace-selection! delete-selection! move-caret! goto-line! set-buffer-text!
         buffer-word-wrap? set-buffer-word-wrap! buffer-line-text buffer-selected-lines buffer-selection-start buffer-selection-end
         text-buffer? buffer-path buffer-read-only-reason buffer-length buffer-substring
         replace-range! call-with-edit-group buffer-selection buffer-selection-or-false set-buffer-selection!
         buffer-line-count buffer-position->line buffer-line-start buffer-line-end
         marker? make-marker marker-position marker-buffer marker-side delete-marker!
         ;; decorations (buffer-api.rkt; TEXT-ENGINE-DESIGN §8 Phase 3, item 6): named sets of ranges an
         ;; extension styles, mapped through edits, drawn by the view, on either engine
         decoration-style decoration-style? register-decoration-set! set-buffer-decorations! clear-buffer-decorations!
         buffer-decorations buffer-decoration-style buffer-decoration-names
         ;; transaction filters, listeners and state fields (buffer-api.rkt; TEXT-ENGINE-DESIGN §4.4, §7;
         ;; #547), on tabs in the text engine only: a filter (state transaction) -> #f or a string
         ;; refuses an edit, a transaction made from that state (rewrite-transaction) rewrites it
         ;; (#558), and it must be pure; a listener (old-state new-state transaction) runs after a
         ;; commit and is the only place side effects belong; a field is a value each engine tab's state
         ;; carries, with a pure update. Contracts are in buffer-api.rkt. On a text% tab they do not
         ;; run (said once per tab in Messages) and the per-tab calls raise.
         text-engine-buffer? editor-state? editor-state-length state-substring
         transaction? transaction-ranges transaction-user-event transaction-map-position rewrite-transaction
         add-transaction-filter! remove-transaction-filter! add-transaction-listener! remove-transaction-listener!
         state-field? state-field-name register-state-field! define-state-field state-field-value
         buffer-field-value set-buffer-field-value!
         ;; a document's structure (buffer-api.rkt; TEXT-ENGINE-DESIGN §4.5, §7; #559), on either engine:
         ;; the tree its Language's structure provider gives (paragraphs when it has none), read-only.
         ;; buffer-structure or state-structure, then the queries; an extension's Language registers a
         ;; provider, which goes with the extension when it unloads. Contracts are in buffer-api.rkt.
         structure? state-structure buffer-structure structure-length structure-provider-name
         structure-root structure-node-kind structure-node-range structure-node-children
         structure-at structure-outline buffer-outline
         structure-heading structure-heading? structure-heading-level structure-heading-from
         structure-heading-to structure-heading-text
         structure-provider? make-structure-provider register-structure-provider! structure-provider-for
         paragraph-structure-provider markdown-structure-provider
         ;; regions (buffer-api.rkt; docs/REGION-KEYMAP-DESIGN.md): behaviour on ranges of text. A region is a
         ;; name; its ranges come from a provider asked at the caret from the tab's structure, or from a
         ;; decoration set whose style names it (decoration-style #:region, with #:click, #:command-click
         ;; and #:hover). Keys bind to it with bind-key! #:region. Contracts are in buffer-api.rkt.
         register-region-provider! buffer-regions-at
         ;; the view (buffer-api.rkt; docs/VIEW-API-DESIGN.md, VIEW-API-A): what a decoration the view does not
         ;; know draws (replace and widget kinds, with what their style source restyles), what a document's
         ;; state carries for it (engine fields and providers, registered for a document kind), Command-click
         ;; and hover given the tab, a structure's last change, and the words a kind draws with inside the box
         ;; the layout gives it. Each goes with the extension when it unloads, and open tabs show it at once.
         register-replace-kind! register-widget-kind! register-style-source!
         make-engine-field make-engine-provider engine-field? engine-provider? register-engine-extension!
         add-view-command-click-handler! remove-view-command-click-handler!
         add-view-hover-handler! remove-view-hover-handler!
         state-has-structure? structure-provider structure-last-report structure-report?
         structure-report-ranges structure-report-detail
         theme-token gfx? gfx-set-smoothing! draw-text! fill-rect! stroke-line! stroke-rounded-rect!
         fill-rounded-rect! make-path path-move-to! path-line-to! path-close! fill-path! call-with-clip
         draw-image-scaled!
         ;; document providers (PLATFORM-DESIGN §10.3): a Language's codec attaches a document to a tab,
         ;; whose view frame.rkt shows in the editor's place. The interfaces state all core sends (#560:
         ;; the edit sequences, can-do-edit-operation? and document-outline included); a provider starts
         ;; from basic-document% (basic-document.rkt) and overrides what it does. attach-document! refuses
         ;; a document that is not a document-view<%>, naming the methods it lacks.
         document<%> document-view<%> basic-document%
         ;; the Library (library/index-api.rkt, which has the contracts; PLATFORM-DESIGN §3 G3): the Library
         ;; folders, and read-only queries of the Library index -- every note, a note's headings, tags,
         ;; front-matter fields and links, notes by tag or field, tasks, dates, backlinks and search --
         ;; plus new-note!, which creates a note. Refresh on the hook 'library-index-changed (paths).
         (all-from-out "library/index-api.rkt")
         ;; the hooks the core runs, with their arguments (rackmac/hook-names.rkt)
         hook-names hook-description hook-public?
         ;; the functions below carry contracts (Phase 0b): a wrong argument is reported against the
         ;; caller. The rest of the exports are macros, constructors with many keywords, or values
         ;; whose arguments are checked where they are used.
         (contract-out
          ;; (run-command name v ...): the values fill the arguments the command asks for, in order; the
          ;; rest are asked (docs/COMMAND-ARGS-DESIGN.md §4)
          [run-command (->* (symbol?) () #:rest list? any)]
          ;; argument specs for (define-command (name [id spec] ...) ...): how each argument is asked for
          ;; when a person runs the command, in the palette's own field. What changes over time
          ;; (items, bounds, an initial text) may be a thunk, called each time it asks.
          [ask-text (->* (string?) (#:initial (or/c string? (-> string?)) #:allow-empty? any/c
                                    #:describe string?) arg-spec?)]
          [ask-number (->* (string?) (#:min arg-bound/c #:max arg-bound/c #:integer? any/c
                                      #:initial arg-bound/c #:describe string?) arg-spec?)]
          [ask-choice (->* (string? (or/c (listof arg-item/c) (-> (listof arg-item/c))))
                           (#:allow-new? any/c #:describe string?) arg-spec?)]
          [ask-file (->* (string?) (#:describe string?) arg-spec?)]
          [ask-note (->* (string?) (#:describe string?) arg-spec?)]
          [the-selection (-> arg-spec?)]
          [arg-spec? (-> any/c boolean?)]
          [arg-spec-prompt (-> arg-spec? string?)]
          [arg-spec-description (-> arg-spec? string?)]
          [command-asks-for (-> command? string?)]
          ;; answers for a test: #f (ask a person) or the answers in order, #f meaning Escape
          [current-answers (parameter/c (or/c #f list?))]
          [call-with-answers (-> list? (-> any) any)]
          [find-command (-> symbol? any)]
          [all-commands (-> any)]
          [add-hook! (->* (symbol? procedure?) (#:priority real?) any)]
          [remove-hook! (-> symbol? procedure? any)]
          [run-hook (->* (symbol?) () #:rest list? any)]
          [current-buffer (-> any)]
          [set-current-buffer! (-> any/c any)]
          [all-buffers (-> any)]
          [new-buffer! (->* () (string? #:mode symbol? #:shown? any/c #:text string?) any)]
          [open-file! (-> path-string? any)]
          [kill-buffer! (-> any/c any)]
          [message (->* (string?) () #:rest list? any)]
          [log-message (->* (string?) () #:rest list? any)]
          [show-messages! (-> any)]
          [buffer-string (->* () (any/c) string?)]
          [selection-string (->* () (any/c) string?)]
          [buffer-modified? (->* () (any/c) any)]
          [eval-string (-> string? any)]
          [set-font-size! (-> real? any)]
          [command-shortcut (-> symbol? any)]
          [ui-parent (-> any)]
          [remove-toolbar-item! (->* (symbol?) (#:mode (or/c symbol? #f)) any)]
          [remove-status-segment! (-> symbol? any)]
          [remove-context-item! (->* (symbol?) (#:mode (or/c symbol? #f)) any)]
          [setting-ref (->* (symbol?) (#:document any/c #:language any/c) any)]
          [setting-save! (-> symbol? any/c any)]
          [unregister-panel! (-> symbol? any)]
          [set-panel-shown! (-> symbol? any/c any)]
          [show-panel-dialog! (-> symbol? any)]
          ;; a Language's codec (mode.rkt): load is (tab bytes) -> any and fills the tab from the
          ;; file's bytes, attaching a document when the file is not text; save is (tab) -> bytes
          [codec (-> (procedure-arity-includes/c 2) (procedure-arity-includes/c 1) codec?)]
          [codec? (-> any/c boolean?)]
          [codec-load (-> codec? procedure?)]
          [codec-save (-> codec? procedure?)]
          ;; the document a tab shows: the one its Language's codec attached, or the tab itself
          [buffer-document (-> (is-a?/c buffer%) any/c)]
          [attach-document! (-> (is-a?/c buffer%) any/c any)]
          [detach-document! (-> (is-a?/c buffer%) any)]
          ;; the basic-document% a tab shows, or #f
          [basic-document-of (-> (is-a?/c buffer%) (or/c (is-a?/c basic-document%) #f))]
          ;; coloring a code Language in the text engine (#584; code/colorers.rkt has the
          ;; protocol, README.md "Coloring a code Language" the guide). make: (path-or-#f) -> colorer, for
          ;; the Language and its children, gone when the extension unloads. A colorer runs on a worker
          ;; thread over a snapshot of the text: it calls nothing of the app's. lexer-colorer takes a
          ;; lexer of racket-lexer's shape, (port) -> (values lexeme type paren start end), that keeps no
          ;; state from line to line, and classify (lexeme type) -> a key or #f (token-type-key when left
          ;; out); whole-text-colorer takes (string) -> a list of (start end key). The keys: 'comment
          ;; 'string 'constant 'keyword 'error 'heading; any other is no color.
          ;; A lexer that takes and returns a mode (7 values) is not supported.
          [register-code-colorer! (-> symbol? (procedure-arity-includes/c 1) any)]
          [lexer-colorer (->* ((procedure-arity-includes/c 1)) ((procedure-arity-includes/c 2)) procedure?)]
          [whole-text-colorer (-> (procedure-arity-includes/c 1) procedure?)]
          [token-type-key (-> any/c any/c (or/c symbol? #f))]))

(define (register-code-colorer! mode make) (cc:register-code-colorer! mode make))
(define (lexer-colorer lexer [classify cc:token-type-key]) (cc:lexer-colorer lexer classify))
(define (whole-text-colorer spans-of) (cc:whole-text-colorer spans-of))
(define (token-type-key lexeme type) (cc:token-type-key lexeme type))

(define (buffer-document b) (core:buffer-document b))

;; (define-state-field id #:init init #:update update) defines id as a state field named 'id,
;; registered with the extension loading now (register-state-field!).
(define-syntax-rule (define-state-field id #:init init #:update update)
  (define id (register-state-field! 'id #:init init #:update update)))
(define (attach-document! b d)
  (unless (is-a? d document-view<%>)
    (define missing
      (if (object? d)
          (for/list ([m (in-list (interface->method-names document-view<%>))]
                     #:unless (method-in-interface? m (object-interface d)))
            m)
          '()))
    (raise-arguments-error
     'attach-document!
     (if (pair? missing)
         (format "a document must implement document-view<%> (start from basic-document%); it lacks: ~a"
                 (string-join (map symbol->string (sort missing symbol<?)) ", "))
         "a document must be an object implementing document-view<%> (start from basic-document%)")
     "document" d))
  (core:attach-document! b d))
(define (detach-document! b) (core:detach-document! b))

;; (bind-key! "Mod-Shift-i" 'insert-date)                    ; everywhere
;; (bind-key! "Mod-b" 'my-command #:mode 'racket-mode)       ; only in one mode
;; (bind-key! "Enter" 'my-command #:region 'clause)          ; only with the caret in a range of region
;;                                                           ; 'clause (with #:mode, only in that Language's tabs)
;; bind-key! and setting-set! are macros over the functions below (definition-site.rkt): a call
;; records where it was written, so the Settings dialog and Keyboard Shortcuts can say "Set by
;; init.rkt, line 12"; used as a value (map, apply) each is still the plain function. A value code
;; sets holds for the session (init.rkt sets it again at each launch) and shows read-only in the
;; dialog; setting-save! is for a script that means to change the settings file itself.
;; A right-click in a range whose decoration style has #:menu shows its commands (buffer-api.rkt), through
;; the context menu's providers (#351), as spelling's suggestions do.
(add-context-provider! region-menu-groups)

(define (bind-key!* seq cmd #:mode [mode-name #f] #:region [region #f] #:site [site #f])
  (unless (or (not region) (symbol? region)) (raise-argument-error 'bind-key! "(or/c symbol? #f)" region))
  (cond
    [region
     ;; a region's keys (buffer.rkt): the Keyboard Shortcuts dialog lists them, under where they apply (cheatsheet.rkt)
     (keymap-bind! (region-keymap region mode-name) seq cmd)
     (record-code-site! 'region-binding (list seq mode-name region) site)]
    [else
     (keymap-bind! (if mode-name (mode-user-keymap mode-name) global-keymap) seq cmd)
     (record-code-site! 'binding (cons seq mode-name) site)
     ;; the same site by the keys parsed, so "Mod-b" and "Cmd-b" find it (rackmac/shortcuts-file.rkt)
     (record-code-site! 'shortcut (cons (parse-key-sequence seq) mode-name) site)]))
(define-site-alias bind-key! bind-key!*)


;; (wrap-command! 'save (lambda (next . args) (apply next args)) #:priority 0 #:name 'my-check)
;; changes what one command does: the function runs around the command, from the menu, a key, the palette
;; and from another command's body alike, gets the command's arguments (the ones it asked for, filled), and
;; calls next to run the rest. It may pass next other arguments, or not call it at all, which is how it stops
;; the command: raising does not stop it, since a function that fails is reported and skipped, and the
;; command runs as if it were not there. Higher #:priority runs outside; at equal priority the one added last
;; does. Only commands can be changed this way: edits have filters and listeners.
;; Help lists each change and where it was written ("Changed by …"). It is undone when its extension unloads.
;; In live code it stays until Rackmac quits: give it a #:name, so evaluating it again replaces it (without
;; one, the same function replaces itself, but a new lambda adds a second change).
;; A macro like bind-key!, so a call records its file and line; as a value it is the plain function. Its
;; contract blames the caller, as contract-out's would.
(define (wrap-procedure? p)    ; takes next and the command's arguments: at least one argument
  (and (procedure? p) (not (zero? (bitwise-and (procedure-arity-mask p) -2)))))
(define-module-boundary-contract wrap-command!/c wrap-command!*
  (->* (symbol? (flat-named-contract "a function taking next and the command's arguments" wrap-procedure?))
       (#:priority real? #:name (or/c symbol? #f) #:site (or/c srcloc? #f))
       void?)
  #:name-for-blame wrap-command!)
(define-site-alias wrap-command! wrap-command!/c)

(define (setting-set!* name val #:document [doc #f] #:language [lang #f] #:site [site #f])
  (settings:setting-set! name val #:document doc #:language lang #:save? #f)
  (unless (or doc lang)
    (record-code-site! 'setting-value name site
                       ;; when the extension unloads, the value it set ends with it
                       #:then (lambda () (restore-global-from-file! name)))))
(define-site-alias setting-set! setting-set!*)

(define (setting-save! name val) (settings:setting-set! name val))

;; The site of a value code set, unloaded with the extension that set it.
(define (record-code-site! kind name site #:then [then void])
  (define old (set-site! kind name (or site (extension-site))))
  (register-undo! 'site (lambda () (restore-site! kind name old) (then))))
(define (unbind-key! seq #:mode [mode-name #f] #:region [region #f])
  (cond
    [region
     (define km (region-keymap-ref region mode-name))
     (when km (keymap-unbind! km seq))
     (clear-code-site! 'region-binding (list seq mode-name region))]
    [else (unbind-key!/keymap seq mode-name)]))
(define (unbind-key!/keymap seq mode-name)
  (keymap-unbind! (if mode-name (mode-user-keymap mode-name) global-keymap) seq)
  ;; the key no longer says "Set by init.rkt"; unloading the extension puts the sites back
  (clear-code-site! 'binding (cons seq mode-name))
  (clear-code-site! 'shortcut (cons (parse-key-sequence seq) mode-name)))

(define (clear-code-site! kind name)
  (define old (set-site! kind name #f))
  (when old (register-undo! 'site (lambda () (restore-site! kind name old)))))

;; The theme, for init files and extensions: the Editor Theme setting, so the whole app follows (pages,
;; toolbar, sidebar, panels and menus: rackmac/appearance.rkt), as View > Editor Theme does. theme.rkt's own
;; set-theme! recolours only what Rackmac paints, which would leave the native controls behind.
(define (api-set-theme! name)
  (unless (memq name '(light dark system)) (raise-argument-error 'set-theme! "(or/c 'light 'dark 'system)" name))
  (settings:setting-set! 'editor-theme name #:save? #f))   ; for this session, as the API's setting-set! is
(define (api-toggle-theme!) (api-set-theme! (if (eq? (current-theme-name) 'dark) 'light 'dark)))
