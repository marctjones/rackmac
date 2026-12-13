#lang racket/base
;; The public API: what init files and live-evaluated code get with (require rackmac/api).
(require racket/class
         "command.rkt" "keymap.rkt" "mode.rkt" "hook.rkt" "editor.rkt" "eval.rkt" "theme.rkt"
         "owner.rkt" "version.rkt" "toolbar.rkt" "status.rkt" "picker.rkt" "context-menu.rkt"
         (rename-in "settings.rkt" [setting-set! settings:setting-set!])
         "definition-site.rkt" "panel.rkt" "panels.rkt" "buffer-api.rkt"
         (only-in "hook-names.rkt" hook-names hook-description hook-public?))
(provide (all-from-out racket/class)
         define-command run-command find-command all-commands
         define-mode register-mode!
         add-hook! remove-hook! run-hook
         current-buffer set-current-buffer! all-buffers new-buffer! open-file! kill-buffer!
         message log-message buffer-string selection-string
         buffer-modified? show-messages!
         eval-string
         (rename-out [api-set-theme! set-theme!] [api-toggle-theme! toggle-theme!]) set-font-size!
         bind-key! unbind-key!
         declare-extension! (rename-out [api-version rackmac-api-version])
         ;; toolbar, status bar and UI helpers
         add-toolbar-item! remove-toolbar-item!
         add-status-segment! remove-status-segment!
         add-context-item! remove-context-item!
         command-enabled? command-title command-icon command-help command-shortcut
         ui-parent pick
         ;; settings (rackmac/settings.rkt): name/contract/default/doc/category/scope,
         ;; resolved document -> Language -> global; #:document and #:language are explicit
         ;; here (no default to current-buffer, so calling setting-ref for a global setting
         ;; never has the side effect of creating a Scratch Pad document).
         define-setting setting-ref setting-set! setting-save!
         ;; panels (rackmac/panel.rkt, docs/TEXT-FIRST-SURFACES-DESIGN.md §6): descriptions an
         ;; extension registers, drawn by Rackmac's native renderer; the view and row names carry
         ;; a panel- prefix so they never collide with an existing extension's own definitions
         define-panel register-panel! unregister-panel! panel-action
         (rename-out [list-view panel-list-view] [table-view panel-table-view] [tree-view panel-tree-view]
                     [form-view panel-form-view] [document-view panel-document-view]
                     [row panel-row] [row-key panel-row-key] [row-cells panel-row-cells]
                     [row-data panel-row-data] [row-children panel-row-children])
         panel-field panel-shown? set-panel-shown! show-panel-dialog!
         ;; the buffer functions (rackmac/buffer-api.rkt; docs/TEXT-ENGINE-DESIGN.md, Phase 0): read and
         ;; change a document's text by position, without any text% method. Of buffer%'s own methods,
         ;; only these are public and kept: get-name, get-path, get-mode, local-ref, local-set!,
         ;; read-only-reason, document-text and is-modified?. Anything else reached with `send` may
         ;; change when the text engine does.
         insert-text replace-selection! delete-selection! move-caret! goto-line! set-buffer-text!
         buffer-word-wrap? set-buffer-word-wrap! buffer-line-text buffer-selected-lines buffer-selection-start buffer-selection-end
         text-buffer? buffer-path buffer-read-only-reason buffer-length buffer-substring
         replace-range! call-with-edit-group buffer-selection set-buffer-selection!
         buffer-line-count buffer-position->line buffer-line-start buffer-line-end
         marker? make-marker marker-position marker-buffer marker-side delete-marker!
         ;; the hooks the core runs, with their arguments (rackmac/hook-names.rkt)
         hook-names hook-description hook-public?)

;; (bind-key! "Mod-Shift-i" 'insert-date)                    ; everywhere
;; (bind-key! "Mod-b" 'my-command #:mode 'racket-mode)       ; only in one mode
;; bind-key! and setting-set! are macros over the functions below (definition-site.rkt): a call
;; records where it was written, so the Settings dialog and Keyboard Shortcuts can say "Set by
;; init.rkt, line 12"; used as a value (map, apply) each is still the plain function. A value code
;; sets holds for the session (init.rkt sets it again at each launch) and shows read-only in the
;; dialog; setting-save! is for a script that means to change the settings file itself.
(define (bind-key!* seq cmd #:mode [mode-name #f] #:site [site #f])
  (keymap-bind! (if mode-name (mode-user-keymap mode-name) global-keymap) seq cmd)
  (record-code-site! 'binding (cons seq mode-name) site)
  ;; the same site by the keys parsed, so "Mod-b" and "Cmd-b" find it (rackmac/shortcuts-file.rkt)
  (record-code-site! 'shortcut (cons (parse-key-sequence seq) mode-name) site))
(define-site-alias bind-key! bind-key!*)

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
(define (unbind-key! seq #:mode [mode-name #f])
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
