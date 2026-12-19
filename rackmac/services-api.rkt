#lang racket/base
;; The app's shared services, public (SERVICES, PLAN-2026-12-18-BEYOND-EMACS.md §10, wave 9's first piece): what a
;; feature takes from the shell for the same few jobs, so a feature that moves to an extension requires public
;; modules only. Require it beside rackmac/api:
;;
;;   (require rackmac/api rackmac/services-api)
;;
;; It RE-EXPORTS, at its own provide and under contracts; the source modules (platform, hook, command, mode, fileio,
;; editor, buffer, buffer-caret, store, owner) are not edited. eval.rkt lists it as public and attaches the app's own
;; instance to every extension, so `find-buffer-by-path` there searches the app's tabs.
;;
;;  * platform: `mac?`, `windows?`, `config-dir`, `current-platform`
;;  * errors and commands: `report-error!`, `run-command/safe`
;;  * Languages (ENGINE-LANGUAGE-lite): `register-engine-language!`, `register-backup-restorer!` (each undone when the
;;    extension unloads), `engine-mode-name?`
;;  * modes: `mode-chain`, `mode-name`, `mode-display-name`, `find-mode`, `mode-for-path`
;;  * file bytes: `decode-file`, `decode-text`, `encode-text`, `safe-write-bytes!`
;;  * tabs: `find-buffer-by-path`, `no-document-open?`, `current-document`, `visible-buffers`, `messages-buffer?`,
;;    `placeholder-buffer?`, `reload-buffer!`, `buffer-text`, `large-file-threshold`
;;  * document kinds (document-kind.rkt, read-only): `document-open?`, `editable-document?`, `markdown-note?`,
;;    `docx-document?`, `table-document?`
;;  * the preferences store: `store-ref`, `store-set!`
;;  * extension handles (owner.rkt): `make-extension`, `unload-extension!`, `current-extension`, `register-undo!`,
;;    `extension?`, `extension-name`
;;
;; NOT here: `edit`, `apply-edits`, `map-position` (rackmac/markdown-api already exports them: a module requiring both
;; would clash); `current-buffer` and the rest of what rackmac/api exports. Left out on purpose, the shell's setters:
;; `error-reporter` (the app's one reporter), `add-hook!`, `register-mode!`/`define-mode`, and owner.rkt's
;; `declare-extension!` and the `extension` constructor (an extension makes its record through `make-extension`).
;;
;; Every export is a function under a contract, a struct predicate or accessor (`mode-name`, `extension?`,
;; `extension-name`: bare, the struct already refuses a wrong argument), or a named value (a parameter).
(require racket/contract/base racket/class
         (only-in "platform.rkt" mac? windows? config-dir current-platform)
         (only-in "hook.rkt" report-error!)
         (only-in "command.rkt" run-command/safe)
         (only-in "mode.rkt" mode? mode-name mode-display-name mode-chain find-mode mode-for-path)
         (only-in "fileio.rkt" decode-file decode-text encode-text safe-write-bytes!)
         (only-in "editor.rkt" find-buffer-by-path no-document-open? current-document visible-buffers
                  messages-buffer? placeholder-buffer? reload-buffer!)
         (only-in "buffer.rkt" large-file-threshold)
         (only-in "buffer-caret.rkt" buffer-text)
         (only-in "document-kind.rkt" document-open? editable-document? markdown-note? docx-document? table-document?)
         (only-in "store.rkt" store-ref store-set!)
         (only-in "lang-plain-text.rkt" [register-engine-language! base:register-engine-language!]
                  unregister-engine-language! engine-mode-name?)
         (only-in "recovery.rkt" [register-backup-restorer! base:register-backup-restorer!] unregister-backup-restorer!)
         (only-in "owner.rkt" extension? extension-name make-extension unload-extension! current-extension
                  register-undo!))

(define nat exact-nonnegative-integer?)
(define path/c (or/c path? path-string?))

;; The two registries a Language needs, each recording its unregister as an undo under the extension loading
;; (register-undo! is a no-op outside a load, so the app's own Languages are never undone).
(define (register-engine-language! name #:kind [kind 'plain-text] #:entered [entered #f])
  (base:register-engine-language! name #:kind kind #:entered entered)
  (register-undo! 'engine-language (lambda () (unregister-engine-language! name))))
(define (register-backup-restorer! mode restore)
  (base:register-backup-restorer! mode restore)
  (register-undo! 'backup-restorer (lambda () (unregister-backup-restorer! mode))))

(provide
 ;; ---- bare: struct predicates and accessors, and parameters (values) ---------------------------------------
 mode? mode-name extension? extension-name current-platform current-extension large-file-threshold
 (contract-out
  [mac? (-> boolean?)]
  [windows? (-> boolean?)]
  [config-dir (-> path?)]
  [register-backup-restorer! (-> symbol? (-> object? string? symbol? string? exact-nonnegative-integer? any) any)]
  [register-engine-language! (->* (symbol?) (#:kind symbol? #:entered (or/c (-> object? any) #f)) any)]
  [engine-mode-name? (-> any/c boolean?)]
  [report-error! (-> any/c any/c any)]
  [run-command/safe (->* (symbol?) #:rest list? any)]
  [mode-display-name (-> symbol? string?)]
  [mode-chain (-> (or/c symbol? #f) (listof mode?))]
  [find-mode (-> any/c (or/c mode? #f))]
  [mode-for-path (->* (path/c) ((or/c string? #f) (or/c bytes? #f)) (or/c symbol? #f))]
  [decode-file (-> bytes? (values string? symbol? string? (or/c string? boolean?)))]
  [decode-text (-> bytes? (values string? symbol? (or/c string? boolean? #f)))]
  [encode-text (-> string? symbol? string? bytes?)]
  [safe-write-bytes! (->* (path/c bytes?) (#:permissions (or/c exact-integer? #f)) any)]
  [find-buffer-by-path (-> any/c (or/c object? #f))]
  [no-document-open? (-> boolean?)]
  [current-document (-> any/c)]
  [visible-buffers (-> (listof object?))]
  [messages-buffer? (-> any/c boolean?)]
  [placeholder-buffer? (-> any/c any/c)]
  [reload-buffer! (-> object? any)]
  [buffer-text (->* (object?) (nat (or/c nat 'eof)) string?)]
  [document-open? (-> boolean?)]
  [editable-document? (-> boolean?)]
  [markdown-note? (->* () (object?) boolean?)]
  [docx-document? (->* () (object?) boolean?)]
  [table-document? (->* () (object?) boolean?)]
  [store-ref (-> path/c any/c any/c any/c)]
  [store-set! (-> path/c any/c any/c any)]
  [make-extension (->* (any/c) (any/c) extension?)]
  [unload-extension! (-> extension? any)]
  [register-undo! (-> any/c (-> any) any)]))
