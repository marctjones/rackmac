#lang racket/base
;; The app's window shell, on Rally: one window holding the current document's view and a status line:
;; the engine view (text-engine/view-rally.rkt) for text, or a document-view<%>'s own Rally element (a
;; table's grid), and the menu bar built from the command and submenu registries. app.rkt's main loads
;; the built-ins and the person's files and opens it. No module it requires reaches racket/gui
;; (tests/gui-free-test.rkt).
;;
;; RACKMAC_CHECK_DUMP=path: after every command and when the window closes, the document's text and
;; its Markdown view (formatted or source) are written there, for checks that drive the app from
;; outside (the Mac's GUI checks).
(require "rally-host.rkt"   ; first: the Rally view class and appearance, before any document opens
         (only-in "host.rkt" set-host-window!)
         "rally-bars.rkt" (only-in "window-bars.rkt" set-current-bars-window! tab-note)
         racket/class racket/list racket/file racket/string racket/contract/base
         (only-in "../rally/host/window.rkt" open-window window-root window-closed? set-menu-bar!
                  wait-for-windows system-appearance set-app-name!)
         "../rally/menu-bar.rkt"
         (only-in "../rally/layout.rkt" column row)
         (only-in "../rally/elements/text.rkt" text)
         (only-in "../rally/signal.rkt" signal signal-set!)
         (only-in "../rally/root.rkt" root-focus!)
         (only-in "../rally/theme/default.rkt" light-theme dark-theme)
         "text-engine/view-core.rkt" "text-engine/view-rally.rkt"
         (only-in "text-engine/document.rkt" engine-document-of)
         (only-in "document-view.rkt" document-view<%> buffer-document)
         (only-in "menu-registry.rkt" menu-scope submenu-specs submenu-spec-title submenu-spec-parent
                  submenu-spec-order submenu-spec-entries submenu-spec-eager? menu-entry-label
                  menu-entry-action menu-entry-enabled? menu-entry-checked?)
         (only-in "text-lib.rkt" editor-state-text text->string)
         "editor.rkt" "command.rkt" "keymap.rkt" "hook.rkt" "theme.rkt"
         (only-in "builtin-extensions.rkt" builtin-compile-deps)
         (only-in "eval.rkt" load-builtin-extensions! failed-builtin-extensions))
(provide (contract-out
          [open-rally-app (->* ((or/c #f path-string?)) (#:width real? #:height real?) any)]
          [rally-app-menu-bar (-> menu-bar*?)]
          [rally-app-dump (-> string?)]
          [load-app-extensions! (-> any)]
          [run-rally-app! (-> any)]))

(set-app-name! "Rackmac")   ; the menu bar's application menu and the Dock, before the first window

;; Every built-in extension, through the loader, but those still being rebuilt on Rally (eval.rkt's
;; builtins-awaiting-rally). RACKMAC_BUILTINS still applies.
;; Never instantiated: makes `raco make rackmac/rally-app.rkt` compile them (the loader loads them dynamically).
;; One name for each built-in not awaiting its port; tests/main-compile-deps-test.rkt checks the list.
(builtin-compile-deps "base" "clipboard-history" "code-languages" "comments" "developer" "docling" "explain" "find"
                      "markdown" "move-to" "note-fields" "session-and-file-changes" "slides" "spelling" "tables"
                      "text-tools" "word")
(define loaded? #f)
(define (load-app-extensions!)
  (unless loaded?
    (set! loaded? #t)
    (load-builtin-extensions!)
    ;; the features' launch point: file-change detection, autosave recovery
    (run-launch-point! 'launch-enable)
    ;; a failure leaves the app without that extension's commands: say so where the person launching it looks
    (for ([f (in-list (failed-builtin-extensions))])
      (eprintf "rackmac: the ~a extension did not load: ~a\n" (car f) (cadr f)))))

;; ---- the menu bar, from the command registry ------------------------------------------------------

(define menu-order '("File" "Edit" "Format" "Table" "View" "Tools" "Help"))

;; A command's first single-key binding as a menu shortcut: '(meta #\s) for Mod-s on macOS.
(define (shortcut-of name)
  (define seq (for/first ([ks (in-list (keymap-keys-for global-keymap name))] #:when (= 1 (length ks))) ks))
  (define k (and seq (car seq)))
  (and k
       (let ([base (key-base k)])
         (append (for/list ([m (in-list (key-mods k))])
                   (case m [(cmd) 'meta] [(ctrl) 'control] [(alt) 'alt] [(shift) 'shift] [else m]))
                 (list (case base [(pageup) 'page-up] [(pagedown) 'page-down] [else base]))))))

(define (label-of c)
  (if (and (command-checked c) (command-checked-title c) (command-checked? c))
      (command-checked-title c)
      (command-title c)))

;; Each menu's commands by #:menu-order, a separator where the tens digit (the group) changes. An eager
;; submenu's entries are a group of their own at the submenu's order, until Rally's bar has submenus
;; (rally#79, rackmac#820); a submenu that is not eager is left off.
(define (command-item c)
  (menu-command (label-of c)
                (let ([n (command-name c)]) (lambda () (run-command/safe n)))
                #:shortcut (shortcut-of (command-name c))
                #:enabled? (command-enabled? c)
                #:checked? (command-checked? c)))
(define (entry-item e)
  (if (eq? e 'separator)
      menu-separator
      (menu-command (menu-entry-label e) (menu-entry-action e)
                    #:enabled? (menu-entry-enabled? e) #:checked? (menu-entry-checked? e))))

(define (rally-app-menu-bar)
  ;; each row: (list order group items), commands one item each, a submenu its entries
  (define by-menu
    (for/fold ([h (hash)]) ([c (in-list (all-commands))]
                            #:when (member (command-menu c) menu-order)
                            ;; a menu scoped to a kind of document (Table) is on the bar only for it
                            #:when (let ([applies? (menu-scope (command-menu c))]) (or (not applies?) (applies?))))
      (define o (or (command-menu-order c) 99))
      (hash-update h (command-menu c) (lambda (l) (cons (list o (quotient o 10) (list (command-item c))) l)) '())))
  (define with-submenus
    (for/fold ([h by-menu]) ([sm (in-list (submenu-specs))]
                             #:when (submenu-spec-eager? sm)
                             #:when (hash-ref h (submenu-spec-parent sm) #f))
      (define items (map entry-item ((submenu-spec-entries sm))))
      (if (null? items)
          h
          (hash-update h (submenu-spec-parent sm)
                       (lambda (l) (cons (list (submenu-spec-order sm) (list 'submenu (submenu-spec-title sm)) items) l))))))
  (apply menu-bar
         (for/list ([title (in-list menu-order)] #:when (hash-ref with-submenus title #f))
           (define rows (sort (reverse (hash-ref with-submenus title)) < #:key car))
           (apply bar-menu title
                  (for/fold ([items '()] [group #f] #:result (reverse items)) ([r (in-list rows)])
                    (define g (cadr r))
                    (values (append (reverse (caddr r))
                                    (if (and group (not (equal? g group))) (cons menu-separator items) items))
                            g))))))

;; ---- the check dump --------------------------------------------------------------------------------

;; The commands that are on (checked) now, by name: a view's mode (Markdown source is
;; toggle-markdown-view) without the core naming any feature.
(define (checked-commands)
  (sort (for/list ([c (in-list (all-commands))] #:when (and (command-enabled? c) (command-checked? c)))
          (symbol->string (command-name c)))
        string<?))

(define (rally-app-dump)
  (define b (current-buffer))
  (string-append
   "checked: " (string-join (checked-commands) " ") "\n"
   "modified: " (if (send b is-modified?) "yes" "no") "\n"
   "text:\n" (buffer-text b)))

(define (buffer-text b)
  (define d (engine-document-of b))
  (define doc (buffer-document b))
  (cond [d (text->string (editor-state-text (send d get-state)))]
        [doc (send doc document-text)]
        [else ""]))

(define (write-dump!)
  (define p (getenv "RACKMAC_CHECK_DUMP"))
  (when (and p (not (string=? p "")))
    (call-with-output-file p #:exists 'truncate (lambda (out) (void (write-string (rally-app-dump) out))))))

;; ---- the window -------------------------------------------------------------------------------------

(define (status-of b)
  (define note (tab-note b))   ; "deleted", "renamed" (#81)
  (string-append (send b get-name) (if note (format " (~a)" note) "") (if (send b is-modified?) " — edited" "")))

;; Opens file in a new window (made when missing), and returns the window. #f: the current tab, or a new
;; untitled one.
(define (open-rally-app file #:width [w 760] #:height [h 560])
  (load-app-extensions!)
  (define b
    (cond
      [file
       (define p (path->complete-path file))
       (unless (file-exists? p) (call-with-output-file p void))
       (open-file! p)]
      [else (or (current-buffer) (new-buffer! "Untitled"))]))
  (set-current-buffer! b)
  ;; the document's view: the engine's for text; a document-view<%>'s object answers get-element (what
  ;; the window shows) and get-focus-element (what takes the keyboard)
  (define engine-doc (engine-document-of b))
  (define doc (buffer-document b))
  (define-values (editor focus-el appearance-changed!)
    (cond
      [engine-doc
       (define view (send engine-doc make-view #f))
       (define el (text-view-element view #:grow 1))
       (values el el (lambda () (send view appearance-changed!)))]
      [(and doc (is-a? doc document-view<%>))
       (define view (send doc make-view #f))
       (values (send view get-element) (send view get-focus-element) void)]
      [else (raise-arguments-error 'open-rally-app "the file opened in no view Rally can show" "file" (or file "untitled"))]))
  (define status (signal (status-of b)))
  ;; the bars features register above and below the document: the file-change banner, Find
  (define-values (bars above below) (rally-window-bars #:refresh-tabs (lambda () (signal-set! status (status-of b)))))
  (set-current-bars-window! bars)
  (define tree (column above editor below
                       ;; the status line, inset from the window's edge and rounded corners
                       (row #:padding 10 (text status))))
  (define win (open-window tree #:title (send b get-name) #:width w #:height h
                           #:theme (if (eq? (current-theme-name) 'dark) dark-theme light-theme)
                           #:follow-appearance (lambda (mode) (set-theme! mode) (appearance-changed!)
                                                 (if (eq? mode 'dark) dark-theme light-theme))
                           ;; back in front: a file may have changed on disk meanwhile (external-change.rkt)
                           #:on-activate (lambda (on?) (when on? (run-hook 'window-activated)))))
  (set-host-window! win)   ; the save panel and alerts attach to it
  (root-focus! (window-root win) focus-el)
  ;; a bar closing or a banner answered gives the document the keyboard back
  (add-hook! 'focus-editor (lambda () (unless (window-closed? win) (root-focus! (window-root win) focus-el))))
  (define (refresh!)
    (signal-set! status (status-of b))
    (set-menu-bar! (rally-app-menu-bar))
    (write-dump!))
  (add-hook! 'after-command (lambda _ (refresh!)))
  (add-hook! 'buffer-modified-changed (lambda _ (refresh!)))
  (refresh!)
  win)

;; Runs the windows until the last one closes (app.rkt's main), then writes the check dump once more.
(define (run-rally-app!)
  (wait-for-windows)
  (write-dump!))
