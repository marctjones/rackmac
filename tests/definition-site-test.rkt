#lang racket/base
;; Where things were defined (rackmac/definition-site.rkt; #916 (old text-first surfaces design §5.1)):
;; define-command, define-setting and define-panel record the srcloc of their use, built-in
;; commands have one, a redefinition replaces it, and unloading the extension restores what was
;; there before.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/list racket/string
         "../rackmac/definition-site.rkt" "../rackmac/command.rkt" "../rackmac/ext/base/commands.rkt"
         "../rackmac/settings.rkt" "../rackmac/panel.rkt" "../rackmac/owner.rkt")

;; quote-srcloc records the source as a string; a registry may also hold a path.
(define (file-of loc) (and loc (format "~a" (srcloc-source loc))))

(test-case "built-in commands record where they were defined"
  (define loc (definition-site 'command 'save))
  (check-true (srcloc? loc))
  (check-regexp-match #rx"rackmac/ext/base/commands[.]rkt$" (file-of loc))
  (check-true (exact-positive-integer? (srcloc-line loc)))
  (for ([n (in-list builtin-command-names)]
        #:unless (regexp-match? #rx"^go-to-tab-" (symbol->string n)))   ; registered by a loop, not define-command
    (check-not-false (definition-site 'command n) (format "~a has a site" n))))

(test-case "a command, a setting and a panel defined in an extension, and unloaded with it"
  (define ext (make-extension "sites"))
  (parameterize ([current-extension ext])
    (define-command (site-test-command) #:help "A test command." (void))
    (define-setting site-test-setting #:contract boolean? #:default #f #:doc "A test setting.")
    (define-panel site-test-panel #:title "Sites" #:view (list-view #:rows (lambda () '()))))
  (for ([kind '(command setting panel)] [name '(site-test-command site-test-setting site-test-panel)])
    (define loc (definition-site kind name))
    (check-regexp-match #rx"definition-site-test[.]rkt$" (file-of loc) (format "~a ~a" kind name)))
  (check-true (< (srcloc-line (definition-site 'command 'site-test-command))
                 (srcloc-line (definition-site 'setting 'site-test-setting))
                 (srcloc-line (definition-site 'panel 'site-test-panel)))
              "each records its own line")
  (unload-extension! ext)
  (check-false (definition-site 'command 'site-test-command))
  (check-false (definition-site 'setting 'site-test-setting))
  (check-false (definition-site 'panel 'site-test-panel)))

(test-case "a redefinition replaces the site, and unloading it gives the old one back"
  (define before (definition-site 'command 'save))
  (define ext (make-extension "override"))
  (parameterize ([current-extension ext])
    (define-command (save) #:help "Overridden." (void)))
  (check-regexp-match #rx"definition-site-test[.]rkt$" (file-of (definition-site 'command 'save)))
  (unload-extension! ext)
  (check-equal? (definition-site 'command 'save) before))

(test-case "a registration without a site records none"
  (register-command! 'site-test-plain void #:help "No site.")
  (check-false (definition-site 'command 'site-test-plain)))

;; ---- the function registries: toolbar, context and status items; setting-set!, bind-key! ----

(require (prefix-in api: "../rackmac/api.rkt") "../rackmac/toolbar.rkt" "../rackmac/context-menu.rkt"
         "../rackmac/status.rkt" racket/runtime-path)
(define-runtime-path api-path "../rackmac/api.rkt")

(test-case "a toolbar, context or status call records its line; unloading takes it back"
  (define ext (make-extension "items"))
  (parameterize ([current-extension ext])
    (add-toolbar-item! 'site-test-tool #:group 'site-test)
    (add-context-item! 'site-test-ctx #:group 'site-test)
    (add-status-segment! 'site-test-seg (lambda () "x")))
  (for ([kind '(toolbar-item context-item status-segment)]
        [name (list (cons 'site-test-tool #f) (cons 'site-test-ctx #f) 'site-test-seg)])
    (define loc (definition-site kind name))
    (check-regexp-match #rx"definition-site-test[.]rkt$" (file-of loc) (format "~a" kind))
    (check-true (exact-positive-integer? (srcloc-line loc))))
  (unload-extension! ext)
  (check-false (definition-site 'toolbar-item (cons 'site-test-tool #f)))
  (check-false (definition-site 'status-segment 'site-test-seg)))

(test-case "used as a value, a registry is the plain function and records the extension's file"
  (define ext (make-extension "values" (string->path "/tmp/values-ext.rkt")))
  (parameterize ([current-extension ext])
    (for-each add-toolbar-item! '(site-test-a site-test-b))
    (apply add-status-segment! (list 'site-test-applied (lambda () "y"))))
  (define loc (definition-site 'toolbar-item (cons 'site-test-a #f)))
  (check-equal? (file-of loc) "/tmp/values-ext.rkt")
  (check-false (srcloc-line loc) "no line: a value call has no call site")
  (check-not-false (definition-site 'status-segment 'site-test-applied))
  (unload-extension! ext)
  (check-false (definition-site 'toolbar-item (cons 'site-test-a #f))))

(test-case "the API's setting-set! and bind-key! record where code set a value or a key"
  (define-setting site-test-value #:contract string? #:default "a" #:doc "A test value.")
  (define ext (make-extension "init"))
  (parameterize ([current-extension ext])
    (api:setting-set! 'site-test-value "b")
    (api:bind-key! "Mod-Shift-F12" 'site-test-command-x))
  (check-equal? (setting-ref 'site-test-value) "b")
  (check-regexp-match #rx"definition-site-test[.]rkt$" (file-of (definition-site 'setting-value 'site-test-value)))
  (check-regexp-match #rx"definition-site-test[.]rkt$" (file-of (definition-site 'binding (cons "Mod-Shift-F12" #f))))
  (unload-extension! ext)
  (check-false (definition-site 'setting-value 'site-test-value))
  (check-false (definition-site 'binding (cons "Mod-Shift-F12" #f)))
  (api:setting-set! 'site-test-value "a")
  (check-true (procedure? (let ([f api:setting-set!]) f)) "still a function as a value"))

(test-case "the panel API is exported under panel- names that leave an extension's own names alone"
  (check-true (procedure? api:panel-table-view))
  (check-true (procedure? api:panel-row))
  (check-true (procedure? api:set-panel-shown!))
  (check-not-exn
   (lambda ()
     (parameterize ([current-namespace (make-base-namespace)])
       (eval `(module site-test-ext racket/base
                (require (file ,(path->string api-path)))
                (define row 1) (define list-view 2) (define table-view 3)))))
   "an extension that already defines row or list-view still compiles"))
