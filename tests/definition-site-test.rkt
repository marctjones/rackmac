#lang racket/base
;; Where things were defined (rackmac/definition-site.rkt; docs/TEXT-FIRST-SURFACES-DESIGN.md §5.1):
;; define-command, define-setting and define-panel record the srcloc of their use, built-in
;; commands have one, a redefinition replaces it, and unloading the extension restores what was
;; there before.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/list racket/string
         "../rackmac/definition-site.rkt" "../rackmac/command.rkt" "../rackmac/commands.rkt"
         "../rackmac/settings.rkt" "../rackmac/panel.rkt" "../rackmac/owner.rkt")

;; quote-srcloc records the source as a string; a registry may also hold a path.
(define (file-of loc) (and loc (format "~a" (srcloc-source loc))))

(test-case "built-in commands record where they were defined"
  (define loc (definition-site 'command 'save))
  (check-true (srcloc? loc))
  (check-regexp-match #rx"rackmac/commands[.]rkt$" (file-of loc))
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
