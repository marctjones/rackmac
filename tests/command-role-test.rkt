#lang racket/base
;; Hardening item 7: the app's own places (the About menu item, the tab strip's "+", the palette, the Settings
;; dialog's Edit as Code) run a role, and an extension fills the role with a command of its own. The core names no
;; feature's command; a role nobody fills does nothing; an extension's role goes at its unload.
(require "no-front.rkt")
(require "isolated-home.rkt")
(require rackunit "../rackmac/command.rkt"
         (only-in "../rackmac/owner.rkt" make-extension current-extension unload-extension!))

(test-case "an unfilled role does nothing"
  (check-false (role-command 'cr-nobody))
  (check-false (run-role-command! 'cr-nobody)))

(test-case "an extension fills a role with its command, and the role leaves with it"
  (define ran 0)
  (define e (make-extension "cr-ext"))
  (parameterize ([current-extension e])
    (register-command! 'cr-about (lambda () (set! ran (add1 ran))))
    (register-command-role! 'cr-place 'cr-about))
  (check-eq? (role-command 'cr-place) 'cr-about)
  (check-true (run-role-command! 'cr-place))
  (check-equal? ran 1)
  (unload-extension! e)
  (check-false (role-command 'cr-place))
  (check-false (run-role-command! 'cr-place)))

(test-case "a later fill replaces an earlier one and gives it back at its unload"
  (register-command! 'cr-first void)
  (register-command! 'cr-second void)
  (register-command-role! 'cr-shared 'cr-first)
  (define e (make-extension "cr-later"))
  (parameterize ([current-extension e]) (register-command-role! 'cr-shared 'cr-second))
  (check-eq? (role-command 'cr-shared) 'cr-second)
  (unload-extension! e)
  (check-eq? (role-command 'cr-shared) 'cr-first))

(test-case "a role whose command is not registered does nothing"
  (register-command-role! 'cr-dangling 'cr-no-such-command)
  (check-false (run-role-command! 'cr-dangling)))
