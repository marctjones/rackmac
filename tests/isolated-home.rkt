#lang racket/base
;; A throwaway config directory for a whole test process. Settings are read from
;; <RACKMAC_HOME>/settings.rktd while rackmac/settings.rkt's define-setting forms run, that is
;; while the `require`s of a test module are being instantiated -- before any `putenv` in the
;; test's own body. A test that sets RACKMAC_HOME in its body has therefore already seen the
;; person's real ~/.config/rackmac (Library folders, theme, autosave interval...). Require this
;; module right after no-front.rkt and before any ../rackmac/ module, and the whole process
;; reads and writes its own empty home instead; nothing the test does reaches the real one.
(require racket/file)
(provide isolated-home)

(define isolated-home (make-temporary-file "rackmac-home~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string isolated-home)))
