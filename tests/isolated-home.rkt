#lang racket/base
;; A throwaway config directory for a whole test process. Settings are read from
;; <RACKMAC_HOME>/settings.rkt while rackmac/settings.rkt's define-setting forms run, that is
;; while the `require`s of a test module are being instantiated -- before any `putenv` in the
;; test's own body. A test that sets RACKMAC_HOME in its body has therefore already seen the
;; person's real ~/.config/rackmac (Library folders, theme, autosave interval...). Require this
;; module right after no-front.rkt and before any ../rackmac/ module, and the whole process
;; reads and writes its own empty home instead; nothing the test does reaches the real one.
;; Only a test file requires this, never a helper it shares: when a helper in tests/ also requires it, a
;; ../rackmac module required before that helper ran first and read the real home (codec-test, 2026-12-20).
(require racket/file)
(provide isolated-home)

(define isolated-home (make-temporary-file "rackmac-home~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string isolated-home)))
;; A test: a subprocess it starts that drops RACKMAC_HOME is refused the real home (platform.rkt's config-dir).
(void (putenv "RACKMAC_TEST" "1"))
