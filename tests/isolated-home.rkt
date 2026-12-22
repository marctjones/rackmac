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
;; Every temporary file of the process goes into one folder of its own, deleted when the process
;; exits: TMPDIR points there, so make-temporary-file and make-temporary-directory (here, in the
;; test and in the subprocesses it starts) put what they make inside it (#931).
(require racket/file)
(provide isolated-home test-temp-dir)

(define test-temp-dir (make-temporary-file "rackmac-test~a" 'directory))
(void (putenv "TMPDIR" (path->string test-temp-dir)))
(void (plumber-add-flush! (current-plumber)
                          (lambda (_) (delete-directory/files test-temp-dir #:must-exist? #f))))

(define isolated-home (make-temporary-directory "rackmac-home~a"))
(void (putenv "RACKMAC_HOME" (path->string isolated-home)))
;; A test: a subprocess it starts that drops RACKMAC_HOME is refused the real home (platform.rkt's config-dir).
(void (putenv "RACKMAC_TEST" "1"))
