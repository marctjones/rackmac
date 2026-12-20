#lang racket/base
;; The registries a Language joins (ENGINE-CUT, from ENGINE-LANGUAGE-lite's services-api test): the engine Language
;; (lang-plain-text.rkt), the tab engine (editor.rkt) and the backup restorer (backup-restorers.rkt). Registered while
;; an extension loads, each is undone when it unloads; registered outside a load (the app's own) each stays; text-mode,
;; the root, is never removed. lang-plain-text.rkt is NOT required statically: editor.rkt loads it on the first tab,
;; and the first case checks that load is the app's even when it happens inside an extension's load.
(require "no-front.rkt")
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/runtime-path
         (only-in "../rackmac/editor.rkt" tab-engine-for register-tab-engine!)
         (only-in "../rackmac/owner.rkt" make-extension unload-extension! current-extension extension-counts)
         (only-in "../rackmac/backup-restorers.rkt" register-backup-restorer! backup-restorer-registered?))

(define-runtime-path plain-text "../rackmac/lang-plain-text.rkt")

(test-case "the root Language loaded on a tab made inside an extension's load is the app's, not the extension's"
  (define e (make-extension 'first-tab-probe))
  (parameterize ([current-extension e]) (check-not-false (tab-engine-for 'text-mode)))
  (check-false (hash-ref (extension-counts e) 'backup-restorer #f) "text-mode's restorer was not recorded as the extension's")
  (check-false (hash-ref (extension-counts e) 'tab-engine #f))
  (unload-extension! e)
  (check-not-false (tab-engine-for 'text-mode))
  (check-true (backup-restorer-registered? 'text-mode))
  (check-true ((dynamic-require plain-text 'engine-mode-name?) 'text-mode)))

(test-case "an extension registers a Language, a tab engine and a backup restorer; unload removes all three"
  (define register-engine-language! (dynamic-require plain-text 'register-engine-language!))
  (define engine-mode-name? (dynamic-require plain-text 'engine-mode-name?))
  (define e (make-extension 'lang-probe))
  (define (restore b text enc eol caret) (void))
  (define (attach b text) (void))
  (parameterize ([current-extension e])
    (register-engine-language! 'probe-lang-mode #:kind 'markdown #:entered (lambda (b) (void)))
    (register-tab-engine! 'probe-lang-mode 'probe-lang-mode attach)
    (register-backup-restorer! 'probe-lang-mode restore))
  (check-true (engine-mode-name? 'probe-lang-mode))
  (check-equal? (cdr (tab-engine-for 'probe-lang-mode)) attach)
  (check-true (backup-restorer-registered? 'probe-lang-mode))
  (for ([k '(engine-language tab-engine backup-restorer)])
    (check-not-false (hash-ref (extension-counts e) k #f) (symbol->string k)))
  (unload-extension! e)
  (check-false (engine-mode-name? 'probe-lang-mode) "the Language went with the extension")
  (check-false (backup-restorer-registered? 'probe-lang-mode) "the restorer went with the extension")
  ;; its tab engine is gone: a tab of it opens as the root's
  (check-equal? (car (tab-engine-for 'probe-lang-mode)) 'text-mode))

(test-case "an extension's tab engine over the app's: unload puts the app's back"
  (define (mine b text) (void))
  (define (theirs b text) (void))
  (register-tab-engine! 'probe-shared-mode 'probe-shared-mode mine)
  (define e (make-extension 'override-probe))
  (parameterize ([current-extension e]) (register-tab-engine! 'probe-shared-mode 'probe-shared-mode theirs))
  (check-equal? (cdr (tab-engine-for 'probe-shared-mode)) theirs)
  (unload-extension! e)
  (check-equal? (cdr (tab-engine-for 'probe-shared-mode)) mine))

(test-case "outside a load nothing is recorded, and text-mode stays regardless"
  (define register-engine-language! (dynamic-require plain-text 'register-engine-language!))
  (define unregister-engine-language! (dynamic-require plain-text 'unregister-engine-language!))
  (define engine-mode-name? (dynamic-require plain-text 'engine-mode-name?))
  (register-engine-language! 'probe-builtin-mode)
  (check-true (engine-mode-name? 'probe-builtin-mode))
  (unregister-engine-language! 'text-mode)
  (check-true (engine-mode-name? 'text-mode))
  (unregister-engine-language! 'probe-builtin-mode)
  (check-false (engine-mode-name? 'probe-builtin-mode)))
