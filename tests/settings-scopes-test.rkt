#lang racket/base
;; Per-Language settings in the file (rackmac/settings.rkt, rackmac/settings/shape.rkt;
;; `tfs-settings-scopes`): (name value language) is a setting's value for one Language. Read when
;; the setting registers, patched by setting-set! #:language with #:save?, session-only from code,
;; refused for a global setting, and kept apart from the everywhere value.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/string
         "../rackmac/settings.rkt" "../rackmac/settings/grammar.rkt" "../rackmac/platform.rkt"
         "../rackmac/editor.rkt" (prefix-in api: "../rackmac/api.rkt"))

(test-case "(name value language) parses with the name (cons name language)"
  (define p (parse-settings "#lang rackmac/settings\n(wrap 72)\n(wrap 90 markdown-mode)\n(wrap 1 \"x\")\n"))
  (check-equal? (for/list ([e (parsed-entries p)]) (cons (entry-name e) (entry-value e)))
                '((wrap . 72) ((wrap . markdown-mode) . 90)))
  (check-equal? (parsed-ref p 'wrap) 72 "the everywhere value is still the plain name's")
  (check-regexp-match #rx"Language comes after its value" (problem-message (car (parsed-problems p)))))

(make-directory* (config-dir))
(define original (string-append "#lang rackmac/settings\n"
                                "(scope-test-width 72)\n"
                                ";; notes wrap wider\n"
                                "(scope-test-width 90 markdown-mode)\n"
                                "(scope-test-global #t markdown-mode)\n"
                                "(scope-test-width \"wide\" racket-mode)\n"))
(display-to-file original (build-path (config-dir) "settings.rkt") #:exists 'replace)
(define-setting scope-test-width #:contract exact-positive-integer? #:default 80 #:scope 'document
  #:doc "A test width.")
(define-setting scope-test-global #:contract boolean? #:default #f #:doc "A test global.")
(define (file) (file->string (build-path (config-dir) "settings.rkt")))

(test-case "a Language's value from the file applies in that Language only"
  (check-equal? (setting-ref 'scope-test-width) 72)
  (check-equal? (setting-ref 'scope-test-width #:language 'markdown-mode) 90)
  (check-equal? (setting-ref 'scope-test-width #:language 'text-mode) 72)
  (check-equal? (setting-ref 'scope-test-width #:language 'racket-mode) 72 "a value that fails the contract is not used")
  (check-false (setting-ref 'scope-test-global #:language 'markdown-mode))
  (define log (send (messages-buffer) get-text))
  (check-regexp-match #rx"line 5: scope-test-global is a global setting; it cannot be set for one Language" log)
  (check-regexp-match #rx"line 6: scope-test-width for racket-mode: \"wide\" does not satisfy its contract" log))

(test-case "setting a Language's value saves it as a patch; the everywhere value is left alone"
  (setting-set! 'scope-test-width 100 #:language 'markdown-mode)
  (check-equal? (file) (string-replace original "(scope-test-width 90 markdown-mode)" "(scope-test-width 100 markdown-mode)"))
  (setting-set! 'scope-test-width 64 #:language 'text-mode)
  (check-regexp-match #rx"\\(scope-test-width \"wide\" racket-mode\\)\n\\(scope-test-width 64 text-mode\\)\n$" (file))
  (check-equal? (setting-ref 'scope-test-width) 72)
  (check-equal? (stored-setting-value 'scope-test-width) 72))

(test-case "from code, a Language's value holds for the session and is not written"
  (define before (file))
  (api:setting-set! 'scope-test-width 120 #:language 'markdown-mode)
  (check-equal? (setting-ref 'scope-test-width #:language 'markdown-mode) 120)
  (check-equal? (file) before))
