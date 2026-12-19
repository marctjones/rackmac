#lang racket/base
;; A smoke run or a test never reaches the person's real config folder: with RACKMAC_SMOKE or RACKMAC_TEST set and no
;; RACKMAC_HOME, config-dir raises (rackmac/platform.rkt). Each case runs in a fresh process, so this test's own
;; environment (and the real ~/.config/rackmac) is never touched.
(require rackunit racket/port racket/system racket/runtime-path racket/file)
(define-runtime-path platform "../rackmac/platform.rkt")

;; Runs `(config-dir)` in a fresh racket with exactly `env` (name . value) set on top of PATH and HOME; returns
;; (cons exit-code output).
(define (config-dir-with env)
  (define vars (make-environment-variables))
  (for ([k '(#"PATH" #"HOME")]) (define v (environment-variables-ref (current-environment-variables) k))
    (when v (environment-variables-set! vars k v)))
  (for ([kv env]) (environment-variables-set! vars (string->bytes/utf-8 (car kv)) (string->bytes/utf-8 (cdr kv))))
  (define out (open-output-string))
  (define code
    (parameterize ([current-environment-variables vars] [current-output-port out] [current-error-port out])
      (system*/exit-code (find-executable-path "racket") "-e"
                         (format "(display (path->string ((dynamic-require (string->path ~s) 'config-dir))))"
                                 (path->string platform)))))
  (cons code (get-output-string out)))

(define tmp (make-temporary-file "rackmac-guard~a" 'directory))

(test-case "a smoke run with no RACKMAC_HOME is refused the real config folder"
  (define r (config-dir-with '(("RACKMAC_SMOKE" . "1"))))
  (check-not-equal? (car r) 0 (cdr r))
  (check-regexp-match #rx"RACKMAC_SMOKE is set but RACKMAC_HOME is not" (cdr r)))

(test-case "a test with no RACKMAC_HOME is refused too"
  (define r (config-dir-with '(("RACKMAC_TEST" . "1"))))
  (check-not-equal? (car r) 0 (cdr r))
  (check-regexp-match #rx"RACKMAC_TEST is set" (cdr r)))

(test-case "with RACKMAC_HOME, both get that folder"
  (define r (config-dir-with (list (cons "RACKMAC_SMOKE" "1") (cons "RACKMAC_TEST" "1") (cons "RACKMAC_HOME" (path->string tmp)))))
  (check-equal? (car r) 0 (cdr r))
  (check-equal? (cdr r) (path->string tmp)))

(test-case "a normal run (neither flag) still gets the person's folder"
  (define r (config-dir-with '()))
  (check-equal? (car r) 0 (cdr r))
  (check-regexp-match #rx"rackmac$" (cdr r)))

(delete-directory/files tmp)
