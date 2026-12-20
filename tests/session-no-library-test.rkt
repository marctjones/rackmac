#lang racket/base
;; The session works with Library left out (F5): session.rkt asks find-setting before it reads Library's
;; library-folders setting, so nothing is reported as an unknown setting and the saved session holds no folders.
;; This file does not require library/folders.rkt, which defines that setting.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class
         "../rackmac/ext/session-and-file-changes/session.rkt" "../rackmac/editor.rkt" "../rackmac/hook.rkt" "../rackmac/settings.rkt")

(define dir (make-temporary-file "rackmac-session-nolib~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string (build-path dir "config"))))

(test-case "with Library left out, saving and restoring a session reports nothing and has no folders"
  (check-false (find-setting 'library-folders) "the setting is not defined in this test")
  (define p (build-path dir "a.txt"))
  (display-to-file "alpha" p)
  (define reports '())
  (parameterize ([error-reporter (lambda (who e) (set! reports (cons (list who e) reports)))])
    (define b (open-file! p))
    (save-session!)
    (define-values (entries active folders) (load-session))
    (check-equal? (length entries) 1)
    (check-equal? folders '() "no Library folders")
    (kill-buffer! b)
    (restore-session!))
  (check-equal? reports '() "nothing reported, as an unknown setting would be")
  (for ([b (in-list (visible-buffers))]) (send b set-modified #f) (kill-buffer! b)))
