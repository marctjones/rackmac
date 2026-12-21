#lang racket/base
;; The settings file, text first (rackmac/settings.rkt with rackmac/settings/grammar.rkt;
;; #916 (old text-first surfaces design §3.1)), against the owner's safeguards for reversing the old re-plan §6's
;; put-preferences (2026-10-17): a one-time migration that keeps a backup, the old settings.rktd
;; still there to read, the file parsed and never evaluated, and the comments a person writes
;; surviving every change. Also: a value set to itself writes nothing, an entry nothing registers
;; is kept, an unreadable file is never written, a bad value is reported at its line, and an
;; open settings.rkt tab is patched as one undo step (saved at once only when it was clean).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Languages, so a code file opens in its own
(require (only-in "../rackmac/buffer-caret.rkt" buffer-text))
(require (only-in "../rackmac/buffer-api.rkt" buffer-length replace-range!)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))
(require rackunit racket/class racket/file racket/string racket/list
         "../rackmac/settings.rkt" "../rackmac/hook.rkt" "../rackmac/owner.rkt" "../rackmac/platform.rkt"
         "../rackmac/editor.rkt" "../rackmac/ui/settings-dialog.rkt")

;; Each case gets a config folder of its own (migration looks at a folder once per run).
(define (fresh-home!)
  (define d (make-temporary-file "rackmac-settings~a" 'directory))
  (putenv "RACKMAC_HOME" (path->string d))
  d)
(define (file-text) (file->string (settings-file-path)))
(define reports '())
(define (with-reports thunk)
  (set! reports '())
  (parameterize ([error-reporter (lambda (who e) (set! reports (cons (if (exn? e) (exn-message e) e) reports)))])
    (thunk)))
(define-syntax-rule (setting! name default contract)
  (define-setting name #:contract contract #:default default #:doc "A test setting."))

(test-case "a new value is a new entry in a #lang rackmac/settings file, read back after a restart"
  (fresh-home!)
  (setting! sf-new "a" string?)
  (setting-set! 'sf-new "b")
  (check-regexp-match #rx"^#lang rackmac/settings\n" (file-text))
  (check-regexp-match #rx"\n[(]sf-new \"b\"[)]\n" (file-text))
  (setting! sf-new "a" string?)                       ; registered again: read from the file
  (check-equal? (setting-ref 'sf-new) "b"))

(test-case "the comments a person writes survive: only the value's characters change"
  (fresh-home!)
  (define by-hand (string-append "#lang rackmac/settings\n;; My settings, by hand.\n\n"
                                 ";; Court filings are reviewed on paper.\n(sf-paper \"Letter\")\n"
                                 "(sf-width 72)   ; narrow, for exhibits\n\n;; the end\n"))
  (make-directory* (config-dir))
  (display-to-file by-hand (settings-file-path))
  (setting! sf-paper "A4" string?)
  (setting! sf-width 80 exact-integer?)
  (check-equal? (setting-ref 'sf-width) 72)
  (setting-set! 'sf-width 66)
  (check-equal? (file-text) (string-replace by-hand "(sf-width 72)" "(sf-width 66)"))
  (setting-set! 'sf-paper "A4")
  (check-equal? (file-text) (string-replace (string-replace by-hand "(sf-width 72)" "(sf-width 66)")
                                            "(sf-paper \"Letter\")" "(sf-paper \"A4\")")))

(test-case "setting a value to what it already is writes nothing"
  (fresh-home!)
  (setting! sf-same 1 exact-integer?)
  (setting-set! 'sf-same 2)
  (define before (file-text))
  (define stamp (file-or-directory-modify-seconds (settings-file-path)))
  (sleep 1.1)
  (setting-set! 'sf-same 2)
  (check-equal? (file-text) before)
  (check-equal? (file-or-directory-modify-seconds (settings-file-path)) stamp "not even rewritten"))

(test-case "an entry no extension registers now is kept, untouched"
  (fresh-home!)
  (make-directory* (config-dir))
  (display-to-file "#lang rackmac/settings\n;; from the Deadlines extension\n(deadlines-default-days 14)\n" (settings-file-path))
  (setting! sf-other #f boolean?)
  (setting-set! 'sf-other #t)
  (check-regexp-match #rx";; from the Deadlines extension\n[(]deadlines-default-days 14[)]\n" (file-text))
  (check-equal? (stored-setting-value 'deadlines-default-days) 14))

(test-case "the file is parsed, never evaluated"
  (fresh-home!)
  (make-directory* (config-dir))
  (define marker (build-path (config-dir) "evaluated"))
  (display-to-file (format "#lang rackmac/settings\n(sf-code (begin (with-output-to-file ~s void) 5))\n"
                           (path->string marker))
                   (settings-file-path))
  (with-reports (lambda () (setting! sf-code 1 exact-integer?)))
  (check-equal? (setting-ref 'sf-code) 1 "a form is data: it fails the contract, and the default is used")
  (check-false (file-exists? marker) "nothing in the file ran")
  (check-true (ormap (lambda (r) (regexp-match? #rx"settings[.]rkt, line 2: sf-code" r)) reports)
              "reported at its line"))

(test-case "a file that cannot be read whole is never written; the change holds for the session"
  (fresh-home!)
  (make-directory* (config-dir))
  (define broken "#lang rackmac/settings\n(sf-broken 1)\n(oops \"unfinished\n")
  (display-to-file broken (settings-file-path))
  (with-reports (lambda () (setting! sf-broken 0 exact-integer?) (setting-set! 'sf-broken 2)))
  (check-equal? (setting-ref 'sf-broken) 2)
  (check-equal? (file-text) broken)
  (check-true (ormap (lambda (r) (regexp-match? #rx"could not be read whole" r)) reports)))

(test-case "migration: once, from settings.rktd, which stays as it was and is also backed up"
  (fresh-home!)
  (make-directory* (config-dir))
  (define old "((sf-mig-a \"kept\") (sf-mig-b 7) (sf-mig-unknown #t))\n")
  (display-to-file old (legacy-settings-file-path))
  (setting! sf-mig-a "x" string?)
  (setting! sf-mig-b 0 exact-integer?)
  (check-equal? (setting-ref 'sf-mig-a) "kept")
  (check-equal? (setting-ref 'sf-mig-b) 7)
  (check-regexp-match #rx"Moved here from settings[.]rktd" (file-text))
  (check-regexp-match #rx"[(]sf-mig-unknown #t[)]" (file-text) "every value moves, registered or not")
  (check-equal? (file->string (legacy-settings-file-path)) old "the old file is left for an older Rackmac")
  (check-equal? (file->string (build-path (config-dir) "settings.rktd.backup")) old)
  (setting-set! 'sf-mig-b 8)
  (check-equal? (file->string (legacy-settings-file-path)) old "and never written again")
  (delete-file (settings-file-path))
  (setting! sf-mig-a "x" string?)
  (check-equal? (setting-ref 'sf-mig-a) "x" "a deleted settings.rkt is not brought back from the old file"))

(test-case "settings.rkt open in a tab: the tab is patched, as one undo step"
  (fresh-home!)
  (setting! sf-tab 1 exact-integer?)
  (setting-set! 'sf-tab 2)
  (define b (open-file! (settings-file-path)))
  (setting-set! 'sf-tab 3)
  (check-regexp-match #rx"[(]sf-tab 3[)]" (buffer-text b))
  (check-false (send b is-modified?) "a clean tab is saved at once")
  (check-regexp-match #rx"[(]sf-tab 3[)]" (file-text))
  (replace-range! (buffer-length b) (buffer-length b) ";; my note\n" b)
  (setting-set! 'sf-tab 4)
  (check-regexp-match #rx"[(]sf-tab 4[)]\n;; my note\n" (buffer-text b) "patched around the person's edit")
  (check-true (send b is-modified?) "a tab with unsaved edits stays unsaved")
  (check-regexp-match #rx"[(]sf-tab 3[)]" (file-text) "the file waits for the person's Save")
  (send (engine-document-of b) undo)
  (check-regexp-match #rx"[(]sf-tab 3[)]" (buffer-text b) "the patch is one undo step")
  (kill-buffer! b))
