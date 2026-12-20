#lang racket/base
;; Values code sets (TEXT-FIRST-SURFACES-DESIGN §3.2), through a real init.rkt: rackmac/api's
;; setting-set! holds for the session and never writes settings.rkt, so no launch reverts a change
;; made in the dialog; the Settings dialog shows such a row read-only with "Set by init.rkt, line N"
;; and a link there; setting-save! is how a script means to write the file; and reloading without
;; the line gives the file's value back.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Languages, so a code file opens in its own
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/gui/base racket/runtime-path racket/list
         "../rackmac/settings.rkt" "../rackmac/eval.rkt" "../rackmac/platform.rkt"
         "../rackmac/definition-site.rkt" "../rackmac/show-definition.rkt" "../rackmac/editor.rkt"
         "../rackmac/ui/settings-dialog.rkt" "../rackmac/ui/controls/main.rkt")
;; wrap-width is text-tools' setting and pdf-paper-size the export extension's: load-init! loads both as built-ins
;; (fast path rule 6: the loader, so no static require of ext/text-tools/ or ext/export/ here).

;; So `#lang rackmac` resolves as a collection, the way init-test.rkt sets it up.
(define-runtime-path checkout "..")
(current-library-collection-paths (cons (simplify-path checkout) (current-library-collection-paths)))

(define (write-init! text)
  (make-directory* (config-dir))
  (display-to-file text (init-file-path) #:exists 'truncate))
(define (row-siblings control) (send (send control get-parent) get-children))

(test-case "a value init.rkt sets holds for the session and is not written to settings.rkt"
  (write-init! "#lang rackmac\n(setting-set! 'wrap-width 72)\n")
  (load-init!)
  (check-equal? (setting-ref 'wrap-width) 72)
  (check-equal? (stored-setting-value 'wrap-width 'none) 'none)
  (check-equal? (site-label (definition-site 'setting-value 'wrap-width)) "init.rkt, line 2"))

(test-case "the dialog shows it read-only, saying where, with a link there"
  (define-values (dlg control-for) (make-settings-dialog))
  (define c (control-for 'wrap-width))
  (check-false (send c is-enabled?))
  (define msg (findf (lambda (w) (is-a? w label-control%)) (row-siblings c)))
  (check-equal? (send msg get-label) "Set by init.rkt, line 2")
  (define show (findf (lambda (w) (is-a? w button-control%)) (row-siblings c)))
  (send show command (new control-event% [event-type 'button]))
  (check-regexp-match #rx"init[.]rkt$" (path->string (send (current-buffer) get-path)))
  (check-false (send (current-buffer) read-only-reason) "a person's own file opens to edit")
  (check-true (send (control-for 'pdf-paper-size) is-enabled?) "a value code did not set stays editable"))

(test-case "a dialog change to another setting is saved and no launch reverts it"
  (setting-set! 'pdf-paper-size 'a4)                ; what the dialog's choice does
  (load-init!)                                      ; a launch runs init.rkt again
  (check-equal? (setting-ref 'pdf-paper-size) 'a4)
  (check-equal? (stored-setting-value 'pdf-paper-size) 'a4))

(test-case "setting-save! writes the file on purpose"
  (write-init! "#lang rackmac\n(setting-save! 'pdf-paper-size 'letter)\n")
  (load-init!)
  (check-equal? (stored-setting-value 'pdf-paper-size) 'letter)
  (check-false (definition-site 'setting-value 'pdf-paper-size) "saved, not set by code: the dialog can change it"))

(test-case "reloading without the line gives back the file's value"
  (setting-set! 'wrap-width 90)                     ; the file now says 90 (the app's own setting-set!)
  (write-init! "#lang rackmac\n(setting-set! 'wrap-width 72)\n")
  (load-init!)
  (check-equal? (setting-ref 'wrap-width) 72)
  (write-init! "#lang rackmac\n;; no longer sets wrap-width\n")
  (load-init!)
  (check-equal? (setting-ref 'wrap-width) 90)
  (check-false (definition-site 'setting-value 'wrap-width)))
