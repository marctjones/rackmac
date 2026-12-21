#lang racket/base
;; Values code sets (#916 (old text-first surfaces design §3.2)), through a real init.rkt: rackmac/api's
;; setting-set! holds for the session and never writes settings.rkt, so no launch reverts a change
;; made in the dialog; the Settings dialog shows such a row read-only with "Set by init.rkt, line N"
;; and a link there; setting-save! is how a script means to write the file; and reloading without
;; the line gives the file's value back.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require rackunit racket/class racket/file  racket/runtime-path racket/list
         "../rackmac/settings.rkt" "../rackmac/eval.rkt" "../rackmac/platform.rkt"
         "../rackmac/definition-site.rkt" "../rackmac/show-definition.rkt" "../rackmac/editor.rkt"
         "../rackmac/ui/settings-dialog.rkt"
         (only-in "../rally/element.rkt" element-key element-descendants element-parent element-children element-enabled?)
         (only-in "../rally/elements/text.rkt" text?) (only-in "../rally/element.rkt" property)
         (only-in "../rally/elements/button.rkt" button? button-text)
         (only-in "../rally/geom.rkt" rect-x rect-y rect-h)
         (only-in "../rally/element.rkt" element-absolute-bounds)
         (only-in "../rally/theme/default.rkt" light-theme) (only-in "../rally/host/headless.rkt" make-headless headless-click!))
;; wrap-width is text-tools' setting and pdf-paper-size the export extension's: load-init! loads both as built-ins
;; (fast path rule 6: the loader, so no static require of ext/text-tools/ or ext/export/ here).

;; So `#lang rackmac` resolves as a collection, the way init-test.rkt sets it up.
(define-runtime-path checkout "..")
(current-library-collection-paths (cons (simplify-path checkout) (current-library-collection-paths)))

(define (write-init! text)
  (make-directory* (config-dir))
  (display-to-file text (init-file-path) #:exists 'truncate))
(define (row tree name) (findf (lambda (e) (eq? (element-key e) name)) (element-descendants tree)))
(define (row-siblings control) (element-children (element-parent control)))

(test-case "a value init.rkt sets holds for the session and is not written to settings.rkt"
  (write-init! "#lang rackmac\n(setting-set! 'wrap-width 72)\n")
  (load-init!)
  (check-equal? (setting-ref 'wrap-width) 72)
  (check-equal? (stored-setting-value 'wrap-width 'none) 'none)
  (check-equal? (site-label (definition-site 'setting-value 'wrap-width)) "init.rkt, line 2"))

(test-case "the Settings window shows it read-only, saying where, with a link there"
  (define tree (settings-view #:close void #:edit-as-code void))
  (define hl (make-headless tree #:width 520 #:height 4000 #:theme light-theme))   ; tall: every row on screen, nothing to scroll
  (define c (row tree 'wrap-width))
  (check-false (element-enabled? c))
  (check-not-false (findf (lambda (e) (and (text? e) (equal? (property e 'text) "Set by init.rkt, line 2"))) (row-siblings c)))
  (define show (findf (lambda (e) (and (button? e) (equal? (button-text e) "Show"))) (row-siblings c)))
  (define bnds (element-absolute-bounds show))
  (headless-click! hl (+ (rect-x bnds) 4) (+ (rect-y bnds) (/ (rect-h bnds) 2)))
  (check-regexp-match #rx"init[.]rkt$" (path->string (send (current-buffer) get-path)))
  (check-false (send (current-buffer) read-only-reason) "a person's own file opens to edit")
  (check-true (element-enabled? (row tree 'pdf-paper-size)) "a value code did not set stays editable"))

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
