#lang racket/base
;; Per-Language publishing settings (#424, rackmac/publish-settings.rkt): the four settings,
;; their defaults, resolution document -> Language -> global, and how the Settings dialog
;; shows them (plain-word labels, choice controls, help text).
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Languages, so a code file opens in its own
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/class  racket/file racket/list racket/string
         "../rackmac/settings.rkt" "../rackmac/editor.rkt" "../rackmac/hook.rkt"
         "../rackmac/ext/publishing/lang-scribble.rkt" "../rackmac/ext/publishing/publish-settings.rkt"
         "../rackmac/ui/settings-dialog.rkt"
         (only-in "../rally/element.rkt" element-key element-descendants)
         (only-in "../rally/accessibility.rkt" accessibility-tree)
         (only-in "../rally/controls/simple.rkt" checkbox?) (only-in "../rally/elements/text-field.rkt" text-field?)
         (only-in "../rally/controls/choice.rkt" choice? choice-selection)
         (only-in "../rally/theme/default.rkt" light-theme) (only-in "../rally/host/headless.rkt" make-headless))

;; Isolated config dir, as in settings-test.rkt: writes never touch the real settings.rktd.
(void (putenv "RACKMAC_HOME" (path->string (make-temporary-file "rackmac-publish~a" 'directory))))

(define names '(publish-output-folder publish-preview-target publish-refresh-on-save publish-outside-library))

(test-case "defaults: browser preview, refresh off, confirm before building outside the Library"
  (define b (new-buffer! "d.scrbl" #:mode 'scribble-mode))
  (check-equal? (publish-setting 'publish-output-folder b) "")
  (check-eq? (publish-setting 'publish-preview-target b) 'browser)
  (check-false (publish-setting 'publish-refresh-on-save b))
  (check-eq? (publish-setting 'publish-outside-library b) 'confirm))

(test-case "each setting resolves per Language, and a document can override its Language"
  (define scr (new-buffer! "a.scrbl" #:mode 'scribble-mode))
  (define scr2 (new-buffer! "b.scrbl" #:mode 'scribble-mode))
  (define note (new-buffer! "n.md" #:mode 'markdown-mode))
  (setting-set! 'publish-output-folder "Handouts" #:language 'scribble-mode)
  (setting-set! 'publish-refresh-on-save #t #:language 'scribble-mode)
  (setting-set! 'publish-preview-target 'embedded #:language 'scribble-mode)
  (setting-set! 'publish-outside-library 'never #:language 'scribble-mode)
  (for ([b (list scr scr2)])
    (check-equal? (publish-setting 'publish-output-folder b) "Handouts")
    (check-true (publish-setting 'publish-refresh-on-save b))
    (check-eq? (publish-setting 'publish-preview-target b) 'embedded)
    (check-eq? (publish-setting 'publish-outside-library b) 'never))
  (check-equal? (publish-setting 'publish-output-folder note) "" "another Language keeps the global value")
  (setting-set! 'publish-output-folder "Board packet" #:document scr)
  (setting-set! 'publish-refresh-on-save #f #:document scr)
  (check-equal? (publish-setting 'publish-output-folder scr) "Board packet")
  (check-false (publish-setting 'publish-refresh-on-save scr) "an override of #f is still an override")
  (check-equal? (publish-setting 'publish-output-folder scr2) "Handouts" "the other document is unaffected"))

(test-case "a value that does not fit is reported and left alone"
  (define seen '())
  (parameterize ([error-reporter (lambda (who e) (set! seen (cons e seen)))])
    (setting-set! 'publish-preview-target 'holographic #:language 'racket-mode)
    (setting-set! 'publish-refresh-on-save "yes" #:language 'racket-mode)
    (setting-set! 'publish-outside-library 'always #:language 'racket-mode))
  (check-equal? (length seen) 3)
  (define b (new-buffer! "r.rkt" #:mode 'racket-mode))
  (check-eq? (publish-setting 'publish-preview-target b) 'browser))

(define (row tree name) (findf (lambda (e) (eq? (element-key e) name)) (element-descendants tree)))
(define (names-in n) (cons (cadr n) (append-map names-in (list-ref n 4))))   ; every name in the accessibility tree
;; the label a chooser shows: its setting's choice at the chooser's selection
(define (shown-choice tree name)
  (cdr (list-ref (setting-choices (find-setting name)) (choice-selection (row tree name)))))

(test-case "the Settings window shows them under Publishing with plain labels"
  (define tree (settings-view #:close void #:edit-as-code void))
  (void (make-headless tree #:width 520 #:height 600 #:theme light-theme))
  (check-true (text-field? (row tree 'publish-output-folder)))
  (check-true (choice? (row tree 'publish-preview-target)))
  (check-true (checkbox? (row tree 'publish-refresh-on-save)))
  (check-true (choice? (row tree 'publish-outside-library)))
  (define labels (names-in (accessibility-tree tree)))
  (for ([l '("Output folder" "Show the preview in" "Refresh the preview when I save"
             "Build files outside the Library")])
    (check-not-false (member l labels) l))
  (check-equal? (shown-choice tree 'publish-preview-target) "My web browser")
  (check-equal? (shown-choice tree 'publish-outside-library) "Ask me first")
  ;; The help text is not drawn under each control, but must exist, for Describe and docs.
  (for ([n names])
    (check-not-equal? (setting-doc (find-setting n)) "" (format "~a has help text" n))))

(test-case "no Emacs vocabulary in the labels, help or choices"
  (for ([n names])
    (define s (find-setting n))
    (define text (string-append (or (setting-label s) "") " " (setting-doc s) " "
                                (string-join (map cdr (or (setting-choices s) '())) " ")))
    (check-false (regexp-match? #rx"(?i:buffer|major mode|minibuffer|kill|yank)" text) text)))
