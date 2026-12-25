#lang racket/base
;; The Settings window (rackmac #965): finding a setting, one of them back to its usual value, and the lines of a part.
(require "isolated.rkt" (except-in "support.rkt" type!) rackunit
         (only-in "../../rally/rally/main.rkt" window-close!)
         (only-in "../../rally/rally/test.rkt" click! find find-all press! type! window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../settings.rkt" "../settings-window.rkt" "../window.rkt")

(start-shell!)
(define shell (open-shell!))
(define window (open-settings! (lambda () shell)))
(turns)
(define (shows? role name) (window-run-frame! window) (pair? (find-all window #:role role #:name name)))
(define mod (if (eq? (system-type) 'macosx) 'meta 'control))
(define field (find window #:name "Find a Setting"))
(define (find! words)
  (click! field)
  (press! window (list mod #\a))
  (press! window 'backspace)
  (unless (equal? words "") (type! window words))
  (turns))

(test-case "one setting goes back to its usual value, and the others stay"
  (check-false (shows? 'button "Back to Usual: Wrap long lines"))
  (set-setting! 'editor.wrap #f)
  (set-setting! 'editor.fixed-width #t)
  (until "the button" (lambda () (shows? 'button "Back to Usual: Wrap long lines")))
  (click! (find window #:role 'button #:name "Back to Usual: Wrap long lines"))
  (turns)
  (until "it to be usual" (lambda () (setting-now 'editor.wrap)))
  (until "the button to go" (lambda () (not (shows? 'button "Back to Usual: Wrap long lines"))))
  (check-true (setting-now 'editor.fixed-width))
  (reset-settings! '(editor.fixed-width)))

(test-case "a part's line comes and goes with the part"
  (define p
    (load-approved!
     (part-folder 'its-setting '() '(require rackmac/shell) '(provide start)
                  '(define (start grants)
                     (register! 'setting 'its-setting.bells (make-setting-spec 'its-setting.bells boolean? #f #:doc "Whether it rings."))
                     (register! 'settings-item 'its-setting.bells (settings-item "Ring the bells" #f "Bells" 90 'switch))))))
  (until "its line" (lambda () (shows? 'switch "Ring the bells")))
  (end-part! p)
  (until "its line to go" (lambda () (not (shows? 'switch "Ring the bells")))))

(test-case "a setting is found by its name, by what it does and by what can be chosen"
  (find! "wrap")
  (until "the others to go" (lambda () (not (shows? 'switch "Fixed-width font"))))
  (check-true (shows? 'switch "Wrap long lines"))
  (find! "factor of its font")
  (until "what it does to find it" (lambda () (shows? 'combo-box "Line spacing")))
  (find! "dark")
  (until "a choice to find it" (lambda () (shows? 'combo-box "Appearance")))
  (find! "no such words")
  (until "nothing to be found" (lambda () (shows? 'label "No setting has these words.")))
  (find! "")
  (until "all of them again" (lambda () (shows? 'switch "Wrap long lines"))))
(window-close! window)
