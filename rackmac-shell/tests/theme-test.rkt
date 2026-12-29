#lang racket/base
;; The setting for the theme, beside Appearance: every open window has the chosen one at once.
(require "isolated.rkt" (except-in "support.rkt" type!) rackunit
         (only-in "../../rally/rally/main.rkt" find-theme-family fluent-theme theme-color window-close! window-content)
         (only-in "../../rally/rally/element.rkt" element-theme)
         (only-in "../../rally/rally/test.rkt" click! find find-all type! window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../settings.rkt" "../settings-window.rkt" "../window.rkt")

(start-shell!)
(define shell (open-shell!))
(define window (open-settings! (lambda () shell)))
(turns)
(define (picture name) (find window #:role 'radio-button #:name name))
(define (choose! name) (click! (picture name)) (turns))
(define (accents) (for/list ([w (in-list (list shell window))]) (theme-color (element-theme (window-content w)) 'accent)))
(define (accent-of id scheme) (theme-color (fluent-theme #:family (find-theme-family id) #:scheme scheme) 'accent))
(define (both id scheme) (let ([its (accent-of id scheme)]) (list its its)))
(define (shows-back?) (window-run-frame! window) (pair? (find-all window #:role 'button #:name "Back to Usual: Theme")))

;; so that its line is in view, in a window that is not scrolled
(click! (find window #:name "Find a Setting"))
(type! window "berry")
(set-setting! 'window.appearance 'light)
(until "the line, found by a theme's name" (lambda () (window-run-frame! window) (null? (find-all window #:role 'combo-box #:name "Appearance"))))

(test-case "nobody has chosen one"
  (check-equal? (setting-now 'window.theme) 'rally)
  (check-equal? (accents) (both 'rally 'light)))

(test-case "a click on a theme's picture gives it to all open windows, in light and in dark"
  (choose! "Forest")
  (check-equal? (setting-now 'window.theme) 'forest)
  (until "both windows to have it" (lambda () (equal? (accents) (both 'forest 'light))))
  (set-setting! 'window.appearance 'dark)
  (until "its dark look" (lambda () (equal? (accents) (both 'forest 'dark)))))

(test-case "it goes back to the usual one"
  (until "the button" shows-back?)
  (click! (find window #:role 'button #:name "Back to Usual: Theme"))
  (until "the usual theme" (lambda () (equal? (accents) (both 'rally 'dark))))
  (until "the button to go" (lambda () (not (shows-back?)))))

(test-case "a theme that there is not, as from settings of another version, is the usual one"
  (set-setting! 'window.theme 'forest)
  (until "another" (lambda () (equal? (accents) (both 'forest 'dark))))
  (set-setting! 'window.theme 'no-such-theme)
  (until "the usual theme" (lambda () (equal? (accents) (both 'rally 'dark)))))
(window-close! window)
