#lang racket/base
;; Appearance (#254, macOS part): which theme the editor uses, and when it changes. The
;; `editor-theme` setting is System (follow macOS), Light or Dark; RACKMAC_THEME still forces
;; one. The system appearance is re-read when the window is activated, so switching macOS
;; to Dark while Rackmac is in the background restyles it once on return. docs/UI-DESIGN.md §5.3.
(require racket/class racket/gui/base
         "settings.rkt" "theme.rkt" "hook.rkt" "editor.rkt" "frame.rkt" "command.rkt")
(provide desired-theme refresh-appearance! editor-themes appearance-detector)

(define editor-themes '(system light dark))

;; Shared with the Settings dialog's choice% (#291) and the View > Editor Theme submenu below,
;; so the two never drift apart.
(define editor-theme-choices
  '((system . "Use System Setting") (light . "Light") (dark . "Dark")))

(define-setting editor-theme
  #:contract (lambda (v) (and (memq v editor-themes) #t))
  #:default 'system
  #:category "Appearance"
  #:choices editor-theme-choices
  #:doc "Editor theme: follow the system appearance, or always Light or Dark. Light keeps every page light in Dark Mode (Always Use a Light Page). In Dark a Word document's page is dark too, its own colors lightened where they would not read.")

;; How the system appearance is read: a parameter so tests can stand in for macOS.
(define appearance-detector (make-parameter detect-theme))

;; The theme the editor should show now. `detect` and `forced` are arguments so tests can
;; stand in for macOS and the environment.
(define (desired-theme #:detect [detect (appearance-detector)]
                       #:forced [forced (getenv "RACKMAC_THEME")])
  (define choice (setting-ref 'editor-theme))
  (cond
    [(and forced (memq (string->symbol forced) '(light dark))) (string->symbol forced)]
    [(eq? choice 'system) (let ([d (detect)]) (if (memq d '(light dark)) d 'light))]
    [else choice]))

;; Apply the desired theme. Restyles and fires 'theme-changed only on a real change, so the
;; frequent activation checks cost nothing. Returns #t when the theme changed.
(define (refresh-appearance! #:detect [detect (appearance-detector)]
                             #:forced [forced (getenv "RACKMAC_THEME")])
  (define want (desired-theme #:detect detect #:forced forced))
  (cond
    [(eq? want (current-theme-name)) #f]
    [else
     (set-theme! want)
     (for ([b (in-list (all-buffers))]) (send b rehighlight!))
     (run-hook 'theme-changed)
     #t]))

(add-hook! 'window-activated (lambda () (refresh-appearance!)))
(add-hook! 'setting-changed
           (lambda (name . _) (when (eq? name 'editor-theme) (refresh-appearance!))))

;; View > Editor Theme ▸ System / Light / Dark, the current choice checked.
(define (populate! m)
  (define current (setting-ref 'editor-theme))
  (for ([choice+label (in-list editor-theme-choices)])
    (define choice (car choice+label))
    (new checkable-menu-item% [label (cdr choice+label)] [parent m] [checked (eq? choice current)]
         [callback (lambda (i e) (setting-set! 'editor-theme choice))])))

(register-submenu! "Editor Theme" #:menu "View" #:menu-order 30 populate!)

;; The page rule's setting by the name people look for (docs/DOCLING-MODE-DESIGN.md §11.7): notes and
;; Docling pages follow the appearance; this keeps them light, as a .docx page always is. It is Editor
;; Theme > Light, so there is one setting, not two.
(define-command (always-light-page)
  #:title "Always Use a Light Page"
  #:aliases ("light page" "white page" "light paper" "paper white")
  #:help "Keep every document's page light, even when macOS is in Dark Mode (View > Editor Theme > Light). Again: follow the system."
  #:checked (lambda () (eq? (setting-ref 'editor-theme) 'light))
  (setting-set! 'editor-theme (if (eq? (setting-ref 'editor-theme) 'light) 'system 'light)))
