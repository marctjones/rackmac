#lang racket/base
;; Appearance (#254, macOS part): which theme the editor uses, and when it changes. The
;; `editor-theme` setting is System (follow macOS), Light or Dark; RACKMAC_THEME still forces
;; one. The system appearance is re-read when the window is activated, so switching macOS
;; to Dark while Rackmac is in the background restyles it once on return. docs/UI-DESIGN.md §5.3.
;;
;; The whole app follows the one choice (the owner, 2026-10-20: "the whole app is either dark or light
;; theme based on the automatic setting or the manual setting"): what Rackmac paints from the tokens
;; (pages, status bar, sidebar, start screen) and the native controls and menus, whose look is AppKit's.
;; System leaves the app's appearance to macOS; Light and Dark set it (NSApplication's appearance), so a
;; Light choice in Dark Mode gives a light toolbar, tabs and panels too, not a light page in a dark window.
(require racket/class racket/gui/base (only-in ffi/unsafe _string) ffi/unsafe/objc ffi/unsafe/atomic
         "settings.rkt" "theme.rkt" "hook.rkt" "editor.rkt" "frame.rkt" "command.rkt" "platform.rkt")
(provide desired-theme refresh-appearance! editor-themes appearance-detector
         desired-app-appearance current-app-appearance)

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
  #:doc "The whole app's theme -- pages, toolbar, sidebar, panels and menus: follow the system appearance, or always Light or Dark. Light keeps every page light in Dark Mode (Always Use a Light Page). A Word document's page stays white in Dark Mode unless Dark Word pages in Dark Mode is on.")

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

;; What the native controls should look like: 'system (macOS decides), 'light or 'dark.
(define (desired-app-appearance #:forced [forced (getenv "RACKMAC_THEME")])
  (define choice (setting-ref 'editor-theme))
  (cond
    [(and forced (memq (string->symbol forced) '(light dark))) (string->symbol forced)]
    [else choice]))

;; The app's appearance now, as applied: 'system, 'light or 'dark (tests read it).
(define applied-app-appearance 'system)
(define (current-app-appearance) applied-app-appearance)

;; Sets NSApplication's appearance: nil follows macOS, else Aqua or Dark Aqua. Every window, control
;; and menu takes it at once. #t when it changed. Only on macOS; elsewhere the OS look stays.
(define (apply-app-appearance! a)
  (cond
    [(eq? a applied-app-appearance) #f]
    [else
     (set! applied-app-appearance a)
     (when (mac?)
       (start-atomic)
       (define app (tell (objc_lookUpClass "NSApplication") sharedApplication))
       (tellv app setAppearance:
              (case a
                [(light dark)
                 (tell (objc_lookUpClass "NSAppearance") appearanceNamed:
                       (tell (objc_lookUpClass "NSString") stringWithUTF8String: #:type _string
                             (if (eq? a 'dark) "NSAppearanceNameDarkAqua" "NSAppearanceNameAqua")))]
                [else #f]))
       (end-atomic))
     #t]))

;; Apply the desired theme: the native appearance first, then Rackmac's own colours. Restyles and fires
;; 'theme-changed only on a real change, so the frequent activation checks cost nothing. Returns #t
;; when anything changed.
(define (refresh-appearance! #:detect [detect (appearance-detector)]
                             #:forced [forced (getenv "RACKMAC_THEME")])
  (define native-changed? (apply-app-appearance! (desired-app-appearance #:forced forced)))
  (define want (desired-theme #:detect detect #:forced forced))
  (cond
    [(and native-changed? (eq? want (current-theme-name)))
     (run-hook 'theme-changed)                ; the chrome changed under the same page colours
     #t]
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

(register-submenu! "Editor Theme" #:menu "View" #:menu-order 30 #:eager? #t populate!)   ; reachable with no document, by VoiceOver too

;; The page rule's setting by the name people look for (docs/DOCLING-MODE-DESIGN.md §11.7): notes and
;; Docling pages follow the appearance; this keeps them light, as a .docx page always is. It is Editor
;; Theme > Light, so there is one setting, not two.
(define-command (always-light-page)
  #:title "Always Use a Light Page"
  #:aliases ("light page" "white page" "light paper" "paper white")
  #:help "Keep every document's page light, even when macOS is in Dark Mode (View > Editor Theme > Light). Again: follow the system."
  #:checked (lambda () (eq? (setting-ref 'editor-theme) 'light))
  (setting-set! 'editor-theme (if (eq? (setting-ref 'editor-theme) 'light) 'system 'light)))
