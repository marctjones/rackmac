#lang racket/base
;; Light/dark colors and the editor's faces and size.
(require racket/class racket/draw racket/list racket/port racket/system "ui/tokens.rkt")
(provide theme-color current-theme-name set-theme! toggle-theme! detect-theme set-system-appearance-reader!
         set-system-control-font!
         font-size set-font-size! default-font-size canvas-background
         mono-face prose-face ui-face ui-font resolve-face mono-faces prose-faces)

; Colors come from ui/tokens.rkt (roles); this module keeps the editor's faces and size.
(define (mac-dark-mode?)
  ;; `AppleInterfaceStyle` is "Dark" in dark mode and absent in light mode.
  (with-handlers ([exn:fail? (lambda (e) #f)])        ; no `defaults` command: assume light
    (regexp-match? #rx"^Dark"
                   (with-output-to-string
                     (lambda () (parameterize ([current-error-port (open-output-nowhere)])
                                  (system* "/usr/bin/defaults" "read" "-g" "AppleInterfaceStyle")))))))

;; How the system's light or dark appearance is read: a thunk giving 'light or 'dark. Read here
;; without a window system (macOS's defaults; light elsewhere); the host the app runs on installs a
;; better reader at start (appearance.rkt for racket/gui; Rally's host appearance, rally#39, for the
;; app on Rally), so this module needs no GUI library.
(define system-appearance-reader
  (lambda () (if (and (eq? (system-type 'os) 'macosx) (mac-dark-mode?)) 'dark 'light)))
(define (set-system-appearance-reader! read)
  (set! system-appearance-reader read)
  (set-appearance! (let ([d (detect-theme)]) (if (memq d '(light dark)) d 'light))))

(define (detect-theme)
  (cond [(getenv "RACKMAC_THEME") => string->symbol]
        [else (system-appearance-reader)]))

(set-appearance! (let ([d (detect-theme)]) (if (memq d '(light dark)) d 'light)))
(define (current-theme-name) current-appearance)
(define (set-theme! name) (set-appearance! name))
(define (toggle-theme!) (set-theme! (if (eq? current-appearance 'dark) 'light 'dark)))

;; Old names used by the highlighter: bg/fg are the surface/text roles, error is a face.
(define (theme-color key)
  (token (case key [(bg) 'surface] [(fg) 'text] [(error) 'face-error] [else key])))

(define (canvas-background) (token 'surface))

;; The zoom percentage segment in the status bar is font-size / (default-font-size).
(define (default-font-size) (if (eq? (system-type 'os) 'macosx) 14 12))
(define font-size (default-font-size))
(define (set-font-size! n) (set! font-size (max 8 (min 48 n))))

;; Faces from the Skeptical Engineering type system (docs/UI-DESIGN.md section 1.3): IBM Plex
;; Mono for code, IBM Plex Serif for prose, IBM Plex Sans for text we paint in the chrome.
;; Plex is used when it is installed; otherwise the first installed fallback, so a machine
;; without Plex still gets a serif page and a monospace code view.
(define mono-faces
  (case (system-type 'os)
    [(macosx) '("IBM Plex Mono" "Menlo")] [(windows) '("IBM Plex Mono" "Cascadia Mono" "Consolas")]
    [else '("IBM Plex Mono" "DejaVu Sans Mono")]))
(define prose-faces
  (case (system-type 'os)
    [(macosx) '("IBM Plex Serif" "Charter" "Georgia")] [(windows) '("IBM Plex Serif" "Cambria" "Georgia")]
    [else '("IBM Plex Serif" "DejaVu Serif")]))
(define ui-faces '("IBM Plex Sans"))

;; The first of `candidates` that is installed, else #f. Tests pass their own `installed`.
(define (resolve-face candidates [installed (installed-faces)])
  (for/first ([f (in-list candidates)] #:when (member f installed)) f))
(define installed-faces
  (let ([cache #f]) (lambda () (or cache (begin (set! cache (get-face-list)) cache)))))

(define mono-face (or (resolve-face mono-faces) (last mono-faces)))
(define prose-face (or (resolve-face prose-faces) (last prose-faces)))
(define ui-face (resolve-face ui-faces))    ; #f: the OS control font

;; A font for text we paint in the chrome (status bar, later the sidebar): IBM Plex Sans at
;; the control font's size when installed, else the control font itself.
;; (Tests pass `face` to exercise the Plex branch on a machine without Plex.)
;; The OS control font: racket/draw's default UI font until the host installs the system's
;; (gui-host.rkt for racket/gui; Rally's host fonts, rally#41, for the app on Rally).
(define system-control-font (make-font #:family 'system #:size 13 #:size-in-pixels? #t))
(define (set-system-control-font! f) (set! system-control-font f))

(define (ui-font [base system-control-font] [face ui-face])
  (if face
      (make-font #:face face #:family 'swiss #:size (send base get-size)
                 #:size-in-pixels? (send base get-size-in-pixels))
      base))
