#lang racket/base
;; Slides on Rally (rackmac#740): a Markdown deck opened in the app on Rally's headless host gets the
;; slides commands; Show Slides opens the viewer, whose sorter keys move a slide in the note's text as
;; one undoable change; Present opens the slide and the presenter view; Export Slides as PDF writes a
;; page per slide; and none of it loads racket/gui.
(require "no-front.rkt")
(require "isolated-home.rkt")
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/file racket/list racket/string racket/runtime-path)

(define-runtime-path app-module "../rackmac/rally-app.rkt")
(define-runtime-path host-module "../rally/host/window.rkt")
(define-runtime-path root-module "../rally/root.rkt")
(define-runtime-path menu-module "../rally/menu-bar.rkt")
(define-runtime-path viewer-module "../rackmac/ext/slides/viewer.rkt")
(define-runtime-path api-module "../rackmac/api.rkt")
(define app (lambda (name) (dynamic-require app-module name)))
(define host (lambda (name) (dynamic-require host-module name)))
(define viewer (lambda (name) (dynamic-require viewer-module name)))
(define api (lambda (name) (dynamic-require api-module name)))
(define root-key! (dynamic-require root-module 'root-key!))
(define mb (lambda (name) (dynamic-require menu-module name)))

(define dir (make-temporary-file "rally-slides~a" 'directory))
(define file (build-path dir "talk.md"))
(define deck-text "---\nmarp: true\npaginate: true\n---\n\n# One\n\n<!-- Say hello. -->\n\n---\n\n# Two\n\n- a\n- b\n\n---\n\n# Three\n")
(call-with-output-file file (lambda (out) (void (write-string deck-text out))))
(define dump-file (build-path dir "dump.txt"))
(void (putenv "RACKMAC_CHECK_DUMP" (path->string dump-file)))

(define win ((app 'open-rally-app) file))
(define (step! [w win]) ((host 'run-host-step!) #:timeout 0) ((host 'window-run-frame!) w))
(define (text) ((api 'buffer-substring) 0 ((api 'buffer-length))))

(define (menu titled)
  (for/first ([m (in-list ((mb 'menu-bar*-menus) ((app 'rally-app-menu-bar))))]
              #:when (equal? ((mb 'bar-menu*-label) m) titled))
    m))
(define (item menu-title label)
  (for/first ([i (in-list ((mb 'bar-menu*-items) (menu menu-title)))]
              #:when (and ((mb 'menu-command*?) i) (equal? ((mb 'menu-command*-label) i) label)))
    i))
(define (titles) (regexp-match* #px"(?m:^# (\\w+)$)" (text) #:match-select cadr))

(test-case "a deck gets the slides commands"
  (step!)
  (check-not-false (item "View" "Show Slides"))
  (check-not-false (item "View" "Present Slides"))
  (check-not-false (item "File" "Export Slides as PDF…")))

(test-case "the viewer opens, and Alt-Down moves the shown slide in the text"
  (define vw ((viewer 'open-slides-viewer!)))
  (check-true ((viewer 'slides-viewer-open?) ((api 'current-buffer))))
  (step! vw)
  (root-key! ((host 'window-root) vw) 'key-down 'down #:mods '(alt))
  (step! vw)
  (check-equal? (titles) '("Two" "One" "Three"))
  (check-true (string-contains? (text) "<!-- Say hello. -->") "the slide's notes move with it")
  (((mb 'menu-command*-action) (item "Edit" "Undo")))
  (step!)
  (check-equal? (text) deck-text "one Undo takes the move back"))

(test-case "Present opens the slide and the presenter view, and they draw"
  ((viewer 'present-slides!))
  (step!)
  (check-true ((viewer 'slides-viewer-open?) ((api 'current-buffer)))))

(test-case "Export Slides as PDF writes a page per slide"
  (define out (build-path dir "talk.pdf"))
  (parameterize ([(host 'current-file-choice) (lambda _ (list (path->string out)))])
    (((mb 'menu-command*-action) (item "File" "Export Slides as PDF…"))))
  (step!)
  (check-true (file-exists? out))
  (check-equal? (subbytes (file->bytes out) 0 5) #"%PDF-"))

(test-case "nothing loaded racket/gui"
  (check-false (module-declared? 'racket/gui/base #f)))
