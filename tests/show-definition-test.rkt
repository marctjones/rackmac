#lang racket/base
;; Show Definition (rackmac/show-definition.rkt, rackmac/ui/definition-menu.rkt;
;; docs/TEXT-FIRST-SURFACES-DESIGN.md §5.2): short labels for a site, Rackmac's own source opened
;; read-only at the definition, a person's own file opened as a document, the built-in fallback
;; when the file is not on disk, and the right-click item on toolbar buttons, status-bar segments
;; and Settings rows, through the real (hidden) window.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Languages, so a code file opens in its own
(require rackunit racket/class racket/gui/base racket/file racket/path racket/string
         "../rackmac/show-definition.rkt" "../rackmac/definition-site.rkt" "../rackmac/ui/definition-menu.rkt"
         "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/platform.rkt" "../rackmac/hook.rkt"
         "../rackmac/ext/base/commands.rkt" "../rackmac/ext/base/toolbar-defaults.rkt" "../rackmac/ext/base/status-defaults.rkt"
         "../rackmac/ui/settings-dialog.rkt" "../rackmac/ext/text-tools/selection-tools.rkt"
         (only-in "../rackmac/ui/status-bar.rkt" seg-view-name)
         "../rackmac/settings.rkt" (only-in "../rackmac/lang-plain-text.rkt")
         (only-in "../rackmac/buffer-api.rkt" text-engine-buffer? buffer-selection buffer-substring
                  buffer-line-start buffer-line-count))

(define f (make-main-frame))   ; hidden: show is never called

(define (path-of b) (and (send b get-path) (path->string (send b get-path))))
(define (selected b) (define-values (s e) (buffer-selection b)) (buffer-substring s e b))

(test-case "labels: Rackmac's own files, the config folder, and a path from another machine"
  (check-regexp-match #rx"^rackmac/ext/base/commands[.]rkt, line [0-9]+$" (site-label (definition-site 'command 'save)))
  (check-equal? (site-label (srcloc (build-path (config-dir) "init.rkt") 12 0 1 1)) "init.rkt, line 12")
  (check-equal? (site-label (srcloc "/build/agent/src/rackmac/ui/status-bar.rkt" 3 0 1 1)) "rackmac/ui/status-bar.rkt, line 3")
  (check-equal? (site-label (srcloc (build-path (config-dir) "ext" "deadlines.rkt") #f #f #f #f)) "ext/deadlines.rkt"))

(test-case "Rackmac's own source opens read-only, the definition selected"
  (define b (show-definition-of 'command 'save))
  (check-not-false b)
  (check-eq? (current-buffer) b)
  (check-regexp-match #rx"rackmac/ext/base/commands[.]rkt$" (path-of b))
  (check-equal? (send b read-only-reason) "Part of Rackmac, shown read-only.")
  (check-regexp-match #rx"^[(]define-command [(]save[)]" (selected b)))

(test-case "a person's own file opens as an ordinary document, at the line"
  (define init (build-path (config-dir) "init.rkt"))
  (make-directory* (config-dir))
  (display-to-file "#lang rackmac\n;; one\n(define-command (mine) (void))\n" init #:exists 'replace)
  (define b (show-definition! (srcloc (path->string init) 3 0 22 30)))   ; 1-based: "(" is the 22nd character
  (check-false (send b read-only-reason))
  (check-regexp-match #rx"^[(]define-command [(]mine[)]" (selected b)))

(test-case "a file in the engine: the definition selected, or the caret at its line (G2)"
  (define p (build-path (config-dir) "defs.txt"))
  (make-directory* (config-dir))
  (display-to-file "first line\nsecond (form here)\nthird\n" p #:exists 'replace)
  (define b (show-definition! (srcloc (path->string p) 2 7 19 11)))   ; 1-based: "(" is the 19th character
  (check-true (text-engine-buffer? b))
  (define-values (s e) (buffer-selection b))
  (check-equal? (buffer-substring s e b) "(form here)")
  (kill-buffer! b)
  (define b2 (show-definition! (srcloc (path->string p) 3 0 #f #f)))
  (define-values (s2 e2) (buffer-selection b2))
  (check-equal? (list s2 e2) '(30 30) "the start of line 3")
  (kill-buffer! b2)
  (define b3 (show-definition! (srcloc (path->string p) 99 0 #f #f)))
  (define-values (s3 e3) (buffer-selection b3))
  (check-equal? s3 (buffer-line-start (buffer-line-count b3) b3) "a line past the end: the last line")
  (kill-buffer! b3))

(test-case "not on disk: says where, opens nothing, never raises"
  (define seen '())
  (define (note! s) (set! seen (cons s seen)))
  (add-hook! 'echo note!)
  (check-false (show-definition! (srcloc "/build/agent/src/rackmac/commands.rkt" 479 0 1 1)))
  (remove-hook! 'echo note!)
  (check-not-false (member "Built into Rackmac (rackmac/commands.rkt, line 479)." seen))
  (check-false (show-definition-of 'command 'no-such-command-anywhere)))

;; ---- the right-click item -------------------------------------------------------------------

(define shown #f)
(define (capture! window menu x y) (set! shown menu))
(define (show-definition-item menu)
  (and menu (for/first ([i (in-list (send menu get-items))] #:when (equal? (send i get-label) "Show Definition")) i)))
(define (choose! item) (send item command (new control-event% [event-type 'menu])))
(define (right-down) (new mouse-event% [event-type 'right-down] [x 2] [y 2]))

(test-case "a toolbar button's right-click opens the command it runs"
  (set! shown #f)
  (define tb (main-toolbar))
  (define undo-button (send tb button-for 'undo))
  (check-not-false undo-button)
  (parameterize ([definition-popup-shower capture!])
    (check-true (send tb on-subwindow-event undo-button (right-down))))
  (define item (show-definition-item shown))
  (check-not-false item)
  (choose! item)
  (check-regexp-match #rx"^[(]define-command [(]undo[)]" (selected (current-buffer))))

(test-case "a status-bar segment's right-click opens the line that added it"
  (set! shown #f)
  (define sb (main-status-bar))
  (set-current-buffer! (new-buffer! "status"))   ; a document, so the bar shows its segments
  (send f reflow-container)                      ; geometry only; the frame is never shown
  (define (has-site? x)
    (define s (send sb hit-test x 5))
    (and s (definition-site 'status-segment (seg-view-name s))))
  (define x (for/first ([x (in-range 0 1100 2)] #:when (has-site? x)) x))
  (check-not-false x "some point of the bar has a segment under it")
  (when x
    (parameterize ([definition-popup-shower capture!])
      (send sb on-event (new mouse-event% [event-type 'right-down] [x x] [y 5])))
    (define item (show-definition-item shown))
    (check-not-false item "the segment under the click has a recorded site")
    (choose! item)
    (check-regexp-match #rx"[(]add-status-segment! " (selected (current-buffer)))))

(test-case "a Settings row's right-click opens its define-setting"
  (set! shown #f)
  (define-values (dlg control-for) (make-settings-dialog))
  (parameterize ([definition-popup-shower capture!])
    (send dlg on-subwindow-event (control-for 'wrap-width) (right-down)))
  (define item (show-definition-item shown))
  (check-not-false item)
  (choose! item)
  (check-regexp-match #rx"selection-tools[.]rkt$" (path-of (current-buffer)))
  (check-regexp-match #rx"^[(]define-setting wrap-width" (selected (current-buffer))))
