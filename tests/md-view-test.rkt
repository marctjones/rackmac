#lang racket/base
;; Formatted / Markdown Source (#269, docs/UI-DESIGN.md §2.2.1): one command reached from the View
;; menu, ⌥⌘U, the status segment and a toolbar button, all in sync; Source is the mono, uncentered,
;; regex-colored look; switching keeps the text, selection, scroll, modified flag and undo; the
;; default view is a setting; each note's view is remembered in recents.rktd; long notes open in
;; Source; a 5,000-line note switches in under a second. Driven through the real hidden window.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require "timing.rkt" rackunit racket/class racket/draw racket/list racket/file racket/string
         "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt"
         "../rackmac/editor.rkt" "../rackmac/buffer.rkt" "../rackmac/hook.rkt" "../rackmac/theme.rkt"
         "../rackmac/settings.rkt" "../rackmac/platform.rkt" "../rackmac/toolbar.rkt"
         "../rackmac/ext/base/status-defaults.rkt" "../rackmac/ui/status-bar.rkt" "../rackmac/ui/layout.rkt"
         "../rackmac/ext/markdown/md-view.rkt" "../rackmac/ext/markdown/md-view-commands.rkt"
         "../rackmac/ext/library/recents.rkt"
         ;; VIEW-API-A's public names that view.rkt and view-kinds.rkt hold in their own (internal) forms
         (except-in "../rackmac/buffer-api.rkt" register-replace-kind! register-widget-kind! register-style-source! add-view-command-click-handler! remove-view-command-click-handler! add-view-hover-handler! remove-view-hover-handler!)
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt" markdown-mode-name)
         (only-in "../rackmac/lang-plain-text.rkt" text-mode-name)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of engine-view-font)
         (only-in "../rackmac/ext/markdown/md-engine-view.rkt" engine-markdown-view)
         "../rackmac/text-engine/view-core.rkt" "../rackmac/text-engine/view-rally.rkt" (only-in "../rackmac/text-engine/layout.rkt" lay-line-h)
         "../rackmac/text-engine/view-kinds.rkt" "../rackmac/text-engine/mark-style.rkt"
         (only-in "../rackmac-text/main.rkt" decoration-set->list decoration-kind decoration-spec decoration-from decoration-to state-decorations))

(define home (make-temporary-file "rackmac-mdview~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string home)))   ; settings and recents go here, not to the real ones

;; Notes open in the engine. Its Formatted and Source looks are tested in text-engine-f1-styles-test.rkt.
(define f (open-test-window!))
(send f reflow-container)                             ; geometry only; the frame is never shown
(define sb (main-status-bar))

(define (pump [n 5]) (for ([i n]) (pump-for! 0.01)))
(define (doc b) (engine-document-of b))
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (heading-scale b text)   ; the size multiple of the "# Long" heading's text, from the engine's marks
  (define ds (decoration-set->list (cdr (assq 'md-styles (state-decorations (send (doc b) get-state))))))
  (or (for/last ([d (in-list ds)]
                 #:when (and (eq? (decoration-kind d) 'mark) (text-style? (decoration-spec d))
                             (<= (decoration-from d) 3) (< 3 (decoration-to d)) (text-style-size (decoration-spec d))))
        (text-style-size (decoration-spec d)))
      1.0))
(define (view-of b) (engine-markdown-view (doc b)))

(define sample "# Minutes\n\nSome **bold** words and `code`.\n\n- first item\n- second item\n")
(define (note [text sample] #:name [name "view.md"])
  (define b (new-buffer! name #:mode 'markdown-mode #:text text))
  (set-current-buffer! b)
  (pump)
  (unless (doc b) (error 'note "~a did not open in the engine" name))
  b)

(define (seg-text name)
  (define s (findf (lambda (s) (eq? (seg-view-name s) name)) (send sb current-model)))
  (and s (seg-view-text s)))
(define (menu-checked?)
  (send (menu-for-title "View") on-demand)
  (send (menu-item-for 'toggle-markdown-view) is-checked?))
(define (in-source? b) (eq? (view-of b) 'source))

;; ---- entry points ---------------------------------------------------------------------------

(test-case "the command switches the view; menu, segment and a toolbar button follow"
  (define b (note))
  (add-toolbar-item! 'toggle-markdown-view #:group 'format-probe #:end? #t)
  (define tb (main-toolbar))
  (send tb rebuild!)
  (check-false (in-source? b) "notes open Formatted")
  (check-true (is-a? (menu-item-for 'toggle-markdown-view) checkable-menu-item%))
  (check-false (menu-checked?))
  (check-equal? (seg-text 'markdown-view) "Formatted")
  (check-false (send tb button-shows-checked? 'toggle-markdown-view))
  (run-command 'toggle-markdown-view)
  (send tb refresh-enabled!)
  (check-true (in-source? b))
  (check-true (menu-checked?))
  (check-equal? (seg-text 'markdown-view) "Markdown")
  (check-true (send tb button-shows-checked? 'toggle-markdown-view) "the button offers Show Formatted")
  (run-command 'toggle-markdown-view)
  (send tb refresh-enabled!)
  (check-false (in-source? b))
  (check-false (menu-checked?))
  (check-equal? (seg-text 'markdown-view) "Formatted")
  (check-false (send tb button-shows-checked? 'toggle-markdown-view))
  (remove-toolbar-item! 'toggle-markdown-view))

(test-case "clicking the status segment runs the same command"
  (define b (note))
  (define ran #f)
  (define (spy n) (set! ran n))
  (add-hook! 'before-command spy)
  (define w (send sb get-width)) (define h (send sb get-height))
  (define m (send sb current-model))
  (define dc (send sb get-dc))
  (send dc set-font (font-for-width w))
  (define r (list-ref (layout-segments m w dc h) (index-of (map seg-view-name m) 'markdown-view)))
  (check-not-false r "the segment is on screen")
  (define x (inexact->exact (round (+ (first r) (/ (third r) 2)))))
  (define y (inexact->exact (round (+ (second r) (/ (fourth r) 2)))))
  (send sb on-event (new fake-mouse-event% [event-type 'left-down] [x x] [y y]))
  (remove-hook! 'before-command spy)
  (check-eq? ran 'toggle-markdown-view)
  (check-true (in-source? b))
  (check-equal? (seg-text 'markdown-view) "Markdown"))

(test-case "the segment sits right after the Language and only shows for Markdown"
  (note)
  (define names (map seg-view-name (send sb current-model)))
  (check-equal? (cadr (member 'language names)) 'markdown-view)
  (set-current-buffer! (new-buffer! "plain" #:mode text-mode-name))
  (check-false (seg-text 'markdown-view))
  (check-false (command-enabled? (find-command 'toggle-markdown-view)) "#:when Markdown")
  (check-false (command-checked? (find-command 'toggle-markdown-view))))

(test-case "⌥⌘U (Chrome's View Source) toggles on macOS; nothing on Windows"
  (check-equal? (default-key-strings 'toggle-markdown-view 'mac) '("Mod-Alt-u"))
  (check-equal? (default-key-strings 'toggle-markdown-view 'windows) '()
                "Ctrl+Alt+letter is AltGr and Ctrl+U is Underline")
  (when (mac?)
    (define b (note))
    (define key (new fake-key-event% [key-code #\u] [meta-down #t] [alt-down #t]))
    (send key set-other-altgr-key-code #\u)
    (send (send (doc b) current-view) on-char key)
    (pump)
    (check-true (in-source? b))
    (check-equal? (text b) sample "the key typed nothing")))

;; ---- what each view looks like --------------------------------------------------------------

;; The engine's two looks (Source mono, Formatted sized) are tests/text-engine-f1-styles-test.rkt's
;; "Formatted and Source: two sets".
(define-syntax-rule (gap-test-case name gap body ...)
  (begin (void (lambda () body ...))
         (eprintf "SKIPPED (engine gap: ~a): ~a\n" gap name)))

;; Was an engine gap: the earlier Source view was "not centered" (Formatted centered at the prose measure, Source at
;; the normal inset). The view asks the state's page look (view-kinds.rkt): md-engine-styles.rkt says Source.
;; Where text starts is the view's position-x (a pointer left of a row's text reads the row's start, so a scan
;; for the first x that reads pos finds 0 on every line).
(test-case "Source is not centered; Formatted is the page"
  (define b (note "# Minutes\n\nSome words.\n"))
  (define hidden #f)
  (define v (new text-view-rally% [parent hidden] [doc (send (doc b) get-shared-doc)] [font (engine-view-font)]
                 [decorated? #t] [fixed-size (cons 1400 300)]))
  (define (text-x pos) (send v position-x pos))
  (define formatted-x (text-x 11))
  (run-command 'toggle-markdown-view)
  (check-true (< (text-x 11) formatted-x) "Source starts further left")
  (send v detach!))

(test-case "a note's own view: Formatted rows carry prose spacing, Source rows the code's"
  (define b (note "# Minutes\n\nSome words.\n"))
  (pump)
  (define v (send (doc b) current-view))
  (check-equal? (send v get-line-spacing) prose-line-spacing "the tab's view is told the prose spacing")
  (define dc (new bitmap-dc% [bitmap (make-bitmap 4 4)]))
  (define-values (w h d a) (send dc get-text-extent "Xg" (send v get-font)))
  (define (row-h) (lay-line-h (send v current-layout)))
  (when (in-source? b) (run-command 'toggle-markdown-view))
  (check-equal? (row-h) (+ (inexact->exact (ceiling h)) prose-line-spacing) "Formatted: the text's height and 4 px")
  (run-command 'toggle-markdown-view)
  (check-true (in-source? b))
  (check-equal? (row-h) (+ (inexact->exact (ceiling h)) code-line-spacing) "Source: the text's height and 1 px")
  (run-command 'toggle-markdown-view))

(test-case "switching changes no text and is not an edit: modified flag and undo untouched"
  (define b (note))
  (replace-range! (buffer-length b) (buffer-length b) "More." b)
  (check-true (send b is-modified?))
  (define t (text b))
  (run-command 'toggle-markdown-view)
  (check-equal? (text b) t)
  (check-true (send b is-modified?) "still modified")
  (send (doc b) undo)
  (check-equal? (text b) sample "undo undoes the typing, not the switch")
  (send b set-modified #f)
  (run-command 'toggle-markdown-view)
  (check-false (send b is-modified?) "switching a clean note leaves it clean"))

(test-case "the selection is kept across a switch"
  (define b (note))
  (set-buffer-selection! 12 18 b)
  (run-command 'toggle-markdown-view)
  (check-equal? (call-with-values (lambda () (buffer-selection b)) list) '(12 18))
  (run-command 'toggle-markdown-view)
  (check-equal? (call-with-values (lambda () (buffer-selection b)) list) '(12 18)))

(test-case "the scroll position is kept: the line at the top stays at the top"
  (define t (string-append* (for/list ([i 400]) (format "Line ~a with **some** words.\n\n" i))))
  (define b (note t))
  (send f reflow-container)
  (define v (send (doc b) current-view))
  (send v scroll-by! 3000)
  (define before (send v get-top))
  (check-true (> before 100) "scrolled well down")
  (run-command 'toggle-markdown-view)
  (check-true (<= (abs (- (send v get-top) before)) 1) (format "Source: top ~a, was ~a" (send v get-top) before))
  (run-command 'toggle-markdown-view)
  (check-true (<= (abs (- (send v get-top) before)) 1) (format "Formatted: top ~a, was ~a" (send v get-top) before)))

(test-case "typing in either view edits the same Markdown"
  (define a (note))
  (define b (note))
  (run-command 'toggle-markdown-view)
  (for ([x (list a b)])
    (set-buffer-selection! 2 2 x)
    (replace-range! 2 2 "Board " x)
    (replace-range! (buffer-length x) (buffer-length x) "## " x))
  (check-equal? (text a) (text b) "the view is a styling layer only"))

(test-case "changing the Language away and back keeps the view"
  (define b (note))
  (run-command 'toggle-markdown-view)
  (send b set-mode! text-mode-name)
  (send b set-mode! markdown-mode-name)
  (pump)
  (check-true (in-source? b) "Markdown again: back in Source")
  (check-equal? (text b) sample))

;; ---- defaults, memory, long notes -----------------------------------------------------------

(test-case "the markdown-default-view setting decides how new notes open"
  (check-equal? (setting-default (find-setting 'markdown-default-view)) 'formatted)
  (setting-set! 'markdown-default-view 'formatted)          ; whatever the real settings file says
  (check-equal? (map car (setting-choices (find-setting 'markdown-default-view))) '(formatted source))
  (setting-set! 'markdown-default-view 'source)
  (define b (note))
  (check-true (in-source? b))
  (setting-set! 'markdown-default-view 'formatted)
  (check-false (in-source? (note))))

(test-case "each note's view is remembered with its recents entry and restored on open"
  (enable-recent-tracking!)
  (enable-markdown-view-memory!)
  (define p (build-path home "kept-in-source.md"))
  (display-to-file sample p #:exists 'replace)
  (define b (open-file! p))
  (set-current-buffer! b)
  (check-false (in-source? b))
  (run-command 'toggle-markdown-view)
  (check-eq? (recent-entry-view (find-recent p)) 'source)
  (kill-buffer! b)
  (reload-recents!)                                    ; read back from disk
  (define again (open-file! p))
  (check-true (in-source? again) "opens in Source next time")
  (check-false (send again is-modified?))
  ;; another note still follows the setting
  (define q (build-path home "other.md"))
  (display-to-file sample q #:exists 'replace)
  (check-false (in-source? (open-file! q)))
  ;; an untitled note keeps its view once saved
  (define u (note))
  (run-command 'toggle-markdown-view)
  (define up (build-path home "was-untitled.md"))
  (send u save-to! up)
  (check-eq? (recent-entry-view (find-recent up)) 'source)
  (enable-markdown-view-memory! #f))

(test-case "a long note opens in Source with a message; the toggle still formats it"
  (define p (build-path home "long.md"))
  (display-to-file (string-append "# Long\n\n" (make-string 3000 #\x) "\n") p #:exists 'replace)
  (define said '())
  (define (spy s) (set! said (cons s said)))
  (add-hook! 'echo spy)
  (define b (parameterize ([large-file-threshold 1000]) (open-file! p)))
  (remove-hook! 'echo spy)
  (check-true (in-source? b))
  (check-true (for/or ([s said]) (regexp-match? #rx"long note, so it opens as Markdown source" s)))
  (set-current-buffer! b)
  (parameterize ([large-file-threshold 1000])
    (run-command 'toggle-markdown-view)
    (check-false (in-source? b) "formatted on request")
    (check-true (> (heading-scale b "# Long\n\nx") 1.0) "and its heading is bigger than the body")))

;; ---- speed ----------------------------------------------------------------------------------

(test-case "a 5,000-line note switches in under a second, both ways"
  (define para (string-append "Some **bold** and *italic* words in a longer sentence, a [link](https://example.com) "
                              "and `code` here, with more words to make the line long like real notes are.\n"))
  (define text
    (string-append*
     (for/list ([i 1000])
       (string-append (format "## Section ~a\n\n" i) para
                      "- item one with a few words\n- item two with a few words\n"))))
  (check-true (>= (length (regexp-match* #rx"\n" text)) 5000))
  (define b (note text))
  (define (timed thunk) (define t0 (current-inexact-milliseconds)) (thunk) (- (current-inexact-milliseconds) t0))
  (define to-source (timed (lambda () (run-command 'toggle-markdown-view))))
  (define to-formatted (timed (lambda () (run-command 'toggle-markdown-view))))
  (printf "md-view: 5,000-line note (~a KB): to Source ~a ms, to Formatted ~a ms\n"
          (quotient (string-length text) 1024) (round to-source) (round to-formatted))
  (check-true (< to-source (budget 1000)) (format "to Source took ~a ms" to-source))
  (check-true (< to-formatted (budget 1000)) (format "to Formatted took ~a ms" to-formatted)))
