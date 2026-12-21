#lang racket/base
;; Markdown on Rally with racket/gui never loaded (the Rally PoC): a note opened in the Markdown
;; Language, shown in the text engine's Rally element (view-rally.rkt) on Rally's headless host,
;; is typed into, continues and ends lists, takes Bold and Insert Link, and switches between
;; Formatted and Source, and none of it declares racket/gui.
(require "headless-host.rkt")   ; first: Rally's host before rally/host/window.rkt loads
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class
         "../rackmac/ext/markdown/main.rkt"
         (only-in "../rackmac/editor.rkt" new-buffer! set-current-buffer!)
         (only-in "../rackmac/command.rkt" run-command set-text-prompt!)
         (only-in "../rackmac/buffer-api.rkt" buffer-substring buffer-length set-buffer-selection!)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/text-engine/view-core.rkt" set-text-view-class!)
         "../rackmac/text-engine/view-rally.rkt"
         (only-in "../rackmac/text-engine/layout.rkt" seg-from)
         (only-in "../rackmac/ext/markdown/md-view.rkt" markdown-view)
         (only-in "../rackmac/settings.rkt" setting-set!)
         (only-in racket/draw bitmap%)
         "../rally/host/headless.rkt"
         (only-in "../rally/host/window.rkt" run-host-step!)
         (only-in "../rally/root.rkt" root-focus!))

(set-text-view-class! text-view-rally%)
(define (buffer-string b) (buffer-substring 0 (buffer-length b) b))

;; A note in the Markdown Language with text s and the caret at `at` (default: the end), shown in
;; a Rally element on a headless root that has the keyboard focus.
(define (note s #:at [at (string-length s)])
  (define b (new-buffer! "note.md" #:mode 'markdown-mode #:text s))
  (set-current-buffer! b)
  (define v (send (engine-document-of b) make-view #f))
  (define el (text-view-element v))
  (define hl (make-headless el #:width 500 #:height 300))
  (root-focus! (headless-root hl) el)
  (settle!)
  (set-buffer-selection! at at b)
  (values b hl v))

;; Runs what the keys queued (route-key's commands run through call-soon) and draws a frame.
(define (settle!) (for ([_ 3]) (run-host-step!)))
(define (type! hl . keys)
  (for ([k (in-list keys)])
    (if (string? k)
        (for ([c (in-string k)]) (headless-key! hl c))
        (headless-key! hl k))
    (settle!)))

(test-case "typing into a note"
  (define-values (b hl _v) (note "# Title\n"))
  (type! hl "Hello")
  (check-equal? (buffer-string b) "# Title\nHello"))

(test-case "Return continues a list item"
  (define-values (b hl _v) (note "- one"))
  (type! hl 'enter "two")
  (check-equal? (buffer-string b) "- one\n- two"))

(test-case "Return on an empty item ends the list, and a blank line keeps the next paragraph out of it"
  (define-values (b hl _v) (note "- one\n- two"))
  (type! hl 'enter 'enter "The end.")
  (check-equal? (buffer-string b) "- one\n- two\n\nThe end."))

(test-case "Bold wraps the selection"
  (define-values (b hl _v) (note "make this bold"))
  (set-buffer-selection! 5 9 b)
  (run-command 'toggle-bold)
  (settle!)
  (check-equal? (buffer-string b) "make **this** bold"))

(test-case "Insert Link asks for the address through the core's text prompt"
  (define-values (b hl _v) (note "see here"))
  (set-text-prompt! (lambda (title label initial) "https://racket-lang.org"))
  (set-buffer-selection! 4 8 b)
  (run-command 'insert-link)
  (settle!)
  (check-regexp-match #rx"\\[here\\]\\(https://racket-lang.org\\)" (buffer-string b)))

(define (pixels hl)
  (headless-paint-all! hl)
  (define bm (headless-bitmap hl))
  (define bs (make-bytes (* 4 (send bm get-width) (send bm get-height))))
  (send bm get-argb-pixels 0 0 (send bm get-width) (send bm get-height) bs)
  bs)

(test-case "Formatted hides the markup that Source shows, and the command switches them"
  (define-values (b hl _v) (note "## Head\n\nSome *text* and **bold**.\n" #:at 0))
  (check-equal? (markdown-view b) 'formatted)
  (define formatted (pixels hl))
  (run-command 'toggle-markdown-view)
  (settle!)
  (check-equal? (markdown-view b) 'source)
  (check-not-equal? (pixels hl) formatted "Source draws the ## and * that Formatted hides")
  (run-command 'toggle-markdown-view)
  (settle!)
  (check-equal? (markdown-view b) 'formatted))

(test-case "the setting decides how a note opens"
  (setting-set! 'markdown-default-view 'source #:save? #f)
  (define-values (b hl _v) (note "Some *text*.\n"))
  (check-equal? (markdown-view b) 'source)
  (setting-set! 'markdown-default-view 'formatted #:save? #f))

(test-case "a click on a task's checkbox ticks it"
  (define-values (b hl v) (note "- [ ] Call the client\n" #:at 0))
  (headless-paint-all! hl)
  (define xy
    (for*/first ([y (in-range 0 200 2)] [x (in-range 0 200 2)]
                 #:when (let-values ([(p sg) (send v hit-at x y)]) (and sg (= (seg-from sg) 2))))
      (list x y)))
  (check-not-false xy "the checkbox is drawn")
  (headless-click! hl (car xy) (cadr xy))
  (settle!)
  (check-equal? (buffer-string b) "- [x] Call the client\n"))

(test-case "nothing here loads racket/gui"
  (check-false (module-declared? 'racket/gui/base #f)))
