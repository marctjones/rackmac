#lang racket/base
;; <config>/toolbar.rkt in #lang rackmac/toolbar (rackmac/toolbar-file.rkt, rackmac/toolbar/): the
;; entry shape, the #lang as a module, the layout as an overlay on the registry (added and hidden
;; buttons, per Language), patches that keep comments, Add to Toolbar…, and Remove from Toolbar on
;; a button's right-click.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/file racket/list racket/string racket/runtime-path
         "../rackmac/toolbar-file.rkt" "../rackmac/toolbar.rkt" "../rackmac/settings/grammar.rkt"
         "../rackmac/toolbar/shape.rkt" "../rackmac/owner.rkt" "../rackmac/command.rkt"
         "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/platform.rkt"
         "../rackmac/commands.rkt" "../rackmac/toolbar-defaults.rkt" "../rackmac/ui/definition-menu.rkt"
         "../rackmac/md-toolbar.rkt" (only-in "../rackmac/lang-markdown-engine.rkt"))

(define (view-of p) (for/list ([e (parsed-entries p)]) (cons (entry-name e) (entry-value e))))
(define (shown-commands [mode 'text-mode] #:document? [document? #t])
  (map toolbar-item-command (append* (toolbar-items-for mode #:document? document?))))

(test-case "an entry is (command add) or (command hide), with a Language after it if only for one"
  (define p (parse-toolbar-layout "#lang rackmac/toolbar\n(insert-date add)\n(redo hide) ; enough\n(toggle-bold add markdown-mode)\n"))
  (check-equal? (view-of p) '(((insert-date . #f) . add) ((redo . #f) . hide) ((toggle-bold . markdown-mode) . add)))
  (check-equal? (parsed-problems p) '())
  (define bad (parse-toolbar-layout "#lang rackmac/toolbar\n(insert-date show)\n(\"x\" add)\n(redo hide 3)\n"))
  (check-equal? (length (parsed-problems bad)) 3)
  (check-regexp-match #rx"add or hide" (problem-message (car (parsed-problems bad))))
  (check-equal? (toolbar-entry-line 'redo 'hide #f) "(redo hide)")
  (check-equal? (toolbar-entry-line 'toggle-bold 'add 'markdown-mode) "(toggle-bold add markdown-mode)"))

(define-runtime-path checkout "..")
(test-case "#lang rackmac/toolbar: a module of its data; a bad entry is a syntax error at its line"
  (define dir (make-temporary-file "rackmac-lang-toolbar~a" 'directory))
  (define good (build-path dir "toolbar.rkt"))
  (display-to-file "#lang rackmac/toolbar\n(insert-date add)\n(redo hide markdown-mode)\n" good)
  (parameterize ([current-library-collection-paths (cons (simplify-path checkout) (current-library-collection-paths))]
                 [current-namespace (make-base-namespace)])
    (check-equal? (dynamic-require good 'layout) '((insert-date add #f) (redo hide markdown-mode)))
    (define bad (build-path dir "bad.rkt"))
    (display-to-file "#lang rackmac/toolbar\n(redo hide)\n(redo show)\n" bad)
    (check-exn (lambda (e) (and (exn:fail:syntax? e) (regexp-match? #rx"bad[.]rkt:3:0" (exn-message e))))
               (lambda () (dynamic-require bad 'layout)))))

(test-case "the layout is an overlay: hidden buttons go, added ones come in a group of their own"
  (check-not-false (memq 'redo (shown-commands)))
  (set-toolbar-layout! '((insert-date . #f) (undo . #f) (toggle-bold . markdown-mode)) '((redo . #f)))
  (check-false (memq 'redo (shown-commands)) "hidden")
  (check-not-false (memq 'redo (map toolbar-item-command (toolbar-items))) "the registry is unchanged")
  (check-equal? (map toolbar-item-command (last (filter (lambda (g) (not (toolbar-item-end? (car g))))
                                                        (toolbar-items-for 'text-mode))))
                '(insert-date) "an added button, once; undo is already there")
  (check-false (memq 'toggle-bold (shown-commands 'text-mode)) "a Language's button only in that Language")
  (check-false (memq 'insert-date (shown-commands #:document? #f)) "the start screen keeps its three tools")
  (set-toolbar-layout! '() '()))

(test-case "an extension's buttons survive the layout's reloads"
  (define ext (make-extension "init"))
  (parameterize ([current-extension ext]) (add-toolbar-item! 'insert-time #:group 'mine))
  (set-toolbar-layout! '() '((save . #f)))
  (set-toolbar-layout! '() '())
  (check-not-false (memq 'insert-time (shown-commands)))
  (unload-extension! ext)
  (check-false (memq 'insert-time (shown-commands))))

(test-case "changes from Rackmac patch the file, keep its comments, and take effect"
  (make-directory* (config-dir))
  (define text "#lang rackmac/toolbar\n;; mine\n(redo hide) ; enough\n\n;; the end\n")
  (display-to-file text (toolbar-file-path) #:exists 'replace)
  (check-equal? (load-toolbar-layout!) '())
  (check-false (memq 'redo (shown-commands)))
  (check-true (toolbar-layout-set! 'insert-date 'add))
  (check-equal? (file->string (toolbar-file-path))
                "#lang rackmac/toolbar\n;; mine\n(redo hide) ; enough\n(insert-date add)\n\n;; the end\n")
  (check-not-false (memq 'insert-date (shown-commands)))
  (check-true (toolbar-layout-forget! 'redo))
  (check-equal? (file->string (toolbar-file-path)) "#lang rackmac/toolbar\n(insert-date add)\n\n;; the end\n")
  (check-not-false (memq 'redo (shown-commands)))
  (display-to-file "#lang rackmac/toolbar\n(redo show)\n" (toolbar-file-path) #:exists 'replace)
  (check-regexp-match #rx"^toolbar.rkt, line 2: " (car (load-toolbar-layout!))))

(test-case "Add to Toolbar… and Remove from Toolbar"
  (delete-file (toolbar-file-path))
  (load-toolbar-layout!)
  (set-current-buffer! (new-buffer! "Toolbar test"))
  (define f (make-main-frame))   ; hidden: show is never called
  (parameterize ([ask-toolbar-command (lambda () 'insert-date)]) (run-command 'add-to-toolbar))
  (check-equal? (file->string (toolbar-file-path)) (string-append toolbar-file-header "(insert-date add)\n"))
  (parameterize ([ask-toolbar-command (lambda () #f)]) (run-command 'add-to-toolbar))
  (parameterize ([ask-toolbar-command (lambda () 'undo)]) (run-command 'add-to-toolbar))
  (check-false (regexp-match? #rx"undo" (file->string (toolbar-file-path))) "already on the bar: nothing written")
  ;; right-click > Remove from Toolbar: a built-in button is hidden, an added one forgotten
  (define tb (main-toolbar))
  (define shown #f)
  (define (remove-item) (for/first ([i (send shown get-items)] #:when (equal? (send i get-label) "Remove from Toolbar")) i))
  (parameterize ([definition-popup-shower (lambda (w m x y) (set! shown m))])
    (send tb on-subwindow-event (send tb button-for 'redo) (new mouse-event% [event-type 'right-down] [x 2] [y 2])))
  (send (remove-item) command (new control-event% [event-type 'menu]))
  (check-false (memq 'redo (shown-commands)))
  (check-regexp-match #rx"\\(redo hide\\)" (file->string (toolbar-file-path)))
  (remove-from-toolbar! 'insert-date)
  (check-false (regexp-match? #rx"insert-date" (file->string (toolbar-file-path))))
  (parameterize ([ask-toolbar-command (lambda () 'redo)]) (run-command 'add-to-toolbar))
  (check-not-false (memq 'redo (shown-commands)) "adding a hidden button shows it again")
  (check-false (regexp-match? #rx"redo" (file->string (toolbar-file-path)))))

;; A person's toolbar.rkt names markdown-mode for notes; an engine note (markdown-engine-mode) follows
;; it (mode.rkt's share-user-entries!), while the built-in items keep to their own Language.
(test-case "entries for markdown-mode apply to an engine note; built-in buttons are not doubled"
  (define (count c mode) (length (filter (lambda (x) (eq? x c)) (shown-commands mode))))
  (check-equal? (count 'toggle-bold 'markdown-engine-mode) 1 "the engine's own button, once")
  (set-toolbar-layout! '((insert-date . markdown-mode)) '((toggle-italic . markdown-mode)))
  (check-not-false (memq 'insert-date (shown-commands 'markdown-engine-mode)) "added for markdown-mode")
  (check-false (memq 'toggle-italic (shown-commands 'markdown-engine-mode)) "hidden for markdown-mode")
  (check-equal? (count 'toggle-bold 'markdown-engine-mode) 1)
  (check-false (memq 'insert-date (shown-commands 'plain-text-engine-mode)) "not in plain text")
  (set-toolbar-layout! '((insert-date . markdown-engine-mode)) '())
  (check-false (memq 'insert-date (shown-commands 'markdown-mode)) "the twin goes one way only")
  (set-toolbar-layout! '() '()))
