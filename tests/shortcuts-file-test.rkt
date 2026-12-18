#lang racket/base
;; <config>/shortcuts.rkt in #lang rackmac/keymap (rackmac/shortcuts-file.rkt, rackmac/keymap/):
;; the grammar on shortcut entries, the #lang as a module of its data, loading and reloading the
;; file's bindings, patches that keep comments, init.rkt's bind-key! winning and locking its
;; shortcut with its line, and the lens laws on generated shortcut files.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/string racket/runtime-path
         "../rackmac/shortcuts-file.rkt" "../rackmac/settings/grammar.rkt" "../rackmac/keymap/shape.rkt"
         "../rackmac/keymap.rkt" "../rackmac/mode.rkt" "../rackmac/owner.rkt" "../rackmac/patch.rkt"
         "../rackmac/editor.rkt" "../rackmac/platform.rkt" "../rackmac-lens/main.rkt"
         (prefix-in api: "../rackmac/api.rkt")
         (only-in "../rackmac/buffer-api.rkt" replace-range! buffer-length)
         (only-in "../rackmac/lang-markdown-engine.rkt"))   ; registers markdown-engine-mode

(define (view-of p) (for/list ([e (parsed-entries p)]) (cons (entry-name e) (entry-value e))))
(define (keys s) (parse-key-sequence s))
(define (bound s [km global-keymap])
  (define-values (kind cmd) (lookup-key (list km) (keys s)))
  (and (eq? kind 'command) cmd))

(define sample (string-append "#lang rackmac/keymap\n"
                              ";; Dates go in every memo.\n"
                              "(\"Mod-Shift-F7\" insert-date)\n"
                              "(\"Mod-Shift-F8\" toggle-bold markdown-mode)   ; only in notes\n"))

(test-case "a shortcut is (\"keys\" command) or (\"keys\" command language), its name the keys parsed"
  (define p (parse-shortcuts sample))
  (check-equal? (view-of p) (list (cons (cons (keys "Mod-Shift-F7") #f) 'insert-date)
                                  (cons (cons (keys "Mod-Shift-F8") 'markdown-mode) 'toggle-bold)))
  (check-equal? (parsed-problems p) '())
  (check-equal? (car (entry-name (car (parsed-entries (parse-shortcuts "#lang rackmac/keymap\n(\"cmd-shift-f7\" x)\n")))))
                (keys "Cmd-Shift-F7") "spelled differently, the same keys")
  (define bad (parse-shortcuts "#lang rackmac/keymap\n(insert-date \"Mod-d\")\n(\"Mod-d\" \"x\")\n(\"Mod-d\" x 3)\n(\"\" x)\n"))
  (check-equal? (length (parsed-problems bad)) 4)
  (check-regexp-match #rx"keys come first" (problem-message (car (parsed-problems bad))))
  (check-regexp-match #rx"first line should be #lang rackmac/keymap"
                      (problem-message (car (parsed-problems (parse-shortcuts "#lang rackmac/settings\n")))))
  (check-equal? (keymap-entry-line "Mod-d" 'insert-date #f) "(\"Mod-d\" insert-date)")
  (check-equal? (keymap-entry-line "Mod-b" 'bold 'markdown-mode) "(\"Mod-b\" bold markdown-mode)"))

(define-runtime-path checkout "..")
(test-case "#lang rackmac/keymap: a module of its data; a bad entry is a syntax error at its line"
  (define dir (make-temporary-file "rackmac-lang-keymap~a" 'directory))
  (define good (build-path dir "shortcuts.rkt"))
  (display-to-file sample good)
  (parameterize ([current-library-collection-paths (cons (simplify-path checkout) (current-library-collection-paths))]
                 [current-namespace (make-base-namespace)])
    (check-equal? (dynamic-require good 'shortcuts)
                  '(("Mod-Shift-F7" insert-date #f) ("Mod-Shift-F8" toggle-bold markdown-mode)))
    (define bad (build-path dir "bad.rkt"))
    (display-to-file "#lang rackmac/keymap\n(\"Mod-d\" x)\n(\"Mod-d\" \"x\")\n" bad)
    (check-exn (lambda (e) (and (exn:fail:syntax? e) (regexp-match? #rx"bad[.]rkt:3:0" (exn-message e))))
               (lambda () (dynamic-require bad 'shortcuts)))))

;; ---- the file in the config folder ---------------------------------------------------------

(test-case "loading binds the file's shortcuts; loading again undoes the old ones"
  (make-directory* (config-dir))
  (display-to-file (string-append sample "(\"Mod-Shift-F9\" \"no good\")\n(\"Mod-Shift-F9\" twice)\n(\"Mod-Shift-F9\" counts)\n")
                   (shortcuts-file-path) #:exists 'replace)
  (define problems (load-shortcuts-file!))
  (check-equal? (bound "Mod-Shift-F7") 'insert-date)
  (check-equal? (bound "Mod-Shift-F8" (mode-user-keymap 'markdown-mode)) 'toggle-bold)
  (check-false (bound "Mod-Shift-F8") "a Language's shortcut is only in that Language")
  (check-equal? (bound "Mod-Shift-F9") 'counts "the last of a repeated shortcut counts")
  (check-equal? (length problems) 2 "a line that is not a shortcut, and a repeated one")
  (check-regexp-match #rx"^shortcuts.rkt, line 5: " (first problems))
  (check-regexp-match #rx"line 5:" (buffer-string (messages-buffer)) "problems go to the Activity log")
  (display-to-file "#lang rackmac/keymap\n(\"Mod-Shift-F10\" insert-date)\n" (shortcuts-file-path) #:exists 'replace)
  (load-shortcuts-file!)
  (check-false (bound "Mod-Shift-F7") "gone from the file, gone from the keys")
  (check-equal? (bound "Mod-Shift-F10") 'insert-date)
  (check-equal? (map cadr (shortcut-file-entries)) '(insert-date))
  (check-equal? (cadddr (car (shortcut-file-entries))) 2 "each entry knows its line"))

(test-case "save-shortcut! patches one entry, keeps every comment, and takes effect"
  (define text (string-append "#lang rackmac/keymap\n;; mine, by hand\n(\"Mod-Shift-F10\" insert-date) ; dates\n\n;; the end\n"))
  (display-to-file text (shortcuts-file-path) #:exists 'replace)
  (load-shortcuts-file!)
  (check-true (save-shortcut! "Mod-Shift-F10" 'insert-time))
  (check-equal? (file->string (shortcuts-file-path))
                (string-replace text "insert-date" "insert-time"))
  (check-equal? (bound "Mod-Shift-F10") 'insert-time)
  (check-true (save-shortcut! "Mod-Shift-F11" 'toggle-bold #:mode 'markdown-mode))
  (check-regexp-match #rx"\\(\"Mod-Shift-F10\" insert-time\\) ; dates\n\\(\"Mod-Shift-F11\" toggle-bold markdown-mode\\)\n"
                      (file->string (shortcuts-file-path)))
  (check-equal? (bound "Mod-Shift-F11" (mode-user-keymap 'markdown-mode)) 'toggle-bold)
  (check-true (remove-shortcut! "Mod-Shift-F10"))
  (check-false (regexp-match? #rx"F10|dates|mine" (file->string (shortcuts-file-path)))
               "removed with the comments that belong to it, above and after")
  (check-regexp-match #rx"\n\n;; the end\n$" (file->string (shortcuts-file-path)) "the file's own comment stays")
  (check-false (bound "Mod-Shift-F10")))

(test-case "a first shortcut makes the file, with its header"
  (delete-file (shortcuts-file-path))
  (load-shortcuts-file!)
  (check-equal? (shortcut-file-entries) '())
  (check-true (save-shortcut! "Mod-Shift-F12" 'insert-date))
  (check-equal? (file->string (shortcuts-file-path)) (string-append shortcuts-file-header "(\"Mod-Shift-F12\" insert-date)\n"))
  (check-equal? (parsed-problems (parse-shortcuts (file->string (shortcuts-file-path)))) '()))

(test-case "init.rkt's bind-key! wins, and its shortcut is read-only here with its line"
  (define ext (make-extension "init"))
  (parameterize ([current-extension ext])
    (api:bind-key! "Cmd-Shift-F12" 'insert-time))      ; spelled differently from the file's entry
  (check-equal? (bound "Mod-Shift-F12") 'insert-time "code wins over the file")
  (define why (shortcut-locked-reason "Mod-Shift-F12"))
  (check-regexp-match #rx"^Set by shortcuts-file-test[.]rkt, line [0-9]+$" why)
  (define before (file->string (shortcuts-file-path)))
  (check-equal? (save-shortcut! "Mod-Shift-F12" 'toggle-bold) why)
  (check-equal? (remove-shortcut! "Mod-Shift-F12") why)
  (check-equal? (file->string (shortcuts-file-path)) before "a refused change leaves the file alone")
  (unload-extension! ext)
  (check-false (shortcut-locked-reason "Mod-Shift-F12"))
  (check-equal? (bound "Mod-Shift-F12") 'insert-date "with init.rkt's binding gone, the file's shows"))

(test-case "unbind-key! clears the site bind-key! recorded; unloading the extension puts it back"
  (define e1 (make-extension "init"))
  (parameterize ([current-extension e1]) (api:bind-key! "Mod-Shift-F5" 'insert-time))
  (check-true (string? (shortcut-locked-reason "Mod-Shift-F5")))
  (define e2 (make-extension "init, later"))
  (parameterize ([current-extension e2]) (api:unbind-key! "Mod-Shift-F5"))
  (check-false (shortcut-locked-reason "Mod-Shift-F5") "an unbound key is not set by init.rkt")
  (unload-extension! e2)
  (check-true (string? (shortcut-locked-reason "Mod-Shift-F5")))
  (unload-extension! e1)
  (check-false (shortcut-locked-reason "Mod-Shift-F5")))

(test-case "saving a shortcuts.rkt tab loads it"
  (define b (open-file! (shortcuts-file-path)))
  ;; through the seam: a #lang rackmac/keymap file is a code tab in the engine (E1)
  (replace-range! (buffer-length b) (buffer-length b) "(\"Mod-Shift-F6\" insert-date)\n" b)
  (send b save-to! (shortcuts-file-path))
  (check-equal? (bound "Mod-Shift-F6") 'insert-date))

;; ---- the lens laws on generated shortcut files ---------------------------------------------

(define pool '("Mod-Shift-F1" "Mod-Shift-F2" "Mod-Shift-F3" "Mod-Alt-F4" "Ctrl-F5" "Mod-k Mod-d"))
(define commands '(insert-date insert-time toggle-bold quit))
(define (random-file rng)
  (define out (open-output-string))
  (write-string "#lang rackmac/keymap\n" out)
  (when (zero? (random 2 rng)) (write-string ";; my shortcuts\n\n" out))
  (for ([k (in-list (take (shuffle pool) (random (add1 (length pool)) rng)))] [i (in-naturals)])
    (when (zero? (random 3 rng)) (fprintf out ";; about ~a\n" i))
    (if (zero? (random 3 rng))
        (fprintf out "(~s ~a markdown-mode)" k (list-ref commands (random 4 rng)))
        (fprintf out "(~s ~a)" k (list-ref commands (random 4 rng))))
    (when (zero? (random 3 rng)) (fprintf out " ; trailing ~a" i))
    (write-string "\n" out))
  (get-output-string out))
(define (get s) (view-of (parse-shortcuts s)))
(define (written name) (for/first ([k (in-list pool)] #:when (equal? (keys k) (car name))) k))
(define (patch-for s e)
  (define q (parse-shortcuts s))
  (case (car e)
    [(set) (set-value-edits q (cadr e) (caddr e)
                            #:header shortcuts-file-header
                            #:entry-line (lambda (n v) (keymap-entry-line (written n) v (cdr n))))]
    [(remove) (remove-entry-edits q (cadr e))]))
(define (put s e) (apply-edits s (patch-for s e)))
(define (expect v e)
  (case (car e)
    [(set) (if (assoc (cadr e) v)
               (for/list ([n+v (in-list v)]) (if (equal? (car n+v) (cadr e)) (cons (car n+v) (caddr e)) n+v))
               (append v (list (cons (cadr e) (caddr e)))))]
    [(remove) (filter (lambda (n+v) (not (equal? (car n+v) (cadr e)))) v)]))
(define (random-edit rng v)
  (define name (cons (keys (list-ref pool (random (length pool) rng))) (and (zero? (random 3 rng)) 'markdown-mode)))
  (if (and (pair? v) (zero? (random 3 rng)))
      (list 'remove (car (list-ref v (random (length v) rng))))
      (list 'set name (list-ref commands (random 4 rng)))))
(define (identity v) (if (pair? v) (list 'set (caar v) (cdar v)) (list 'remove (cons (keys "F20") #f))))
(define (comments s) (sort (regexp-match* #px";[^\n]*" s) string<?))
(define (untouched s s2 e)
  (case (car e)
    [(set) (or (equal? (comments s) (comments s2)) (not (parsed-entry (parse-shortcuts s) (cadr e))))]
    [(remove) (subset? (comments s2) (comments s))]))
(define (subset? a b) (andmap (lambda (x) (member x b)) a))

(test-case "the lens laws hold on generated shortcut files"
  (define failures
    (lens-law-failures #:seed 1017 #:runs 300 #:steps 6
                       #:source random-file #:edit random-edit #:get get #:put put #:expect expect
                       #:identity identity #:untouched untouched))
  (for ([f (in-list failures)]) (displayln (lens-failure->string f)))
  (check-equal? (map lens-failure-law failures) '()))

;; Markdown notes opened in the engine are markdown-engine-mode; a person's shortcuts, written
;; before the switch, name markdown-mode (mode.rkt's share-user-entries!). Bound into markdown-mode's
;; user keymap, as this file's loader and init.rkt's bind-key! #:mode both do (the shortcuts.rkt tab an
;; earlier case left open would otherwise be read instead of the file).
(test-case "a shortcut for markdown-mode works in an engine note, and not in plain text"
  (define (bound-in mode s)
    (define-values (kind cmd) (lookup-key (mode-keymaps mode) (keys s)))
    (and (eq? kind 'command) cmd))
  (check-equal? (mode-user-twin 'markdown-engine-mode) 'markdown-mode)
  (keymap-bind! (mode-user-keymap 'markdown-mode) "Mod-Shift-F12" 'toggle-bold)
  (check-equal? (bound-in 'markdown-engine-mode "Mod-Shift-F12") 'toggle-bold)
  (check-equal? (bound-in 'markdown-mode "Mod-Shift-F12") 'toggle-bold "the notes under their old name too")
  (check-false (bound-in 'plain-text-engine-mode "Mod-Shift-F12") "only notes")
  (keymap-bind! (mode-user-keymap 'markdown-engine-mode) "Mod-Shift-F12" 'toggle-italic)
  (check-equal? (bound-in 'markdown-engine-mode "Mod-Shift-F12") 'toggle-italic
                "an entry naming the engine's own Language comes first")
  (keymap-unbind! (mode-user-keymap 'markdown-engine-mode) "Mod-Shift-F12")
  (keymap-unbind! (mode-user-keymap 'markdown-mode) "Mod-Shift-F12")
  (check-false (bound-in 'markdown-engine-mode "Mod-Shift-F12")))
