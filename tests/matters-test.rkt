#lang racket/base
;; Matters, the first first-party extension (rackmac/ext/matters.rkt; docs/PLATFORM-DESIGN.md,
;; "Findings from Matters"): loaded through the normal loader, headless, on temp files. No dialog is
;; shown: the commands ask for a matter, and the test answers through current-answers.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/path racket/runtime-path racket/string
         "../rackmac/command.rkt" "../rackmac/eval.rkt" "../rackmac/editor.rkt" "../rackmac/settings.rkt"
         "../rackmac/panel.rkt" "../rackmac/hook.rkt" "../rackmac/owner.rkt"
         "../rackmac/ext/base/commands.rkt"   ; Undo (library/folders.rkt no longer brings commands.rkt in), loaded first as app.rkt does
         (only-in "../rackmac/buffer-api.rkt" buffer-selection-start buffer-length))

(define-runtime-path matters-file "../rackmac/ext/matters.rkt")

(define lib (make-temporary-file "matters-lib~a" 'directory))
(define (note! rel text)
  (define p (build-path lib rel))
  (make-directory* (path-only p))
  (display-to-file text p #:exists 'truncate)
  p)
(define roe-1 (note! "roe-1.md" "---\ntitle: One\nmatter: Roe v. Doe\n---\n# Deposition outline\ntext\n"))
(define roe-2 (note! "cases/roe-2.md" "---\nmatter: \"Roe v. Doe\"\n---\nNo heading here\n"))
(define acme (note! "acme.md" "---\nmatter: 'Acme: merger'\n---\n# Closing checklist\n"))
(define bare (note! "bare.md" "# No front matter\nmatter: not in a front matter block\n"))
(define other (note! "other.txt" "---\nmatter: Not a note file\n---\n"))
(define hidden (note! ".git/hid.md" "---\nmatter: Hidden\n---\n"))
;; ---- loading through the normal loader --------------------------------------------------------

;; Library too (Matters needs its door; the library-folders setting is Library's): loader only, no Library module is
;; required here (rule 6).
(define loaded (load-builtin-extensions!))
(setting-set! 'library-folders (list (path->string lib)))
;; Other built-ins (export, publishing, ...) load too as features move to ext/; this file checks only its own two.
(define (own names) (filter (lambda (n) (member n '("matters" "tags"))) names))
(check-equal? (own (map extension-name loaded)) '("matters" "tags") "the built-in loads through load-extension!")
(check-equal? (own (map extension-name (loaded-extensions))) '("matters" "tags"))

(define (ext-ref name) (extension-ref "matters" name))   ; the loaded instance (EXT-LOADER: its own namespace)
(define (answer-with name thunk) (call-with-answers (list name) thunk))

(test-case "its commands, panel and setting register, with plain-word titles"
  (for ([c '(show-matters hide-matters new-note-for-matter set-matter)])
    (check-not-false (find-command c) (symbol->string c)))
  (check-equal? (command-title (find-command 'show-matters)) "Show Matters")
  (check-equal? (command-title (find-command 'new-note-for-matter)) "New Note for Matter")
  (check-equal? (command-title (find-command 'set-matter)) "Set Matter for This Note")
  (check-not-false (find-setting 'matters-field))
  (check-equal? (setting-ref 'matters-field) "matter")
  (define p (find-panel 'matters))
  (check-equal? (panel-place p) 'right)
  (check-equal? (panel-title p) "Matters")
  (check-equal? (length (panel-actions p)) 2)
  (for ([c (all-commands)] #:when (regexp-match? #rx"matter" (symbol->string (command-name c))))
    (check-false (regexp-match? #rx"(?i:emacs)" (string-append (command-title c) (command-help c) (command-doc c))))))

(test-case "it reads only the public API (rackmac/api, rackmac/ext/markdown/api and the Library's door)"
  (define forms (call-with-input-file matters-file
                  (lambda (in) (parameterize ([read-accept-reader #t]) (read in)))))
  (define specs (append* (for/list ([f (in-list (cdr (cadddr forms)))] #:when (and (pair? f) (eq? (car f) 'require)))
                           (cdr f))))
  (define (spec-ok? s)
    (cond [(string? s) (and (member s '("../api.rkt" "markdown/api.rkt" "library/api.rkt")) #t)]   ; rackmac/api, rackmac/ext/markdown/api, rackmac/ext/library/api
          [(symbol? s) (regexp-match? #rx"^racket/" (symbol->string s))]
          [(and (pair? s) (eq? (car s) 'only-in)) (spec-ok? (cadr s))]
          [else #f]))
  (check-true (pair? specs))
  (for ([s specs]) (check-true (spec-ok? s) (format "~s" s))))

;; ---- the panel lists matters and their notes across the Library -------------------------------------

(define (tree) (for/list ([r ((view-rows (panel-view (find-panel 'matters))))])
                 (list (row-cells r) (map row-cells (row-children r)))))

(test-case "the panel lists matters, and the notes under each, from the Library's note files"
  (check-equal? (tree)
                '((("Acme: merger" "1") (("Closing checklist" "")))
                  (("Roe v. Doe" "2") (("Deposition outline" "") ("roe-2" "")))))
  (define rows ((view-rows (panel-view (find-panel 'matters)))))
  (check-equal? (row-key (car rows)) '(matter "Acme: merger")))

(test-case "the default action opens the selected note; a matter row has nothing to open"
  (define rows ((view-rows (panel-view (find-panel 'matters)))))
  (define roe (cadr rows))
  (define open (car (panel-actions (find-panel 'matters))))
  (check-true (panel-action-default? open))
  (check-false ((panel-action-enabled? open) roe))
  (define note (car (row-children roe)))
  (check-true ((panel-action-enabled? open) note))
  ((panel-action-proc open) note)
  (check-equal? (send (current-buffer) get-path) (simplify-path roe-1)))

(test-case "the setting names the field"
  (define notes (note! "alt.md" "---\nclient: Initech\n---\n# Alt\n"))
  (check-equal? (hash-keys ((ext-ref 'scan-matters))) '("Acme: merger" "Roe v. Doe"))
  (setting-set! 'matters-field "client")
  (check-equal? (hash-keys ((ext-ref 'scan-matters))) '("Initech"))
  (setting-set! 'matters-field "matter")
  (delete-file notes))

;; ---- Set Matter for This Note ---------------------------------------------------------------------------

(define (open-note p) (let ([b (open-file! p)]) (set-current-buffer! b) b))

(test-case "Set Matter changes the matter line in place, as one undoable edit"
  (define b (open-note roe-1))
  (answer-with "Roe v. Smith" (lambda () (run-command 'set-matter)))
  (check-equal? (buffer-string b) "---\ntitle: One\nmatter: Roe v. Smith\n---\n# Deposition outline\ntext\n")
  (check-true (buffer-modified? b))
  ;; the panel counts the open note as the tab says, before it is saved
  (check-equal? (map (lambda (r) (car (row-cells r))) ((view-rows (panel-view (find-panel 'matters)))))
                '("Acme: merger" "Roe v. Doe" "Roe v. Smith"))
  (run-command 'undo)                                          ; b is the current tab
  (check-equal? (buffer-string b) "---\ntitle: One\nmatter: Roe v. Doe\n---\n# Deposition outline\ntext\n" "one undo undoes it")
  (run-command 'redo)
  (run-command 'undo))

(test-case "Set Matter adds the field to a front matter without it, or a front matter to a note without one"
  (define p (note! "plain.md" "---\ntitle: X\n---\nbody\n"))
  (define b (open-note p))
  (answer-with "Acme: merger" (lambda () (run-command 'set-matter)))
  (check-equal? (buffer-string b) "---\ntitle: X\nmatter: \"Acme: merger\"\n---\nbody\n" "a colon is quoted")
  (check-equal? (hash-ref ((ext-ref 'scan-matters)) "Acme: merger" #f)
                (list (cons "Closing checklist" (path->string (simplify-path acme)))
                      (cons "plain" (path->string (simplify-path p))))
                "and read back as the same name")
  (define q (note! "nofm.md" "# Heading\ntext\n"))
  (define b2 (open-note q))
  (answer-with "Roe v. Doe" (lambda () (run-command 'set-matter)))
  (check-equal? (buffer-string b2) "---\nmatter: Roe v. Doe\n---\n# Heading\ntext\n")
  (run-command 'undo)                                          ; b2 is the current tab
  (check-equal? (buffer-string b2) "# Heading\ntext\n")
  (answer-with #f (lambda () (run-command 'set-matter)))       ; cancelled: nothing changes
  (check-equal? (buffer-string b2) "# Heading\ntext\n"))

;; ---- New Note for Matter -------------------------------------------------------------------------------------------

(test-case "New Note for Matter creates a Library note with the matter already in its front matter"
  (define before (length (all-buffers)))
  (answer-with "Roe v. Doe" (lambda () (run-command 'new-note-for-matter)))
  (define b (current-buffer))
  (check-equal? (length (all-buffers)) (add1 before))
  (check-true (file-exists? (send b get-path)))
  (check-equal? (path-only (send b get-path)) (path-only (simplify-path (build-path lib "x"))))
  (check-equal? (buffer-string b) "---\nmatter: Roe v. Doe\n---\n\n")
  (check-equal? (buffer-selection-start b) (buffer-length b) "the caret waits at the end")
  (send b save-to! (send b get-path))                          ; saved, it joins the panel's Roe v. Doe
  (check-equal? (length (hash-ref ((ext-ref 'scan-matters)) "Roe v. Doe")) 3))

(test-case "a new matter name is used as typed, trimmed"
  (answer-with "  Initech   Co  " (lambda () (run-command 'new-note-for-matter)))
  (check-equal? (buffer-string (current-buffer)) "---\nmatter: Initech Co\n---\n\n"))

;; ---- unloading -------------------------------------------------------------------------------------------------------------

(test-case "unloading removes everything it registered"
  (unload-all-extensions!)
  (for ([c '(show-matters hide-matters new-note-for-matter set-matter)])
    (check-false (find-command c) (symbol->string c)))
  (check-false (find-panel 'matters))
  (check-false (find-setting 'matters-field))
  (check-equal? (loaded-extensions) '())
  ;; the app's own startup and Reload Extensions (load-init!) bring it back, once, in a fresh namespace
  (load-init!)
  (check-equal? (own (map extension-name (loaded-extensions))) '("matters" "tags"))
  (check-equal? (length (filter (lambda (p) (eq? (panel-name p) 'matters)) (all-panels))) 1)
  (load-init!)
  (check-equal? (length (filter (lambda (p) (eq? (panel-name p) 'matters)) (all-panels))) 1 "a reload replaces")
  (unload-all-extensions!)
  (check-false (find-panel 'matters)))
