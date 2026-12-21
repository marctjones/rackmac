#lang racket/base
;; Quick Capture (rackmac/ext/capture.rkt): a line added to the Inbox note in the first Library folder, on disk
;; or in its open tab. Loaded through the loader with Library and Markdown (rule 6: no extension module is
;; required here); the command's question is answered through call-with-answers.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/list racket/runtime-path
         "with-builtin-extensions.rkt"
         "../rackmac/command.rkt" "../rackmac/editor.rkt"
         (only-in "../rackmac/settings.rkt" setting-set!))

(define-runtime-path capture-file "../rackmac/ext/capture.rkt")

(define lib (make-temporary-directory "capture-lib~a"))
(define inbox (build-path lib "Inbox.md"))

(define (file-lines p) (filter (lambda (l) (not (string=? l ""))) (file->lines p)))
(define (capture! text) (call-with-answers (list text) (lambda () (run-command 'quick-capture))))

(with-builtin-extensions '(base library markdown capture)
  (test-case "with no Library folder nothing is written"
    (setting-set! 'library-folders '())
    (capture! "Nowhere to go")
    (check-false (file-exists? inbox)))

  (setting-set! 'library-folders (list (path->string lib)))

  (test-case "its command registers, with a plain-word title and a shortcut"
    (check-equal? (command-title (find-command 'quick-capture)) "Quick Capture\u2026")
    (check-not-false (find-command 'open-inbox)))

  (test-case "the first capture makes the Inbox with a heading; each adds a checklist item at the end"
    (capture! "Call J. Roe about the lease")
    (check-equal? (file->string inbox) "# Inbox\n\n- [ ] Call J. Roe about the lease\n")
    (capture! "  Two\nlines  ")
    (check-equal? (file->string inbox) "# Inbox\n\n- [ ] Call J. Roe about the lease\n- [ ] Two lines\n"))

  (test-case "blank text adds nothing"
    (capture! "   ")
    (check-equal? (file->string inbox) "# Inbox\n\n- [ ] Call J. Roe about the lease\n- [ ] Two lines\n"))

  (test-case "a file without a final line break gets one before the new line"
    (display-to-file "# Inbox\n\n- [ ] One" inbox #:exists 'truncate)
    (capture! "Two")
    (check-equal? (file->string inbox) "# Inbox\n\n- [ ] One\n- [ ] Two\n"))

  (test-case "Capture as a task off adds a plain list item"
    (setting-set! 'capture-as-task #f)
    (capture! "A thought")
    (check-equal? (last (file-lines inbox)) "- A thought")
    (setting-set! 'capture-as-task #t))

  (test-case "with the Inbox open, the line goes into its tab, unsaved, and one Undo takes it back"
    (define before (file->string inbox))
    (run-command 'open-inbox)
    (define b (current-buffer))
    (capture! "Into the tab")
    (check-equal? (buffer-string b) (string-append before "- [ ] Into the tab\n"))
    (check-equal? (file->string inbox) before "the file is left for the person to save")
    (run-command 'undo)
    (check-equal? (buffer-string b) before)))

(test-case "it reads only the public API (rackmac/api and the Library's door)"
  (define forms (call-with-input-file capture-file
                  (lambda (in) (parameterize ([read-accept-reader #t]) (read in)))))
  (define specs (append* (for/list ([f (in-list (cdr (cadddr forms)))] #:when (and (pair? f) (eq? (car f) 'require)))
                           (cdr f))))
  (define (spec-ok? s)
    (cond [(string? s) (and (member s '("../api.rkt" "library/api.rkt")) #t)]
          [(symbol? s) (regexp-match? #rx"^racket/" (symbol->string s))]
          [else #f]))
  (check-true (pair? specs))
  (for ([s specs]) (check-true (spec-ok? s) (format "~s" s))))

(delete-directory/files lib)
