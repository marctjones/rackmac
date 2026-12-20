#lang racket/base
;; Note Types (rackmac/ext/note-types/): a new note of a kind gets its fields, its headings and its folder;
;; Choose a Value sets a field to one its kind allows; a type defined by another file leaves with it.
;; Loaded through the loader (rule 6: no extension module is required here).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/date racket/file racket/list racket/runtime-path racket/string
         "with-builtin-extensions.rkt"
         "../rackmac/command.rkt" "../rackmac/editor.rkt" "../rackmac/panel.rkt"
         (only-in "../rackmac/api.rkt" buffer-path)
         (only-in "../rackmac/date-text.rkt" current-clock date-string)
         (only-in "../rackmac/settings.rkt" setting-set!))

(define-runtime-path nt-dir "../rackmac/ext/note-types")

(define lib (make-temporary-directory "types-lib~a"))

(with-builtin-extensions '(base library markdown note-types)
  (define (nt name) (extension-ref 'note-types name))

  (test-case "Meeting and Project ship as examples"
    (check-equal? (map (nt 'note-type-name) ((nt 'all-note-types))) '("Meeting" "Project")))

  (test-case "a new note's text: type, every field with its default, the title and the headings"
    (define t ((nt 'find-note-type) "project"))
    (check-equal? ((nt 'new-typed-note-text) t "Office move")
                  (string-append "---\ntype: Project\nstatus: planned\nowner: \ndue: \n---\n"
                                 "\n# Office move\n\n## Goal\n\n## Tasks\n\n## Log\n\n")))

  (test-case "a note's type is read from its type: field"
    (check-equal? ((nt 'note-type-name) ((nt 'note-type-of) "---\ntype: Meeting\n---\n# x\n")) "Meeting")
    (check-false ((nt 'note-type-of) "---\ntype: Recipe\n---\n"))
    (check-false ((nt 'note-type-of) "# No front matter\n")))

  (test-case "with no Library folder nothing is written"
    (setting-set! 'library-folders '())
    (call-with-answers '("Meeting" "Board") (lambda () (run-command 'new-note-of-kind)))
    (check-false (directory-exists? (build-path lib "Meetings"))))

  (setting-set! 'library-folders (list (path->string lib)))

  (test-case "New Note of Kind writes into the kind's folder, with today's date, and opens it"
    (parameterize ([current-clock (lambda () (find-seconds 0 0 12 16 12 2026))])
      (call-with-answers '("Meeting" "Board: Q1 / plan") (lambda () (run-command 'new-note-of-kind))))
    (define p (build-path lib "Meetings" "Board Q1 plan.md"))
    (check-true (file-exists? p))
    (define text (file->string p))
    (check-true (string-prefix? text "---\ntype: Meeting\ndate: 2026-12-16\nattendees: \nproject: \n---\n"))
    (check-true (string-contains? text "# Board: Q1 / plan\n\n## Agenda\n\n## Notes\n"))
    (check-equal? (path->string (buffer-path (current-buffer))) (path->string p)))

  (test-case "an existing note of that name is opened, never overwritten"
    (define p (build-path lib "Meetings" "Board Q1 plan.md"))
    (display-to-file "# Mine\n" p #:exists 'truncate)
    (call-with-answers '("Meeting" "Board Q1 plan") (lambda () (run-command 'new-note-of-kind)))
    (check-equal? (file->string p) "# Mine\n"))

  (test-case "Choose a Value sets a field to one its kind allows, as one undoable edit"
    (call-with-answers '("Project" "Office move") (lambda () (run-command 'new-note-of-kind)))
    (define b (current-buffer))
    (define before (buffer-string b))
    (check-true (command-enabled? (find-command 'choose-note-value)))
    (call-with-answers (list "status\tdone") (lambda () (run-command 'choose-note-value)))
    (check-true (string-contains? (buffer-string b) "status: done\n"))
    (run-command 'undo)
    (check-equal? (buffer-string b) before))

  (test-case "Choose a Value does not apply to a Meeting (no field with choices)"
    (call-with-answers '("Meeting" "Standup") (lambda () (run-command 'new-note-of-kind)))
    (check-false (command-enabled? (find-command 'choose-note-value))))

  (test-case "Notes by Kind lists each kind with its notes, a Project with its status"
    (run-launch-handlers-of 'library 'launch-enable)
    (define (rows) ((view-rows (panel-view (find-panel 'notes-by-kind)))))
    (let loop ([n 0])
      (unless (or (= 2 (length (rows))) (> n 500)) (sleep 0.02) (loop (add1 n))))
    (check-equal? (for/list ([r (rows)]) (list (car (row-cells r)) (map row-cells (row-children r))))
                  `(("Meeting (1)" (("Standup" ,(date-string))))
                    ("Project (1)" (("Office move" "planned")))))))

(test-case "it reads only the public API (rackmac/api, its own folder, Markdown's and the Library's doors)"
  (for ([f '("main.rkt" "types.rkt" "api.rkt")])
    (define forms (call-with-input-file (build-path nt-dir f)
                    (lambda (in) (parameterize ([read-accept-reader #t]) (read in)))))
    (define specs (append* (for/list ([x (in-list (cdr (cadddr forms)))] #:when (and (pair? x) (eq? (car x) 'require)))
                             (cdr x))))
    (define (path-of s) (if (and (pair? s) (eq? (car s) 'only-in)) (cadr s) s))
    (define (spec-ok? s)
      (define p (path-of s))
      (cond [(string? p) (and (member p '("../../api.rkt" "../../date-text.rkt" "../../owner.rkt" "types.rkt" "api.rkt"
                                          "../markdown/api.rkt" "../library/api.rkt")) #t)]
            [(symbol? p) (regexp-match? #rx"^racket/" (symbol->string p))]
            [else #f]))
    (for ([s specs]) (check-true (spec-ok? s) (format "~a: ~s" f s)))))

(delete-directory/files lib)
