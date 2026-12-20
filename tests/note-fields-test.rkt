#lang racket/base
;; Note Fields (rackmac/ext/note-fields.rkt): a note's front matter as a list of fields, changed one line at a
;; time without seeing YAML. Loaded through the loader with Base and Markdown (rule 6: no extension module is
;; required here); the command's questions are answered through call-with-answers.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/file racket/list racket/runtime-path
         "../rackmac/api.rkt"
         (only-in "../rackmac/panel.rkt" find-panel panel-view view-rows panel-actions panel-action-label
                  panel-action-enabled? row-cells)
         "with-builtin-extensions.rkt")

(define-runtime-path fields-file "../rackmac/ext/note-fields.rkt")

(define dir (make-temporary-directory "rackmac-fields~a"))
(define (open-note! name text)
  (define p (build-path dir name))
  (display-to-file text p #:exists 'replace)
  (define b (open-file! p))
  (set-current-buffer! b)
  b)
(define (rows) (map row-cells ((view-rows (panel-view (find-panel 'note-fields))))))
(define (set-field! . answers) (call-with-answers answers (lambda () (run-command 'set-note-field))))

(with-builtin-extensions '(base markdown note-fields)
  (test-case "the panel lists the current note's fields, a list joined with commas"
    (open-note! "a.md" "---\ntitle: Kickoff\nclient: Acme\ntags: [x, y]\n---\n# Kickoff\n")
    (check-equal? (rows) '(("title" "Kickoff") ("client" "Acme") ("tags" "x, y")))
    (check-equal? (map panel-action-label (panel-actions (find-panel 'note-fields))) '("Change\u2026" "Add Field\u2026")))

  (test-case "Set Note Field changes one line, as one undoable edit"
    (define b (open-note! "b.md" "---\ntitle: Kickoff\nclient: Acme\n---\n# Kickoff\n"))
    (set-field! "client" "Initech")
    (check-equal? (buffer-string b) "---\ntitle: Kickoff\nclient: Initech\n---\n# Kickoff\n")
    (check-true (buffer-modified? b))
    (run-command 'undo)
    (check-equal? (buffer-string b) "---\ntitle: Kickoff\nclient: Acme\n---\n# Kickoff\n"))

  (test-case "a new field is added to the front matter, or gives the note one; a value that needs quotes gets them"
    (define b (open-note! "c.md" "---\ntitle: X\n---\nbody\n"))
    (set-field! "due" "2026-12-21")
    (check-equal? (buffer-string b) "---\ntitle: X\ndue: 2026-12-21\n---\nbody\n")
    (set-field! "client" "Acme: merger")
    (check-equal? (buffer-string b) "---\ntitle: X\ndue: 2026-12-21\nclient: \"Acme: merger\"\n---\nbody\n")
    (define b2 (open-note! "d.md" "# No fields\n"))
    (check-equal? (rows) '())
    (set-field! "status" "draft")
    (check-equal? (buffer-string b2) "---\nstatus: draft\n---\n# No fields\n"))

  (test-case "a list field and a bad field name are refused, and the text is unchanged"
    (define b (open-note! "e.md" "---\ntags: [x, y]\n---\n"))
    (set-field! "tags" "z")
    (check-equal? (buffer-string b) "---\ntags: [x, y]\n---\n")
    (set-field! "two words" "v")
    (check-equal? (buffer-string b) "---\ntags: [x, y]\n---\n")
    (define change (car (panel-actions (find-panel 'note-fields))))
    (check-false ((panel-action-enabled? change) (car ((view-rows (panel-view (find-panel 'note-fields))))))
                 "Change is off on a list")))

(test-case "it reads only the public API (rackmac/api and Markdown's door)"
  (define forms (call-with-input-file fields-file
                  (lambda (in) (parameterize ([read-accept-reader #t]) (read in)))))
  (define specs (append* (for/list ([f (in-list (cdr (cadddr forms)))] #:when (and (pair? f) (eq? (car f) 'require)))
                           (cdr f))))
  (define (spec-ok? s)
    (cond [(string? s) (and (member s '("../api.rkt" "markdown/api.rkt")) #t)]
          [(symbol? s) (regexp-match? #rx"^racket/" (symbol->string s))]
          [else #f]))
  (check-true (pair? specs))
  (for ([s specs]) (check-true (spec-ok? s) (format "~s" s))))

(delete-directory/files dir)
