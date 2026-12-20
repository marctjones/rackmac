#lang racket/base
;; Move Section to Note (rackmac/ext/move-to.rkt): the section under the cursor goes to the end of another
;; note, open in a tab or not. Loaded through the loader with Base and Markdown (rule 6: no extension module is
;; required here); the note it asks for is answered through call-with-answers.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/file racket/list racket/runtime-path
         "../rackmac/api.rkt"
         "with-builtin-extensions.rkt")

(define-runtime-path move-file "../rackmac/ext/move-to.rkt")

(define dir (make-temporary-directory "rackmac-move~a"))
(define (note! name text) (let ([p (build-path dir name)]) (display-to-file text p #:exists 'replace) p))
(define (open! p) (let ([b (open-file! p)]) (set-current-buffer! b) b))
(define (move! target) (call-with-answers (list (path->string target)) (lambda () (run-command 'move-section-to-note))))

(define source-text "# Calls\n\n## Roe\nCalled J. Roe.\n### Follow-up\n- [ ] Send letter\n\n## Doe\nLeft a message.\n")

(with-builtin-extensions '(base markdown move-to)
  (test-case "the section and its subsections move to the end of a note on disk"
    (define src (note! "calls.md" source-text))
    (define dst (note! "roe.md" "# Roe v. Doe\n\nNotes.\n"))
    (define b (open! src))
    (set-buffer-selection! 20 20 b)                     ; inside "## Roe"
    (move! dst)
    (check-equal? (buffer-string b) "# Calls\n\n## Doe\nLeft a message.\n")
    (check-equal? (file->string dst) "# Roe v. Doe\n\nNotes.\n\n## Roe\nCalled J. Roe.\n### Follow-up\n- [ ] Send letter\n\n")
    (run-command 'undo)
    (check-equal? (buffer-string b) source-text "one Undo puts the section back"))

  (test-case "into a note open in a tab, the section goes into the tab"
    (define src (note! "calls2.md" source-text))
    (define dst (note! "doe.md" "# Doe"))
    (define d (open! dst))
    (define b (open! src))
    (set-buffer-selection! (- (string-length source-text) 3) (- (string-length source-text) 3) b)   ; in "## Doe"
    (move! dst)
    (check-equal? (buffer-string d) "# Doe\n\n## Doe\nLeft a message.\n")
    (check-equal? (file->string dst) "# Doe" "the other note's file is left for its tab to save")
    (check-equal? (buffer-string b) "# Calls\n\n## Roe\nCalled J. Roe.\n### Follow-up\n- [ ] Send letter\n\n"))

  (test-case "above the first heading, or to the same note, nothing moves"
    (define src (note! "calls3.md" (string-append "Intro.\n" source-text)))
    (define b (open! src))
    (set-buffer-selection! 2 2 b)
    (move! (note! "other.md" ""))
    (check-equal? (buffer-string b) (string-append "Intro.\n" source-text))
    (set-buffer-selection! 30 30 b)
    (move! src)
    (check-equal? (buffer-string b) (string-append "Intro.\n" source-text))))

(test-case "it reads only the public API (rackmac/api and Markdown's door)"
  (define forms (call-with-input-file move-file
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
