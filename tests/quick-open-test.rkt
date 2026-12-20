#lang racket/base
;; Quick Open in the whole app. The project search lives in the core's quick-open.rkt (fast path §4: the
;; Library needs nothing of commands.rkt); commands.rkt defines `quick-open` with it, and the Library
;; (library/folders.rkt) redefines `quick-open` to search the Library first. The Library's must win, so it
;; must load after commands.rkt: the app loads built-ins after the core. This file requires app.rkt, then
;; tests/builtins.rkt, before any other app module, so it sees that order (tests that require library files directly do not).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file
         "../rackmac/app.rkt" "builtins.rkt"     ; the core in the app's order, then the built-ins (Library) after it
         (only-in "../rackmac/command.rkt" find-command command-doc command-title)
         (only-in "../rackmac/ext/base/commands.rkt" builtin-command-names)
         (only-in "../rackmac/editor.rkt" open-file! set-current-buffer! kill-buffer!)
         "../rackmac/quick-open.rkt")

(test-case "the Library's Quick Open is the one the app runs, and commands.rkt still owns the name"
  (define c (find-command 'quick-open))
  (check-equal? (command-title c) "Quick Open…")
  (check-regexp-match #rx"Library" (command-doc c) "library/folders.rkt's redefinition, not commands.rkt's")
  (check-not-false (memq 'quick-open builtin-command-names) "commands.rkt's snapshot names it"))

(test-case "project-root: the enclosing git repo of the current document, else its folder"
  (define repo (make-temporary-file "quick-open-repo~a" 'directory))
  (make-directory* (build-path repo ".git"))
  (make-directory* (build-path repo "notes" "deep"))
  (define note (build-path repo "notes" "deep" "a.md"))
  (display-to-file "# a\n" note)
  (define b (open-file! note))
  (set-current-buffer! b)
  (check-equal? (path->directory-path (simplify-path (project-root))) (path->directory-path (simplify-path repo)))
  (kill-buffer! b)
  (define loose (make-temporary-file "quick-open-loose~a" 'directory))
  (define other (build-path loose "b.md"))
  (display-to-file "# b\n" other)
  (define b2 (open-file! other))
  (set-current-buffer! b2)
  (check-equal? (path->directory-path (simplify-path (project-root))) (path->directory-path (simplify-path loose)))
  (kill-buffer! b2))
