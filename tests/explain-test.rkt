#lang racket/base
;; Explain (rackmac/ext/explain.rkt): Explain a Setting, a Language and This Spot, answered in the Help tab.
;; Loaded through the loader with Base and Code languages (rule 6: no extension module is required here);
;; the commands' questions are answered through call-with-answers.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/file racket/string
         "../rackmac/api.rkt"
         (only-in "../rackmac/frame.rkt" make-main-frame)
         "with-builtin-extensions.rkt")

(define f (make-main-frame))
(send f reflow-container)                             ; geometry only; the frame is never shown

(define dir (make-temporary-directory "rackmac-explain~a"))
(define (help-text) (buffer-substring 0 (buffer-length (current-buffer)) (current-buffer)))
(define (ask! cmd answer) (call-with-answers (list answer) (lambda () (run-command cmd))))

(with-builtin-extensions '(base code-languages explain)
  (test-case "its commands register in the Help menu with plain-word titles"
    (check-equal? (command-title (find-command 'explain-setting)) "Explain a Setting\u2026")
    (check-equal? (command-title (find-command 'explain-language)) "Explain a Language\u2026")
    (check-equal? (command-title (find-command 'explain-this-spot)) "Explain This Spot"))

  (test-case "Explain a Setting: what it does, its value now and by default, its choices"
    (ask! 'explain-setting 'editor-theme)
    (define t (help-text))
    (check-equal? (send (current-buffer) get-name) "Help")
    (check-true (string-contains? t "(editor-theme)"))
    (check-regexp-match #rx"\nNow: " t)
    (check-regexp-match #rx"\nDefault: " t)
    (check-regexp-match #rx"\nChoices: " t)
    (check-regexp-match #rx"setting-set! 'editor-theme" t))

  (test-case "Explain a Language: what it builds on, its files and its keys"
    (ask! 'explain-language 'racket-mode)
    (define t (help-text))
    (check-true (string-contains? t "Racket  (racket-mode)"))
    (check-regexp-match #rx"Builds on: Code" t)
    (check-regexp-match #rx"Opens: \\*\\.rkt" t)
    (check-regexp-match #rx"Its keys:" t)
    (check-regexp-match #rx"indent-racket-lines" t))

  (test-case "Explain This Spot: the Language, line and column, and the marks at the cursor"
    (define p (build-path dir "spot.rkt"))
    (display-to-file "(define (f x)\n  (g x))\n" p)
    (define b (open-file! p))
    (set-current-buffer! b)
    (set-buffer-selection! 16 16 b)
    (run-command 'next-expression)                     ; moves the caret, so the bracket marks are drawn
    (define pos (let-values ([(s e) (buffer-selection b)]) e))
    (run-command 'explain-this-spot)
    (define t (help-text))
    (check-regexp-match #rx"^spot.rkt, line 2, column" t)
    (check-regexp-match #rx"Language: Racket \\(racket-mode\\) \u2192 Code \\(prog-mode\\)" t)
    (check-regexp-match #rx"Keys are looked up in: racket-mode" t)
    (check-regexp-match #rx"Settings of this Language: comment-start" t)))

(delete-directory/files dir)
