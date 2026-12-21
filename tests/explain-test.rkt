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
    (check-regexp-match #rx"Settings of this Language: comment-start" t))

  ;; A4 (#619): who defined, changed, bound or set a thing, with where it was written
  (test-case "What Does This Do? for a command: who defined it, each change, its keys"
    (wrap-command! 'explain-setting (lambda (next . args) (apply next args)) #:name 'explain-test-wrap #:priority 3)
    (bind-key! "Mod-Shift-F12" 'explain-setting)
    (define cs (what-does 'command 'explain-setting))
    (check-equal? (map contribution-role cs) '(defined changed bound))
    (check-equal? (contribution-who (car cs)) "Explain")
    (check-true (srcloc? (contribution-site (cadr cs))) "the change says where it was written")
    (check-regexp-match #rx"explain-test" (srcloc->string (contribution-site (caddr cs))))
    (call-with-answers (list 'command "explain-setting") (lambda () (run-command 'what-does-this-do)))
    (define t (help-text))
    (check-regexp-match #rx"^Command explain-setting\n" t)
    (check-regexp-match #rx"Defined by Explain" t)
    (check-regexp-match #rx"Changed by [^\n]*, priority 3 [(][^)]*explain-test" t)
    (check-regexp-match #rx"Key [^\n]*F12, in the global keys" t))

  (test-case "What Does This Do? for a key: the command it runs, in each keymap"
    (define cs (what-does 'key "Mod-Shift-F12"))
    (check-equal? (map contribution-role cs) '(bound))
    (check-equal? (cadr (memq 'command (contribution-what (car cs)))) 'explain-setting))

  (test-case "What Does This Do? for a hook: who declared it and who runs a function on it"
    (define (probe . _) (void))
    (add-hook! 'after-save probe #:priority 7)
    (define cs (what-does 'hook 'after-save))
    (check-equal? (contribution-role (car cs)) 'defined)
    (check-true (for/or ([c (in-list cs)])
                  (and (eq? (contribution-role c) 'runs) (equal? (contribution-what c) '(priority 7)))))
    (remove-hook! 'after-save probe))

  (test-case "What Does This Do? for a setting: where it is defined and the value code set"
    (setting-set! 'editor-theme 'dark)
    (define cs (what-does 'setting 'editor-theme))
    (check-equal? (map contribution-role cs) '(defined set))
    (check-equal? (contribution-what (cadr cs)) '(value dark))
    (check-regexp-match #rx"explain-test" (srcloc->string (contribution-site (cadr cs)))))

  (test-case "What Does This Do? for something nothing touches says so"
    (check-equal? (what-does 'command 'no-such-command) '())
    (check-equal? (what-does 'key "Mod-Shift-Alt-F19") '())
    (call-with-answers (list 'hook "no-such-hook") (lambda () (run-command 'what-does-this-do)))
    (check-regexp-match #rx"Nothing defines" (help-text))))

(delete-directory/files dir)
