#lang racket/base
;; Programs in Rackmac (rackmac #904): opened through the app, in a window that is not on the screen.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list
         (only-in "../../rally/rally/main.rkt" [document-save! save!] signal-peek)
         (only-in "../../rally/rally/test.rkt" window-run-frame!)
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-set->list decoration-to decoration-set?)
         "../../rackmac-kernel/main.rkt" "../files.rkt" (only-in "../kinds/code.rkt" language-of) "../look.rkt" "../settings.rkt" "../workspace.rkt" (only-in "../window.rkt" open-shell!))
(start-shell!)
(define shell (open-shell!))
(define (opened name text) (or (open-file! (put! name text)) (error 'opened "~a was not opened: ~a" name (messages))))
(define (record view) (view-record (current-workspace) view))
(define (kind view) (document-record-kind (record view)))
(define (frame!) (turns) (window-run-frame! shell))
(define (coloured view)
  (define made (hash-ref (document-record-derived (record view)) 'code-colours #f))
  (if (decoration-set? made) (for/list ([d (in-list (decoration-set->list made))]) (substring (text-in view) (decoration-from d) (decoration-to d))) '()))
(define (look view) (signal-peek (text-look-in view)))

(test-case "a program has its colours, line numbers, and a font whose characters are all as wide"
  (define view (opened "a.py" "def f(x):  # note\n    return 'a'\n"))
  (frame!)
  (check-eq? (kind view) 'code)
  (check-eq? (language-of (record view)) 'python)
  (until "the colours" (lambda () (equal? (coloured view) '("def" "# note" "return" "'a'"))))
  (frame!)
  (check-true (text-look-line-numbers? (look view)))
  (check-false (text-look-wrap? (look view)))
  (type! view "if ")
  (until "the colours after typing" (lambda () (equal? (coloured view) '("if" "def" "# note" "return" "'a'"))))
  (frame!)
  (save! (file-of view))
  (check-equal? (file->string (file "a.py")) "if def f(x):  # note\n    return 'a'\n"))

(test-case "a note stays as it was, and so does a text"
  (for ([name '("n.md" "t.txt")])
    (define view (opened name "words\n"))
    (check-false (text-look-line-numbers? (look view)))
    (check-true (text-look-wrap? (look view)))))

(test-case "a script without an ending is known by its first line, and what is in no language has no colours"
  (define (language name text) (language-of (record (opened name text))))
  (check-equal? (language "tool" "#!/usr/bin/env python3\nprint(1)\n") 'python)
  (check-equal? (language "run" "#!/bin/bash -e\necho 1\n") 'shell)
  (check-eq? (kind (opened "plain" "words\n")) 'text)
  (check-eq? (kind (opened "other" "#!/usr/bin/perl\n1\n")) 'text))

(test-case "what the person sets for code counts, and until then nothing is said to be set"
  (define view (opened "b.sh" "echo 1\n"))
  (check-false (setting-of-kind? 'editor.wrap 'code))
  (set-setting! 'editor.wrap #t 'code)
  (check-true (setting-of-kind? 'editor.wrap 'code))
  (check-true (text-look-wrap? (look view)))
  (reset-settings! '(editor.wrap) 'code)
  (check-false (setting-of-kind? 'editor.wrap 'code))
  (check-false (text-look-wrap? (look view)))
  (set-setting! 'editor.line-numbers #t)
  (check-true (text-look-line-numbers? (look (opened "u.txt" "words\n"))))
  (frame!)
  (reset-settings! '(editor.line-numbers)))

(test-case "text of an old Windows file is saved in its own encoding"
  (define view (opened "old.sql" #"select 'caf\351' -- x\r\n"))
  (check-eq? (kind view) 'code)
  (type! view " ")
  (save! (file-of view))
  (check-equal? (file->bytes (file "old.sql")) #" select 'caf\351' -- x\r\n"))
(close-all!)
