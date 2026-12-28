#lang racket/base
;; The person's own keys (rackmac #965, #461): seen in a panel, given by pressing them, taken from another command, and taken back.
(require "isolated.rkt" "support.rkt" rackunit racket/list
         (only-in "../../rally/rally/main.rkt" shortcut->string)
         (only-in "../../rally/rally/test.rkt" click! find find-all press!)
         (only-in "../../rally/rally/private/tree/keys.rkt" current-unshifted-key)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../keys.rkt" "../own-keys.rkt" "../palette.rkt" "../panel.rkt" "../settings.rkt" "../shortcuts.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(turns)
(define mod (if (eq? (system-type) 'macosx) 'meta 'control))
(define (row name) (findf (lambda (c) (eq? (named-command-name c) name)) (shortcut-rows)))
(define (keys name) (named-command-keys (row name)))
(define (shown s) (shortcut->string (chord->shortcut (key-chord s))))

(define-command (count-one) #:title "Count One" #:help "Counts." (begin (set! ones (add1 ones)) (void)))
(define-command (count-two) #:title "Count Two" #:help "Counts." (begin (set! twos (add1 twos)) (void)))
(define-values (ones twos) (values 0 0))
(define waiting (make-semaphore))
(define-command (wait-long) #:title "Wait" #:help "Waits." (begin (semaphore-post waiting) (void (sync/timeout 60 never-evt))))
(void (register! 'key-binding (key-chord "Mod+Alt+7") (invocation-template 'count-one '())))
(define note (open-file! (put! "a.md" "words")))
(turns 60)
(define-syntax-rule (counted n body ...) (let ([before n]) body ... (turns 30) (- n before)))
(define (press-in-note! . keys) (press! shell keys))

(define (ask! name)
  (run! #f 'change-shortcut (row name))
  (until "the window" keys-asking-window))
(define (hear! . keys) (press! (keys-asking-window) keys) (turns))
(define (says rx) (pair? (find-all (keys-asking-window) #:name rx)))
(define (choose! button) (click! (find (keys-asking-window) #:role 'button #:name button)) (turns) (until "it to close" (lambda () (not (keys-asking-window)))))

(test-case "every name of a key comes back from what is pressed"
  (for ([s '("Mod+Z" "Mod+Shift+Z" "Mod+Alt+1" "Mod+Shift+8" "Mod+Plus" "Mod+-" "Mod+]" "Mod+Shift+." "Mod+Alt+Shift+[" "F6" "Shift+F6" "Mod+Shift+Enter")])
    (define-values (mods key) (split-at-right (chord->shortcut (key-chord s)) 1))
    (check-not-false (member (key-chord s) (pressed->chords (first key) mods)) s)))

(test-case "a command is given the keys that are pressed, in place of those it had, and they are kept as text"
  (check-equal? (keys 'count-one) (shown "Mod+Alt+7"))
  (check-equal? (counted ones (press-in-note! mod 'alt #\7)) 1)
  (ask! 'count-one)
  (check-true (says #rx"Press the new keys for .Count One"))
  (hear! mod 'alt #\8)
  (check-true (says "Nothing else has these keys."))
  (check-equal? (keys 'count-one) (shown "Mod+Alt+7") "not before it is confirmed")
  (choose! "Use These Keys")
  (check-equal? (keys 'count-one) (shown "Mod+Alt+8"))
  (check-equal? (setting-now 'keys.own) '((count-one "Mod+Alt+8")))
  (check-equal? (counted ones (press-in-note! mod 'alt #\8)) 1)
  (check-equal? (counted ones (press-in-note! mod 'alt #\7)) 0))

(test-case "keys of another command are taken from it, and it has them again when they are given back"
  (ask! 'count-two)
  (hear! mod 'alt #\8)
  (check-true (says #rx"now does .Count One., which will not have it any more"))
  (choose! "Use These Keys")
  (check-equal? (list (keys 'count-one) (keys 'count-two)) (list "" (shown "Mod+Alt+8")))
  (check-equal? (counted twos (press-in-note! mod 'alt #\8)) 1)
  (ask! 'count-two)
  (hear! mod 'alt #\7)
  (check-true (says "Nothing else has these keys.") "Count One has none now")
  (choose! "Cancel")
  (ask! 'count-one)
  (choose! "Usual Keys")
  (check-equal? (keys 'count-one) (shown "Mod+Alt+7"))
  ;; a key that a command came with, and that nobody was asked to change
  (ask! 'count-two)
  (hear! mod 'alt #\7)
  (choose! "Use These Keys")
  (check-equal? (list (keys 'count-one) (keys 'count-two)) (list "" (shown "Mod+Alt+7")))
  (usual-keys!)
  (turns)
  (check-equal? (list (keys 'count-one) (keys 'count-two)) (list (shown "Mod+Alt+7") "")))

(test-case "what types, what moves and what is fixed is refused, with the reason, and Escape closes the window"
  (ask! 'count-two)
  (define (refused! rx . keys) (apply hear! keys) (check-true (says rx) (format "~s" keys)) (check-equal? (setting-now 'keys.own) '()))
  (refused! #rx"types or moves" #\k)
  (refused! #rx"is for .Copy., which cannot be changed" mod #\c)
  (refused! #rx"is for .Save., which cannot be changed" mod #\s)
  (refused! #rx"moves through text" mod 'left)
  (hear! 'escape)
  (until "it to close" (lambda () (not (keys-asking-window))))
  (check-equal? (setting-now 'keys.own) '()))

;; F10 opens a menu bar on Windows and Linux; on macOS Mod+Shift+4 takes a picture of the screen.
(test-case "keys that the system usually has are said to be its own, and can be given all the same"
  (ask! 'count-two)
  (check-true (says #rx"^When nothing happens here"))
  (if (eq? (system-type) 'macosx) (hear! 'meta 'shift #\4) (hear! 'f10))
  (check-true (says #rx"usually belongs to .* for .*Nothing else has these keys"))
  (choose! "Cancel"))

(test-case "a sign that Shift makes is the key that it is on"
  (parameterize ([current-unshifted-key #\8])
    (check-equal? (first (pressed->chords #\* (list 'shift 'meta))) (key-chord "Mod+Shift+8")))
  (ask! 'count-two)
  (hear! mod 'shift #\8)
  (check-true (says #rx"now does .Bulleted List"))
  (choose! "Cancel"))

(test-case "Stop works while the window waits for keys"
  (for ([keys (list (list mod #\.) '(escape))])
    (ask! 'count-two)
    (define done (run-command-evt 'wait-long (make-context (current-workspace) #:view note)))
    (sync waiting)
    (apply hear! keys)
    (check-not-false (sync/timeout 15 done) (format "~s" keys)))
  (until "it to close" (lambda () (not (keys-asking-window)))))

(test-case "a command can have no key"
  (ask! 'count-one)
  (choose! "No Keys")
  (check-equal? (keys 'count-one) "")
  (check-equal? (counted ones (press-in-note! mod 'alt #\7)) 0)
  (run! #f 'usual-shortcuts)
  (until "its key" (lambda () (equal? (keys 'count-one) (shown "Mod+Alt+7")))))

(test-case "a key for one kind of document is taken there alone"
  (give-keys! 'bold (list (key-chord "Mod+Alt+7")))
  (turns)
  (check-equal? (keys 'bold) (shown "Mod+Alt+7"))
  (check-equal? (keys 'count-one) (shown "Mod+Alt+7") "it has it in other documents")
  (check-equal? (counted ones (press-in-note! mod 'alt #\7)) 0)
  (check-equal? (text-in note) "**words**")
  (usual-keys! 'bold)
  (turns)
  (check-equal? (setting-now 'keys.own) '()))

(test-case "the panel lists every command with its keys, those that cannot be changed too, and a double click asks for others"
  (run-from-window! note 'show-panel 'shortcuts)
  (until "the rows" (lambda () (pair? (find-all shell #:name #rx"^Accept All Changes"))))
  (check-equal? (panel-title (panel-named 'shortcuts)) "Keyboard Shortcuts")
  (check-false (findf (lambda (c) (eq? (named-command-name c) 'take-turn)) (shortcut-rows)))
  (check-not-false (findf (lambda (c) (and (equal? (named-command-title c) "Save") (equal? (named-command-where c) "Cannot be changed"))) (shortcut-rows)))
  (check-equal? (named-command-where (row 'bold)) "Notes")
  (check-regexp-match #rx"[.]docx files.*Docling|Docling.*[.]docx files|[.]docx files" (named-command-where (row 'wordprocessor-bold)))
  (click! (first (find-all shell #:name #rx"^Accept All Changes")) #:clicks 2)
  (until "the window" keys-asking-window)
  (check-true (says #rx"Accept All Changes"))
  (press! (keys-asking-window) 'escape))
