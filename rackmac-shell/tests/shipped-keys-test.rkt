#lang racket/base
;; The keys Rackmac ships (#906, #632, #779). They are written with Mod, which is Ctrl on Windows and Linux, so the same
;; checks are read as each of those systems has them. The names of the keys do not change with the system this runs on.
(require "isolated.rkt" "support.rkt" rackunit racket/list racket/string
         (only-in "../../rally/rally/main.rkt" shortcut->string)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../keys.rkt" "../palette.rkt" "../registry-changes.rkt" "../shortcuts.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(turns)
(define note (open-file! (put! "a.md" "words")))
(turns)
(define table (bindings (chain-at (current-workspace) note)))

(define (letter? k) (and (string? k) (= (string-length k) 1) (char-alphabetic? (string-ref k 0))))
(define (mods c) (key-chord-modifiers c))
(define (command-of chord)
  (define found (hash-ref table (list (key-chord chord)) #f))
  (and found (invocation-template-command found)))
(define (shown chord os) (shortcut->string (chord->shortcut (key-chord chord)) #:os os))
(define (row-named title) (findf (lambda (c) (equal? (named-command-title c) title)) (shortcut-rows)))

(test-case "Rackmac ships no keys in a row"
  (check-equal? (filter (lambda (e) (eq? (owner-from (entry-owner e)) 'shipped)) (registry-entries 'key-sequence)) '())
  (for ([(keys bound) (in-hash table)])
    (check-equal? (length keys) 1 (format "~a is a row of keys" (map key-chord->string keys)))))

(test-case "a letter key has Mod with it, and Ctrl with Alt is left for AltGr"
  (for ([(keys bound) (in-hash table)])
    (define c (car keys))
    (when (letter? (key-chord-key c))
      (check-not-false (or (member "Mod" (mods c)) (and (equal? (mods c) '("Ctrl")) (string=? (key-chord-key c) "Tab")))
                       (key-chord->string c))
      (check-false (and (member "Ctrl" (mods c)) (member "Alt" (mods c)) (not (member "Mod" (mods c))))
                   (format "~a is AltGr on many layouts" (key-chord->string c))))))

(test-case "the same keys are Ctrl on Windows and Linux, and Command on the Mac"
  (for ([(keys bound) (in-hash table)] #:when (member "Mod" (mods (car keys))))
    (define c (car keys))
    (check-regexp-match #rx"^Ctrl[+]" (shown (key-chord->string c) 'windows) (key-chord->string c))
    (check-regexp-match #rx"^Ctrl[+]" (shown (key-chord->string c) 'unix) (key-chord->string c))
    (check-regexp-match #rx"⌘" (shown (key-chord->string c) 'macosx) (key-chord->string c)))
  (check-equal? (shown "Ctrl+Tab" 'windows) "Ctrl+Tab")
  (check-equal? (shown "Ctrl+Tab" 'macosx) "⌃⇥"))

(test-case "Undo, Find, Save and Search All Notes keep the keys Office and the Mac share"
  (check-equal? (command-of "Mod+Z") 'undo)
  (check-equal? (command-of "Mod+Shift+Z") 'redo)
  (check-equal? (command-of "Mod+F") 'find-in-text)
  (check-equal? (command-of "Mod+G") 'find-next)
  (check-equal? (command-of "Mod+Shift+G") 'find-previous)
  (check-equal? (command-of "Mod+Shift+F") 'search-notes)
  (check-equal? (command-of "Mod+Shift+O") 'quick-open)
  (check-equal? (command-of "Mod+Alt+S") 'show-library)
  (check-equal? (command-of "Mod+B") 'bold)
  (check-equal? (command-of "Mod+Shift+P") 'find-command)
  ;; Open, New and Close are the window's own, and cannot be changed. Save is a command (#1049).
  (check-equal? (command-of "Mod+S") 'save)
  (check-equal? (named-command-keys (row-named "Save")) (shortcut->string '(meta #\s)))
  (check-equal? (named-command-keys (row-named "Save As…")) (shortcut->string '(meta shift #\s)))
  (check-equal? (named-command-keys (row-named "Open…")) (shortcut->string '(meta #\o)))
  (check-equal? (named-command-keys (row-named "New")) (shortcut->string '(meta #\n)))
  (check-equal? (named-command-keys (row-named "New Markdown Note")) (shortcut->string '(meta shift #\n)))
  (check-equal? (named-command-keys (row-named "Close Tab")) (shortcut->string '(meta #\w))))

(test-case "no shipped key is one the Mac or Windows keeps"
  (define mac '("⌘H" "⌥⌘H" "⌘M" "⌘Tab" "⌘Space" "⌃Space" "⌥⌘Escape" "⌃⌘Q" "⇧⌘3" "⇧⌘4" "⇧⌘5"))
  (define windows '("Alt+Tab" "Ctrl+Escape" "Ctrl+Alt+Delete" "Alt+Space" "Alt+Escape"))
  (for ([(keys bound) (in-hash table)])
    (define name (key-chord->string (car keys)))
    (check-false (member (shown name 'macosx) mac) name)
    (check-false (member (shown name 'windows) windows) name)))
