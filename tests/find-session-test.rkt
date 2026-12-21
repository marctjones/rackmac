#lang racket/base
;; The find bar's state and actions (ext/find/find-session.rkt, through find-bar.rkt's commands'
;; procedures), with no window: next, previous and wrap, the options, the count, Replace and Replace
;; All, In selection, and highlight-all (#109). The window is a bars-window (window-bars.rkt); the bar
;; on Rally, with keys and clicks: tests/rally-app-find-test.rkt.
(require "isolated-home.rkt")   ; first: before any ../rackmac module reads a setting
(require rackunit racket/class racket/string racket/list
         "../rackmac/ext/base/commands.rkt" "../rackmac/editor.rkt" "../rackmac/hook.rkt"
         "../rackmac/window-bars.rkt"
         "../rackmac/ext/find/find-bar.rkt" "../rackmac/ext/find/find-session.rkt"
         "../rackmac/ext/find/find-highlight.rkt"
         (only-in "../rally/signal.rkt" signal-ref)
         (only-in "../rackmac/buffer-caret.rkt" text-model-document))

(set-current-bars-window! (make-bars-window))

;; The text a test edits and reads: the tab's engine document.
(define (ed b) (text-model-document b))
(define (doc text [pos 0])
  (define b (new-buffer! "w"))
  (set-current-buffer! b)
  (send (ed b) insert text)
  (send (ed b) set-position pos)
  b)
(define (fs) (find-bar-session (main-find-bar)))
(define (count-text) (signal-ref (find-session-count (fs))))

;; ---- find and replace ------------------------------------------------------------

(define (sel b) (cons (send (ed b) get-start-position) (send (ed b) get-end-position)))

(test-case "find: next, wrap around, previous"
  (define b (doc "cat dog cat dog"))
  (set-find-options! "dog")
  (check-true (find! 'forward))
  (check-equal? (sel b) '(4 . 7))
  (find! 'forward)
  (check-equal? (sel b) '(12 . 15))
  (find! 'forward)
  (check-equal? (sel b) '(4 . 7) "wraps to the first match")
  (find! 'backward)
  (check-equal? (sel b) '(12 . 15) "backward wraps to the last"))

(test-case "find: match case"
  (define b (doc "Dog dog"))
  (set-find-options! "dog" #:match-case? #t)
  (find! 'forward)
  (check-equal? (sel b) '(4 . 7))
  (set-find-options! "dog")
  (send (ed b) set-position 0)
  (find! 'forward #:from-start? #t)
  (check-equal? (sel b) '(0 . 3) "case-insensitive by default"))

(test-case "find: not found leaves the selection alone"
  (define b (doc "abc" 1))
  (set-find-options! "zzz")
  (check-false (find! 'forward))
  (check-equal? (sel b) '(1 . 1)))

(test-case "replace all: counts, one undo step, replacement containing the query"
  (define b (doc "a-a-a"))
  (set-find-options! "a" #:replace "aa")
  (replace-all!)
  (check-equal? (buffer-string b) "aa-aa-aa" "no infinite loop when the replacement contains the query")
  (send (ed b) undo)
  (check-equal? (buffer-string b) "a-a-a" "one undo step"))

(test-case "replace current: only when the selection is a match"
  (define b (doc "one two one"))
  (set-find-options! "one" #:replace "1")
  (send (ed b) set-position 4 7)                  ; "two" selected: not a match, just moves to the next
  (replace-current!)
  (check-equal? (buffer-string b) "one two one")
  (replace-current!)                         ; now "one" at 8 is selected: replaced
  (check-equal? (buffer-string b) "one two 1"))

;; ---- find row: count, Advanced, whole word, regex, in-selection, Esc (the old UI design §7.4 (git history)) --


(test-case "find bar: typing updates the count live, colored, never 'K of N' until a step"
  (doc "cat dog cat")
  (set-find-options! "")                     ; clears query and every option from earlier tests
  (find-session-set-query! (fs) "cat")   ; as typing in the field reports it
  (check-equal? (count-text) "2 matches"))

(test-case "find bar: No matches, and an empty query shows nothing"
  (doc "abc")
  (set-find-options! "zzz")
  (check-equal? (count-text) "No matches")
  (set-find-options! "")
  (check-equal? (count-text) ""))

(test-case "find bar: stepping shows 'K of N', wrapping back to 1"
  (doc (string-join (make-list 12 "x") " "))  ; 12 single-character matches
  (set-find-options! "x")
  (for ([_ 3]) (find! 'forward))
  (check-equal? (count-text) "3 of 12")
  (for ([_ 9]) (find! 'forward))              ; now at the 12th (last) match
  (check-equal? (count-text) "12 of 12")
  (find! 'forward)
  (check-equal? (count-text) "Wrapped · 1 of 12"))

(test-case "find bar: Whole word narrows the results"
  (doc "cat catalog cat")
  (set-find-options! "cat")
  (check-equal? (count-text) "3 matches")
  (find-session-set-option! (fs) 'word? #t)
  (check-equal? (count-text) "2 matches"))

(test-case "find bar: Advanced discloses and hides the regex/in-selection row"
  (check-false (signal-ref (find-session-advanced-shown? (fs))))
  (find-session-toggle-advanced! (fs))
  (check-true (signal-ref (find-session-advanced-shown? (fs))))
  (find-session-toggle-advanced! (fs))
  (check-false (signal-ref (find-session-advanced-shown? (fs)))))

(test-case "find bar: an invalid regular expression is reported, not thrown"
  (doc "abc")
  (set-find-options! "(unclosed" #:regex? #t)
  (check-equal? (count-text) "Invalid pattern"))

(test-case "find bar: regex replace-all with a \\1 \\2 group reference, one undo step"
  (define b (doc "John Smith, Jane Doe"))
  (set-find-options! "(\\w+) (\\w+)" #:replace "\\2 \\1" #:regex? #t)
  (replace-all!)
  (check-equal? (buffer-string b) "Smith John, Doe Jane")
  (send (ed b) undo)
  (check-equal? (buffer-string b) "John Smith, Jane Doe"))

(test-case "find bar: In selection restricts matches to the selection at open time"
  (define b (doc "cat cat cat cat"))
  (send (ed b) set-position 4 7)                  ; the second "cat" only
  (show-find-bar!)
  (set-find-options! "cat" #:in-selection? #t)
  (check-equal? (count-text) "1 match")
  (hide-find-bar!))

(test-case "find bar: hiding it gives the editor the keyboard back"
  (doc "hello")
  (show-find-bar!)
  (check-true (bar-shown? 'find))
  (define refocused #f)
  (define (spy) (set! refocused #t))
  (add-hook! 'focus-editor spy)
  (hide-find-bar!)
  (remove-hook! 'focus-editor spy)
  (check-true refocused)
  (check-false (bar-shown? 'find)))

(test-case "find bar: In selection survives Replace All shrinking the buffer past the old bounds"
  (define b (doc "aaa"))
  (send (ed b) set-position 0 3)                  ; the whole (and only) buffer is selected
  (show-find-bar!)
  (set-find-options! "a" #:replace "" #:in-selection? #t)
  (replace-all!)                             ; used to crash: substring past the now-empty buffer
  (check-equal? (buffer-string b) "")
  (check-equal? (count-text) "No matches")
  (hide-find-bar!))

;; ---- find bar: highlight all matches (#109) ----------------------------------------------

(test-case "find bar: every match is highlighted, not just the one being stepped to"
  (define b (doc "cat dog cat dog cat"))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (find-highlight-ranges (ed b)) '((0 . 3) (8 . 11) (16 . 19))
                "all three, before any Next/Previous")
  (find! 'forward)
  (check-equal? (find-highlight-ranges (ed b)) '((0 . 3) (8 . 11) (16 . 19))
                "stepping narrows the selection, not the highlight set")
  (hide-find-bar!))

(test-case "find bar: an empty query clears the highlights"
  (define b (doc "cat cat"))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (find-highlight-ranges (ed b)) '((0 . 3) (4 . 7)))
  (set-find-options! "")
  (check-equal? (find-highlight-ranges (ed b)) '() "no query, nothing to highlight")
  (hide-find-bar!))

(test-case "find bar: No matches clears the highlights too"
  (define b (doc "cat cat"))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (find-highlight-ranges (ed b)) '((0 . 3) (4 . 7)))
  (set-find-options! "zzz")
  (check-equal? (find-highlight-ranges (ed b)) '())
  (hide-find-bar!))

(test-case "find bar: closing it (Esc, or hide-find-bar!) clears the highlights"
  (define b (doc "cat cat"))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (find-highlight-ranges (ed b)) '((0 . 3) (4 . 7)))
  (hide-find-bar!)
  (check-equal? (find-highlight-ranges (ed b)) '() "closed: nothing stays painted"))

(test-case "find bar: switching to another document drops the previous one's highlights"
  (define a (doc "cat cat"))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (find-highlight-ranges (ed a)) '((0 . 3) (4 . 7)))
  (define b (doc "cat"))                       ; a new current buffer; the bar itself never saw this
  (set-find-options! "cat")                    ; the bar's next recompute now targets b
  (check-equal? (find-highlight-ranges (ed a)) '() "a's stale wash is dropped, not left painted forever")
  (check-equal? (find-highlight-ranges (ed b)) '((0 . 3)))
  (hide-find-bar!))

(test-case "find bar: editing the document while it's open refreshes the highlights and count"
  (define b (doc "cat cat"))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (count-text) "2 matches")
  (send (ed b) insert " cat" (string-length (buffer-string b)))   ; "cat cat" -> "cat cat cat", not through the bar
  (check-equal? (find-highlight-ranges (ed b)) '((0 . 3) (4 . 7) (8 . 11)) "ranges recomputed, not shifted")
  (check-equal? (count-text) "3 matches")
  (hide-find-bar!))

