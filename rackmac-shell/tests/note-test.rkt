#lang racket/base
;; A note in the window, without one on the screen, used from the keyboard and by its buttons (rackmac #973): Find and Replace, the
;; formatted and the source view, the Format commands, and the text when the part that shows it fails.
(require "isolated.rkt" "support.rkt" rackunit racket/list racket/string
         (only-in "../../rally/rally/main.rkt" set-clipboard-text! window-content)
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-set->list decoration-set? decoration-to
                  selection-main selection-single sel-range-from sel-range-to text-view?)
         (only-in "../../rally/rally/element.rkt" element-descendants element-root-of property)
         (only-in "../../rally/rally/test.rkt" click! find find-all press! root-focused window-run-frame!)
         (prefix-in kit: (only-in "../../rally/rally/test.rkt" type!))
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-text)
         "../date-words.rkt" "../files.rkt" "../settings.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(turns)
(define mod (if (eq? (system-type) 'macosx) 'meta 'control))
(define (press . keys) (press! shell (if (null? (rest keys)) (first keys) keys)) (turns))
(define (typing s) (kit:type! shell s) (turns))

;; Opens a file with this text, with the keyboard in it.
(define (open! name text)
  (define view (open-file! (put! name text)))
  (until "the text to have the keyboard" (lambda () (text-view? (focused))))
  view)
(define (focused) (root-focused (element-root-of (window-content shell))))
(define (selected view)
  (define range (selection-main (view-state-selection (view-of (current-workspace) view))))
  (list (sel-range-from range) (sel-range-to range)))
(define (select! view from to) (update-view! view #:selection (selection-single from to)) (turns))
(define (says? words) (pair? (find-all shell #:name words)))
(define (field-named name) (find shell #:role 'text-input #:name name))
(define (finding?) (pair? (find-all shell #:role 'text-input #:name "Find")))
(define (press-button name) (click! (find shell #:role 'button #:name name)) (turns))
;; Where the matches are marked in the text that shows, from the sources that the text view was given.
(define (marks view)
  (define shown (findf text-view? (element-descendants (window-content shell))))
  (define text (document-text (document-record-value (view-record (current-workspace) view))))
  (define length (string-length (text-in view)))
  (sort (remove-duplicates
         (for*/list ([source (in-list (let ([given (property shown 'decorations)]) (if (list? given) given (list given))))]
                     #:when (procedure? source)
                     [d (in-list (let ([found (source text 0 length)]) (if (decoration-set? found) (decoration-set->list found) found)))])
           (list (decoration-from d) (decoration-to d))))
        < #:key first))

;; ---- Find -------------------------------------------------------------------------------------------

(test-case "Find opens with the selected words, goes round, and Escape gives the text the keyboard with the match selected"
  (define view (open! "find.txt" "one two one two one"))
  (select! view 0 3)
  (press mod #\f)
  (check-true (finding?))
  (check-equal? (marks view) '((0 3) (8 11) (16 19)))
  (press 'enter)
  (check-equal? (selected view) '(8 11))
  (check-true (says? "2 of 3") "it says which one is selected")
  (press mod #\g)
  (check-equal? (selected view) '(16 19))
  (press-button "Next")
  (check-equal? (selected view) '(0 3) "after the last comes the first")
  (press mod 'shift #\g)
  (check-equal? (selected view) '(16 19) "before the first comes the last")
  (press-button "Previous")
  (check-equal? (selected view) '(8 11))
  (press 'escape)
  (check-false (finding?))
  (check-equal? (marks view) '())
  (check-true (text-view? (focused)))
  (check-equal? (selected view) '(8 11))
  (close-all!))

(test-case "what is typed in Find is looked for at once, with or without its capitals; no match says so and moves nothing"
  (define view (open! "case.txt" "Tea tea TEA"))
  (press mod #\f)
  (typing "tea")
  (check-true (says? "1 of 3"))
  (check-equal? (length (marks view)) 3)
  (click! (find shell #:role 'checkbox #:name "Match case"))
  (turns)
  (check-equal? (marks view) '((4 7)))
  (define before (selected view))
  (press! (field-named "Find") 'end)
  (typing "pot")
  (check-true (says? "No match"))
  (check-equal? (selected view) before)
  (press 'escape)
  (close-all!))

;; Up to Rally 0.17 the whole program ended here, without an error that a test could catch.
(test-case "a line of 40,000 letters pasted into Find is looked for, and can be deleted again (#1000)"
  (define long (make-string 40000 #\w))
  (define view (open! "long.txt" (string-append "tea " long " tea")))
  (press mod #\f)
  (set-clipboard-text! long)
  (press mod #\v)
  (window-run-frame! shell)
  (check-equal? (marks view) '((4 40004)))
  (check-true (says? "1 of 1"))
  (press mod #\a)
  (typing "tea")
  (window-run-frame! shell)
  (check-true (says? "2 of 2"))
  (press 'escape)
  (close-all!))

(test-case "Replace changes one match and goes to the next; Replace All is one step of Undo"
  (define view (open! "replace.txt" "cat cat cat cat"))
  (press mod #\f)
  (typing "cat")
  (kit:type! (field-named "Replace with") "dog")
  (press-button "Replace")
  (check-equal? (text-in view) "dog cat cat cat")
  (check-equal? (selected view) '(4 7))
  (press-button "Replace All")
  (check-equal? (text-in view) "dog dog dog dog")
  (check-true (says? "3 replaced"))
  (check-equal? (run! view 'undo) 'done)
  (check-equal? (text-in view) "dog cat cat cat")
  (press 'escape)
  (close-all!))

(test-case "a word with accents is found, also between hidden marks; one that marks run through is looked for as it is written"
  (define view (open! "accents.md" "Caf\u00E9 and **caf\u00E9**, caf**\u00E9**"))
  (press mod #\f)
  (typing "caf\u00E9")
  (check-equal? (marks view) '((0 4) (11 15)))
  (press 'escape)
  (close-all!))

;; ---- the two views of a note ------------------------------------------------------------------------

(define (source? view) (and (memq 'markdown-source (view-state-modes (view-of (current-workspace) view))) #t))
(define words "First\n\nSecond line\n")
(test-case "formatted and source hold the same text, with the caret at the same place"
  (define view (open! "views.md" "# Title\n\n**bold** words\n"))
  (define text (text-in view))
  (select! view 12 12)
  (for ([on? '(#t #f)])
    (check-equal? (run! view 'show-markdown-source) 'done)
    (turns)
    (check-equal? (source? view) on?)
    (check-equal? (text-in view) text)
    (check-equal? (selected view) '(12 12))
    (check-false (unsaved? view)))
  (close-all!))

(test-case "every command of the Format menu changes the note and is undone in one step, in both views"
  (define expected
    '((bold "**First**\n\nSecond line\n") (italic "*First*\n\nSecond line\n") (strikethrough "~~First~~\n\nSecond line\n")
      (inline-code "`First`\n\nSecond line\n") (heading-1 "# First\n\nSecond line\n") (heading-2 "## First\n\nSecond line\n")
      (heading-3 "### First\n\nSecond line\n") (bulleted-list "- First\n\nSecond line\n") (numbered-list "1. First\n\nSecond line\n")
      (checklist "- [ ] First\n\nSecond line\n") (quote-lines "> First\n\nSecond line\n")))
  (for ([in-source? '(#f #t)])
    (define view (open! "format.md" words))
    (when in-source? (run! view 'show-markdown-source))
    (for ([e expected])
      (select! view 0 5)
      (check-equal? (run! view (first e)) 'done)
      (check-equal? (text-in view) (second e) (format "~a" (first e)))
      (check-equal? (run! view 'undo) 'done)
      (check-equal? (text-in view) words (format "~a undone" (first e))))
    (close-all!)))

(test-case "the commands that change what is there already, and their Undo"
  (for ([e `((body-text "## One\n" "One\n" 4) (mark-done "- [ ] One\n" ,(format "- [x] One done ~a\n" (today)) 7) (indent-item "- One\n- Two\n" "- One\n  - Two\n" 9)
             (outdent-item "- One\n  - Two\n" "- One\n- Two\n" 12))])
    (define-values (command before after place) (apply values e))
    (define view (open! "change.md" before))
    (select! view place place)
    (check-equal? (run! view command) 'done)
    (check-equal? (text-in view) after (format "~a" command))
    (check-equal? (run! view 'undo) 'done)
    (check-equal? (text-in view) before)
    (close-all!)))

(test-case "Return goes on with a list, and ends it on an empty line"
  (define view (open! "list.md" "- One"))
  (select! view 5 5)
  (press 'enter)
  (check-equal? (text-in view) "- One\n- ")
  (typing "Two")
  (check-equal? (text-in view) "- One\n- Two")
  (press 'enter)
  (press 'enter)
  (check-equal? (string-trim (text-in view)) "- One\n- Two")
  (typing "After")
  (check-regexp-match #rx"\n+After$" (text-in view))
  (close-all!))

;; ---- the editor as a part ---------------------------------------------------------------------------

(test-case "an editor that fails goes, and Rackmac's own shows the text with the selection and the place in it as they were"
  (define view (open! "long.txt" (string-append* (for/list ([i 2000]) (format "line ~a\n" i)))))
  (define text (text-in view))
  (define (scroll) (view-state-scroll (view-of (current-workspace) view)))
  (update-view! view #:selection (selection-single 800 804))
  (until "the text to scroll there" (lambda () (positive? (or (scroll) 0))))
  (define place (scroll))
  (define p
    (load-approved!
     (part-folder 'falling-editor '((provides (service editor)) (needs (view elements) (documents read) (documents change)))
                  '(require rackmac/elements) '(provide start)
                  '(define (start grants) (provide-service! 'editor (lambda (p) (error "it falls")))))))
  (set-setting! 'services.editor 'falling-editor)
  (turns)
  (for ([name '("second.txt" "third.txt" "fourth.txt")]) (void (open-file! (put! name "other"))) (turns))   ; it is asked for each
  (void (open-file! (file "long.txt")))
  (until "it to be set aside"
         (lambda () (for/or ([r (in-list (recent-reports 50))]) (regexp-match? #rx"set aside until the next start" (report-message r)))))
  (until "the text to show" (lambda () (findf text-view? (element-descendants (window-content shell)))))
  (turns)
  (check-equal? (text-in view) text)
  (check-equal? (selected view) '(800 804))
  (check-equal? (scroll) place)
  (reset-settings! '(services.editor))
  (end-part! p)
  (close-all!))

(test-case "a kind of text that a part makes, with a value it works out from the text while one types"
  (define p
    (load-approved!
     (part-folder 'counted '((needs (documents read))) '(require rackmac/documents rackmac/text rackmac/shell) '(provide start)
                  '(define (start grants)
                     (register! 'document-kind 'counted (make-text-kind 'counted #:doc "Counted lines." #:files '("*.counted") #:examples '("one\ntwo\n")))
                     (register! 'derived 'lines (derived (lambda (value) (rope-line-count (document-text value))) 10) #:scope (in-kind 'counted))))))
  (define view (open! "a.counted" "one\ntwo"))
  (define (record) (view-record (current-workspace) view))
  (define (lines) (hash-ref (document-record-derived (record)) 'lines #f))
  (check-eq? (document-record-kind (record)) 'counted)
  (until "the lines to be counted" (lambda () (eqv? (lines) 2)))
  (press 'enter)
  (until "them to be counted again" (lambda () (eqv? (lines) 3)))
  (check-equal? (run! view 'undo) 'done)
  (check-equal? (text-in view) "one\ntwo")
  (close-all!)
  (end-part! p))
