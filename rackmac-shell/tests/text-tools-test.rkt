#lang racket/base
;; The part text-tools: case, order, width and ends of the selected lines (rackmac #901).
(require "isolated.rkt" "support.rkt" rackunit racket/list racket/string
         (only-in "../../rally/rally/editor.rkt" selection-main selection-single sel-range-from sel-range-to)
         "../../rackmac-kernel/main.rkt" "../../rackmac-kernel/part/documents.rkt" (only-in "../../rackmac-docx/tests/build.rkt" docx-bytes) (only-in "../../rackmac-kernel/part/text.rkt" document-properties property-set-in text-change)
         "../files.rkt" "../workspace.rkt" (only-in "../window.rkt"))

(start-shell!)
(define count 0)
(define view #f)
;; What a text becomes when a command runs with this selected: a string, or two positions. The document stays as `view`.
(define (after command text selected #:in [ending "txt"] . arguments)
  (set! count (add1 count))
  (set! view (open-file! (put! (format "t~a.~a" count ending) text)))
  (apply again command selected arguments))
(define (again command selected . arguments)
  (define text (text-in view))
  (define at (if (string? selected)
                 (let ([at (caar (regexp-match-positions (regexp-quote selected) text))]) (list at (+ at (string-length selected))))
                 selected))
  (update-view! view #:selection (selection-single (first at) (second at)))
  (apply run! view command (call-service 'documents 'hand (document-record-ref (view-record (current-workspace) view)) '(read commit-one)) arguments)
  (text-in view))
(define (selected-now)
  (define at (selection-main (view-state-selection (view-of (current-workspace) view))))
  (substring (text-in view) (sel-range-from at) (sel-range-to at)))
;; Which of the commands can be chosen here.
(define (offered)
  (define ctx (make-context (current-workspace) #:view view))
  (for/list ([name (in-list '(change-case sort-lines))] #:when ((command-applies (entry-value (resolve 'command name (context-scope ctx)))) ctx)) name))
(define (changed?) (unsaved? view))
(define (lines . l) (string-join l "\n"))

(test-case "the case of the selected words, or of the word at the caret"
  (check-equal? (after 'change-case "one two three" "two" "UPPERCASE") "one TWO three")
  (check-equal? (selected-now) "TWO")
  (check-equal? (again 'change-case '(1 1) "UPPERCASE") "ONE TWO three")
  (run! view 'undo)
  (check-equal? (text-in view) "one TWO three" "one step")
  (check-equal? (after 'change-case "WHAT'S up at o\u2019brien" '(0 20) "Title Case") "What's Up At O\u2019brien")
  (check-equal? (after 'change-case "IT IS. is IT? yes\nno" '(0 20) "Sentence case") "It is. Is it? Yes\nNo")
  (check-equal? (after 'change-case "die straße hier" "straße" "UPPERCASE") "die STRASSE hier")
  (check-equal? (selected-now) "STRASSE")
  (check-equal? (after 'change-case "same" "same" "lowercase") "same")
  (check-false (changed?)))

(test-case "in a letter each letter keeps its look, and it is one step of Undo (#1012)"
  (set! view (open-file! (put! "case.docx" (docx-bytes "<w:p><w:r><w:t xml:space=\"preserve\">the of</w:t></w:r><w:r><w:rPr><w:b/></w:rPr><w:t>fice</w:t></w:r><w:r><w:t xml:space=\"preserve\"> is</w:t></w:r></w:p>"))))
  (define (bold) (for/list ([r (in-list (property-set-in (document-properties (document-record-value (view-record (current-workspace) view))) 0 12))] #:when (eq? (third r) 'bold)) (take r 2)))
  (define was (bold))
  (check-equal? was '((6 10)))
  (check-equal? (string-trim (again 'change-case '(0 13) "UPPERCASE")) "THE OFFICE IS")
  (check-equal? (bold) was)
  (check-equal? (string-trim (again 'change-case "OFFICE" "Title Case")) "THE Office IS")
  (check-equal? (bold) was)
  (run! view 'undo)
  (check-equal? (string-trim (text-in view)) "THE OFFICE IS")
  (check-equal? (bold) was))

(test-case "what a change of another part says of the letters that it puts in a letter stays, also while changes are tracked (#1012)"
  (define (document) (document-record-value (view-record (current-workspace) view)))
  (define (said . keys) (for/list ([r (in-list (property-set-in (document-properties (document)) 0 (string-length (text-in view))))] #:when (memq (third r) keys)) (list (substring (text-in view) (first r) (second r)) (third r) (fourth r))))
  (define (commit! edits set remove)
    (define d (call-service 'documents 'hand (document-record-ref (view-record (current-workspace) view)) '(read commit-one)))
    (define now (call-service 'documents 'read d))
    (check-not-false (call-service 'documents 'commit-one d (snapshot-version now) (text-change (snapshot-value now) edits #:set set #:remove remove) (hasheq 'label "Other"))))
  (define body "<w:p><w:r><w:t xml:space=\"preserve\">one two </w:t></w:r><w:r><w:rPr><w:b/></w:rPr><w:t>three</w:t></w:r></w:p>")
  (define (open! name) (set! view (open-file! (put! name (docx-bytes body)))))
  (open! "said.docx")
  ;; two words change places, and one that was bold is not any more; what is said of a word that was there is not about these letters
  (commit! '((0 3 "four\r\nfive") (8 13 "six\u0001 seven")) '((6 10 italic #t) (11 14 underline #t)) '((15 18 bold)))
  (check-equal? (string-trim (text-in view)) "four\nfive two six seven")
  (check-equal? (said 'italic 'underline 'bold) '(("five" italic #t) (" seven" bold #t)))
  (run! view 'undo)
  (check-equal? (said 'bold) '(("three" bold #t)))
  (open! "tracked.docx")
  (run! view 'wordprocessor-track-changes)
  (commit! '((4 7 "2")) '((4 5 italic #t)) '())
  (check-equal? (string-trim (text-in view)) "one two2 three")
  (check-equal? (said 'italic 'bold) '(("2" italic #t) ("three" bold #t))))

(test-case "sorting"
  (check-equal? (after 'sort-lines "x\nPear\napple\nZoe\nend" "Pear\napple\nZoe\n" "A to Z") (lines "x" "apple" "Pear" "Zoe" "end"))
  (check-equal? (again 'sort-lines "apple\nPear\nZoe" "Z to A") (lines "x" "Zoe" "Pear" "apple" "end"))
  (check-equal? (selected-now) "Zoe\nPear\napple")
  (check-equal? (after 'sort-lines "Zug\nEnde\n\u00c9cole\nEbene" '(0 20) "A to Z") "Ebene\n\u00c9cole\nEnde\nZug")
  (check-exn #rx"Select the lines to sort" (lambda () (after 'sort-lines "b\na" '(0 0) "A to Z"))))

(test-case "spaces at the ends of lines, which can be a line break in a note"
  (define text "one  \ntwo \n   \nthree  \n\nend\t")
  (check-equal? (after 'remove-end-spaces text '(0 0)) "one\ntwo\n\nthree\n\nend")
  (check-equal? (after 'remove-end-spaces text '(0 0) #:in "md") "one  \ntwo\n\nthree\n\nend")
  (check-equal? (after 'remove-end-spaces text "two ") "one  \ntwo\n   \nthree  \n\nend\t"))

(test-case "breaking lines at a width"
  (check-equal? (after 'wrap-lines "aaaa bbbb cccc\ndddd eeee\n\nnext one is left" '(3 3) 10) "aaaa bbbb\ncccc dddd\neeee\n\nnext one is left")
  (check-equal? (after 'wrap-lines "aaaa bbbb cccccccccccc d" '(0 24) 10) "aaaa bbbb\ncccccccccccc\nd")
  (define note (lines "---" "title: a long one here" "more: things" "---" "aaaa bbbb cccc" "- item that is long" "```" "code that is long" "and more" "```" "dddd eeee ffff"))
  (check-equal? (after 'wrap-lines note (list 0 (string-length note)) 10 #:in "md")
                (string-replace (string-replace note "bbbb cccc" "bbbb\ncccc") "eeee ffff" "eeee\nffff"))
  (check-exn #rx"10 to 1000 letters" (lambda () (after 'wrap-lines "aa" '(0 0) 3))))

(test-case "lines that are there twice, that have some words, and numbers before them (#897)"
  (check-equal? (after 'remove-duplicate-lines "b\na\n\nb\n\na\nc\nb" '(0 0)) "b\na\n\n\nc")
  (check-equal? (after 'remove-duplicate-lines "a\na\na\n" "a\na\n") "a\na\n" "only what is selected")
  (check-equal? (after 'keep-lines-with "Tea\nwater\ngreen tea\n" '(0 0) "tea") "Tea\ngreen tea\n")
  (run! view 'undo)
  (check-equal? (text-in view) "Tea\nwater\ngreen tea\n" "one step")
  (check-equal? (again 'remove-lines-with '(0 0) "TEA") "water\n")
  (check-equal? (after 'remove-lines-with "a x\nb x" '(0 0) "x") "")
  (check-equal? (after 'remove-lines-with "a\nb x\nc x" '(0 0) "x") "a")
  (check-exn #rx"No line has" (lambda () (after 'keep-lines-with "a\nb" '(0 0) "x")))
  (check-equal? (text-in view) "a\nb")
  (check-equal? (after 'number-lines "one\n\ntwo\nthree" "one\n\ntwo\n" 9) "9. one\n\n10. two\nthree")
  (check-exn #rx"Select the lines" (lambda () (after 'number-lines "a" '(0 0) 1))))

(test-case "swapping"
  (check-equal? (after 'swap-words "one, two three" '(4 4)) "two, one three")
  (check-equal? (after 'swap-words "one two" '(1 1)) "two one")
  (check-equal? (after 'swap-lines "a\nb\nc" '(0 0)) "b\na\nc")
  (check-equal? (after 'swap-lines "a\nb\nc" '(4 4)) "a\nc\nb"))

(test-case "a letter has none of them, since its words and paragraphs have a look of their own"
  (set! view (open-file! (put! "letter.docx" (docx-bytes "<w:p><w:r><w:t>The office</w:t></w:r></w:p>"))))
  (check-equal? (offered) '(change-case))
  (set! view (open-file! (put! "list.md" "b\na")))
  (check-equal? (offered) '(change-case sort-lines)))

(test-case "a part cannot change a document that can only be shown, and what its file has become comes in"
  (set! view (open-file! (put! "m.eml" "Subject: Hello\n\nwords here\n")))
  (define record (view-record (current-workspace) view))
  (define was (text-in view))
  (define (commit! note)
    (call-service 'documents 'commit-one (document-record-ref record) (document-record-version record) (text-change (document-record-value record) '((0 0 "x"))) note))
  (check-false (commit! (hasheq 'label "Change")))
  (check-equal? (text-in view) was)
  (check-not-false (commit! (hasheq 'purpose 'background)))
  (turns)
  (check-equal? (text-in view) (string-append "x" was)))
