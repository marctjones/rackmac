#lang racket/base
;; Search in all notes (rackmac #898), what links to a note, and renaming one with the links to it (#767).
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/path racket/string
         (only-in "../../rally/rally/editor.rkt" sel-range-from sel-range-to selection-cursor selection-main)
         (only-in "../../rally/rally/test.rkt" current-choice-answer)
         "../../rackmac-kernel/main.rkt" (except-in "../entries.rkt" panel) "../files.rkt" "../folders.rkt" "../note-changes.rkt" "../note-links.rkt" "../note-search.rkt" "../panel.rkt" "../workspace.rkt")

(define here (build-path folder "Notes" "a.md"))
(define (renamed text name) (for/list ([l (in-list (links-in text here))]) (let ([e (renamed-link text l name)]) (string-append (substring text 0 (first e)) (third e) (substring text (second e))))))
(define (leads text) (map (lambda (l) (path->string (file-name-from-path (note-link-path l)))) (filter note-link-path (links-in text here))))

(test-case "the links of a note that lead to files"
  (check-equal? (leads "[[Plan]] [x](Plan.md#a) [y](https://a.b) <https://a.b> [z](#here) ![p](p.png)") '("Plan.md" "Plan.md" "p.png"))
  (check-equal? (leads "[a][b]\n\n[b]: <My%20Plan.md>\n") '("My Plan.md"))
  (check-equal? (leads "> [b]: Plan.md\n") '("Plan.md"))
  (check-equal? (map note-link-heading (links-in "[[#Here now]] [x](#here-now) [[Plan#a]]" #f)) '("Here now" "here-now"))
  (check-equal? (leads "`[[Plan]]`\n\n    [x](Plan.md)\n") '()))

(test-case "a link with another name keeps everything else"
  (check-equal? (renamed "see [[Plan]]." "New one.md") '("see [[New one]]."))
  (check-equal? (renamed "[[Plan#Costs|the costs]]" "New.md") '("[[New#Costs|the costs]]"))
  (check-equal? (renamed "[[Plan.md]]" "New.md") '("[[New.md]]"))
  (check-equal? (renamed "[x](sub/Plan.md#a%20b \"t\")" "New one.md") '("[x](sub/New%20one.md#a%20b \"t\")"))
  (check-equal? (renamed "[[Old/Far]] [[../Up#A|b]]" "Near.md") '("[[Old/Near]] [[../Up#A|b]]" "[[Old/Far]] [[../Near#A|b]]"))
  (check-equal? (renamed "[[My old/Far]]" "C#.md") '("[C#](My%20old/C%23.md)"))
  (check-equal? (renamed "[x](<My Plan.md>)" "N.md") '("[x](<N.md>)"))
  (check-equal? (renamed "[x][y]\n\n[y]: Plan.md 'T'\n" "New.md") '("[x][y]\n\n[y]: New.md 'T'\n"))
  (check-equal? (renamed "[[Plan#Costs now]]" "C# notes.md") '("[C# notes](C%23%20notes.md#costs-now)")))

(define (made text e) (string-append (substring text 0 (first e)) (third e) (substring text (second e))))
(test-case "a link to another heading"
  (define (to text words) (for/list ([l (in-list (links-in text here))]) (made text (link-to-heading text l words))))
  (check-equal? (to "[[Plan#Costs|c]]" "All costs") '("[[Plan#All costs|c]]"))
  (check-equal? (to "[[#Costs]]" "A [b]") '("[[#a-b]]"))
  (check-equal? (to "[x](Plan.md#costs 't')" "All costs") '("[x](Plan.md#all-costs 't')"))
  (check-equal? (to "[x](<My Plan.md#costs>)" "All costs") '("[x](<My Plan.md#all-costs>)")))

(test-case "the names a note had are in its front matter, and nothing else there changes"
  (define (renamed-from old new text) (define e (alias-edit text old new)) (and e (made text e)))
  (check-equal? (renamed-from "Plan" "New" "Hi\n") "---\naliases:\n  - Plan\n---\nHi\n")
  (check-equal? (renamed-from "B" "C" "---\r\ntitle: x\r\naliases: [A]\r\ndue: 1\r\n---\r\n") "---\r\ntitle: x\r\naliases:\r\n  - A\r\n  - B\r\ndue: 1\r\n---\r\n")
  (check-equal? (aliases-in "---\naliases:\n  - \"a: b, c\"\n---\n") '("a: b, c"))
  (check-equal? (aliases-in (renamed-from "a: b, c" "x" "")) '("a: b, c"))
  (check-equal? (renamed-from "C" "A" "---\naliases: [A]\n---\n") "---\naliases:\n  - C\n---\n" "back to an old name")
  (check-false (renamed-from "B" "C" "---\naliases: {a: 1}\n---\n") "what cannot be read is left"))

(define (under . steps) (apply build-path folder "Notes" steps))
(test-case "which note a link means"
  (define index (make-note-index (list (list (under "Deep" "In" "Plan.md")) (list (under "Old" "Plan.md")) (list (under "Zed.md") "Was") (list (under "Old" "Far.md") "Then"))))
  (define (means text) (map (lambda (l) (let ([p (link-note index l)]) (and p (path->string (find-relative-path (under) p))))) (links-in text here)))
  (check-equal? (means "[[Zed]] [x](Zed.md) [[Was]] [x](Was.md) [[Old/Then]]") '("Zed.md" "Zed.md" "Zed.md" "Zed.md" "Old/Far.md"))
  (check-equal? (means "[[plan]] [[Then]]") '("Old/Plan.md" "Old/Far.md") "in any folder, the shortest path first")
  (check-equal? (means "[x](Plan.md) [[Gone]] [[In/Plan]]") '(#f #f #f) "but only for a name alone"))

(test-case "the links when a note goes to another folder"
  (define (moved own text old new . others)
    (define files (list* own old others))
    (define (index ps) (make-note-index (map list (remove-duplicates ps))))
    (for/fold ([text text]) ([e (in-list (reverse (sort (link-edits (index files) (index (map (lambda (p) (if (equal? p old) new p)) files)) text own (links-in text own) old new) < #:key first)))])
      (made text e)))
  (define-values (plan to) (values (under "Plan.md") (under "Old stuff" "Plan.md")))
  (check-equal? (moved here "[[Plan]] [x](Plan.md#a 't') [y]\n\n[y]: <Plan.md>\n" plan to) "[[Plan]] [x](Old%20stuff/Plan.md#a 't') [y]\n\n[y]: Old%20stuff/Plan.md\n")
  (check-equal? (moved here "[[Plan#H|w]]" plan to (under "Two" "Plan.md")) "[[Plan#H|w]]" "the shortest is still the one")
  (check-equal? (moved here "[[Plan#H|w]]" plan to (under "A" "Plan.md")) "[[Old stuff/Plan#H|w]]" "another would be meant")
  (check-equal? (moved plan "![p](pic/a b.png) ![p](pic/a%20b.png) [[a]] [[Plan]] [[Ghost]] [b](a.md) [c](https://x.y/z)" plan to here)
                "![p](pic/a b.png) ![p](../pic/a%20b.png) [[a]] [[Plan]] [[Ghost]] [b](../a.md) [c](https://x.y/z)"))

(test-case "where words are: all of them, in any capitals, and not as a pattern"
  (check-equal? (places-of "Red and red" '("RED")) '((0 . 3) (8 . 11)))
  (check-equal? (places-of "red" '("red" "blue")) '())
  (check-equal? (places-of "red" '("red" "blue") "Blue") '((0 . 3)))
  (check-equal? (places-of "axb" '("a.b")) '()))

;; ---- in Rackmac -------------------------------------------------------------------------------------------

(start-shell!)
(define notes (build-path folder "Notes"))
(define (note . steps) (apply build-path notes steps))
(define (write! path words) (make-parent-directory* path) (call-with-output-file path #:exists 'truncate (lambda (out) (void (write-string words out)))))
(write! (note "Plan.md") "# Plan\n\nThe budget is 200.\n\nSee [[Plan#Plan]].\n")
(write! (note "Jo.md") "Talked about the Budget.\nThe plan: [[Plan]] and [again](Plan.md#plan).\n")
(write! (note "Old" "Far.md") "From [far](../Plan.md), no money.\n")
(write! (note "Other.md") "[[Plans]] and `[[Plan]]`\n")
(define (rows name [view (active-view (current-workspace))]) ((panel-content (panel-named name)) (make-context (current-workspace) #:source 'menu #:view view)))
(define (words rows) (append-map (lambda (r) (append (panel-item-cells r) (words (panel-item-children r)))) rows))
(define (search! typed) (check-equal? (run! (active-view (current-workspace)) 'search-notes typed) 'done))
(define (found? . wanted) (let ([w (words (rows 'note-search))]) (and (andmap (lambda (x) (member x w)) wanted) w)))

(test-case "with no folder of notes the search says so"
  (check-exn #rx"no folder of notes" (lambda () (run! #f 'search-notes "x"))))
(void (choosing notes (run! #f 'add-notes-folder)))

(test-case "a search lists the notes that have all words, each with its lines, and shows its panel"
  (search! "budget")
  (define w (until "the notes" (lambda () (found? "2 notes have budget"))))
  (check-equal? w '("2 notes have budget" "Jo" "Talked about the Budget." "Plan" "The budget is 200."))
  (check-true (panel-in-front? (shown-layout (current-workspace)) 'note-search))
  (search! "\"budget is\" 200")
  (check-equal? (until "one" (lambda () (found? "1 note has budget is + 200"))) '("1 note has budget is + 200" "Plan" "The budget is 200."))
  (search! "nowhere")
  (void (until "none" (lambda () (found? "No note has nowhere")))))

(test-case "a line that was found opens its note with the words chosen"
  (search! "money")
  (void (until "it" (lambda () (found? "1 note has money"))))
  (define line (first (panel-item-children (second (rows 'note-search)))))
  (check-equal? (run! #f 'open-note-place #:subject (chosen-subject (list (presented (panel-item-value line) (address 'workspace '(note-search)) 0 #f)))) 'done)
  (define view (until "the note" (lambda () (view-of-file (note "Old" "Far.md")))))
  (turns)
  (define range (selection-main (view-state-selection (view-of (current-workspace) view))))
  (check-equal? (substring (text-in view) (sel-range-from range) (sel-range-to range)) "money")
  (close-all!))

(test-case "what is typed and not saved is found, and what changed on the disk"
  (define view (open-file! (note "Other.md")))
  (type! view "Zebra ")
  (write! (note "Jo.md") "Talked about a zebra, for long.\nThe plan: [[Plan]] and [again](Plan.md#plan).\n")
  (search! "zebra")
  (void (until "both" (lambda () (found? "2 notes have zebra" "Jo" "Other"))))
  (close-all!))

(test-case "the notes that link to the one in front"
  (define view (open-file! (note "Plan.md")))
  (define w (until "the links" (lambda () (let ([w (words (rows 'links-here view))]) (and (pair? w) w)))))
  (check-equal? w '("Jo" "The plan: [[Plan]] and [again](Plan.md#plan)." "Far" "From [far](../Plan.md), no money."))
  (close-all!))

(define (file-row name) (let find ([rows (rows 'folders)]) (for/or ([r (in-list rows)]) (if (equal? (panel-item-cells r) (list name)) r (find (panel-item-children r))))))
(define (rename! old name)
  (until "its row" (lambda () (file-row old)))
  (run! #f 'rename-note #:subject (chosen-subject (list (presented (panel-item-value (file-row old)) (address 'workspace '(folders)) 0 #f))) '#:subject name))
(define (now . steps) (file->string (apply note steps)))
(define (there? . steps) (file-exists? (apply note steps)))
(define plan "# Plan\n\nThe budget is 200.\n\nSee [[Plan#Plan]].\n")
(define jo (now "Jo.md"))
(define far (now "Old" "Far.md"))
(define (undo!) (answering "Undo Rename" (check-equal? (run! #f 'undo-rename) 'done) (turns)))

(define (at! view words)
  (define at (caar (regexp-match-positions (regexp-quote words) (text-in view))))
  (update-view! view #:selection (selection-cursor at))
  (turns))

(test-case "renaming asks about the links to the note; Cancel renames nothing"
  (answering "Cancel" (rename! "Plan.md" "Budget") (until "the question" (lambda () (pair? asked))))
  (check-true (there? "Plan.md"))
  (check-equal? (now "Jo.md") jo))

(define new-far "From [far](../Budget%202027.md), no money.\n")
(define new-jo "Talked about a zebra, for long.\nThe plan: [[Budget 2027]] and [again](Budget%202027.md#plan).\n")
(define (rename-plan! answer) (answering answer (rename! "Plan.md" "Budget 2027") (until "the new name" (lambda () (there? "Budget 2027.md")))))

(test-case "renaming changes the links, the note keeps its old name, and what is open and saved is saved again"
  (define view (open-file! (note "Jo.md")))
  (rename-plan! "Change Links")
  (check-equal? (now "Old" "Far.md") new-far)
  (check-equal? (kept-rename) '("Plan" . "Budget 2027") "for the next run too")
  (check-equal? (now "Budget 2027.md") "---\naliases:\n  - Plan\n---\n# Plan\n\nThe budget is 200.\n\nSee [[Budget 2027#Plan]].\n")
  (check-equal? (now "Other.md") "[[Plans]] and `[[Plan]]`\n")
  (check-equal? (text-in view) new-jo)
  (void (until "it to be saved" (lambda () (equal? (now "Jo.md") new-jo)))))

(test-case "Undo Rename gives all of them what they had, open or not"
  (undo!)
  (void (until "the old name" (lambda () (and (there? "Plan.md") (not (there? "Budget 2027.md")) (equal? (now "Jo.md") jo)))))
  (check-equal? (now "Plan.md") plan)
  (check-equal? (now "Old" "Far.md") far)
  (check-equal? (run! #f 'undo-rename) 'not-applicable)
  (close-all!))

(test-case "Undo Rename leaves a note that was changed since, and says so"
  (rename-plan! "Change Links")
  (write! (note "Old" "Far.md") "Mine now\n")
  (undo!)
  (check-equal? (now "Old" "Far.md") "Mine now\n")
  (check-equal? (now "Jo.md") jo)
  (check-true (there? "Plan.md"))
  (check-true (ormap (lambda (m) (regexp-match? #rx"Far.md.* was not changed: it was changed since" m)) (messages))))

(test-case "a note that another program changed while the question stood is not written over"
  (write! (note "Old" "Far.md") far)
  (parameterize ([current-choice-answer (lambda (_message buttons) (write! (note "Old" "Far.md") "Newer [far](../Plan.md)\n") (index-of buttons "Change Links"))])
    (rename! "Plan.md" "Budget 2027")
    (until "the new name" (lambda () (there? "Budget 2027.md")))
    (turns))
  (check-equal? (now "Old" "Far.md") "Newer [far](../Plan.md)\n")
  (check-true (ormap (lambda (m) (regexp-match? #rx"Far.md.* was not changed: it was changed meanwhile" m)) (messages)))
  (check-equal? (now "Jo.md") new-jo)
  (undo!))

(test-case "a link that was left opens the note by the name it had, and it is listed as one that links to it"
  (rename-plan! "Leave Links")
  (check-equal? (now "Jo.md") jo)
  (define view (open-file! (note "Jo.md")))
  (at! view "[[Plan")
  (check-equal? (run! view 'open-link) 'done)
  (define its-view (until "the note" (lambda () (view-of-file (note "Budget 2027.md")))))
  (void (until "the links" (lambda () (member "Jo" (words (rows 'links-here its-view))))))
  (undo!)
  (close-all!))

(test-case "a note that starts with a link to itself gets its old name above it"
  (write! (note "Self.md") "[[Self]]")
  (run! #f (quote refresh-notes))
  (rename! "Self.md" "Me")
  (until "the text" (lambda () (and (there? "Me.md") (equal? (now "Me.md") "---\naliases:\n  - Self\n---\n[[Me]]"))))
  (undo!)
  (check-equal? (now "Self.md") "[[Self]]"))

(test-case "[[#Heading]] leads to the heading of the note itself"
  (define words "[[#Other]] and [[#Other|x]]\n\n# First\n\n# Other\n")
  (define view (open-file! (put! "own.md" words)))
  (define (caret) (sel-range-from (selection-main (view-state-selection (view-of (current-workspace) view)))))
  (until "its look" (lambda () (hash-ref (document-record-derived (view-record (current-workspace) view)) 'markdown-look #f)))
  (for ([at '("Other]]" "x]]")])
    (at! view at)
    (check-equal? (run! view 'open-link) 'done)
    (void (until "the heading" (lambda () (= (caret) (caar (regexp-match-positions #rx"# Other\n" words)))))))
  (close-all!))

(test-case "renaming a heading changes the links to it, in the note in one step of Undo with it, and in others"
  (write! (note "Plan.md") "# Plan\n\n## TODO *What* it costs\n\n[a](#what-it-costs) [[#What it costs]] [b](Plan.md#other)\n\n## Other\n")
  (write! (note "Jo.md") "[[Plan#What it costs|x]] [y](Plan.md#what-it-costs) [z](Plan.md)\n")
  (define view (open-file! (note "Plan.md")))
  (at! view "it costs")
  (answering "Change Links" (check-equal? (run! view 'rename-heading "The *price*") 'done)
             (until "the other note" (lambda () (regexp-match? #rx"price" (now "Jo.md")))))
  (check-equal? (now "Jo.md") "[[Plan#The price|x]] [y](Plan.md#the-price) [z](Plan.md)\n")
  (define new "# Plan\n\n## TODO The *price*\n\n[a](#the-price) [[#The price]] [b](Plan.md#other)\n\n## Other\n")
  (check-equal? (text-in view) new)
  (void (until "it to be saved" (lambda () (equal? (now "Plan.md") new))))
  (undo!)
  (check-equal? (now "Jo.md") "[[Plan#What it costs|x]] [y](Plan.md#what-it-costs) [z](Plan.md)\n")
  (check-regexp-match #rx"TODO [*]What[*] it costs" (text-in view)))

(test-case "a heading that nobody links to is renamed without a question, as typing would"
  (define view (view-of-file (note "Plan.md")))
  (until "it to be saved" (lambda () (not (unsaved? view))))
  (at! view "Other\n")
  (answering "Change Links" (run! view 'rename-heading "Last") (until "it" (lambda () (regexp-match? #rx"## Last" (text-in view)))))
  (check-equal? asked '())
  (check-regexp-match #rx"\\[b\\]\\(Plan.md#last\\)" (text-in view))
  (check-true (unsaved? view))
  (check-equal? (run! view 'undo) 'done)
  (check-regexp-match #rx"## Other" (text-in view))
  (at! view "it costs")
  (check-exn #rx"another heading" (lambda () (run! view 'rename-heading "Other")))
  (check-exn #rx"needs words" (lambda () (run! view 'rename-heading "  ")))
  (close-all!))

(test-case "moving a note keeps the links in it and to it right, and Undo Rename moves it back"
  (define-values (plan jo) (values "[jo](Jo.md) ![p](p.png) [[Far]]\n" "[[Plan]] [x](Plan.md)\n"))
  (write! (note "Plan.md") plan)
  (write! (note "Jo.md") jo)
  (write! (note "p.png") "x")
  (run! #f 'refresh-notes)
  (define (move! where)
    (until "its row" (lambda () (file-row "Plan.md")))
    (run! #f 'move-note #:subject (chosen-subject (list (presented (panel-item-value (file-row "Plan.md")) (address 'workspace '(folders)) 0 #f))) '#:subject (panel-item-value (file-row where))))
  (define view (open-file! (note "Plan.md")))
  (answering "Change Links" (move! "Old") (until "it to be there" (lambda () (and (there? "Old" "Plan.md") (regexp-match? #rx"Old" (now "Jo.md"))))))
  (check-false (there? "Plan.md"))
  (check-equal? (now "Jo.md") "[[Plan]] [x](Old/Plan.md)\n")
  (void (until "it to be saved" (lambda () (equal? (now "Old" "Plan.md") "[jo](../Jo.md) ![p](../p.png) [[Far]]\n"))))
  (check-equal? view (view-of-file (note "Old" "Plan.md")))
  (undo!)
  (check-equal? asked '("Move \u201CPlan.md\u201D back to \u201CNotes\u201D?"))
  (void (until "it to be back" (lambda () (and (there? "Plan.md") (equal? (now "Plan.md") plan)))))
  (check-equal? (now "Jo.md") jo)
  (close-all!))

(test-case "the links that lead nowhere, and only those"
  (write! (note "Other.md") "[[Nobody]] [a](gone.pdf) ![b](p.png)\n![c](q.png) [[Far]] [d](https://x.y/z) [e](#no)\n")
  (check-equal? (run! #f 'find-lost-links) 'done)
  (define w (until "them" (lambda () (found? "Other" "[[Nobody]] [a](gone.pdf) ![b](p.png)" "![c](q.png) [[Far]] [d](https://x.y/z) [e](#no)"))))
  (check-regexp-match #rx"^[0-9]+ links lead nowhere, in" (first w))
  (check-false (member "Jo" w)))

(test-case "after [[ the notes in other folders are offered too"
  (define view (open-file! (put! "Notes/Jo.md" "[[Fa")))
  (define offer (entry-value (findf (lambda (e) (eq? (entry-key e) 'markdown)) (registry-entries 'text-completions))))
  (check-equal? (cdr (offer view "[[Fa")) '(("Far" . "Far]]")))
  (close-all!))

(test-case "words are replaced in all notes, open or not, once they were listed and the person said so, and Undo puts them back"
  (write! (note "One.md") "Acme here. acme there, and Acme.\r\nEnd\n")
  (write! (note "Two.md") "By Acme\n")
  (write! (note "Three.md") "Acme too\n")
  (run! #f 'refresh-notes)
  (until "them in the folder" (lambda () (andmap file-row '("One.md" "Two.md" "Three.md"))))
  (define texts (lambda () (map now '("One.md" "Two.md" "Three.md"))))
  (define before (texts))
  (define view (open-file! (note "Two.md")))
  (type! view "Typed. ")
  (check-equal? (run! view 'replace-in-all-notes "Acme" "Zenith [1]") 'done)
  (until "the places" (lambda () (found? "Replace 4 places in 3 notes\u2026" "Typed. By Acme")))
  (check-equal? (texts) before "nothing is written yet")
  (define (go! answer)
    (define offer (panel-item-value (first (rows 'note-search))))
    (answering answer (check-equal? (run! #f 'replace-what-was-found #:subject (chosen-subject (list (presented offer (address 'workspace '(note-search)) 0 #f)))) 'done) (turns)))
  (go! "Cancel")
  (check-equal? (texts) before)
  (write! (note "Three.md") "Acme, changed since\n")
  (go! "Replace")
  (until "the words" (lambda () (equal? (now "One.md") "Zenith [1] here. acme there, and Zenith [1].\r\nEnd\n")))
  (check-equal? (text-in view) "Typed. By Zenith [1]\n")
  (check-true (unsaved? view) "it had something unsaved, so it is not saved")
  (check-equal? (now "Three.md") "Acme, changed since\n")
  (check-true (ormap (lambda (m) (regexp-match? #rx"was replaced in 2 notes" m)) (messages)))
  (answering "Undo Replace" (check-equal? (run! #f 'undo-rename) 'done) (turns))
  (until "the words of before" (lambda () (equal? (now "One.md") (first before))))
  (check-equal? (text-in view) "Typed. By Acme\n")
  (close-all!))
