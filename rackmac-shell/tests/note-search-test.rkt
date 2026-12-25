#lang racket/base
;; Search in all notes (rackmac #898), what links to a note, and renaming one with the links to it (#767).
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/path racket/string
         (only-in "../../rally/rally/editor.rkt" sel-range-from sel-range-to selection-main)
         "../../rackmac-kernel/main.rkt" (except-in "../entries.rkt" panel) "../files.rkt" "../folders.rkt" "../note-links.rkt" "../note-search.rkt" "../panel.rkt" "../workspace.rkt")

(define here (build-path folder "Notes" "a.md"))
(define (renamed text name) (for/list ([l (in-list (links-in text here))]) (let ([e (renamed-link text l name)]) (string-append (substring text 0 (first e)) (third e) (substring text (second e))))))
(define (leads text) (map (lambda (l) (path->string (file-name-from-path (note-link-path l)))) (links-in text here)))

(test-case "the links of a note that lead to files"
  (check-equal? (leads "[[Plan]] [x](Plan.md#a) [y](https://a.b) <https://a.b> [z](#here) ![p](p.png)") '("Plan.md" "Plan.md"))
  (check-equal? (leads "[a][b]\n\n[b]: <My%20Plan.md>\n") '("My Plan.md"))
  (check-equal? (leads "> [b]: Plan.md\n") '("Plan.md"))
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

(define (rename! name) 
  (define row (let find ([rows (rows 'folders)]) (for/or ([r (in-list rows)]) (if (equal? (panel-item-cells r) '("Plan.md")) r (find (panel-item-children r))))))
  (run! #f 'rename-note #:subject (chosen-subject (list (presented (panel-item-value row) (address 'workspace '(folders)) 0 #f))) '#:subject name))

(test-case "renaming asks about the links to the note; Cancel renames nothing"
  (answering "Cancel" (rename! "Budget") (until "the question" (lambda () (pair? asked))))
  (check-true (file-exists? (note "Plan.md")))
  (check-regexp-match #rx"\\[\\[Plan\\]\\]" (file->string (note "Jo.md"))))

(test-case "renaming changes the links: those in closed notes in their files, those in an open one as a step of Undo"
  (define jo (open-file! (note "Jo.md")))
  (answering "Change Links" (rename! "Budget 2027")
             (until "the new name" (lambda () (and (file-exists? (note "Budget 2027.md")) (regexp-match? #rx"Budget" (file->string (note "Old" "Far.md")))))))
  (check-equal? (file->string (note "Old" "Far.md")) "From [far](../Budget%202027.md), no money.\n")
  (check-equal? (file->string (note "Budget 2027.md")) "# Plan\n\nThe budget is 200.\n\nSee [[Budget 2027#Plan]].\n")
  (check-equal? (file->string (note "Other.md")) "[[Plans]] and `[[Plan]]`\n")
  (void (until "the open one" (lambda () (regexp-match? #rx"\\[\\[Budget 2027\\]\\] and \\[again\\]\\(Budget%202027.md#plan\\)" (text-in jo)))))
  (check-true (unsaved? jo))
  (check-equal? (run! jo 'undo) 'done)
  (check-regexp-match #rx"\\[\\[Plan\\]\\]" (text-in jo))
  (close-all!))
