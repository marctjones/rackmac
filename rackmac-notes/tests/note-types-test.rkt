#lang racket/base
;; Types of note as data (rackmac #692): what a template says, what it asks for, and the notes that come of it.
(require rackunit rackcheck racket/list racket/string "../note-types.rkt" "../records.rkt" "../view-query.rkt")

(define (with . pairs) (lambda (name) (hash-ref (apply hash pairs) name #f)))
(define usual (lambda (key) (and (member key '("date" "day")) #t)))
(define project
  (string-append "---\ntemplate: true\ntype: Project\ntemplate.folder: Projects\n# mine\nfield.status: [planned, on hold, done]\nfield.owner: text\nfield.due: Day\n"
                 "field.sure:\n  - yes\n  - \"no, never\"\nfield.paid: yes or no\ntags: [work, \"{{client}}\"]\nre: \"{{title}}: {{client}}\"\nmap: {a: 1}\n---\n# {{title}}\n\nFor {{client}} on {{day}}, {{status}}\n"))

(test-case "what a template says is read, and a slip in it is a plain field"
  (define t (read-note-type project "Some File"))
  (check-equal? t (note-type "Project" "Projects" "" (list (note-field "status" '("planned" "on hold" "done")) (note-field "owner" 'text) (note-field "due" 'day)
                                                           (note-field "sure" '("yes" "no, never")) (note-field "paid" 'yes-or-no))))
  (check-equal? (read-note-type "# Just a note\n" "Letter") (note-type "Letter" "" "" '()))
  (check-equal? (note-type-fields (read-note-type "---\nfield.a: whatever\nfield.b:\nfield.c: []\nfield.A: day\n---\n" "x")) (list (note-field "a" 'text) (note-field "b" 'text) (note-field "c" 'text)))
  (check-equal? (field-names-in project) '("status" "owner" "due" "sure" "paid")))

(test-case "it asks for the title, the fields, and what other blanks there are, each once"
  (define t (read-note-type project "x"))
  (check-equal? (map note-field-name (type-questions project t usual)) '("Title" "status" "owner" "due" "sure" "paid" "client"))
  (check-equal? (type-questions "# {{day}}\n" (note-type "Diary" "" "{{day}}" '()) usual) '())
  (check-equal? (map note-field-name (type-questions "x\n" (note-type "L" "Cases/{{court}}" "{{day}} {{Client}}" '()) usual)) '("court" "Client")))

(test-case "the note has its fields where the template says what they are, and nothing that is the template's own"
  (define note (note-from-template project (with "title" "Roe: Lease #12" "client" "A, \"B\"" "day" "2027-01-08" "status" "on hold" "due" "2027-02-01" "sure" "no, never")))
  (check-equal? note
                (string-append "---\ntype: Project\n# mine\nstatus: on hold\nowner:\ndue: 2027-02-01\nsure: no, never\npaid:\ntags: [work, \"A B\"]\nre: \"Roe: Lease #12: A, \\\"B\\\"\"\nmap: {a: 1}\n---\n"
                               "# Roe: Lease #12\n\nFor A, \"B\" on 2027-01-08, on hold\n"))
  (check-equal? (cdr (assoc "re" (note-values note))) "Roe: Lease #12: A, \"B\"")
  (check-equal? (cdr (assoc "tags" (note-values note))) '("work" "A B"))
  (check-equal? (note-not-understood note) '("map")))

(test-case "a blank without an answer stays, front matter that was all the template's goes, and Windows' line ends stay"
  (check-equal? (note-from-template "---\ntemplate: true\n---\n# {{title}} {{x}}\n" (with "title" "T")) "# T {{x}}\n")
  (check-equal? (note-from-template "---\r\ntemplate: true\r\nfield.a: text\r\n---\r\n{{a}}\r\n" (with "a" "1")) "---\r\na: \"1\"\r\n---\r\n1\r\n")
  (check-equal? (note-from-template "no front {{a}}" (with "a" "1")) "no front 1"))

(define client-call (note-type "Client Call" "Calls" "{{day}} {{title}}" (list (note-field "client" 'text) (note-field "billable" 'yes-or-no) (note-field "outcome" '("won" "lost, for now")) (note-field "on" 'today))))
(test-case "what the form makes reads back as the same type"
  (define text (new-type-text client-call '("Summary" "Next Steps")))
  (check-equal? (read-note-type text "x") client-call)
  (check-true (string-suffix? text "---\n# {{title}}\n\n## Summary\n\n\n## Next Steps\n\n\n"))
  (check-regexp-match #rx"\ntemplate: true\n" text))

(test-case "a type that is changed keeps all else that its template has"
  (define t (read-note-type project "x"))
  (define new (change-type-text project (struct-copy note-type t [folder ""] [fields (list (note-field "stage" '("a" "b")))])))
  (check-equal? (map note-field-name (note-type-fields (read-note-type new "x"))) '("stage"))
  (check-equal? (note-type-folder (read-note-type new "x")) "")
  (check-regexp-match #rx"# mine\n" new)
  (check-regexp-match #rx"\nmap: {a: 1}\n---\n# {{title}}" new)
  (check-equal? (read-note-type (change-type-text "# Letter\n" client-call) "x") client-call)
  (check-equal? (change-type-text new (read-note-type new "x")) (change-type-text (change-type-text new (read-note-type new "x")) (read-note-type new "x"))))

(test-case "names that mean something else, or that no line can have, are refused"
  (define (problem . names) (problem-with-type (note-type "T" "" "" (map (lambda (n) (note-field n 'text)) names))))
  (check-false (problem "client" "due date" "\u00C9tat" "x" "e.g"))
  (for ([bad (in-list '("" "title" "Type" "template.x" "field.y" "a: b" "a,b" "#a" "-a" "a{b" "a " "1a" "a\nb"))]) (check-true (string? (problem bad)) bad))
  (check-regexp-match #rx"Two fields" (problem "Client" "client"))
  (check-regexp-match #rx"needs a name" (problem-with-type (note-type " " "" "" '()))))

(test-case "a list of a type asks for its fields also before it has a note"
  (define (record-of text) (note-records (note-read text) #:title "A" #:folder "Calls" #:modified "2027-01-08" #:today "2027-01-08" #:waits (lambda (_) '()) #:source (lambda (_) #f)))
  (define names (for/hash ([n (in-list (field-names-in (new-type-text client-call '())))]) (values n #f)))
  (define (ask . texts) (ask-view (type-list-question client-call) (cons (record 'template names #f #f) (append-map record-of texts)) #:today "2027-01-08" #:me "" #:this "List"))
  (check-equal? (answer-found (ask)) 0)
  (define one (ask (note-from-template (new-type-text client-call '()) (with "title" "A" "client" "Acme" "billable" "yes" "outcome" "won" "on" "2027-01-08")) "---\ntype: Other\n---\n"))
  (check-equal? (answer-found one) 1)
  (check-equal? (map value-words (row-cells (first (group-rows (first (answer-groups one)))))) '("A" "Acme" "yes" "won" "2027-01-08"))
  (check-equal? (type-list-question (note-type "T" "" "" (list (note-field "total" 'number) (note-field "paid by" 'text) (note-field "sum" 'text)))) "notes where type is \"T\"\nshow as table with title, sum"))

(test-case "the word after `is` is not a field that some note has"
  (define (note title . lines) (note-records (note-read (string-append "---\n" (string-join lines "\n") "\n---\n")) #:title title #:folder "" #:modified "2027-01-08" #:today "2027-01-08" #:waits (lambda (_) '()) #:source (lambda (_) #f)))
  (define records (append (note "A" "type: Project") (note "B" "type: Meeting" "project: Meeting") (note "C" "type: x" "project: y")))
  (define (found question) (for*/list ([g (in-list (answer-groups (ask-view question records #:today "2027-01-08" #:me "" #:this #f)))] [r (in-list (group-rows g))]) (hash-ref (record-fields (row-record r)) "title")))
  (check-equal? (found "notes where type is Project") '("A"))
  (check-equal? (found "notes where type is not project") '("B" "C"))
  (check-equal? (found "notes where type = project") '("B")))

(test-case "a value that is put in is the one that is read, and nothing else changes"
  (check-property
   (property ([value (gen:let ([cs (gen:list (gen:one-of (string->list "ab1- #:,[]{}\"'\\|>%@!&*?=~.\u00E9")) #:max-length 12)]) (list->string cs))] [there? gen:boolean])
     (define text (if there? "---\na: 1\nx:\n  - old\n# c\nb: 2\n---\nbody\n" "---\na: 1\n# c\nb: 2\n---\nbody\n"))
     (define its (string-normalize-spaces value))
     (define new (with-note-value text "x" value))
     (check-equal? (cdr (assoc "x" (note-values new))) its)
     (check-equal? (remove (assoc "x" (note-values new)) (note-values new)) '(("a" . "1") ("b" . "2")))
     (check-true (string-suffix? new "---\nbody\n"))
     (check-true (string-contains? new "\n# c\n"))))
  (check-equal? (with-note-value "body\n" "tags" '("a" "b c")) "---\ntags:\n  - a\n  - b c\n---\nbody\n"))
