#lang scribble/manual
@(require scribble/example (for-label (except-in racket/base) racket/contract/base rackmac-markdown/outline))
@(define ev (make-base-eval))
@(ev '(require rackmac-markdown/outline))

@title{Tasks and outlines in notes: the grammar as a library}
@author["marctjones"]

What a task line, the fields of a heading and the workflow of a note mean is in two modules, which read text and nothing else: no setting, no file and
no clock. The grammar itself, with its reasons, is in @tt{docs/OUTLINE-FORMAT.md}. These modules are for the code of Rackmac and its tools. A part cannot require them.

@table-of-contents[]

@section[#:tag "workflow"]{Workflows}
@declare-exporting[rackmac-markdown/outline rackmac-markdown/workflow]

@tt{rackmac-markdown/workflow.rkt}. A note names the words that its tasks go through, in four groups; @tt{outline.rkt} gives these names too.

@defstruct*[workflow ([open (listof string?)] [in-progress (listof string?)] [done (listof string?)] [cancelled (listof string?)]) #:transparent]{
The words of each group. @tt{open} and @tt{done} have at least one.}
@defthing[kind/c contract?]{@racket['open], @racket['in-progress], @racket['done] or @racket['cancelled].}
@defthing[builtin-workflow workflow?]{That of a note which names none.}
@defproc[(parse-workflow [s string?]) (or/c workflow? #f)]{The workflow that front matter writes, or @racket[#f] when it does not read as one.}
@defproc[(workflow->string [w workflow?]) string?]{The same, written.}
@defproc[(workflow-keywords [w workflow?]) (listof string?)]{All its words, in order.}
@defproc[(workflow-group [w workflow?] [kind kind/c]) (listof string?)]{The words of one group.}
@defproc[(workflow-kind [w workflow?] [word string?]) (or/c kind/c #f)]{The group that a word is in.}
@defproc[(workflow-first [w workflow?] [kind kind/c]) (or/c string? #f)]{The word that a change to this kind writes.}
@defproc[(note-workflow [fields (listof (cons/c string? any/c))]) workflow?]{The workflow of a note with these fields in its front matter.}

@examples[#:eval ev #:label #f
(workflow->string builtin-workflow)
(define w (parse-workflow "TODO WAITING | DOING | DONE FILED | CANCELLED"))
(workflow-open w)
(workflow-keywords w)
(workflow-group w 'done)
(workflow-kind w "WAITING")
(workflow-first w 'cancelled)
(parse-workflow "todo | done")
(equal? (note-workflow '()) builtin-workflow)
(kind/c 'done)]

@section[#:tag "lines"]{A line}
@declare-exporting[rackmac-markdown/outline]

@defproc[(parse-item-line [s string?] [#:workflow w workflow? builtin-workflow]) item-line?]{
Reads one line of a note. Every line reads: one that is no heading and no list item is all title.}
@defproc[(item-line->string [l item-line?]) string?]{The line written. One that was only read gives back the same characters.}
@defstruct*[item-line ([prefix string?] [form (or/c 'heading 'checkbox 'bullet #f)] [level (or/c exact-positive-integer? #f)] [box (or/c kind/c #f)]
                       [keyword (or/c string? #f)] [keyword-gap string?] [title string?] [fields (listof field?)] [braces (or/c braces? #f)] [trailing string?]) #:transparent]{
The pieces of a line, in the order they stand in it.}
@defproc[(item-line-task? [l item-line?]) boolean?]{Whether it is a task: it has a checkbox, or is a heading with a word of the workflow.}
@defproc[(item-line-kind [l item-line?] [w workflow?]) (or/c kind/c #f)]{How far the task is. For a checkbox its box decides.}
@defproc[(item-line-mismatch? [l item-line?] [w workflow?]) boolean?]{Whether a checkbox and the word after it say two different things.}
@defproc[(item-line-title-text [l item-line?]) string?]{The title without the blanks round it.}
@defproc[(item-line-brace-ref [l item-line?] [key string?]) (or/c string? #f)]{A value in the braces at the end of the line.}
@defproc[(mid-line-fields [l item-line?]) (listof (cons/c exact-nonnegative-integer? string?))]{
Words in the title that would be fields at the end of the line, each with where it begins.}

@examples[#:eval ev #:label #f
(define line (parse-item-line "- [ ] Send the lease due 2027-03-01 @Jane #office {case=\"12 b\"}"))
(item-line-form line)
(item-line-title-text line)
(item-line-task? line)
(item-line-kind line builtin-workflow)
(item-line-brace-ref line "case")
(item-line->string line)
(item-line-mismatch? (parse-item-line "- [x] TODO Call") builtin-workflow)
(mid-line-fields (parse-item-line "- [ ] Rent due 2027-03-01 for May"))]

@section[#:tag "fields"]{Fields}
@declare-exporting[rackmac-markdown/outline]

@defthing[field-name/c contract?]{@racket['due], @racket['start], @racket['on], @racket['at], @racket['done], @racket['created], @racket['warn], @racket['every],
@racket['estimate], @racket['after], @racket['person], @racket['tag], @racket['priority] or @racket['id].}
@defthing[field-words (listof string?)]{The words that begin a field.}
@defthing[priorities (listof symbol?)]{What a priority can be, the highest first. In a note each has a @tt{!} before it: @tt{!high}.}
@defstruct*[field ([name field-name/c] [value any/c] [lead string?] [raw string?]) #:transparent]{
One field. @tt{raw} is its text in the line, and @tt{lead} the blanks before it.}
@defstruct*[repeat ([n exact-positive-integer?] [unit symbol?] [from-done? boolean?] [until (or/c date/c #f)]) #:transparent]{The value of @tt{every}.}
@defstruct*[duration ([parts (listof (cons/c exact-nonnegative-integer? symbol?))]) #:transparent]{The value of @tt{estimate} and @tt{warn}.}
@defstruct*[task-ref ([kind (or/c 'id 'link)] [target string?]) #:transparent]{What @tt{after} names: another task by its @tt{^id}, or a link.}
@defstruct*[braces ([lead string?] [raw string?] [pairs (listof pair?)]) #:transparent]{What stands in braces at the end of the line.}
@defproc[(item-line-field [l item-line?] [name field-name/c]) (or/c field? #f)]{The first field of that name.}
@defproc[(item-line-field-value [l item-line?] [name field-name/c]) any/c]{Its value, or @racket[#f].}
@defproc[(item-line-fields-named [l item-line?] [name field-name/c]) (listof field?)]{All of them, such as the tags.}
@defproc[(field->text [name field-name/c] [value any/c]) string?]{A field as it is written.}
@defproc[(set-item-field [l item-line?] [name field-name/c] [value any/c]) item-line?]{The line with that value. Only the text of the field changes; one that was not there comes last.}
@defproc[(add-item-field [l item-line?] [name field-name/c] [value any/c]) item-line?]{The line with one more, such as a second tag.}
@defproc[(remove-item-field [l item-line?] [name field-name/c]) item-line?]{The line without any of that name.}
@defproc[(set-item-box [l item-line?] [kind kind/c]) item-line?]{The line with its box changed.}
@defproc[(set-item-keyword [l item-line?] [word (or/c string? #f)]) item-line?]{The line with another word of the workflow, or with none.}

@examples[#:eval ev #:label #f
(item-line-field-value line 'due)
(field-raw (item-line-field line 'person))
(map field-value (item-line-fields-named line 'tag))
(item-line->string (set-item-field line 'due "2027-04-01"))
(item-line->string (add-item-field line 'tag "law"))
(item-line->string (remove-item-field line 'person))
(item-line->string (set-item-box line 'in-progress))
(item-line->string (set-item-keyword (parse-item-line "## TODO Move") "DOING"))
(define again (item-line-field-value (parse-item-line "- [ ] Pay every 2 weeks") 'every))
again
(list (repeat-n again) (repeat-unit again) (repeat-from-done? again) (repeat-until again))
(field->text 'every again)
(define after (item-line-field-value (parse-item-line "- [ ] File after ^lease") 'after))
(list (task-ref-kind after) (task-ref-target after))
(braces-pairs (item-line-braces line))
(and (field-name/c 'due) (member "due" field-words) #t)
priorities
(item-line->string (set-item-field line 'priority 'high))]

@section[#:tag "dates"]{Dates, repeats and durations}
@declare-exporting[rackmac-markdown/outline]

@defthing[date/c contract?]{A string such as @racket["2027-03-01"] that names a real day.}
@defproc[(parse-date [s string?]) (or/c (list/c exact-integer? exact-integer? exact-integer?) #f)]{Year, month and day.}
@defproc[(date-add-days [d date/c] [n exact-integer?]) date/c]{So many days on.}
@defproc[(date-add-months [d date/c] [n exact-integer?]) date/c]{So many months on. The last day of a month stays the last day.}
@defproc[(date-weekday [d date/c]) (integer-in 0 6)]{The day of the week, from Sunday, which is 0.}
@defproc[(date-diff [a date/c] [b date/c]) exact-integer?]{How many days it is from @tt{a} to @tt{b}.}
@defproc[(next-repeat-date [r repeat?] [base date/c] [today date/c]) (or/c date/c #f)]{
The next date of a task that repeats, whose date is @tt{base} and which is done @tt{today}: the first after today. @racket[#f] when the repeat has ended.}
@defproc[(duration-minutes [d duration?]) exact-nonnegative-integer?]{Working time: a day has 8 hours and a week 5 days.}
@defproc[(duration-days [d duration?]) exact-nonnegative-integer?]{Days of the calendar.}

@examples[#:eval ev #:label #f
(parse-date "2027-02-30")
(date/c "2027-02-28")
(date-add-days "2027-02-28" 1)
(date-add-months "2027-01-31" 1)
(date-weekday "2027-03-01")
(date-diff "2027-03-01" "2027-04-01")
(next-repeat-date again "2027-03-01" "2027-03-20")
(define estimate (item-line-field-value (parse-item-line "- [ ] Draft estimate 1d") 'estimate))
(duration-minutes estimate)
(duration-days (duration '((2 . week))))]

@section[#:tag "notes"]{A whole note}
@declare-exporting[rackmac-markdown/outline]

@defstruct*[outline-item ([line exact-positive-integer?] [pos exact-nonnegative-integer?] [item item-line?] [workflow workflow?] [tags (listof string?)]
                          [people list?] [sections (listof string?)]) #:transparent]{
A heading or a list item: its line, from 1, where that begins in the text, and what it takes from the headings above it.}
@defproc[(outline-items [text string?]) (listof outline-item?)]{All headings and list items. What Markdown takes for code is none.}
@defproc[(outline-tasks [text string?]) (listof outline-item?)]{Those that are tasks.}
@defproc[(transition-item-line [l item-line?] [w workflow?] [kind kind/c] [today date/c]) (values item-line? boolean?)]{
The line with its task moved to that kind. A repeating task that is done goes to its next date and stays open, and then the second value is true.}
@defproc[(change-task-state [text string?] [line exact-positive-integer?] [kind kind/c] [today date/c]) (or/c task-change? #f)]{
The same for a line of a note, with the workflow that applies there. @racket[#f] when no task begins on that line.}
@deftogether[(@defproc[(task-change? [v any/c]) boolean?]
              @defproc[(task-change-line [c task-change?]) exact-positive-integer?]
              @defproc[(task-change-old [c task-change?]) string?]
              @defproc[(task-change-new [c task-change?]) string?]
              @defproc[(task-change-kind [c task-change?]) kind/c]
              @defproc[(task-change-keyword [c task-change?]) (or/c string? #f)]
              @defproc[(task-change-title [c task-change?]) string?]
              @defproc[(task-change-id [c task-change?]) (or/c string? #f)]
              @defproc[(task-change-repeated? [c task-change?]) boolean?])]{
What was done: the line and its text before and after, the task's kind, word, title and @tt{^id} now, and whether it went to its next date.}

@examples[#:eval ev #:label #f
(define note "# Flat #home\n\n- [ ] Pay the rent due 2027-03-01 every month ^rent\n- milk\n")
(for/list ([i (outline-items note)]) (list (outline-item-line i) (item-line-title-text (outline-item-item i)) (outline-item-sections i)))
(map outline-item-tags (outline-tasks note))
(define paid (change-task-state note 3 'done "2027-03-02"))
(task-change-new paid)
(list (task-change-line paid) (task-change-title paid) (task-change-id paid) (task-change-kind paid) (task-change-keyword paid) (task-change-repeated? paid))
(string-length (task-change-old paid))
(task-change? (change-task-state note 4 'done "2027-03-02"))
(define-values (moved repeated?) (transition-item-line line builtin-workflow 'done "2027-03-02"))
(item-line->string moved)]
