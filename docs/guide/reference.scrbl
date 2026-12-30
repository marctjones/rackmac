#lang scribble/manual
@(require "example.rkt" "passed-on.rkt" "program.rkt"
          (for-label (except-in rackmac-kernel/part/language #%module-begin require) rackmac-kernel/part/text rackmac-kernel/part/undo
                     rackmac-kernel/part/documents rackmac-kernel/part/data rackmac-elements/views
                     (only-in rackmac-elements/elements element-view element-view? read-picture drag-data request-drag-data)
                     rackmac-shell/entries))
@(define (bold-row . cells) (map (lambda (c) (bold c)) cells))

@title{What a part can use: reference}
@author["marctjones"]

This page has every name that is Rackmac's own in the language of a part and in the libraries a part can require. How to
make a part is in the guide, @tt{docs/guide/parts.scrbl}, and its programs, in @tt{docs/guide/parts}, show most of these names at work.

A @italic{part} begins with @tt{#lang rackmac/part}. Its main file runs when the part is turned on, and a procedure @tt{start} that it defines is called then with the part's grants.
Everything a part registers is taken away when the part is turned off or loaded again.

@table-of-contents[]

@; ------------------------------------------------------------------------------------------------
@section[#:tag "language"]{The language}
@declare-exporting[rackmac-kernel/part/language]

The examples on this page are run each time it is built, as parts like yours. What stands in one is in the part's @tt{start}, whose argument is
@tt{grants}, and an arrow shows the value.

@tt{rackmac/part} has most of what @racketmodname[racket/base] has for values: definitions, loops, numbers, text, lists, vectors,
hashes, boxes, bytes, regular expressions, ports made of strings, channels and semaphores. Those names mean what they mean in Racket.

@bold{What differs from Racket}

@itemlist[
 @item{@tt{require} takes only a library from the table below, or a file of the part's own as a string, such as @tt{"words.rkt"}. It has no
       @tt{only-in} and no @tt{prefix-in}.}
 @item{Macros are made with @tt{define-syntax-rule}. There is no other kind.}
 @item{There is @racket[start-work] and no @tt{thread}.}
 @item{A @tt{struct} takes no properties and no generic interfaces.}
 @item{Files, the network, programs, the environment and the clipboard are reached with the procedures of @secref["outside"], and with nothing else.}]

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (bold-row "Library" "What is in it" "Needs")
       (list @elem{@tt{racket/list}, @tt{racket/math}, @tt{racket/string}} "As in Racket" "nothing")
       (list @tt{racket/match} @elem{As in Racket, without @tt{define-match-expander}} "nothing")
       (list @tt{racket/set} "As in Racket, without sets that have an equality of their own, and without contracts for sets" "nothing")
       (list @secref["text"] "A text with properties, and changes to it" "nothing")
       (list @secref["documents"] "What the service documents gives and takes" "nothing")
       (list @secref["undo"] "Histories, for a part that does undo" "nothing")
       (list @secref["data"] "Files that hold one list of plain data" "nothing")
       (list @secref["views"] "Views described as data, and the keys" "nothing")
       (list @secref["shell"] "What the window's services give and take. The shell is the window; a part’s look and commands run as that part" "the grants the part was given")
       (list @secref["elements"] "Rally's elements and its text editor" @tt{(view elements)}))]

The last four are there only in a program with a window, and so are the libraries for one format each: @tt{rackmac/docx}, @tt{rackmac/docling}, @tt{rackmac/mail}, @tt{rackmac/old-office}, @tt{rackmac/pages} and @tt{rackmac/to-read}, which need nothing, @tt{rackmac/days}, which needs nothing and asks for a day in words or from a calendar, @tt{rackmac/characters}, which needs nothing and gives the character that a name of the HTML standard means, @tt{rackmac/spelling}, the system's spelling checker, which needs @tt{(documents read)}, @tt{rackmac/sheets}, which needs nothing and reads and changes the data of sheets,
and @tt{rackmac/drawings}, which draws charts and pictures of office files, @tt{rackmac/pdf}, @tt{rackmac/pictures} and @tt{rackmac/slides}, which need @tt{(view elements)}, @tt{rackmac/markdown}, which needs @tt{(documents read)}, @tt{rackmac/in-text}, for elements that stand in a text, which needs @tt{(view elements)}, @tt{rackmac/notes}, for the names that a link in a note can lead to, which needs @tt{(notes names)}, and @tt{rackmac/note-questions}, for what a view finds in all notes, and for the texts of all files of the part's own kinds, which needs @tt{(notes tasks)}. @tt{docs/ELEMENTS.md}, section 6, says what is in them.

@defproc[(start-work [work (-> any)]) evt?]{
Runs @tt{work} on a thread of the part's own, which goes on after the procedure that started it has returned. The result is an event that is
ready when the work has ended. Stop ends the work while the command that started it is still running. It is refused when the part has four threads already.}

@example|{
(define sum (box 0))
(define work (start-work (lambda () (set-box! sum (+ 1 2 3)))))
(void (sync work))
(unbox sum)
}|

@defproc*[([(log-info [words string?] [value any/c] ...) void?] [(log-warning [words string?] [value any/c] ...) void?] [(log-error [words string?] [value any/c] ...) void?])]{
Writes a line to the Activity Log, as a note, a warning or an error of the part. With values, @tt{words} is a pattern as for @tt{format}. Racket's own log gets it too, with the part's id as its topic.
They are procedures, not the macros that Racket has under these names. A line ends after 2000 characters, and no more than 50 are written in a second. Write no words of a document: the log is there to be shown to others.}

@example|{
(log-info "~a files read" 3)
(log-warning "The list is old.")
(log-error "~s is not a date." "yesterday")
}|

@; ------------------------------------------------------------------------------------------------
@section[#:tag "grants"]{Grants}
@declare-exporting[rackmac-kernel/part/language]

A @italic{grant} is a value that opens one thing. A part writes what it asks for in @tt{part.rktd}, the person allows it, and @tt{start}
is called with a hash from each request to its grant. A command that needs less is best handed only the grant it uses.

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (bold-row "Request" "What it gives")
       (list @tt{(file "~/Notes/todo.md" read)} @elem{One file, to read; with @tt{read-write} also to write})
       (list @tt{(folder "~/Notes" read)} "A folder and what is in it, in the same two ways")
       (list @tt{(network "example.org" 443)} "Connections to one host and port")
       (list @tt{(program "/usr/bin/pandoc")} "Running one program")
       (list @tt{(environment "LANG")} "Reading one environment variable")
       (list @tt{(clipboard-read)} "Reading the clipboard")
       (list @tt{(open-with-system)} "Opening links and files in other programs")
       (list @tt{(observe-input)} "Being told of the keys that are pressed")
       (list @tt{(notes tasks)} "Saying which tasks, times and sections are in the files of the part's own kinds, in the folders of notes, and reading and changing those files")
       (list @tt{(notes names)} "The names of the notes that a link can lead to, and of the headings in them, and whether a file is beside an open document")
       (list @tt{(documents titles)} "The names of the open documents")
       (list @tt{(documents read)} "The above, and what is in every open document")
       (list @tt{(documents change)} "The above, and changing every open document")
       (list @tt{(call (command name))} @elem{Using a command, a setting or a service of somebody else's, such as @tt{(call (service picker))}})
       (list @tt{(replace (command name))} "Taking the place of an entry of somebody else's")
       (list @tt{(wrap (command name))} "Stepping in before and after one")
       (list @tt{(provide name)} @elem{Providing a service. In the manifest this is written @tt{(provides (service name))}})
       (list @tt{(view elements)} @elem{The libraries @tt{rackmac/elements} and @tt{rackmac/editor}})
       (list @tt{(full)} "Everything, in any language of Racket's"))]

A path is a whole one, or begins with @tt{~/}. Every part has @tt{(view data)} without asking.

@defproc[(grant? [v any/c]) boolean?]{Whether @tt{v} is a grant.}
@defproc[(grant-request [g grant?]) list?]{The request it was given for.}
@defproc[(grant-live? [g grant?]) boolean?]{Whether it still opens anything: no longer once it was taken back or its part has ended.}

@example[#:needs '((folder "~/" read))]|{
(define notes (hash-ref grants '(folder "~/" read)))
(grant? notes)
(grant-request notes)
(grant-live? notes)
}|

@; ------------------------------------------------------------------------------------------------
@section[#:tag "registering"]{Registering}
@declare-exporting[rackmac-kernel/part/language]

@defproc[(register! [kind symbol?] [name any/c] [value any/c] [#:scope scope scope? everywhere] [#:doc doc (or/c #f string?) #f]) void?]{
Adds an entry. It is refused when the value does not fit the kind, when the part lacks what the kind needs, and when somebody else has an entry
with that name and the part was not given @tt{(replace (kind name))}. A key alone is left out then, with a message, and the part goes on. For @tt{text-decorations}, @tt{change-listener} and @tt{change-filter} there is no name to take: every entry applies.}

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (bold-row "Kind" "Name" "Value" "Needs")
       (list @tt{command} "a symbol, the command's own" @racket[make-command] "nothing")
       (list @tt{command-limit} "the name of a command of the part's own" @racket[make-command-limit] "nothing")
       (list @tt{key-binding} @racket[key-chord] @racket[invocation-template] "for a command of somebody else's, the grant to call it")
       (list @tt{key-sequence} @elem{a list of @racket[key-chord]s} @racket[invocation-template] "the same")
       (list @tt{key-preset} "a symbol" @elem{a list of pairs of keys, as strings, and an @racket[invocation-template]: a set of keys that the setting @tt{keys.preset} chooses, such as @tt{emacs}} "that of the commands")
       (list @tt{setting} "a symbol, the setting's own" @racket[make-setting-spec] "nothing")
       (list @tt{mode} "a symbol, the mode's own" @racket[mode-spec] "nothing")
       (list @tt{document-kind} "a symbol, the kind's own" @elem{@racket[make-text-kind] or @racket[make-document-kind]} "nothing")
       (list @tt{text-outline} "a symbol" @elem{a procedure of a document's record that gives a list of @racket[outline-entry]} "nothing")
       (list @tt{outline-place} "a symbol" @elem{for a kind with a @tt{document-view}: a procedure of a document's record and the view's scroll, that gives the position of the heading there, or @tt{#f}} "nothing")
       (list @tt{text-pages} "a symbol" @elem{a procedure of a document's record that gives a @racket[paper-look], to have it shown on pages, or @tt{#f}. It is asked on every key} @tt{(documents read)})
       (list @tt{text-links} "a symbol" @elem{a procedure of a document's record and a position that gives a @racket[document-link] or @tt{#f}} "nothing")
       (list @tt{text-tasks} "the kind of document, the part's own" @elem{a @racket[task-format], which finds the open tasks in a file of the kind, for Today, and says how one is changed} @tt{(notes tasks)})
       (list @tt{text-readers} "the kind of document, the part's own" @elem{a procedure of a file's name and its text, which gives what a panel or a search of the part's own needs of it (@tt{texts-read} in @tt{rackmac/note-questions})} @tt{(notes tasks)})
       (list @tt{text-sections} "the kind of document, the part's own" @elem{a @racket[section-format], which says what a heading has under it and how it reads elsewhere, for Move Heading To} @tt{(notes tasks)})
       (list @tt{text-archives} "the kind of document, the part's own" @elem{an @racket[archive-format], which says what is finished and where it goes, for Archive Heading and Archive All Finished} @tt{(notes tasks)})
       (list @tt{line-break} "a symbol" @elem{a procedure of the document's record and the place where a single line break is typed, that gives a @racket[line-break] to make in its place, or @tt{#f}} @tt{(documents read)})
       (list @tt{kind-words} "the kind of document, the part's own" @elem{a @racket[kind-words]: what the status line, Settings and the File menu say of it} "nothing")
       (list @tt{text-start} "a symbol" @elem{a procedure of a document that gives where the caret is when it has just been opened, for a kind whose first lines are not for typing in} "nothing")
       (list @tt{part-check} "words that say what is checked" @elem{a @racket[part-check] or a @racket[command-check], which @tt{Check This Part} runs} "nothing")
       (list @tt{reason-to-read} "the kind of document" @elem{for a kind whose value is no text: a procedure of the value that gives why the file opens only to be read, as a list of a sentence and whether it can be
             edited all the same, or @tt{#f}} "nothing")
       (list @tt{author-restriction} "the kind of document" @elem{for a kind whose value is no text: a procedure of the value that gives what the file's author restricted, as a list of that in words and
             whether it is to be read only, or @tt{#f}. It is said in a bar, and followed only with the setting @tt{documents.follow-restrictions}} "nothing")
       (list @tt{styled-paste} "a symbol" @elem{the name of the command that puts words into this kind of document with the formatting they had: it is given the document they come from, and from where to where} "nothing")
       (list @tt{text-copies} "a symbol" @elem{a procedure of the document's record and the places from and to, which gives the further forms of what is copied there, such as @tt{copied-as-html} of @tt{rackmac/markdown}, for other programs} @tt{(documents read)})
       (list @tt{text-arrivals} "a symbol" @elem{a procedure of what came (@tt{'text} for words that were pasted, @tt{'files} for a list of @racket[arrived-file]), its value, and the words that are chosen there, that gives the text that goes in their place, or @tt{#f} for what it does not take. Rackmac keeps the files} @tt{(documents change)})
       (list @tt{copy-listener} "a symbol" "a procedure that is told of each text that is copied or cut in Rackmac, but not of what other programs copy" @tt{(clipboard-read)})
       (list @tt{assistant-listener} "a symbol" "a procedure without arguments that is told, soon after, that the conversation with the assistant has changed" @tt{(call (service assistant))})
       (list @tt{formula-function} "a symbol, the function's name in formulas" "a procedure for the formulas under a note's tables and for views: it is given numbers, texts and booleans, and gives one of them" @tt{(documents read)})
       (list @tt{text-completions} "a symbol" @elem{a procedure of the view, the text before the caret or the end of it, the whole text as a rope, and where the caret is, that gives what could be typed there: @tt{#f}, or a pair of where in the text before the caret the typed words start and
             a list of pairs, each what the list shows and what is put in. It runs on a thread of its own} @tt{(documents read)})
       (list @tt{text-source} "the kind of document" @elem{the name of the kind that shows what is written in its files, for Show as Text} "nothing")
       (list @tt{text-instead} "the kind of document" @elem{the name of the kind that opens a file with the same ending when it is text, such as a private key named @tt{.key}} "nothing")
       (list @tt{kind-by-words} "the kind of document" @elem{a list of a pattern of file names, such as @tt{"*.json"}, and a regular expression for bytes: a file of that name that would open as text opens as this kind when it has those words} "nothing")
       (list @tt{panel} "a symbol" @tt{panel} @elem{for a view of elements, @tt{(view elements)}})
       (list @tt{menu} "a symbol" @racket[menu-title] "nothing")
       (list @elem{@racket[menu-item], @racket[toolbar-item]} "a symbol" "the struct of that name" "for a command of somebody else's, the grant to call it")
       (list @racket[status-segment] "a symbol" @racket[status-segment] "the same, for the command that a click runs")
       (list @racket[command-group] "a symbol" @racket[command-group] "the same, for each command in it")
       (list @tt{note-type} "a symbol" @elem{a @racket[note-template]: a type of note that New from Template offers} "nothing")
       (list @racket[settings-item] "the setting's own name" @racket[settings-item] "that the setting is the part's own")
       (list @tt{matcher} "a symbol, the value of the setting picker.matcher" @tt{matcher} "nothing")
       (list @tt{wrap} @elem{a pair, such as @racket[(cons 'command 'save)]} "a procedure that takes a procedure and gives another"
             @elem{@tt{(wrap (command save))}, unless the entry is the part's own})
       (list @tt{derived} "a symbol" @tt{derived} @tt{(documents read)})
       (list @tt{document-view} "a symbol" @elem{a procedure from a @tt{document-pane} to a view: it shows the documents of a kind in place of the text editor} @tt{(documents read)})
       (list @tt{text-beside} "a symbol" @elem{a @racket[beside-view]: it shows something beside the text of a document} @tt{(documents read)})
       (list @tt{paper-slides} "a symbol" @elem{a procedure of a document's record that gives its slides, as @tt{read-slides} of @tt{rackmac/slides} does, or @tt{#f}: Print and Export as PDF make a page of each} @tt{(documents read)})
       (list @tt{words-to-read} "a symbol" @elem{for a kind with a @tt{document-view}: a procedure of a document's record that gives all that it says as one string, or @tt{#f} while it cannot be read. The assistant reads the document so. Without one it reads what @tt{searched-places} gives.} @tt{(documents read)})
       (list @tt{searched-places} "a symbol" @elem{for a kind with a @tt{document-view}: a procedure of a document's record and @tt{look!}. It calls @tt{(look! place name text)} for each thing with words, such as a cell, where @tt{name} says where it is, and gives @tt{#f} when the file has not been read yet. Search Open Tabs asks it, and hands the place to @tt{document-pane-goes!}} @tt{(documents read)})
       (list @tt{before-saving} "a symbol" "a procedure that is given the words of a text that is about to be saved, and gives those to save" @tt{(documents change)})
       (list @tt{marked-pattern} "a symbol" @elem{what @racket[mark-pattern!] makes} @tt{(documents read)})
       (list @tt{text-decorations} "a symbol" "a procedure of a document's record that gives a list of decorations" @tt{(documents read)})
       (list @tt{paper-sections} "a symbol" @elem{a procedure of a document's record that gives a list of @racket[paper-section], for a document with parts that are printed on paper of their own. Without one, or with an empty list, all is on that of @tt{text-pages}} @tt{(documents read)})
       (list @tt{edge-decorations} "a symbol" @elem{a procedure of the document in a @racket[page-edge] that gives a list of decorations: how headers and footers look} @tt{(documents read)})
       (list @tt{paper-notes} "a symbol" @elem{a procedure of a document's record that gives the notes that are printed after the text, such as endnotes, each a pair of its mark and its words} @tt{(documents read)})
       (list @tt{page-feet} "a symbol" @elem{a procedure of a document's record that gives a hash from names to documents: what stands at the foot of the page where the text has the name as its property @tt{'foot}, such as footnotes. A document that is as it was is given again as the same one} @tt{(documents read)})
       (list @tt{margin-typing} "a symbol" @elem{what makes the headers, footers and texts of @tt{page-feet} ones that are edited in the page. A procedure of a document's record, the place as @racket[margin-of] has it, a list of edits of the text there, each a list of from, to and new words, and what goes with the change. It gives the change of the document that they are, or @tt{#f}. The document of a text that is edited so ends with a line break} @tt{(documents change)})
       (list @tt{page-decorations} "a symbol" @elem{the same, also given whether the view shows the document on its pages} @tt{(documents read)})
       (list @tt{selection-decorations} "a symbol" @elem{the same, also given what is selected in the view, or @tt{#f}, and asked again when that moves} @tt{(documents read)})
       (list @tt{heard-at-caret} "a symbol" @elem{what a screen reader says of the place where the caret is, besides the text, such as @tt{"2 comments"}. That a line is a heading, by the property @tt{heading}, and an item's number or bullet, by @tt{list-level}, Rally says itself: a procedure of a document's record, the place, and where the caret was before, or @tt{#f}. @tt{""} says nothing, and @tt{#f} that it is not known yet, so that it is asked again} @tt{(documents read)})
       (list @tt{prose} "the kind of document" @elem{a procedure of a document's record and two places, where a line starts and where one ends. It says what is to be known of ranges between them, each a list of two places and @tt{'other} for what is not prose, such as code, @tt{'gone} for what is not part of the words, such as deleted text, or a language, such as @tt{"en-GB"}; or it gives @tt{#f} when nothing in the document is prose. Spelling is checked in the rest, in the system's own language where none is named. A kind without one is not checked} @tt{(documents read)})
       (list @tt{change-listener} "a symbol" @elem{a procedure of a @tt{commit}} @tt{(documents read)})
       (list @tt{change-filter} "a symbol" @elem{a procedure of an @tt{edit} and the document's value, that gives a change, or @tt{#f} to refuse it}
             @tt{(documents change)}))]

A command has to be registered before the key, menu item or button that runs it.

@bold{Scopes.} Where an entry applies. When several of one name do, the narrowest is used.

@defthing[everywhere scope?]{In every place.}
@defproc[(in-kind [name symbol?]) scope?]{In documents of that kind, and of the kinds that have it for a parent.}
@defproc[(in-mode [name symbol?] [#:kind kind (or/c #f symbol?) #f]) scope?]{While that mode is on; with @tt{kind}, only in documents of that kind.}
@defproc[(in-region [name symbol?] [#:kind kind (or/c #f symbol?) #f]) scope?]{In a region of a document, such as a code block.}
@defproc[(in-document [number exact-positive-integer?]) scope?]{In one open document, by its number.}

@example|{
(register! 'command 'shout
           (make-command 'shout (lambda (context) (void)) #:title "Shout" #:help "Does nothing yet."))
(define shout (invocation-template 'shout '()))
(register! 'key-binding (key-chord "Mod+Alt+Shift+1") shout #:scope everywhere)
(register! 'key-binding (key-chord "Mod+Alt+Shift+2") shout #:scope (in-kind 'markdown) #:doc "In notes.")
(register! 'key-binding (key-chord "Mod+Alt+Shift+3") shout #:scope (in-mode 'drafting #:kind 'markdown))
(register! 'key-binding (key-chord "Mod+Alt+Shift+4") shout #:scope (in-region 'code-block))
(register! 'key-binding (key-chord "Mod+Alt+Shift+5") shout #:scope (in-document 1))
}|

@bold{In fewer words}

These are made of the names above and below, and do nothing that those cannot do. Running one again in a part that goes on takes the place of what it added before.

@defform[(define-command (name ctx [argument type option ...] ...) help option ... body ...)]{
Defines the procedure @tt{name}, and registers a command that calls it. @tt{help} is a string and may be left out. The options are @tt{#:title}, which is made of the name when it is left out; @tt{#:key}, a string as for
@racket[key-chord]; @tt{#:applies}, @tt{#:repeatable?} and @tt{#:scope}. An argument's options are those of @racket[make-argument]. What the body gives is ignored, unless it is an invocation or a list of them.}
@defproc[(selected-text [ctx context?]) string?]{What is selected in the text that the command is run in, and @tt{""} when only the caret is there.}
@defproc[(caret-position [ctx context?]) exact-nonnegative-integer?]{Where the selection ends, which is where the caret is when nothing is selected.}
@defproc[(whole-text [ctx context?]) string?]{All of the text, as it is now.}
@defproc[(replace-selection! [ctx context?] [words string?]) void?]{Puts the words in the place of what is selected.}
@defproc[(insert-text! [ctx context?] [words string?]) void?]{Puts the words where the selection ends.}
@defproc[(replace-text! [ctx context?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [words string?]) void?]{Puts the words in the place of what is between the two positions, in the text as it is now.}
@defproc[(in-text? [ctx context?]) boolean?]{Whether a text is in front: for @tt{#:applies}.}

These work in a command made with @racket[define-command], and in what that calls. What is selected is found again after each change, and all the changes are one step for Undo.

@example[#:runs 'frame #:in "tea"]|{
(define-command (frame ctx)
  "Puts a line in a frame of dashes."
  #:key "Mod+Alt+Shift+6" #:applies in-text?
  (define words (whole-text ctx))
  (replace-text! ctx 0 (string-length words) (string-append "- " words))
  (insert-text! ctx (if (= 0 (caret-position ctx)) "" " -")))
(define-command (loud ctx)
  (replace-selection! ctx (string-upcase (selected-text ctx))))
}|

@defproc[(bind-key! [key string?] [command symbol?] [#:scope scope scope? everywhere]) void?]{Gives the command that key. For a command of somebody else's it needs the grant to call it.}
@defproc[(wrap-command! [command symbol?] [around procedure?]) void?]{Has @tt{around} called in the place of the command, with a procedure that does what the command did, the context and the command's arguments.
For a command of somebody else's it needs the grant @tt{(wrap (command name))}.}
@defproc[(wrap-function! [part symbol?] [file string?] [name symbol?] [around procedure?]) void?]{The same for a function that is defined at the top of a file of a part, with that function and its arguments.
It needs the grant @tt{(wrap (function "part/file.rkt/name"))}.}
@defproc[(granted [request list?]) grant?]{What the part was given for that request. It raises an exception when that was not allowed.}

@example[#:needs '((wrap (function "text/main.rkt/replace")) (clipboard-read))]|{
(define-command (hello ctx) (void))
(bind-key! "Mod+Alt+Shift+7" 'hello)
(wrap-command! 'hello (lambda (next ctx . arguments) (apply next ctx arguments)))
(wrap-function! 'text "main.rkt" 'replace (lambda (next . arguments) (apply next arguments)))
(grant-request (granted '(clipboard-read)))
}|

@defproc[(before-saving! [name symbol?] [change (-> string? string?)] [#:scope scope scope? everywhere]) void?]{Has @tt{change} called with the words of each text that is about to be saved, and saves
what it gives. For files that are plain text. It needs the grant @tt{(documents change)}.}
@defproc[(mark-pattern! [name symbol?] [pattern (or/c regexp? string?)] [#:color color (or/c #f symbol?) #f] [#:background background (or/c #f symbol?) #f]
[#:weight weight (or/c #f 'bold 'normal) #f] [#:slant slant (or/c #f 'italic 'normal) #f] [#:underline underline (or/c #f 'line 'wavy) #f] [#:strike strike (or/c #f 'line) #f]
[#:scope scope scope? everywhere]) void?]{Shows what the pattern finds in a text in another look. A color is the name of one of the theme's, such as @tt{danger}. It needs the grant
@tt{(documents read)}.}

@example[#:libraries '(rackmac/shell) #:needs '((documents change) (documents read))]|{
(before-saving! 'one-blank (lambda (words) (regexp-replace* #rx"  +" words " ")))
(mark-pattern! 'todo "TODO" #:color 'danger #:weight 'bold)
}|

@bold{Settings and kinds of document}

@defproc[(make-setting-spec [name symbol?] [contract flat-contract?] [default any/c] [#:doc doc string?] [#:scopes scopes (listof symbol?)]) any/c]{
A setting, for @racket[register!]. @tt{contract} says which values it may have, and @tt{doc} is what a person reads about it.
@tt{scopes} are the levels it may be set at: @tt{region}, @tt{document}, @tt{mode}, @tt{kind}, @tt{folder} and @racket[everywhere]. Without it, all of them.}


@example|{
(register! 'setting 'example.loud
           (make-setting-spec 'example.loud boolean? #f #:doc "Whether Shout uses capitals."))
}|
@defproc[(make-text-kind [name symbol?] [#:doc doc string?] [#:parent parent symbol? 'text] [#:files files (listof string?) '()]
                                           [#:examples examples (listof string?) '()] [#:empty empty (or/c string? document? (-> (or/c string? document?))) ""]
                                           [#:decode decode (or/c #f (-> bytes? (or/c document? string?))) #f]
                                           [#:encode encode (or/c #f (-> document? (or/c #f bytes?) bytes?)) #f]
                                           [#:read-only? read-only? boolean? #f]) document-kind?]{
A kind of text file. Its documents are texts, so editing, undo and every command for text work in them. @tt{files} are patterns such as @tt{"*.log"}.
@tt{empty} is what a new one has in it, or a procedure that makes that when it is first needed. Files are read and written as UTF-8; one in Windows-1252 or UTF-16 keeps its encoding, which the kind does not see.

With @tt{decode} and @tt{encode}, which go together, the file is something else that is shown as a text. @tt{decode} gives the document, or a string that says why the
file cannot be shown. @tt{encode} is given the document and the bytes that were read, or @tt{#f} when it is in no file yet. A document that was not changed is written as it was.
With @tt{read-only?} the document can be looked at and not changed.
A document that @tt{decode} gives with the property @tt{only-to-read} on all of its text opens to be read, and a bar above it says why. The value is a list of a
sentence and whether the person may change the document all the same. The property @tt{author-restriction} says what the file's author asks of others: a list of that in
words and whether it is to be read only. A bar says it, and the document can be changed, unless the setting @tt{documents.follow-restrictions} is on.}


@example|{
(register! 'document-kind 'log (make-text-kind 'log #:doc "What a program wrote down." #:files '("*.log") #:read-only? #t))
}|
@defproc[(mode-spec [name symbol?] [title string?] [doc string?] [kinds (listof symbol?)]) any/c]{
A way to show a document, which is on or off in each view, and which entries can be for alone, with @racket[in-mode]. @tt{kinds} are the kinds of document that it is for, none for any. The command @tt{switch-mode} turns
it on in the view that it is run in, or off again. A part calls that one with the grant @tt{(call (command switch-mode))}.}

@example|{
(register! 'mode 'plain-log (mode-spec 'plain-log "Plain Log" "Shows a log without colours." '(log)))
}|
@defproc[(document-name [record document-record?]) (or/c #f string?)]{The name of the file that the document is from, or @racket[#f] when it is from none.}

@example[#:libraries '(rackmac/documents rackmac/shell)]|{
(register! 'text-outline 'log-file (lambda (record) (list (outline-entry 1 (or (document-name record) "Untitled") 0))))
}|

@defproc[(make-document-kind [name symbol?]
           [#:empty empty (or/c any/c (-> any/c))]
           [#:apply apply (-> any/c any/c (values any/c any/c))]
           [#:present present (-> any/c string?)]
           [#:encode encode (-> any/c bytes?)]
           [#:decode decode (-> bytes? any/c)]
           [#:doc doc string?]
           [#:rebase rebase (-> any/c any/c any/c) (lambda (_change _over) #f)]
           [#:compose compose (-> any/c any/c any/c) (lambda (_change _later) #f)]
           [#:examples examples list? '()]
           [#:files files (listof string?) '()]
           [#:round-trip round-trip (or/c 'exact 'lossy) 'exact]
           [#:keeps-file? keeps-file? boolean? #f]
           [#:read-only? read-only? boolean? #f]) document-kind?]{
A kind of document whose value is the part's own plain data. It has other arguments than the procedure of the same name in the kernel's manual.
@itemlist[
 @item{@tt{apply} is given a change and the value, and gives the new value and the change that takes it back.}
 @item{@tt{present} gives the value as text, and @tt{encode} and @tt{decode} write and read a file.}
 @item{@tt{rebase} is given two changes made to the same value, and gives the first as it is after the second, or @tt{#f} when they cannot both be made.}
 @item{@tt{compose} is given a change and the one made after it, and gives one that does both, or @tt{#f}. With it the changes of one command, or of one group, are one step of undo.}
 @item{The empty value and every example are shown, written and read again when the kind is made. What comes back has to be the same, unless
       @tt{round-trip} is @racket['lossy]. A kind that fails this is refused.
       When @tt{empty} is a procedure, it is called and its value checked when a new document is asked for, and not when the kind is made: for a kind whose reader takes long to load.}
 @item{With @tt{keeps-file?} the bytes of the file are kept: @tt{encode} is given the data and those bytes, or @tt{#f} for a document in no file yet, and
       both procedures may give a string that says why it cannot be done.}
 @item{With @tt{read-only?} the document can be looked at and not changed.}]}

@defproc[(kind-value? [v any/c]) boolean?]{Whether @tt{v} is a value of a kind made with @racket[make-document-kind].}
@defproc[(kind-value-data [v kind-value?]) any/c]{The part's data in it.}
@defproc[(kind-change [kind symbol?] [data any/c]) change?]{A change to such a document, to commit.}

@example[#:libraries '(rackmac/documents) #:runs 'count-more #:in "21" #:file "count"]|{
(register! 'document-kind 'counter
           (make-document-kind 'counter
                               #:empty 0
                               #:apply (lambda (change value) (values (+ value change) (- change)))
                               #:present number->string
                               #:encode (lambda (value) (string->bytes/utf-8 (number->string value)))
                               #:decode (lambda (bytes) (string->number (bytes->string/utf-8 bytes)))
                               #:doc "A number that goes up and down."
                               #:files '("*.count")))
(register! 'command 'count-more
           (make-command 'count-more
                         (lambda (context document)
                           (define value (context-value context))
                           (define now (call-service 'documents 'read document))
                           (void (call-service 'documents 'commit-one document (snapshot-version now)
                                               (kind-change 'counter (kind-value-data value)) (hasheq 'label "Double"))))
                         #:title "Count More" #:help "Doubles the number."
                         #:applies (lambda (context) (kind-value? (context-value context)))
                         #:arguments (list (make-argument 'document document-handle-type)))
           #:scope (in-kind 'counter))
}|

@; ------------------------------------------------------------------------------------------------
@section[#:tag "commands"]{Commands}
@declare-exporting[rackmac-kernel/part/language]

@defproc[(make-command [name symbol?] [procedure procedure?] [#:title title string?] [#:help help string?]
           [#:arguments arguments (listof argument?) '()] [#:applies applies (-> context? any/c) always]
           [#:repeatable? repeatable? boolean? #t] [#:open? open? boolean? #f]) command?]{
A command. @tt{procedure} takes the context and then one value for each argument. @tt{title} is what menus and Find a Command show, and
@tt{help} is a sentence about it. The command can be chosen only where @tt{applies} gives a true value. Another part may run it without asking when it is @tt{open?}.}

@defproc[(make-command-limit [why string?] [#:note note (or/c #f string?) #f] [#:when when (or/c #f (-> context? any/c)) #f]) any/c]{
Says that a command can do nothing in some documents that it is otherwise there for, such as those whose file has no place for what it makes. It is an entry of the kind
@tt{command-limit}, under the command's name and with a scope. The command is grey there, and who chooses it from Find a Command or with its key reads @tt{why}, one or two whole
sentences. @tt{note} says it in a word or two behind the command's title in the menus. With @tt{when} it is so only where that gives a true value.}

@example[#:needs '((replace (command count-more)))]|{
(register! 'command 'sign-page (make-command 'sign-page (lambda (context) (void)) #:title "Sign Page" #:help "Puts a name below the page."))
(register! 'command-limit 'sign-page (make-command-limit "A plain text has no pages." #:note "not in plain text") #:scope (in-kind 'text))
}|

@defproc[(make-argument [name symbol?] [type presentation-type?] [#:prompt prompt (or/c #f string?) #f] [#:default default (or/c #f (-> context? any/c)) #f]
           [#:optional? optional? boolean? #f] [#:from-subject? from-subject? boolean? #f] [#:many? many? boolean? #f]) argument?]{
Something the command needs. The person is asked with @tt{prompt} when it is not given. @tt{default} proposes an answer. With @tt{from-subject?} it is
taken from what the person chose, when that fits. With @tt{many?} the value is a list.}

@deftogether[(@defthing[text-type presentation-type?]
              @defthing[string-type presentation-type?]
              @defthing[number-type presentation-type?]
              @defthing[boolean-type presentation-type?]
              @defthing[symbol-type presentation-type?]
              @defthing[value-type presentation-type?]
              @defthing[document-handle-type presentation-type?]
              @defthing[file-to-read-type presentation-type?]
              @defthing[file-to-write-type presentation-type?]
              @defthing[folder-to-read-type presentation-type?]
              @defthing[folder-to-write-type presentation-type?])]{
What an argument may be. One of @racket[document-handle-type] is a handle that opens the document the command was run in, and nobody is asked for it. The value for one of the last four is a grant.
The person chooses it in the system's dialog.}
@defproc[(one-of-type [noun string?] [texts (or/c (non-empty-listof string?) (-> context? (listof string?)))]) presentation-type?]{One of these texts, which the person picks from. @tt{noun} says what they are, such as @tt{"order"}. A procedure gives the texts
that there are when the person is asked.}

@example|{
(define wants
  (list (make-argument 'note text-type #:optional? #t) (make-argument 'names string-type #:many? #t)
        (make-argument 'copies number-type #:default (lambda (context) 1)) (make-argument 'bold? boolean-type)
        (make-argument 'style symbol-type) (make-argument 'thing value-type #:from-subject? #t)
        (make-argument 'document document-handle-type)
        (make-argument 'from file-to-read-type) (make-argument 'to file-to-write-type)
        (make-argument 'source folder-to-read-type) (make-argument 'target folder-to-write-type)
        (make-argument 'order (one-of-type "order" '("A to Z" "Z to A")))
        (make-argument 'word (one-of-type "word" (lambda (context) '("as" "they" "are" "then"))))))
(length wants)
}|

@defproc[(invocation-template [command symbol?] [arguments list?]) any/c]{A command with its arguments, for a key.}
@defproc[(key-chord [text string?]) any/c]{A key, such as @tt{"Mod+Shift+K"}. @tt{Mod} is Cmd on a Mac and Ctrl elsewhere.}

@bold{What a command is told.} Its context answers these.

@defproc[(context? [v any/c]) boolean?]{Whether @tt{v} is a context.}
@defproc[(context-value [ctx context?]) any/c]{The value of the document it was run in. For a text this is a document of @tt{rackmac/text}.}
@defproc[(context-derived [ctx context?] [name symbol?]) any/c]{What was last worked out from that document under this name, by an entry of the kind @tt{derived}, or @tt{#f}.}
@defproc[(context-selection [ctx context?]) (or/c #f (list/c exact-nonnegative-integer? exact-nonnegative-integer?))]{
Where what is chosen begins and ends, the same twice when there is only a caret, and @tt{#f} without a text.}
@defproc[(context-modes [ctx context?]) (listof symbol?)]{The ways of showing the document that are on in the view it was run in, such as @tt{'as-text}.}
@defproc[(context-document [ctx context?]) (or/c #f exact-positive-integer?)]{
The number of the document it was run in, or @tt{#f}. With a number, the services need the part's own grant. To change the document without one, give the command an argument of @tt{document-handle-type}.}
@defproc[(context-view [ctx context?]) any/c]{The view it was run in, or @tt{#f}.}
@defproc[(context-subject [ctx context?]) any/c]{What the person had chosen for it to work on.}
@defproc[(context-focus [ctx context?]) any/c]{
The value of the one thing in it that the person was at, such as the row of a panel that they clicked, or @tt{#f}.}
@defproc[(context-source [ctx context?]) symbol?]{How it was started: @tt{key}, @tt{menu}, @tt{palette}, @tt{toolbar}, @tt{context-menu}, @tt{script}, @tt{replay} or @tt{follow-up}.}
@defproc[(context-extend? [ctx context?]) boolean?]{Whether Shift was held.}
@defproc[(context-caller [ctx context?]) symbol?]{Who had it run: @tt{person}, @tt{kernel} or the id of a part.}
@defproc[(context-setting [ctx context?] [name symbol?]) any/c]{
A setting as it is there. For a setting that is not the part's own it needs @tt{(call (setting name))}.}

@bold{Running other commands.} One of somebody else's has to be open, or the part needs @tt{(call (command name))}.

@defproc[(run-named-command [name symbol?] [ctx context?] [argument any/c] ...) any]{Runs it inside the command that is running, and gives its result.}
@defproc[(ask-for-command [name symbol?] [ctx context?] [argument any/c] ...) any]{
Has it run after what is running now. This is how work that was started with @racket[start-work] brings its result into a document.}
@defproc[(make-invocation [name symbol?] [ctx context?] [#:arguments arguments list? '()]) any/c]{A command to run next: what a command gives as its result to have another follow it.}
@defthing[cancelled any/c]{Stands for an answer that the person did not give.}
@defproc[(cancelled? [v any/c]) boolean?]{Whether @tt{v} is that.}

@example[#:libraries '(rackmac/documents rackmac/text) #:runs 'say-where #:in "Here: "]|{
(define (append-words document words)
  (define now (call-service 'documents 'read document))
  (define end (rope-length (document-text (snapshot-value now))))
  (void (call-service 'documents 'commit-one document (snapshot-version now)
                      (text-change (snapshot-value now) (list (list end end words)))
                      (hasheq 'label "Append"))))
(register! 'command 'append-words
           (make-command 'append-words (lambda (context document words) (append-words document words))
                         #:title "Append Words" #:help "Puts words at the end." #:open? #t
                         #:arguments (list (make-argument 'document document-handle-type)
                                           (make-argument 'words string-type #:prompt "Which words" #:default (lambda (context) "again")))))
(register! 'command 'say-where
           (make-command 'say-where
                         (lambda (context document)
                           (define told
                             (list (context-selection context) (context-modes context) (context-extend? context) (context-source context) (context-caller context)))
                           (append-words document (format "~s" told))
                           ;; the next command, when this one is done
                           (make-invocation 'append-words context #:arguments (list document ".")))
                         #:title "Say Where" #:help "Writes what a command is told."
                         #:applies (lambda (context) (document? (context-value context)))
                         #:arguments (list (make-argument 'document document-handle-type))))
}|


@example[#:libraries '(rackmac/documents rackmac/text) #:runs 'sign-as-set #:in "Done"]|{
(register! 'setting 'example.sign (make-setting-spec 'example.sign string? "!" #:doc "What Sign puts at the end."))
(register! 'command 'sign
           (make-command 'sign
                         (lambda (context document sign)
                           (define now (call-service 'documents 'read document))
                           (define end (rope-length (document-text (snapshot-value now))))
                           (void (call-service 'documents 'commit-one document (snapshot-version now)
                                               (text-change (snapshot-value now) (list (list end end sign))) (hasheq 'label "Sign"))))
                         #:title "Sign" #:help "Ends the text with a sign."
                         #:arguments (list (make-argument 'document document-handle-type) (make-argument 'sign string-type))))
(register! 'command 'sign-as-set
           (make-command 'sign-as-set
                         (lambda (context document)
                           (define sign (context-setting context 'example.sign))
                           ;; what the person chose or was at, when that is a string
                           (define chosen (or (context-focus context) (context-subject context)))
                           (define given (if (string? chosen) chosen sign))
                           ;; inside this command, so one Undo takes both back
                           (if (string=? given "") cancelled (run-named-command 'sign context document given)))
                         #:title "Sign as Set" #:help "Ends the text with the sign from Settings."
                         #:applies context?
                         #:arguments (list (make-argument 'document document-handle-type))))
(cancelled? cancelled)
;; nobody calls a part that is only starting
(current-caller)
}|

@program["docs/guide/parts/brackets/main.rkt"]

@; ------------------------------------------------------------------------------------------------
@section[#:tag "services"]{Services}
@declare-exporting[rackmac-kernel/part/language]

A @deftech{service} is a job that one part does for all of Rackmac and another part can take over.

@defproc[(call-service [service symbol?] [operation symbol?] [argument any/c] ...) any]{
Asks a service. One that does only one thing is given that operation's name all the same, and does not look at it.
It needs @tt{(call (service name))}, but for @tt{documents} and @tt{history}, whose table is below.}

@defproc*[([(provide-service! [service symbol?] [procedure procedure?]) any]
                             [(provide-service! [service symbol?] [#:operation procedure procedure?] ...) any])]{
Offers to do the job: with one procedure, or with one for each operation, whose name is the keyword. The manifest has to say @tt{(provides (service name))}.
The result is a grant for the value that the service keeps, or @tt{#f} for a service that keeps none.}


@example[#:provides '(history)]|{
(define (undo document) #f)
(provide-service! 'history #:undo undo #:redo undo #:steps (lambda (document) '())
                   #:undo-of (lambda (document source) #f) #:redo-of (lambda (document source) #f))
}|

This is a part that provides a service in earnest, the one with Undo that comes with Rackmac. The parts for @tt{documents} and @tt{settings} are
@tt{rackmac-parts/documents/main.rkt} and @tt{rackmac-parts/settings/main.rkt}.

@program["rackmac-parts/history/main.rkt"]

@bold{Services a part can provide.} An operation that takes longer than its time, in milliseconds, has failed.

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (bold-row "Service" "What it is given, and what it gives" "Time")
       (list @tt{picker} @elem{A @racket[picking] and a procedure to call with the answer: a @racket[candidate], a string, or @tt{#f} for none. Gives a view} "200")
       (list @tt{keys} @elem{A state and a list of @racket[key-row]. Gives a hash from a key's name, or @racket['other], to a @racket[key-step]} "100")
       (list @tt{menus} @elem{@tt{menu-bar}: the @racket[menu-heading]s and everything @racket[offered]; gives a list of @racket[menu-section]. @tt{context-menu}: what is offered; gives a list of entries} "100")
       (list @tt{toolbar} @elem{What is @racket[offered]. Gives a list of entries} "100")
       (list @tt{status} @elem{A list of @racket[offered-segment]. Gives the names of those to show, from the start of the line; @racket['message] has to be among them} "100")
       (list @tt{outline} @elem{A list of pairs, each a heading's level and title. Gives a list of @racket[panel-item], each with the number of its heading, from 0, for a value} "200")
       (list @tt{folders} @elem{A list of grants for folders, those of them whose files are all to be shown and not only the notes, the endings of the names of the files that are listed in the others, such as @tt{"md"}, and a procedure to call, from any thread, with a list of @racket[panel-item]} "200")
       (list @tt{today} @elem{A list of @racket[open-task]. Gives a list of @racket[panel-item], each task's with its number, from 0, for a value} "200")
       (list @tt{calendar} @elem{A @racket[calendar-request]. Gives a view} "200")
       (list @tt{panels} @elem{@tt{place}: a panel's name, where it wants to be, and the layout; gives the layout with it. @tt{view}: a @racket[panel-request]; gives a view} "200")
       (list @tt{editor} @elem{A @racket[pane]. Gives an @racket[element-view]. Its provider also needs @tt{(view elements)}, @tt{(documents read)} and @tt{(documents change)}} "200")
       (list @tt{session} @elem{@tt{keep} and @tt{bring-back}: a list of @tt{place}. Each gives those that stay} "200")
       (list @tt{files} @elem{@tt{open}: a grant for a file; gives its bytes. @tt{save}: the grant and the bytes; returns when the file has them} "60000")
       (list @tt{documents} @elem{@tt{open}, @tt{close}, @tt{read}, @tt{commit}, @tt{commit-one}, @tt{since}, @tt{hand}, @tt{take-back} and @tt{change-kind}} "20")
       (list @tt{history} @elem{@tt{undo}, @tt{redo}, @tt{steps}, @tt{undo-of} and @tt{redo-of}} "20")
       (list @tt{settings} @elem{@tt{open}, @tt{text}, @tt{set}, @tt{remove}, @tt{lines}, @tt{problems}, @tt{hand} and @tt{resume}} "20"))]

An @deftech{entry} of a menu or the toolbar is the key of something that was offered, @racket['separator], or for menus also a @racket[menu-section].

@bold{The operations of} @tt{documents}@bold{,} @tt{history} @bold{and} @tt{settings}

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (bold-row "Operation" "Gives" "Needs")
       (list @tt{(documents open kind value)} "the new document's number" @tt{(documents change)})
       (list @tt{(documents close document)} "nothing" @tt{(documents change)})
       (list @tt{(documents read document)} @elem{a @tt{snapshot}} @tt{(documents read)})
       (list @tt{(documents commit edits)} @elem{the new versions, or @tt{#f} when one could not be made, and then none is} @tt{(documents change)})
       (list @tt{(documents commit-one document base change note)} @elem{the new version, or @tt{#f}} @tt{(documents change)})
       (list @tt{(documents since document version)} @elem{the @tt{commit}s after that version, oldest first, or @tt{#f} when they are no longer all kept} @tt{(documents read)})
       (list @tt{(documents hand document operations)} "a handle that opens only these operations" @tt{(documents change)})
       (list @tt{(history undo document)} @elem{the new version, or @tt{#f} when there is nothing to undo} "a handle that opens the document, or the grant for it")
       (list @tt{(history redo document)} "the same" "the same")
       (list @tt{(history steps document)} "the names of what Undo would take back, newest first" "the same")
       (list @tt{(history undo-of document source)} @elem{takes back every step of that source: @tt{'done}, @tt{'beside} when the person has since changed what it did, which stays, @tt{'stuck} when it cannot be told from what came after, @tt{'busy} when the document changed meanwhile, or @tt{#f} when there is none} "the same")
       (list @tt{(history redo-of document source)} "does them again: the same answers" "the same")
       (list @tt{(settings text)} "the settings as text" @tt{(call (service settings))})
       (list @tt{(settings set name value scope)} "nothing" "the same")
       (list @tt{(settings remove name scope)} "nothing" "the same")
       (list @tt{(settings lines)} "a list of the name, value, scope and line of each setting" "the same")
       (list @tt{(settings problems)} "what is wrong with them, as strings" "the same")
       (list @tt{(versions list number)} @elem{the earlier versions of the open document with this number, each a @racket[kept-version], the newest first} @tt{(call (service versions))})
       (list @tt{(versions file number id)} "the file as it was, in bytes" "the same")
       (list @tt{(versions document number id)} "the same as a value of the document's kind" "the same")
       (list @tt{(versions now number)} "the file that the document would be if it were saved" "the same")
       (list @tt{(versions file-name number)} "what the document's file is called, without its folder" "the same")
       (list @tt{(versions name number id name)} @elem{nothing; the version has this name, or with @tt{#f} none} "the same"))]

A document is named by its number or by a handle. A handle that opens the operation is enough, and no grant is needed: a command gets one as an argument of @tt{document-handle-type}, as the program above does.
@tt{documents take-back} and @tt{change-kind}, and @tt{settings open}, @tt{hand} and @tt{resume}, need @tt{(full)}: they are for Rackmac itself.

@bold{For a part that provides a service}

@defproc[(current-caller) (or/c #f symbol?)]{Who is calling, by the id of its part, or @tt{#f} on a thread of the part's own.}
@defproc[(caller-holds? [request list?]) boolean?]{Whether the caller was given that.}
@defproc[(cell-ref [cell any/c]) any/c]{The value that the service keeps. It outlives the part, so another one can go on with it.}
@defproc[(cell-swap! [cell any/c] [old any/c] [new any/c]) boolean?]{
Puts @tt{new} in its place when it is still @tt{old}, and otherwise gives @tt{#f}: then read it and try again.}
@defproc[(make-document-handle [service symbol?] [value any/c] [operations (listof symbol?)]) document-handle?]{
A handle for one thing of a service that the part provides. Whoever has it may use these operations on it and learns nothing from it.}
@defproc[(document-handle? [v any/c]) boolean?]{Whether @tt{v} is a handle.}
@defproc[(document-handle-value [handle document-handle?]) any/c]{What it stands for. Only the provider of its service may ask.}
@defproc[(document-handle-allows? [handle document-handle?] [operation symbol?]) boolean?]{Whether it opens that operation.}
@defproc[(registered [kind symbol?] [number exact-positive-integer?] [document-kind symbol?]) list?]{
For the provider of @tt{documents}: the entries of @tt{change-filter} or @tt{change-listener} that apply to a document, oldest first.}
@defproc[(call-registered [entry any/c] [otherwise any/c] [argument any/c] ...) any]{Calls one of those. When it fails, that is reported and the result is @tt{otherwise}.}
@defproc[(call-origin) list?]{Who asked for the change that this call makes, the number of the command's run or @tt{#f}, and the time in milliseconds.}
@defproc[(tell-settings! [lines list?]) list?]{
For the provider of @tt{settings}: puts these lines in force, each a list of name, value, scope and line, and gives what is wrong with them.}

@; ------------------------------------------------------------------------------------------------
@section[#:tag "outside"]{Files, the network and other programs}
@declare-exporting[rackmac-kernel/part/language]

Each of these takes the grant for it first. It is refused when the grant is of another kind, was taken back, or belongs to a part that has ended.

@defproc[(file-read [file grant?]) bytes?]{What is in the file. One that is larger than half the memory the part may use is refused.}
@defproc[(file-write! [file grant?] [content bytes?]) any]{Writes the whole file. It always is the old one or the new one, never half of each. It needs a grant with @tt{read-write}.}
@defproc[(file-facts [file grant?]) (or/c #f hash?)]{Its size in bytes, as @racket['size], and when it was changed, in seconds, as @racket['modified]. @tt{#f} when there is no such file.}
@defproc[(file-trash! [file grant?]) void?]{Moves the file to the system's trash. It needs @tt{read-write}, and fails when there is no such file or the system has no trash for it.}
@defproc[(file-delete! [file grant?]) any]{Deletes the file for good. It needs @tt{read-write}.}
@defproc[(folder-list [folder grant?]) (listof (cons/c string? (or/c 'file 'folder)))]{What is in the folder.}
@defproc[(folder-file [folder grant?] [path string?] [mode (or/c #f 'read 'read-write) #f]) grant?]{
A grant for one file in the folder, which need not exist yet. It gives no more than the folder's own, and ends with it.}
@defproc[(folder-subfolder [folder grant?] [path string?] [mode (or/c #f 'read 'read-write) #f]) grant?]{The same for a folder in it.}
@defproc[(folder-make! [folder grant?]) any]{Makes the folder, and those above it, when it is not there. It needs @tt{read-write}.}
@defproc[(folder-rename! [folder grant?] [from string?] [to string?]) any]{
Gives a file in the folder another name, or another place in it. It needs @tt{read-write}, and is refused when the name is taken.}
@defproc[(environment-read [variable grant?]) (or/c #f string?)]{The variable's value, or @tt{#f}.}
@defproc[(open-with-system [g grant?] [what (or/c string? grant?)]) void?]{
Opens an @tt{http}, @tt{https} or @tt{mailto} link, or a file for which the part has a grant, in the program that the system uses for it. It refuses a file that would run.}

@example[#:needs '((folder "~/" read-write) (environment "HOME") (open-with-system))]|{
(define notes (hash-ref grants '(folder "~/" read-write)))
(folder-list notes)
(define todo (folder-file notes "todo.md" 'read))
(file-read todo)
(define draft (folder-file notes "drafts/letter.txt"))
(folder-make! (folder-subfolder notes "drafts"))
(void (file-write! draft #"Dear Jo,"))
(hash-ref (file-facts draft) 'size)
(void (folder-rename! notes "drafts/letter.txt" "letter.txt"))
(folder-list notes)
(void (file-delete! (folder-file notes "letter.txt")))
(file-facts draft)
(void (file-write! draft #"Dear Jo,"))
(file-trash! draft)
(string? (environment-read (hash-ref grants '(environment "HOME"))))
(open-with-system (hash-ref grants '(open-with-system)) "https://www.example.org/")
}|

The next three may take long. They are refused in a command itself: use them in @racket[start-work], and @racket[ask-for-command] when they are done.

@defproc[(network-connect [g grant?] [#:tls? tls? boolean? #t]) (values input-port? output-port?)]{
Connects, and gives a port to read from and one to write to. With @tt{tls?} the host has to prove its name. After 30 seconds without an answer it fails.}
@defproc[(program-run [g grant?] [arguments (listof string?)] [#:input input bytes? #""] [#:in folder (or/c #f grant?) #f]
           [#:within-ms ms (and/c real? positive?) 60000]) (values exact-integer? bytes? bytes?)]{
Runs the program, and gives its exit code, what it wrote, and what it wrote as errors. No shell reads the arguments. @tt{folder} is a grant for the folder it starts in.
It is ended when its time is over, and fails when it writes more than 16 MB.}
A program that keeps running is started with @racket[program-start], which can be used in a command too. It goes on when the command has ended. It ends by
itself, with @racket[program-stop!], when the person stops the command that started it or chooses Stop at any time, and with the part. A part has eight at a time. In a
manifest @tt{(program "git")} asks for a program by its name: the person says where it is, and the part finds its grant under @tt{'(program "git")}.

@defproc[(program-start [g grant?] [arguments (listof string?)] [#:in folder (or/c #f grant?) #f]
           [#:memory-mb megabytes (or/c #f exact-positive-integer?) #f]) program?]{
Starts the program and returns at once. With @tt{megabytes} the system ends it when it takes more memory.}
@defproc[(program? [v any/c]) boolean?]{Whether @tt{v} is a program that was started so.}
@defproc[(program-next-evt [p program?]) evt?]{
An event for @racket[sync]: what the program writes next, as @tt{(list 'output bytes)}, or @tt{(list 'errors bytes)} for what it writes as errors, and
@tt{(list 'ended code)} when there is no more. A piece can end in the middle of a line. A program that writes faster than the part takes it waits. The code is
@tt{'memory} when it took more than it may, and @tt{#f} when it was stopped.}
@defproc[(program-write! [p program?] [content bytes?]) void?]{
Gives the program input, and returns when it is taken. It is refused in a command itself, and when the program takes no more.}
@defproc[(program-close-input! [p program?]) any]{Tells the program that no more input is coming.}
@defproc[(program-stop! [p program?]) any]{Ends the program, and what it started. Does nothing when it has ended.}
@defproc[(clipboard-text [g grant?]) (or/c #f string?)]{The clipboard's text, or @tt{#f} when it has none. It fails after 5 seconds without an answer.}

@program["docs/guide/parts/quotation/main.rkt"]


@example[#:needs '((program "/bin/cat") (network "localhost" 1))]|{
(define said (box #f))
(define work
  (start-work
   (lambda ()
     (define-values (code out errors) (program-run (hash-ref grants '(program "/bin/cat")) '() #:input #"hello"))
     (set-box! said (list code out errors)))))
(void (sync work))
(unbox said)

;; one that keeps running
(define cat (program-start (hash-ref grants '(program "/bin/cat")) '()))
(define (talk)
  (program-write! cat #"one")
  (define answer (sync (program-next-evt cat)))
  (program-close-input! cat)
  (list answer (sync (program-next-evt cat))))
(void (sync (start-work (lambda () (set-box! said (talk))))))
(unbox said)
(program? cat)
(program-stop! cat)

;; nothing answers there
(define (page)
  (define-values (in out) (network-connect (hash-ref grants '(network "localhost" 1)) #:tls? #f))
  (write-string "GET / HTTP/1.0\r\n\r\n" out)
  (close-output-port out)
  (read-line in))
(void (sync (start-work (lambda () (set-box! said (with-handlers ([exn:fail? (lambda (e) "no answer")]) (page)))))))
(unbox said)
}|
@program["docs/guide/parts/signature/main.rkt"]

@; ------------------------------------------------------------------------------------------------
@section[#:tag "text"]{rackmac/text}
@declare-exporting[rackmac-kernel/part/text]

A document that is a text has the text itself, a @deftech{rope}, and properties of places in it. Positions are counted in characters from 0, and lines from 1.

@defproc[(document? [v any/c]) boolean?]{Whether @tt{v} is such a document.}
@defproc[(document-text [d document?]) rope?]{Its text.}
@defproc[(rope? [v any/c]) boolean?]{Whether @tt{v} is a rope.}
@defproc[(property-set? [v any/c]) boolean?]{Whether @tt{v} is a set of properties.}
@defproc[(change? [v any/c]) boolean?]{Whether @tt{v} is a change of any kind of document.}
@defproc[(document-properties [d document?]) property-set?]{Its properties.}
@defproc[(make-document [text rope?] [settings (listof list?) '()]) document?]{A document. Each of @tt{settings} is a list of from, to, key and value.}
@defproc[(text-change [d document?] [edits (listof list?)] [#:set set (listof list?) '()] [#:remove remove (listof list?) '()]) document-change?]{
A change to @tt{d}. Each edit is a list of from, to and the new text, with the positions of @tt{d} as it is, and no two overlap.
@tt{set} is a list of from, to, key and value, and @tt{remove} one of from, to and key, both with the positions of the text after the edits. Values are plain data.}
@defproc[(document-change? [v any/c]) boolean?]{Whether @tt{v} is a change to such a document.}
@defproc[(document-change-edits [c document-change?]) (listof list?)]{Its edits, as @racket[text-change] takes them.}
@defproc[(document-change-sets [c document-change?]) (listof list?)]{What it sets, as @racket[text-change] takes it.}
@defproc[(document-change-removals [c document-change?]) (listof list?)]{What it takes away, as @racket[text-change] takes it.}
@defproc[(document-change-with [c document-change?] [#:set set (listof list?) '()] [#:remove remove (listof list?) '()]) document-change?]{
The same change, and after it these settings and removals, as @racket[text-change] takes them.}
@defproc[(document-difference [from document?] [to document?]) document-change?]{
The change that makes the second document of the first. Only the text between the beginning and the end that both have is put in anew.}
@defproc[(change-places [c document-change?]) (listof pair?)]{Where it changes something, each as from and to.}
@defproc[(same-value? [a any/c] [b any/c]) boolean?]{
Whether two values of a document, of any kind, are the same content, however each came to be. For texts @racket[equal?] does not say that.}
@defproc[(plain-data? [v any/c]) boolean?]{
Whether @tt{v} can be neither changed nor called: numbers, symbols, characters, booleans, keywords, and strings, bytes, lists, vectors and hashes that cannot be changed.}

@example[#:libraries '(rackmac/text)]|{
(define letter (make-document (string->rope "Dear Jo,\nhello") '((0 4 bold #t))))
(document? letter)
(rope->string (document-text letter))
(property-set->list (document-properties letter))
(define change (text-change letter '((5 7 "Sam")) #:set '((9 14 italic #t)) #:remove '((0 4 bold))))
(document-change? change)
(document-change-edits change)
(document-change-sets change)
(document-change-removals change)
(change-places change)
(define-values (new back) (change-apply change letter))
(rope->string (document-text new))
(rope-line-string (document-text new) 2)
(document-change-edits (document-difference letter new))
(define-values (bolder _back) (change-apply (document-change-with change #:set '((5 8 bold #t))) letter))
(property-set->list (document-properties bolder))
(same-value? letter (make-document (string->rope "Dear Jo,\nhello") '((0 4 bold #t))))
(plain-data? '(1 "two" three))
}|

These are Rally's, unchanged. Its manual for text, @tt{rally/rally-text/scribblings}, says what each takes and gives.

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (bold-row "For" "Names")
       (list "changes of any kind" @tt{change-apply change-rebase change-empty?})
       (list "ropes" @tt{empty-rope string->rope bytes->rope rope->string rope->bytes rope-length rope-ref-string})
       (list "lines of a rope" @tt{rope-line-count rope-offset->line rope-line->offset rope-line-end rope-line-string})
       (list "properties" @tt{empty-property-set property-set-at property-set-in property-set->list property-set-count})
       (list "a table" @tt{text-table? text-table-at text-table-from text-table-to text-table-break text-table-properties text-table-rows text-table-column-count text-table-column-widths text-table-cell-at text-table-cell-ref})
       (list "its rows" @tt{text-table-row? text-table-row-index text-table-row-from text-table-row-to text-table-row-break text-table-row-properties text-table-row-cells})
       (list "its cells" @tt{text-table-cell? text-table-cell-row text-table-cell-column text-table-cell-row-span text-table-cell-column-span text-table-cell-from text-table-cell-to text-table-cell-break text-table-cell-properties}))]

@; ------------------------------------------------------------------------------------------------
@section[#:tag "documents"]{rackmac/documents}
@declare-exporting[rackmac-kernel/part/documents]

What the service @tt{documents} speaks in.

@defstruct*[snapshot ([document exact-positive-integer?] [kind symbol?] [version exact-nonnegative-integer?] [value any/c])]{A document as it was at one moment.}
@defstruct*[edit ([document any/c] [base exact-nonnegative-integer?] [change change?] [note hash?])]{
A change to make, for the document at version @tt{base}. @tt{note} is an immutable hash with any of these: @racket['label], a string for the Undo menu; @racket['purpose], which is
@racket['edit], @racket['undo], @racket['redo] or, for a change that is no step of undo, @racket['background]; @racket['typing?], whether it may join the typing before it; and @racket['new-step?], whether typing begins a step all the same, as the first after a save does.}
@defstruct*[commit ([document exact-positive-integer?] [version exact-nonnegative-integer?] [change any/c] [inverse any/c] [before any/c] [after any/c]
                                      [note hash?] [by (or/c #f symbol?)] [run (or/c #f exact-integer?)] [time real?])]{
A change that was made. @tt{version} is the document's after it, @tt{inverse} takes it back, and @tt{before} and @tt{after} are the values. @tt{by} is the part that asked.
The last commit of a document is its closing, which has no change and no value after it.}

@example[#:libraries '(racket/list rackmac/documents rackmac/text) #:needs '((documents change))]|{
(define note (call-service 'documents 'open 'text (make-document (string->rope "one"))))
(define first-look (call-service 'documents 'read note))
(list (snapshot-kind first-look) (snapshot-version first-look))
(define end (text-change (snapshot-value first-look) '((3 3 " two"))))
(void (call-service 'documents 'commit (list (edit note 0 end (hasheq 'label "Add")))))
(define made (call-service 'documents 'since note 0))
(for/list ([c (in-list made)]) (list (commit-version c) (hash-ref (commit-note c) 'label) (rope->string (document-text (commit-after c)))))
(void (call-service 'documents 'close note))
}|
@defstruct*[record ([kind symbol?] [value any/c] [version exact-nonnegative-integer?] [log list?] [logged exact-nonnegative-integer?])]{
What the provider of @tt{documents} keeps for each open document. @tt{log} has its newest commits, newest first.}

@; ------------------------------------------------------------------------------------------------
@section[#:tag "undo"]{rackmac/undo}
@declare-exporting[rackmac-kernel/part/undo]

For a part that provides @tt{history}. But for those with an entry here the names are Rally's: @tt{history-record}, @tt{history-map}, @tt{history-undo}, @tt{history-redo},
@tt{history-can-undo?}, @tt{history-can-redo?}, @tt{history-undo-step}, @tt{history-redo-step}, @tt{history-current}, @tt{history-steps}, @tt{history-node-label}, @tt{history-node-time} and
@tt{history-node-count}, @tt{history-node-source}, @tt{history-undo-at}, @tt{history-undo-plan} and @tt{undo-plan-dependents}. A history that a part makes has two queues. The first, which
these take when none is given, has the steps whose source is @racket['person] and those of the assistant. The other, @tt{assistants}, has only the assistant's.

@defthing[empty-history history?]{A history without steps, with these two queues.}
@defthing[assistants undo-queue?]{The queue of what the assistant did, for @tt{#:queue}.}
@defproc[(assistant-source [request exact-positive-integer?]) list?]{The source of all that one request to the assistant changed.}
@defproc[(assistant-source? [v any/c]) boolean?]{Whether @tt{v} is such a source.}

@defproc[(history? [v any/c]) boolean?]{Whether @tt{v} is a history.}
@defstruct*[past ([version exact-nonnegative-integer?] [history history?] [group any/c] [last any/c] [before any/c])]{
What is kept for each document: the version up to which it is recorded, its history, what the last step is grouped by, the commit that made that step, or @tt{#f}, and whatever the part
keeps to give back what was there before the last run, when that is stopped or fails, or @tt{#f}.}

@example[#:libraries '(rackmac/undo)]|{
(define nothing-yet (past 0 empty-history #f #f #f))
(past-version nothing-yet)
(history-can-undo? (past-history nothing-yet))
(assistant-source? (assistant-source 3))
(history-can-redo? empty-history #:queue assistants)
}|

@; ------------------------------------------------------------------------------------------------
@section[#:tag "data"]{rackmac/data}
@declare-exporting[rackmac-kernel/part/data]

For a file that holds one list of plain data, such as @tt{part.rktd}, when a part changes one element and leaves the rest as it was written.

@defproc[(data? [v any/c]) boolean?]{Whether @tt{v} is a symbol, string, number, boolean or keyword, or a list of such.}
@defproc[(read-elements [text string?]) (listof list?)]{
Reads the list. For each element it gives a list of the element, where it begins and ends in the text, in characters from 0, and its line, from 1.
It fails when the text is not one list of plain data, or is larger than 64 KB.}

@example[#:libraries '(rackmac/data)]|{
(read-elements "(part 1\n (id tally))")
(data? '(id tally))
(data? car)
}|

@; ------------------------------------------------------------------------------------------------
@section[#:tag "views"]{rackmac/views}
@declare-exporting[rackmac-elements/views]

A view described as data. A part needs no grant for it.

@defproc[(described-view [title string?] [describe (-> description?)] [#:on-event on-event (-> view-event? any) void]) described-view?]{
A view. @tt{describe} gives what it shows. It is asked when the view is first shown, after each event, and after @racket[view-changed!].
@tt{on-event} is told what the person did. Neither runs on the window's thread. When @tt{describe} fails, the view stays as it was.}
@defproc[(described-view? [v any/c]) boolean?]{Whether @tt{v} is one.}
@defproc[(view-changed! [view described-view?]) any]{Has the view described again.}
@defproc[(drag-description [#:text text (or/c #f string?) #f] [#:html html (or/c #f string?) #f] [#:value value plain-data? #f]
           [#:actions actions (listof (or/c 'move 'copy)) '(move copy)] [#:on-end on-end (or/c #f symbol?) #f]) any/c]{
What a row or a control gives when it is dragged. It is Rally's, without files.}


@example[#:libraries '(rackmac/views rackmac/shell)]|{
(define count 0)
(define counter
  (described-view "Counter"
                  (lambda ()
                    (column/data (text/data (format "~a" count) #:drag (drag-description #:text "a count"))
                                 (button/data "More" #:action 'more)))
                  #:on-event (lambda (event) (when (eq? (view-event-id event) 'more) (set! count (add1 count))))))
(described-view? counter)
(register! 'panel 'counter (panel "Counter" 'right counter))
;; it changed for another reason than an event
(set! count 10)
(void (view-changed! counter))
}|
@defproc[(description? [v any/c]) boolean?]{Whether @tt{v} describes a view, as what @tt{column/data} and the others below give.}
@deftogether[(@defproc[(view-event? [v any/c]) boolean?]
              @defproc[(view-event-id [event view-event?]) symbol?]
              @defproc[(view-event-key [event view-event?]) any/c]
              @defproc[(view-event-value [event view-event?]) any/c])]{
What a person did in a view: the symbol that its description gave for it, the key of the element, and what was typed or chosen, if anything.}

@bold{What a view is made of.} Each has the keywords of Rally's element of that name whose values are data. For what the person does, a keyword such as @tt{#:action} or @tt{#:on-change} takes a symbol,
and a @tt{view-event} comes back with that symbol as @tt{view-event-id}, the element's @tt{view-event-key}, and @tt{view-event-value}.

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (bold-row "For" "Names")
       (list "places" @tt{row/data column/data form/data})
       (list "controls" @tt{text/data button/data field/data list/data table/data})
       (list "rows" @tt{item item? item-key item-label item-text item-cells item-detail item-icon item-children item-enabled? item-presents})
       (list "actions" @tt{action-data action-data? action-data-id action-data-title action-data-keys action-data-icon action-data-enabled? action-data-checked?})
       (list "a text to edit" @tt{editor/data shared-text shared-text? shared-text-string shared-text-properties shared-text-version shared-text-held shared-text-take shared-text-change})
       (list "what is done in it" @tt{text-edited text-edited? text-edited-number text-edited-version text-edited-replacements rich-text-edited rich-text-edited? rich-text-edited-number rich-text-edited-version rich-text-edited-replacements rich-text-edited-steps text-selected text-selected? text-selected-number text-selected-version text-selected-from text-selected-to})
       (list "a grid of cells" @tt{grid/data cell-data cell-data? cell-data-text cell-data-kind cell-data-align cell-data-style cell-data-editable? cells-edited cells-edited? cells-edited-number cells-edited-version cells-edited-edits})
       (list "what is moved and dropped in a grid" @tt{columns-moved columns-moved? columns-moved-number columns-moved-version columns-moved-first columns-moved-last columns-moved-before cells-dropped cells-dropped? cells-dropped-number cells-dropped-version cells-dropped-form cells-dropped-value cells-dropped-action cells-dropped-place})
       (list "dragging" @tt{drag-description? row-drag-description row-drag-description? drop-description drop-description? dropped dropped? dropped-form dropped-value dropped-row dropped-place dropped-action})
       (list "any of them" @tt{description description-kind description-key description-properties description-children}))]

Rally's manual, @tt{rally/rally/scribblings/rally.scrbl}, says what each takes. @tt{docs/ELEMENTS.md} has a whole view as an example.

@bold{Keys.} A part with @tt{(observe-input)} registers a procedure under the kind @tt{input-observer}. It is called with each key after it was pressed, and can neither take it nor change it.

@defproc[(key-press? [v any/c]) boolean?]{Whether @tt{v} is a key that was pressed.}
@defproc[(key-press-type [k key-press?]) (or/c 'key-down 'key-up)]{Whether it went down or up.}
@defproc[(key-press-key [k key-press?]) (or/c char? symbol?)]{Which key, such as @tt{#\a} or @racket['return].}
@defproc[(key-press-mods [k key-press?]) (listof symbol?)]{What was held: any of @tt{shift}, @tt{control}, @tt{alt} and @tt{meta}.}


@example[#:libraries '(rackmac/views) #:needs '((observe-input))]|{
(define returns 0)
(register! 'input-observer 'count-returns
           (lambda (key)
             (when (and (key-press? key) (eq? (key-press-type key) 'key-down) (eqv? (key-press-key key) 'return) (null? (key-press-mods key)))
               (set! returns (add1 returns)))))
}|
@; ------------------------------------------------------------------------------------------------
@section[#:tag "elements"]{rackmac/elements and rackmac/editor}
@declare-exporting[rackmac-elements/elements]

Rally's own elements and its text editor, for a part with @tt{(view elements)}.

@defproc[(element-view [title string?] [build (-> element?)]) element-view?]{
A view made of elements. @tt{build} runs on the window's thread each time the view is put in a window. Everything it makes is changed on that thread alone:
from a command or from @racket[start-work], use @tt{signal-post!} or @tt{call-soon}.}
@defproc[(element-view? [v any/c]) boolean?]{Whether @tt{v} is one.}

@bold{What differs from Rally's}

@defproc[(read-picture [content bytes?] [#:scale scale (and/c real? positive?) 1]) any/c]{
The picture in these bytes, or @racket[#f] when they are no PNG, JPEG, GIF or BMP. It takes no path: a part reads a file with @racket[file-read].}
@defproc[(drag-data [#:text text (or/c #f string?) #f] [#:clip clip (or/c #f clip?) #f] [#:value value any/c #f]) drag-data?]{
What is dragged, for @tt{drag}, in at least one of these forms. It takes no files.}
@defproc[(request-drag-data [data drag-data?] [wanted (listof symbol?)] [on-answer (-> (or/c #f symbol?) any/c any)]) any]{
Asks for the first of @tt{wanted} that can be had of what was dropped. @tt{on-answer} is called with the form and its value, or with @racket[#f] twice. The form @racket['files] is refused.}

@bold{For a grid with many cells}

Each call into a part has a price, and a grid asks for every cell that it draws. These two make procedures for @tt{grid-source} that keep what the part said, for as long as the signal, which is the source's @tt{#:revision},
has the same value.

@defproc[(kept-while [revision signal?] [proc (or/c (-> any/c any/c) (-> any/c any/c any/c))]) procedure?]{
For @tt{#:rows} and @tt{#:columns}, where @tt{proc} is given the signal's value, and for @tt{#:row-label} and @tt{#:column-label}, where it is given the row or column too. For @tt{#:merges} it is given the range that is asked about.}
@defproc[(cell-by-block [revision signal?] [proc (-> any/c exact-nonnegative-integer? exact-nonnegative-integer? any/c)]) procedure?]{
For @tt{#:cell}, @tt{#:align}, @tt{#:editable?} and @tt{#:cell-style}: @tt{proc} is given the signal's value, a row and a column. It is asked for the cells round about at the same time, so also for some that do not show, and for some past the
last row or column, for which it must give something too.}


@example[#:libraries '(rackmac/elements rackmac/shell) #:needs '((view elements))]|{
(define clock
  (element-view "Clock" (lambda () (text (signal-map (lambda (seconds) (format "~a s" seconds)) (signal 0))))))
(element-view? clock)
(register! 'panel 'clock (panel "Clock" 'right clock))
(define sheet (signal (vector "one" "two" "three")))
(define source
  (grid-source #:revision sheet
               #:rows (kept-while sheet (lambda (its) (vector-length its)))
               #:columns (lambda () 1)
               #:cell (cell-by-block sheet (lambda (its r c) (if (and (< r (vector-length its)) (= c 0)) (vector-ref its r) "")))))
(grid-source-cell source 1 0)
(define data (drag-data #:text "hello"))
(drag-data? data)
(with-handlers ([exn:fail? exn-message]) (drag-data #:files '("~/todo.md")))
(with-handlers ([exn:fail? exn-message]) (read-picture "~/todo.md"))
(define target
  (drop-target #:over (lambda (event) 'copy)
               #:on-drop (lambda (event action) (request-drag-data (drop-event-data event) '(text) (lambda (form given) (void))))))
(drop-target? target)
}|
@bold{What is Rally's.} Its manual, @tt{rally/rally/scribblings/rally.scrbl}, says what each of these takes and gives. @tt{docs/ELEMENTS.md}, section 5, says which names of
Rally's are left out, and why.

@passed-on["rackmac/elements" "../../rackmac-elements/elements.rkt"]
@passed-on["rackmac/editor" "../../rackmac-elements/editor.rkt"]

@program["docs/guide/parts/task-list/main.rkt"]

@; ------------------------------------------------------------------------------------------------
@section[#:tag "shell"]{rackmac/shell}
@declare-exporting[rackmac-shell/entries]

The shell is the window. These are the values a part and the window exchange. A part’s code runs as that part, with the grants it was given. A part reads a document and draws its look through those grants.

@bold{For the window.} Things with the same @tt{group} stand together, and @tt{order} says which comes first.

@defproc[(panel [title string?] [place (or/c 'sidebar 'right 'bottom)] [content (or/c view? (-> context? any/c))]
           [#:type type (or/c #f symbol?) #f] [#:current current (or/c #f (-> context? any/c)) #f] [#:activate-on activate-on (or/c 'double 'click) 'double]
           [#:columns columns (or/c #f (listof list?)) #f] [#:empty empty string? "Nothing to show"] [#:renames renames (or/c #f symbol? (listof symbol?)) #f]
           [#:ticks ticks (or/c #f symbol?) #f]) panel?]{
Something beside the documents, which the View menu lists. @tt{content} is a view, or a procedure whose value has the rows for its parts. The procedure is asked after each change while the panel shows, with the
context of the document in front. The options are for rows: @tt{type} is the presentation type whose default command opens one, and the part has to be one that may run it; @tt{current} gives the value whose row is the current one;
@tt{activate-on} says whether one click opens a row or two; each of @tt{columns} is a list of a title and a width or @tt{#f}; @tt{empty} is what shows when there are none; and @tt{renames} is the command that gives what a row stands for
another name, or a list of them, of which the first that takes it counts. F2 runs it, and when a name is all that it still asks for, that is typed in the row. @tt{ticks} is the command that a box in the row runs: each row whose value it takes has one, and Space ticks it too. The part has to be one that may run them.}
@deftogether[(@defproc[(panel? [v any/c]) boolean?]
              @defproc[(panel-title [p panel?]) string?]
              @defproc[(panel-place [p panel?]) (or/c 'sidebar 'right 'bottom)]
              @defproc[(panel-content [p panel?]) (or/c view? procedure?)]
              @defproc[(panel-type [p panel?]) (or/c #f symbol? procedure?)]
              @defproc[(panel-current [p panel?]) (or/c #f procedure?)]
              @defproc[(panel-activate-on [p panel?]) (or/c 'double 'click)]
              @defproc[(panel-columns [p panel?]) (or/c #f (listof list?))]
              @defproc[(panel-empty [p panel?]) string?]
              @defproc[(panel-renames [p panel?]) (or/c #f symbol? (listof symbol?))]
              @defproc[(panel-ticks [p panel?]) (or/c #f symbol?)])]{What a panel was made with.}
@defstruct*[menu-title ([label string?] [order exact-integer?])]{A menu of the menu bar, with @tt{&} before the letter that opens it.}
@defstruct*[menu-item ([what any/c] [menu symbol?] [group exact-integer?] [order exact-integer?])]{
A line in a menu. @tt{what} is the name of a command. @tt{menu} is the name of a menu, such as @racket['tools], or @racket['context] for a right click in a document.
There it is asked at the click, and @tt{what} can also be @racket['(choices correct-word)], an item for each of the first six values that the command's first argument could have there,
or @racket['(when-it-applies learn-word)], the command only where it applies, in place of a grey item. In a menu of the menu bar it is there and grey.}
@defstruct*[toolbar-item ([what any/c] [icon (or/c #f symbol?)] [group exact-integer?] [order exact-integer?])]{A button in the toolbar, with one of Rally's pictures, or with the command's title for @tt{#f}.}
@defstruct*[command-group ([title string?] [commands (listof symbol?)])]{
Commands that one key shows together, each with a letter. An argument with a few values to pick from, such as one of @racket[one-of-type] or @racket[boolean-type], is a choice in that menu, changed with a digit;
the others are asked for. The key runs @tt{show-command-group} with the group's name: @tt{(invocation-template 'show-command-group '(lines))}.}
@defstruct*[note-template ([name string?] [text string?])]{
A type of note that New from Template offers, an entry of the kind @tt{note-type}. @tt{text} is the note that new ones begin as. Its front matter says what is asked for and where they go, as section 16 of
@tt{docs/OUTLINE-FORMAT.md} describes. It is data, and nothing in it is run. A template of the person's own with the same name goes before it.}

@example[#:libraries '(rackmac/shell)]|{
(define visit (note-template "Site Visit" "---\ntemplate: true\ntype: Site Visit\nfield.on: today\n---\n# {{title}}\n"))
(register! 'note-type 'site-visit visit)
(note-template-name visit)
}|

@defstruct*[status-segment ([text (-> context? (or/c #f string?))] [command (or/c #f symbol?)] [order exact-integer?])]{
Words in the status line, asked for after each change, or @tt{#f} for none. A click runs @tt{command}.}
@defstruct*[settings-item ([label string?] [help (or/c #f string?)] [section string?] [order exact-integer?] [control any/c])]{
A line in Settings for the setting of the same name. It is offered for one kind of document too, unless the setting's scopes are only @racket['everywhere]. @tt{control} is @racket['switch], @racket['text], @racket['themes], which shows a picture of each theme and gives its name as a symbol, a list of @racket['number], the least and the most, or a list of @racket['choice] and pairs of a value and its name, or of @racket['choice-of] and a procedure that gives those pairs.}
@defstruct*[document-link ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [target string?] [words string?])]{
A link in a text: where it stands, where it leads as it is written there, and the words that show for it. Rackmac decides whether it may open.}
@defstruct*[(command-link document-link) ([command symbol?] [arguments list?])]{
A link that runs a command of the part that found it. @tt{target} is what a pointer that rests on it is told.}
@defstruct*[(pressed-link command-link) ()]{One that a click without a key presses, such as the box of a task. The pointer is told nothing about it.}
@defstruct*[margin-note ([title string?] [words string?] [position exact-nonnegative-integer?] [name (or/c string? #f)])]{
Something said about a place in a document, such as a comment. @tt{title} is who said it, or which note it is, and @tt{name} what your part knows it by.
A command with an argument of the type @tt{margin-note-type} that comes from the subject is offered for a row of the panel Comments.}

@defthing[margin-note-type presentation-type?]{The type of a @racket[margin-note], for an argument.}
@defstruct*[kept-version ([id exact-positive-integer?] [time exact-integer?] [size exact-nonnegative-integer?] [name (or/c string? #f)] [original? boolean?])]{
An earlier version of a document, as the service @tt{versions} lists it. @tt{time} is when it was saved, in seconds, @tt{name} what the person called it, and
@tt{original?} whether it is what the file was before Rackmac first wrote it. The rows of the panel Version History are such values.}
@defthing[kept-version-type presentation-type?]{The type of a @racket[kept-version], for an argument.}
@defproc[(part-check [check (-> any)]) (-> (or/c #f string?))]{A check that calls the procedure. It is wrong when that raises, as @racket[expect] does.}
@defproc[(expect [is any/c] [wanted any/c]) void?]{Raises, in words, when the first is not @racket[equal?] to the second. For a @racket[part-check].}
@defproc[(not-as-expected [is any/c] [wanted any/c]) (or/c #f string?)]{The same words, or @racket[#f] when they are equal.}
@defproc[(command-check [command symbol?] [before string?] [after string?] [#:select select (or/c #f (list/c exact-nonnegative-integer? exact-nonnegative-integer?)) #f]
                        [#:kind kind symbol? 'text] [#:arguments arguments list? '()]) command-check?]{
A check that runs a command in a document of the kind with the text @tt{before}, and looks whether its text is @tt{after} then. The document shows in no tab. Without
@tt{select} the caret is at its start. The kind has to be one of text.}
@defproc*[([(command-check? [v any/c]) boolean?] [(command-check-command [check command-check?]) symbol?] [(command-check-before [check command-check?]) string?] [(command-check-after [check command-check?]) string?]
           [(command-check-select [check command-check?]) (or/c #f list?)] [(command-check-kind [check command-check?]) symbol?] [(command-check-arguments [check command-check?]) list?])]{What was said of it.}
@defproc[(time-in-words [seconds exact-integer?] [now exact-integer? (current-seconds)]) string?]{A time as the person reads it, such as "Yesterday, 14:05".}
@defstruct*[document-pane ([view any/c] [value any/c] [derived any/c] [chosen! (-> any/c any)] [commands! (-> (hash/c symbol? procedure? #:immutable #t) any)]
                           [attach! (-> any/c any)] [run! (->* (symbol?) () #:rest list? any)] [goes! (-> (-> any/c any) any)]
                           [place-left (-> any/c)] [keep-place! (-> (listof (or/c symbol? string? exact-integer? #f)) any)]
                           [leaving! (-> any)] [follow-link! (-> string? string? any)])]{
What an entry of @tt{document-view} is given, for the window's thread. @tt{value} and @tt{derived} are signals of the document's value and of what was worked out from it.
Tell @tt{chosen!} what is chosen, which Copy takes, or @racket[#f]. @tt{commands!} takes the commands that the view does itself while it has the keyboard, by name. One named @tt{finish-typing} is called
before the document is saved or closed. It puts what is still being typed, such as in a cell, in the document, and gives whether that was done. @tt{attach!} is given each
element that has the keyboard, once. @tt{run!} runs a command of the part's as the person's own act, and gives @racket['done], @racket['running], or in words why it failed.
@tt{goes!} takes what the view does to go to a place that the kind's entry of @tt{searched-places} named. When one is waiting, it is called with it at once.
@tt{keep-place!} is told where the person is, such as @tt{'("Costs" 11 2)}, in the form that @tt{goes!} takes. Go Back uses it too, and @tt{place-left} gives that when the file is opened again, after Rackmac was closed or with Reopen Closed Tab, or
@racket[#f]. The file may have changed since, so look whether it has that place.
@tt{follow-link!} is for a link that the person clicked or pressed in the view: it takes the target as the file has it and the words that show for it, and opens it by the rules for all links, so the person is asked first when the
words name another address. @tt{leaving!} is for a link to a place in the same document: call it right before the view goes there, and Go Back leads to where the person was.}

@deftogether[(@defproc[(chosen-value [title (or/c string? (-> string?))] [text (or/c string? (-> string?))] [data any/c]) chosen-value?]
              @defproc[(chosen-value? [v any/c]) boolean?]
              @defproc[(chosen-value-in [context any/c] [its? (-> any/c any/c)]) any/c]
              @defproc[(chosen-value-data [v any/c] [its? (-> any/c any/c)]) any/c])]{
What is chosen in a view of the part's own, for @tt{chosen!} of a @racket[document-pane]. Menus show its title, and Copy takes its text. A procedure in place of either is called when somebody asks, and
runs as the part. @tt{data} is what the part knows the choice by. Only the part that made the value gets it back: @racket[chosen-value-in] gives that of the first one chosen where a command was run which
@tt{its?} takes, and @racket[chosen-value-data] that of a value the command was given. Both give @racket[#f] for none.}
@defproc[(margin-of [context context?]) (or/c #f list?)]{What of its document is edited in a page where a command was run: a list of its place and where the selection in it starts and ends, or @racket[#f] when it is the
text itself. The place is a pair of @racket['edge] and the @tt{name} of a @racket[page-edge], or of @racket['foot] and a name of @tt{page-feet}. The context's selection is that of the text all the while.}
@defproc[(tell-person! [words string?] [#:level level (or/c 'info 'warning) 'warning]) void?]{Says a sentence in the line of messages, as a warning unless @racket[level] is @racket['info], after the message of the command that is at work. For what a person should know of something that was done; raise an error for what was not.}

@example[#:libraries '(rackmac/shell)]|{
(struct cells (row count))
(define two (chosen-value "Row 3" (lambda () "Tea\t3.50") (cells 3 2)))
(chosen-value? two)
(cells-count (chosen-value-data two cells?))
(define (count-cells context)
  (define its (chosen-value-in context cells?))
  (tell-person! (format "~a cells are chosen." (if its (cells-count its) 0))))
(register! 'command 'count-cells
           (make-command 'count-cells count-cells #:title "Count Cells" #:help "Says how many cells are chosen."
                         #:applies (lambda (context) (and (chosen-value-in context cells?) #t))))
}|

@example[#:libraries '(rackmac/shell)]|{
(define (say-where context)
  (define open (margin-of context))
  (tell-person! (if open (format "The caret is at ~a of a text in the margin." (list-ref open 2)) "The caret is in the text.")))
(register! 'command 'say-where (make-command 'say-where say-where #:title "Say Where" #:help "Says which text is edited."))
}|

@example[#:libraries '(racket/list rackmac/elements rackmac/shell rackmac/text) #:needs '((documents read) (view elements))]|{
(register! 'command 'tidy-lines
           (make-command 'tidy-lines (lambda (context) (void)) #:title "Tidy Lines" #:help "Puts the chosen lines in order."))
(register! 'setting 'example.sort (make-setting-spec 'example.sort symbol? 'up #:doc "Which way lines are sorted."))
(register! 'menu 'example (menu-title "E&xample" 90))
(register! 'menu-item 'tidy-lines (menu-item 'tidy-lines 'example 30 10))
(register! 'toolbar-item 'tidy-lines (toolbar-item 'tidy-lines 'arrow-sort 30 10))
(register! 'status-segment 'sorted (status-segment (lambda (context) "Sorted") 'tidy-lines 50))
(register! 'command-group 'example (command-group "Example" '(tidy-lines)))
(register! 'settings-item 'example.sort
           (settings-item "Sort lines" "Which way the lines go." "Example" 10 '(choice (up . "Up") (down . "Down"))))
(define (long-lines context)
  (list (panel-item 1 '("The first line" "120") #f '() #f)))
(define lines (panel "Long Lines" 'bottom long-lines #:columns '(("Line" #f) ("Length" 80)) #:empty "No line is long"))
(register! 'panel 'long-lines lines)
(panel? lines)
(list (panel-title lines) (panel-place lines) (panel-empty lines) (panel-activate-on lines) (panel-columns lines))
(list (panel-type lines) (panel-current lines) (panel-renames lines) (panel-ticks lines) (procedure? (panel-content lines)))
(define (headings record)
  (if (eq? (document-record-kind record) 'log) (list (outline-entry 1 "The beginning" 0)) '()))
(register! 'text-outline 'log headings #:scope (in-kind 'log))
(define log-words (kind-words "Log" "Logs" "New &Log" 50))
(register! 'kind-words 'log log-words)
(list (kind-words-name log-words) (kind-words-order log-words))
(define counted (beside-view 'line-count 'without-count #f (lambda (p caret go! alone?) (element-view "Line count" (lambda () (text "3 lines"))))))
(register! 'text-beside 'log counted #:scope (in-kind 'log))
(list (beside-view? counted) (beside-view-when counted) (beside-view-off counted) (beside-view-alone counted) (procedure? (beside-view-make counted)))
(define foot (page-edge 'footer 'default (make-document (string->rope "Page 1\n") '((0 7 align center))) '((5 6 page)) 48 #f))
(define annex (paper-look 1123 794 '(96 96 96 96) 1 #f #f #f '() 'both (hash)))
(define a4 (paper-look 794 1123 '(96 96 96 96) 1 1 #f #f (list foot) 'both (hash 1 annex)))
(register! 'text-pages 'log (lambda (record) a4) #:scope (in-kind 'log))
(list (paper-look-width a4) (paper-look-margins a4) (page-edge-side foot) (page-edge-numbers foot))
(register! 'edge-decorations 'log (lambda (document) '()) #:scope (in-kind 'log))
(define cover (paper-section 0 120 'next #f a4))
(register! 'paper-sections 'log (lambda (record) (list cover)) #:scope (in-kind 'log))
(list (paper-section-from cover) (paper-section-to cover) (paper-section-start cover) (paper-section-number cover) (eq? (paper-section-look cover) a4))
(define (links record position)
  (document-link 0 4 "https://www.example.org/" "here"))
(register! 'text-links 'log links #:scope (in-kind 'log))
(define opens-it (command-link 0 4 "What came with it" "letter.pdf" 'tidy-lines '()))
(define box (pressed-link 0 3 "" "[ ]" 'sort-lines '()))
(map document-link-words (list opens-it box))
(define remark (margin-note "A. Doe" "Is this so?" 12 "comment 1"))
(margin-note-words remark)
(define sent (kept-version 3 1790000000 5120 "Sent to the client" #f))
(list (kept-version-name sent) (string? (time-in-words (kept-version-time sent))))
(define sum (part-check (lambda () (expect (+ 1 1) 2))))
(register! 'part-check "adds" sum)
(list (sum) (not-as-expected 1 2))
(define tidies (command-check 'tidy-lines "b\na" "a\nb" #:select '(0 3)))
(register! 'part-check "puts lines in order" tidies)
(list (command-check? tidies) (command-check-command tidies) (command-check-before tidies) (command-check-after tidies) (command-check-select tidies) (command-check-kind tidies) (command-check-arguments tidies))
}|

@defstruct*[paper-look ([width (and/c real? positive?)] [height (and/c real? positive?)] [margins (list/c (>=/c 0) (>=/c 0) (>=/c 0) (>=/c 0))] [line-spacing (real-in 1 3)]
                                          [first-number (or/c #f exact-nonnegative-integer?)] [first-page? boolean?] [even-pages? boolean?] [edges (listof page-edge?)]
                                          [paragraph-space (or/c 'both 'larger)] [sections (hash/c exact-nonnegative-integer? paper-look? #:immutable #t)])]{
The pages that a document is shown on, for @tt{text-pages}. Sizes are in pixels at the usual size of the text, 96 to the inch, and @tt{margins} are those at the top, the right, the bottom and the left.
@tt{first-number} is the number of the first page, or @tt{#f} for 1, and in a section for the one after the page before. With @tt{first-page?} or @tt{even-pages?}, that page or those pages have headers and footers of their own, or none.
@tt{paragraph-space} is @racket['both] where the space after a paragraph and the one before the next are both left between them, and @racket['larger] where the larger one is, as in Word. It counts on one long page too.
@tt{sections} are the pages of parts that differ, such as an annex on its side. A part starts a page with the paragraph whose break has its number as the property @tt{section}, and goes on to the next one that does;
a number that is not in the hash starts nothing. The first part needs none.}
@defstruct*[paper-section ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [start (or/c 'next 'even 'odd)] [number (or/c #f exact-nonnegative-integer?)] [look paper-look?])]{
A part of a document that is printed on paper of its own, for @tt{paper-sections}. It starts on the next page, or on the next that has an even or an odd number; @tt{number} is what its first page has, or @tt{#f} where the numbers go on.}

@defstruct*[kind-words ([name (or/c string? (-> (listof symbol?) string?))] [several (or/c #f string?)] [new (or/c #f string?)] [order real?])]{
What the window says of a kind of document, for @tt{kind-words}. @tt{name} is what the status line has, or a procedure of the view's modes that gives it. @tt{several} is what such
documents are called in the Settings window, where they can have settings of their own, or @tt{#f} where that is not offered. @tt{new} is the title of an entry in the File menu
that makes an empty one, or @tt{#f}; @tt{order} is its place among those.}

@defstruct*[beside-view ([when symbol?] [off symbol?] [alone (or/c #f symbol?)]
                          [make (-> document-pane? any/c (->* (exact-nonnegative-integer?) (exact-nonnegative-integer?) any) boolean? any/c)])]{
What stands beside the text of a document, for @tt{text-beside}, such as the slides that a note makes. @tt{when} is the name of an entry of @tt{derived}: it shows for a document of which that gives
something. @tt{off} is a mode of the view in which it does not show, and @tt{alone} one in which it shows in place of the text, or @tt{#f}. @tt{make} gives the view. It is given a @tt{document-pane}, a signal of where the caret is, a procedure that puts the caret somewhere,
or with a second place selects what is between the two, and whether it shows alone.}

@defstruct*[page-edge ([side (or/c 'header 'footer)] [on (or/c 'default 'first 'even)] [text document?] [numbers list?] [distance (or/c #f (>=/c 0))] [name (or/c #f string?)])]{
A header or footer, and which pages it is on. @tt{text} is a document, whose look comes from @tt{edge-decorations}. @tt{numbers} says which of its words are the number of the page, or how many pages there are: a list of two places
and @tt{'page} or @tt{'pages} each. @tt{distance} is how far it is from the edge of the paper, @tt{#f} for the middle of the margin.
One with a distance that needs more than its margin moves the text of its page away. @tt{name} is what its document calls it when it is edited in the page, with @tt{margin-typing}, or @tt{#f} for one that is only shown.}

@bold{For the services}

@defstruct*[candidate ([key exact-nonnegative-integer?] [title string?] [detail (or/c #f string?)] [help (or/c #f string?)])]{
Something to pick. @tt{detail} is a few words beside it, and @tt{help} a sentence shown while it is chosen.}
@defstruct*[pick-request ([title string?] [prompt string?] [problem (or/c #f string?)] [candidates (listof candidate?)] [typed? boolean?]
                                            [initial string?])]{
What the picker is asked. @tt{problem} is what was wrong with the answer before. With @tt{typed?}, what is typed is an answer too. @tt{initial} is what the field has at first.}
@defstruct*[(picking pick-request) ([find (-> string? (listof candidate?))] [at! (-> (or/c #f candidate?) any)])]{
What the picker is given: a @racket[pick-request] with two procedures. @tt{find} gives the candidates that go with what is typed, the best first. Call @tt{at!} with the
candidate that is highlighted, or @tt{#f}, and a right click there offers the commands that take what it stands for.}
@defstruct*[matcher ([title string?] [rank (-> string? (listof string?) (listof (or/c #f real?)))])]{
A way to match what is typed with what can be picked, which the person chooses in Settings by its title. @tt{rank} is given what is typed and all the titles. It gives a
number for each, the best the highest, or @tt{#f} for one that does not match. If it fails, Rackmac's own way is used.}
@defstruct*[key-row ([keys (non-empty-listof string?)] [shown (listof string?)] [title string?])]{A key, or several in a row, and the title of the command they run. @tt{shown} is how this system writes them.}
@defstruct*[key-step ([state any/c] [keys (or/c #f (non-empty-listof string?))] [hint (or/c #f string?)])]{
What a key does: the state after it, the keys of the row that is run or @tt{#f}, and what the status line says then.}
@defstruct*[menu-heading ([name symbol?] [title string?])]{A menu of the menu bar.}
@defstruct*[offered ([key exact-nonnegative-integer?] [kind (or/c 'command 'document 'edit 'panel)] [name symbol?] [title string?] [menu (or/c #f symbol?)] [group real?])]{
Something for a menu or the toolbar. @tt{menu} is the one it asks to be in. Those with the same @tt{group} belong together.}

@example[#:libraries '(rackmac/shell) #:provides '(menus keys status session)]|{
(define (by-menu headings things)
  (for/list ([h (in-list headings)])
    (menu-section (menu-heading-title h)
                  (for/list ([o (in-list things)] #:when (eq? (offered-menu o) (menu-heading-name h))) (offered-key o)))))
(by-menu (list (menu-heading 'file "&File")) (list (offered 1 'command 'save "Save" 'file 10)))
(provide-service! 'menus #:menu-bar by-menu #:context-menu (lambda (things) (map offered-key things)))

(define (keys state rows)
  (for/hash ([r (in-list rows)] #:when (null? (cdr (key-row-keys r))))
    (values (car (key-row-keys r)) (key-step #f (key-row-keys r) #f))))
(hash-count (keys #f (list (key-row '("Mod+S") '("⌘S") "Save"))))
(provide-service! 'keys keys)

(define (status segments) (map offered-segment-name segments))
(status (list (offered-segment 'message #f) (offered-segment 'words #t)))
(provide-service! 'status status)

(register! 'matcher 'begins
           (matcher "Titles that begin with it"
                    (lambda (typed titles)
                      (for/list ([t (in-list titles)]) (and (regexp-match? (regexp (string-append "^" (regexp-quote typed))) t) 1)))))
(define plum (candidate 1 "Plum" "a fruit" #f))
(define asked (picking "Fruit" "Which fruit" #f (list plum) #f "" (lambda (typed) (list plum)) void))
(pick-request? asked)
(pick-request-title asked)
(map candidate-title ((picking-find asked) "pl"))

(provide-service! 'session #:keep (lambda (places) places) #:bring-back (lambda (places) places))
(place-path (place 1 "/notes/todo.md" '((0 . 0)) 0 #f))
}|

@defstruct*[offered-segment ([name symbol?] [clicks? boolean?])]{
Something for the status line, by the name it was registered with. What it says is not told. @tt{clicks?} says whether a click runs something.}
@defstruct*[menu-section ([title string?] [entries list?])]{A menu with its entries.}
@deftogether[(@defproc[(derived [compute (-> any/c any/c)] [pause exact-nonnegative-integer?] [#:of of (or/c 'value 'record) 'value] [#:when when (or/c #f symbol?) #f] [#:paper? paper? boolean? #t]) derived?]
              @defproc[(derived? [v any/c]) boolean?]
              @defproc[(derived-compute [d derived?]) (-> any/c any/c)]
              @defproc[(derived-pause [d derived?]) exact-nonnegative-integer?]
              @defproc[(derived-of [d derived?]) (or/c 'value 'record)]
              @defproc[(derived-when [d derived?]) (or/c #f symbol?)]
              @defproc[(derived-paper? [d derived?]) boolean?]
              @defproc[(derive-again! [name symbol?]) void?])]{
Something the part that owns the feature works out from a document's value, once nothing has changed for @tt{pause} milliseconds. The part’s code runs as that part. The result is found in @racket[document-record-derived], under the entry's name, and by a command or the status line with @racket[context-derived].
With @racket[#:of] @racket['record] the procedure is given the document's record, which also says its kind. @racket[#:when] names a setting that is on or off: where it is off, nothing is worked out. @racket[derive-again!] has what the entries of
that name give worked out again in every document, for one that rests on something else too, such as a list of words that has a new one.
Print and Export as PDF wait for all that can show on paper. Say @racket[#:paper?] @racket[#f] for what only marks something on the screen, such as misspelled words.}

@example[#:libraries '(rackmac/shell rackmac/text) #:needs '((documents read))]|{
(register! 'derived 'length (derived (lambda (document) (rope-length (document-text document))) 200))
(define (long? record)
  (> (hash-ref (document-record-derived record) 'length 0) 1000))
(define (marks record)
  (if (and (long? record) (document-name record)) (list) '()))
(register! 'text-decorations 'long marks)
(define (length-in-words context)
  (define length (context-derived context 'length))
  (and length (format "~a characters" length)))
(register! 'status-segment 'length (status-segment length-in-words #f 60))
(derive-again! 'length)
(define lines (derived (lambda (record) 1) 200 #:of 'record))
(list (derived? lines) (derived-of lines) (derived-when lines) (derived-paper? lines) (derived-pause lines) ((derived-compute lines) (hash)))
}|
@defproc[(document-record-kind [record any/c]) symbol?]{The kind of an open document, for @tt{text-outline} and @tt{text-decorations}, which are given its record.}
@defproc[(document-record-value [record any/c]) any/c]{Its value.}
@defproc[(document-record-derived [record any/c]) hash?]{What was worked out from it.}
@defproc[(document-name [record any/c]) (or/c #f string?)]{What its file is called, without the folder. @racket[#f] when it has no file.}
@defstruct*[arrived-file ([name string?] [target string?] [beside? boolean?] [picture? boolean?])]{A file that was put in a text, for a procedure under @tt{text-arrivals}. @racket[target] is what a link
to it says, from the folder of the text. @racket[beside?] says whether the file is in that folder itself, and @racket[picture?] whether it can show in the text.
@example[#:libraries '(rackmac/shell)]|{
(define came (arrived-file "Plan 1.pdf" "Plan%201.pdf" #t #f))
(format "[~a](~a)" (arrived-file-name came) (arrived-file-target came))
}|}

@defstruct*[outline-entry ([level exact-positive-integer?] [title string?] [position exact-nonnegative-integer?])]{A heading, and where it is in the text.}
@defstruct*[panel-item ([key any/c] [cells (listof string?)] [value any/c] [children list?] [open? boolean?])]{
A row for a side panel. @tt{cells} are its words, the title first. @tt{value} is what commands are given for it. @tt{children} are the rows below it, which show at first when it is @tt{open?}.}
@defstruct*[panel-row ([key any/c] [cells (listof string?)] [children list?] [open? boolean?] [opens? boolean?] [box? boolean?])]{A row as the service @tt{panels} is given it. @tt{opens?} says whether opening it does something, and @tt{box?} whether it has a box to tick.}
@defstruct*[panel-request ([title string?] [columns (or/c #f list?)] [activate-on (or/c 'double 'click)] [empty string?] [rows any/c] [source any/c] [at any/c] [chosen any/c]
                                             [finding? any/c] [open (-> any/c any)] [ticked any/c] [tick! (or/c #f (-> any/c any))])]{
What @tt{panels} is asked to draw. @tt{rows}, @tt{source}, @tt{at}, @tt{chosen} and @tt{finding?} are signals. The view sets @tt{at}, the key of the row the keyboard is at, and @tt{chosen}, the set of the chosen rows' keys.
@tt{open} does what opening the row with a key does. @tt{tick!} does what ticking its box does, or is @tt{#f} in a panel without boxes, and @tt{ticked} is a signal of the set of the keys whose box was just ticked.}
@defstruct*[pane ([view any/c] [text any/c] [selection any/c] [decorations any/c] [font any/c] [wrap? any/c] [line-spacing any/c] [paragraph-space any/c] [pages any/c] [zoom any/c] [gutter any/c] [keys any/c] [read-only? any/c] [scroll (-> any/c)] [edit! (-> list? any)]
                                    [replace! (-> list? any)] [find-apart! procedure?] [found! (-> any/c any)] [list! (-> string? list? any)] [selected! (-> any/c any)] [scrolled! (-> any/c any)] [counted! (-> exact-positive-integer? any)] [margin! (-> any/c any)] [zoom! (-> real? any)] [attach! (-> any/c any)]
                                    [key-did! (-> symbol? boolean? any)])]{
What @tt{editor} is given for one view of a text. From @tt{text} to @tt{read-only?} they are signals. The procedures say what the person did: @tt{edit!} and @tt{replace!} take a list of edits, and the second makes a step of undo of its own.
@tt{paragraph-space} is for a @tt{text-view}'s @tt{#:paragraph-space}. @tt{pages} has a @tt{page-setup} of @tt{rackmac/editor}, or @tt{#f} for one long page, @tt{zoom} says how many times as large the pages are shown, for its @tt{#:zoom}, and @tt{counted!} is told how many pages there are. @tt{margin!} is told by its @tt{#:on-margin} of the text that is edited in a page. @tt{gutter} has the columns beside the text, for a @tt{text-view}'s @tt{#:gutter}: one for the numbers of the lines, or none. @tt{keys} has the keys that type something else in this text, for its @tt{#:keymap}.
@tt{find-apart!} takes a @tt{text-search}, a text, the replacement and a procedure, and looks for a pattern without holding the window up. The procedure gets a list of places, each with from, to and the words to
put there, or @tt{'stopped}, or @tt{'late} when it took more than ten seconds. The result is a procedure that ends the search.
@tt{found!} takes the decoration source that marks what Find looks for, or @tt{#f} when it marks nothing. What stands in the text, such as a table of a note, marks the same words.
@tt{list!} takes what was looked for and the places that have it, pairs of from and to, and lists them in the panel of the searches.
@tt{attach!} is given the element that has the text, once. @tt{key-did!} is told when a key moved the caret or deleted something, by the name in @tt{text-commands}, and whether it selected on the way; without that a
recording does not have it.}
@defstruct*[place ([view exact-positive-integer?] [path string?] [ranges (non-empty-listof pair?)] [main exact-nonnegative-integer?] [scroll any/c])]{
A file that is open in a view, for @tt{session}: what is selected in it, which range is the main one, and how far down it is.}

@defstruct*[open-task ([text string?] [note string?] [due (or/c #f string?)] [days (or/c #f exact-integer?)] [warn (or/c #f exact-nonnegative-integer?)] [starts (or/c #f exact-integer?)]
                                  [priority (or/c #f 'highest 'high 'medium 'low 'lowest)] [state (or/c 'open 'in-progress)] [waits (listof string?)])]{
A task in one of the person's notes, for @tt{today}. @tt{due} is its day in words, and @tt{days} how many days away that is, less than 0 when it is late. It wants to be seen @tt{warn} days before, and
not before @tt{starts} days from now. @tt{waits} has the names of what has to be done before it. This part shows the tasks by note instead:}

@example[#:libraries '(rackmac/shell racket/list) #:provides '(today)]|{
(define (by-note tasks)
  (define numbered (for/list ([t (in-list tasks)] [n (in-naturals)]) (cons n t)))
  (for/list ([its (in-list (group-by (lambda (p) (open-task-note (cdr p))) numbered))])
    (define note (open-task-note (cdr (first its))))
    (panel-item note (list note "") #f
                (for/list ([p (in-list its)]) (panel-item (open-task-text (cdr p)) (list (open-task-text (cdr p)) (or (open-task-due (cdr p)) "")) (car p) '() #f))
                #t)))
(provide-service! 'today by-note)
(define call (open-task "Call Bob" "Lease" "Friday" 3 #f #f 'high 'open '()))
(map panel-item-cells (by-note (list call)))
(list (open-task-days call) (open-task-warn call) (open-task-starts call) (open-task-priority call) (open-task-state call))
}|

@defstruct*[calendar-request ([month any/c] [marks any/c] [today any/c] [chosen any/c] [turn! (-> exact-integer? (integer-in 1 12) any)] [choose! (-> string? any)] [in-words (-> string? string?)])]{
What @tt{calendar} is asked to draw. The first four are signals: the year and the month that show, as a pair; a hash from each day of that month with something due to how many things; today; and the day that the panel Today shows, or @tt{#f}.
A day is @tt{"2027-01-08"}. @tt{turn!} shows another month, @tt{choose!} shows a day in Today, and @tt{in-words} gives the whole of a day as this computer writes it.}

@example[#:libraries '(rackmac/shell)]|{
(define request (calendar-request '(2027 . 1) (hash "2027-01-08" 2) "2027-01-04" #f void void values))
(define (due-on day) (hash-ref (calendar-request-marks request) day 0))
(list (calendar-request-month request) (due-on "2027-01-08") (due-on (calendar-request-today request)))
}|

@defstruct*[text-task ([place exact-nonnegative-integer?] [title string?] [due (or/c #f string?)] [start (or/c #f string?)] [warn (or/c #f exact-nonnegative-integer?)]
                       [priority (or/c #f 'highest 'high 'medium 'low 'lowest)] [state (or/c 'open 'in-progress)])]{
An open task in a text of a part's own kind. @tt{place} is in its line. @tt{due} and @tt{start} are days, such as @tt{"2027-01-08"}, and @tt{warn} is how many days before it is due it wants to be seen.}
@defstruct*[task-format ([find (-> string? (listof text-task?))]
                         [change (-> string? exact-nonnegative-integer? (or/c 'done 'in-progress 'cancelled (list/c 'due (or/c #f string?))) (or/c string? list?))]
                         [add (or/c #f (-> string? text-task? list?))]
                         [dates (or/c #f (-> string? (listof text-date?)))])]{
What an entry of the kind @tt{text-tasks} holds, under the name of the part's own kind of text. Rackmac lists files of that kind in the person's folders of notes, reads them, with what is open
and not saved, and shows their tasks in Today. @tt{change} is given a text, the place of a task and what is to become of it. It gives edits, each @tt{(list from to words)}, or words for the person that say why it cannot be.
@tt{add} is given a text and a task that Capture has for it, with place 0, and gives the edits that put it there; with it, such a file can be chosen as the Inbox in Settings.
@tt{dates} gives what has a day in a text: Rackmac reminds of what has a time as well, as it does for notes, and writes all of it with Export Dates to a Calendar File. So a part needs no timer and no notification of its own.
The part opens no file. It is called on a thread beside the window's:}

@example[#:libraries '(racket/list rackmac/shell) #:needs '((notes tasks))]|{
(define (places text) (map car (regexp-match-positions* #px"(?m:^\\[ \\] )" text)))
(define (find text)
  (for/list ([at (in-list (places text))])
    (text-task at (car (regexp-match #rx"[^\n]*" text (+ at 4))) #f #f #f #f 'open)))
(define (change _text place what)
  (if (eq? what 'done) (list (list (+ place 1) (+ place 2) "x")) "A task list only knows open and done."))
(define (add text task) (list (list 0 0 (string-append "[ ] " (text-task-title task) "\n"))))
(register! 'document-kind 'errands (make-text-kind 'errands #:doc "A list of errands." #:files '("*.errands")))
(define (dates text) (for/list ([t (in-list (find text))]) (text-date (text-task-place t) (text-task-title t) 'on #t "2027-01-08" 540 #f #f #f)))
(define errands (task-format find change add dates))
(register! 'text-tasks 'errands errands)
(define t (car (find "Today:\n[ ] Call the printer\n")))
(list (text-task-place t) (text-task-title t) (text-task-due t) (text-task-start t) (text-task-warn t) (text-task-priority t) (text-task-state t))
((task-format-change errands) "" (text-task-place t) 'done)
(task-format-find errands)
((task-format-add errands) "" t)
(define d (first ((task-format-dates errands) "[ ] Call the printer\n")))
(list (text-date-place d) (text-date-title d) (text-date-what d) (text-date-task? d) (text-date-day d) (text-date-time d) (text-date-end-time d) (text-date-repeats d) (text-date-lead d))
}|

@defstruct*[text-date ([place exact-nonnegative-integer?] [title string?] [what (or/c 'on 'due)] [task? boolean?] [day string?] [time (or/c #f exact-nonnegative-integer?)] [end-time (or/c #f exact-nonnegative-integer?)]
                       [repeats (or/c #f (list/c exact-positive-integer? (or/c 'day 'week 'month 'year)))] [lead (or/c #f exact-nonnegative-integer?)])]{
What has a day in a text of a part's own kind, and is not done. @tt{what} is @racket['due] for a deadline. Times are minutes after midnight. An event that repeats, for which @tt{task?} is
@racket[#f], comes back by itself; a task does when its text changes. @tt{lead} is how many minutes before its time the text itself asks to be reminded; for @racket[#f] the setting Remind me says it.}
@defstruct*[section-format ([find (-> string? exact-nonnegative-integer? (or/c #f (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))]
                            [headings (-> string? (listof outline-entry?))]
                            [move (-> string? exact-nonnegative-integer? string? (or/c #f exact-nonnegative-integer?) (or/c string? (list/c exact-nonnegative-integer? string?)))])]{
What an entry of the kind @tt{text-sections} holds, under the name of the part's own kind of text. With it the command Move Heading To works in such files: Rackmac offers the headings of this file and of
those in the person's folders of notes, which are listed because the kind has @tt{text-tasks} too, and writes both files. @tt{find} gives where the section that a place is in begins and ends, with all under its heading, and its title. @tt{move} is given a text, a place
in the section, the text that it goes to and the place of the heading there that it goes under, or @racket[#f] for the top level. It gives where in that text it goes and the words that are put there, or
words for the person that say why it cannot be. In the same file, the text that it goes to is given without the section. All three are called on a thread beside the window's:}

@example[#:libraries '(racket/list racket/string rackmac/shell) #:needs '((notes tasks))]|{
;; one line is a section, and all are at the top level
(define (starts text) (cons 0 (filter (lambda (i) (< i (string-length text))) (map cdr (regexp-match-positions* #rx"\n" text)))))
(define (find text place)
  (define from (last (filter (lambda (i) (<= i place)) (starts text))))
  (define line (car (regexp-match #rx"[^\n]*\n?" text from)))
  (list from (+ from (string-length line)) (string-trim line)))
(define (headings text) (for/list ([i (in-list (starts text))]) (outline-entry 1 (third (find text i)) i)))
(define (move text place to under)
  (list (if under (second (find to under)) (string-length to)) (string-append (third (find text place)) "\n")))
(register! 'document-kind 'lines (make-text-kind 'lines #:doc "A list of lines." #:files '("*.lines")))
(define lines (section-format find headings move))
(register! 'text-sections 'lines lines)
((section-format-find lines) "One\nTwo\n" 5)
(map outline-entry-title ((section-format-headings lines) "One\nTwo\n"))
((section-format-move lines) "One\nTwo\n" 5 "Three\n" #f)
}|

@defstruct*[archive-format ([finished (-> string? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))]
                            [archive (-> string? (non-empty-listof exact-nonnegative-integer?) string? (or/c string? (list/c (or/c #f string?) string? (-> string? (list/c exact-nonnegative-integer? string?)))))])]{
What an entry of the kind @tt{text-archives} holds, under the name of the part's own kind of text. @tt{finished} gives the sections that are done, in order and none inside another, each as @tt{find} of a @racket[section-format] does.
@tt{archive} is given a text, the places of the sections that go and the file's name. It gives the name of the file that they go to, or @racket[#f] for the same one; what that file begins with when it is made; and a procedure
that is given its text, without the sections, and gives where they go and the words that are put there. Or it gives words for the person that say why it cannot be. The file is beside the other, and is of its kind or has a name that begins with
the other's: Rackmac writes no other. Archive Heading needs a @tt{text-sections} of the kind too.}

@example[#:libraries '(racket/string racket/list rackmac/shell) #:needs '((notes tasks))]|{
;; a line that begins with x is done
(define (finished text) (for/list ([m (in-list (regexp-match-positions* #px"(?m:^x [^\n]*\n)" text))]) (list (car m) (cdr m) (substring text (+ (car m) 2) (sub1 (cdr m))))))
(define (archive text places name)
  (define (line place) (car (regexp-match #rx"[^\n]*\n" text place)))
  (list (string-append name ".done") "" (lambda (there) (list (string-length there) (string-append* (map line places))))))
(register! 'document-kind 'chores (make-text-kind 'chores #:doc "A list of chores." #:files '("*.chores")))
(define chores (archive-format finished archive))
(register! 'text-archives 'chores chores)
((archive-format-finished chores) "x Sweep\nMop\n")
((third ((archive-format-archive chores) "x Sweep\nMop\n" '(0) "home.chores")) "x Dust\n")
}|

@defstruct*[line-break ([edits (non-empty-listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))] [caret exact-nonnegative-integer?] [label string?])]{
What an entry of the kind @tt{line-break} gives for a line break that is typed: the @tt{edits} that are made in its place, each from, to and the words there, as one step of Undo that is called @tt{label}, and where the caret is then, in the text
after them. The first entry that gives one is taken. With @racket[#f] from all of them, and where one fails, Enter is a line break.}

@example[#:libraries '(rackmac/shell rackmac/text) #:needs '((documents read))]|{
;; Enter in a line that begins with > begins the next one so too
(register! 'document-kind 'quotes (make-text-kind 'quotes #:doc "Quotes." #:files '("*.quotes")))
(define (next-quote record at)
  (define text (rope->string (document-text (document-record-value record))))
  (define line (cadr (regexp-match #rx"([^\n]*)$" (substring text 0 at))))
  (and (regexp-match? #rx"^> ." line) (line-break (list (list at at "\n> ")) (+ at 3) "Next Quote")))
(register! 'line-break 'next-quote next-quote #:scope (in-kind 'quotes))
(line-break-edits (line-break '((5 5 "\n> ")) 8 "Next Quote"))
}|

Rackmac's own parts for these services are @tt{rackmac-parts/picker/main.rkt}, @tt{rackmac-parts/panels/main.rkt} and @tt{rackmac-parts/editor/main.rkt}, and
@tt{rackmac-parts/pictures/main.rkt} has a view for a kind of document.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "blocks"]{Blocks in a Markdown note that are drawn}

Two kinds of fenced code block are drawn in their place in the formatted view. They are plain text in the file, and in Source they show as it. A block is
drawn once it has its last line, and only when it is in no list and no quotation. The name after the fence is read without regard to capitals, and what follows
the name after a blank is ignored.

@subsection[#:tag "chart-block"]{chart}

@verbatim|{
```chart
kind: column
title: Sales by month
stacked: yes
columns: Month, North, South
```
}|

The numbers come from the last table above the block that is in no list and no quotation. Each line is a name, a colon and a value; blanks around them do not
count, and neither do capitals in a name. All lines can be left out. Where a name is there twice the first counts, and one with nothing after its colon counts as left out.

@tabular[#:sep @hspace[2] #:style 'boxed #:row-properties '(bottom-border ())
(list (bold-row "Name" "Value")
      (list @tt{kind} @elem{@tt{column}, @tt{bar} (columns that lie), @tt{line}, @tt{pie} or @tt{scatter}. Without it, @tt{column}.})
      (list @tt{title} @elem{The words above the chart. A pie without one has the name of its column.})
      (list @tt{stacked} @elem{@tt{yes}, @tt{true} or @tt{on} puts the series on top of each other. Anything else is no. It counts for @tt{column}, @tt{bar} and @tt{line}.})
      (list @tt{columns} @elem{The heads of the columns to show, in this order, with commas between them. Without it, all.}))]

The first shown column has the words along the axis, or the x values of a scatter chart. Each other column in which at least one cell is a number is a series,
and one with none is left out. A pie shows the first series only. A table with one shown column has the numbers of the rows along the axis. A cell is a number
when it is written as one: @tt{1,200.50}, @tt{(3)}, @tt{$5} and @tt{12%} are.

@bold{What is not known.} A line with another name, or that has no colon, is ignored. For a @tt{kind} that there is not, a column that the table does not have, no table above, a table of more than
1000 rows, one with no numbers, or a scatter chart whose first shown column has none, a sentence in the chart's place says so.

@subsection[#:tag "mermaid-block"]{mermaid}

@verbatim|{
```mermaid
flowchart TD
  A[Write a draft] --> B{Good?}
  B -- yes --> C([Send it])
  B -->|no| A
```
}|

A small part of the flowcharts of @hyperlink["https://mermaid.js.org/syntax/flowchart.html"]{Mermaid} is read:

@itemlist[
 @item{The first line is @tt{flowchart} or @tt{graph} with a direction: @tt{TD} or @tt{TB} (down), @tt{BT} (up), @tt{LR} (right), @tt{RL} (left).}
 @item{A node is a name of letters, digits and @tt{_}, with single dashes inside it, and right after it its words in a shape: @tt|{[box]}|, @tt|{(rounded)}|, @tt|{([ends round])}|, @tt|{((circle))}| or @tt|{{diamond}}|.
       Words in double quotes may have brackets in them, and others none of @tt|{[ ] ( ) { } < > | / \ "}| or a backquote. @tt{<br>}, or @tt{<br/>}, begins a new line, and @tt{#quot;} is a double quote.
       These cannot be names: @tt{end}, @tt{subgraph}, @tt{direction}, @tt{classDef}, @tt{class}, @tt{style}, @tt{linkStyle} and @tt{click}. A node with no words shows its name; one described twice looks as it was described last.}
 @item{A link is @tt{-->}, @tt{---}, @tt{-.->}, @tt{-.-}, @tt{==>} or @tt{===}. Its words are inside it, @tt{-- yes -->}, or after it, @tt{-->|yes|}. A longer one, such as @tt{---->}, is drawn as the short one.}
 @item{Links can follow each other in a line, @tt{A --> B --> C}, and @tt{&} joins nodes, @tt{A & B --> C}.}
 @item{A line may end in a semicolon. One that begins with @tt{%%} is a comment.}]

@bold{What is not known.} When a block has anything else, such as a subgraph, a style, another shape, a link that ends in a circle or a cross, or another kind of diagram, or more than 100 nodes or 200 links, none of it is drawn: it shows as the code it is. Nothing in a block is ever run, and nothing is fetched.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "versions"]{Versions}

The number in @tt{(part 1 ...)} is the version of the manifest's form, and @tt{1} is the only one. There is no number yet for what this page describes, and a
manifest cannot say which one it needs. Rackmac is in beta: a name can change or go from one version to the next. A part that uses such a name does not
start then. Rackmac says which name it was, and the rest goes on.

What changed for parts that worked before:

@itemlist[
 @item{A procedure given to @racket[described-view], @racket[element-view] or @tt{signal-observe!} has to take the number of arguments that it is called with, and is refused at once when it does not.}
 @item{A property of an element refuses a value that it does not accept, where it is set.}
 @item{@racket[drag-description] and @racket[drag-data] take no files, under any name.}
 @item{A procedure under @tt{text-arrivals} gives the words that stand for what came, and Rackmac keeps the files and puts the words in. It was given the view and did both itself.}
 @item{A procedure under @tt{text-copies} is given the document's record, and not the view.}
 @item{A procedure under @tt{text-completions} is also given the whole text and where the caret is, after the two arguments that it had.}]
