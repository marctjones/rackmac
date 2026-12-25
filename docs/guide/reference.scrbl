#lang scribble/manual
@(require "program.rkt")
@(define (bold-row . cells) (map (lambda (c) (bold c)) cells))

@title{What a part can use: reference}
@author["marctjones"]

This page has every name that is Rackmac's own in the language of a part and in the libraries a part can require. How to
make a part is in the guide, @tt{docs/guide/parts.scrbl}, and its programs, in @tt{docs/guide/parts}, show most of these names at work.

A @italic{part} begins with @tt{#lang rackmac/part}, and provides a procedure @tt{start} that is called with the part's grants.
Everything a part registers is taken away when the part is turned off or loaded again.

@table-of-contents[]

@; ------------------------------------------------------------------------------------------------
@section[#:tag "language"]{The language}

@tt{rackmac/part} has most of what @racketmodname[racket/base] has for values: definitions, loops, numbers, text, lists, vectors,
hashes, boxes, bytes, regular expressions, ports made of strings, channels and semaphores. Those names mean what they mean in Racket.

@bold{What differs from Racket}

@itemlist[
 @item{@tt{require} takes only a library from the table below, or a file of the part's own as a string, such as @tt{"words.rkt"}. It has no
       @tt{only-in} and no @tt{prefix-in}.}
 @item{Macros are made with @tt{define-syntax-rule}. There is no other kind.}
 @item{There is @tt{start-work} and no @tt{thread}.}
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
       (list @secref["shell"] "What the window's services give and take" "nothing")
       (list @secref["elements"] "Rally's elements and its text editor" @tt{(view elements)}))]

The last four are there only in a program with a window.

@defproc[#:link-target? #f (start-work [work (-> any)]) evt?]{
Runs @tt{work} on a thread of the part's own, which goes on after the procedure that started it has returned. The result is an event that is
ready when the work has ended. Stop ends the work while the command that started it is still running. It is refused when the part has four threads already.}

@; ------------------------------------------------------------------------------------------------
@section[#:tag "grants"]{Grants}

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

@defproc[#:link-target? #f (grant? [v any/c]) boolean?]{Whether @tt{v} is a grant.}
@defproc[#:link-target? #f (grant-request [g grant?]) list?]{The request it was given for.}
@defproc[#:link-target? #f (grant-live? [g grant?]) boolean?]{Whether it still opens anything: no longer once it was taken back or its part has ended.}

@; ------------------------------------------------------------------------------------------------
@section[#:tag "registering"]{Registering}

@defproc[#:link-target? #f (register! [kind symbol?] [name any/c] [value any/c] [#:scope scope scope? everywhere] [#:doc doc (or/c #f string?) #f]) void?]{
Adds an entry. It is refused when the value does not fit the kind, when the part lacks what the kind needs, and when somebody else has an entry
with that name and the part was not given @tt{(replace (kind name))}. A key alone is left out then, with a message, and the part goes on. For @tt{text-decorations}, @tt{change-listener} and @tt{change-filter} there is no name to take: every entry applies.}

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (bold-row "Kind" "Name" "Value" "Needs")
       (list @tt{command} "a symbol, the command's own" @tt{make-command} "nothing")
       (list @tt{key-binding} @tt{key-chord} @tt{invocation-template} "for a command of somebody else's, the grant to call it")
       (list @tt{key-sequence} @elem{a list of @tt{key-chord}s} @tt{invocation-template} "the same")
       (list @tt{setting} "a symbol, the setting's own" @tt{make-setting-spec} "nothing")
       (list @tt{document-kind} "a symbol, the kind's own" @elem{@tt{make-text-kind} or @tt{make-document-kind}} "nothing")
       (list @tt{text-outline} "a symbol" @elem{a procedure of a document's record that gives a list of @tt{outline-entry}} "nothing")
       (list @tt{text-links} "a symbol" @elem{a procedure of a document's record and a position that gives a @tt{document-link} or @tt{#f}} "nothing")
       (list @tt{text-arrivals} "a symbol" @elem{a procedure of the view, what came (@tt{'files}, @tt{'text} or @tt{'picture}), its value, the places from and to that it is for and the document's version, that
             gives whether it takes what is pasted or dropped there} @tt{(documents change)})
       (list @tt{text-completions} "a symbol" @elem{a procedure of the view and the text before the caret that gives what could be typed there: @tt{#f}, or a pair of where in that text the typed words start and
             a list of pairs, each what the list shows and what is put in. It runs on a thread of its own} @tt{(documents read)})
       (list @tt{text-source} "the kind of document" @elem{the name of the kind that shows what is written in its files, for Show as Text} "nothing")
       (list @tt{text-instead} "the kind of document" @elem{the name of the kind that opens a file with the same ending when it is text, such as a private key named @tt{.key}} "nothing")
       (list @tt{panel} "a symbol" @tt{panel} @elem{for a view of elements, @tt{(view elements)}})
       (list @tt{menu} "a symbol" @tt{menu-title} "nothing")
       (list @elem{@tt{menu-item}, @tt{toolbar-item}} "a symbol" "the struct of that name" "for a command of somebody else's, the grant to call it")
       (list @tt{status-segment} "a symbol" @tt{status-segment} "the same, for the command that a click runs")
       (list @tt{settings-item} "the setting's own name" @tt{settings-item} "that the setting is the part's own")
       (list @tt{matcher} "a symbol, the value of the setting picker.matcher" @tt{matcher} "nothing")
       (list @tt{wrap} @elem{a pair, such as @racket[(cons 'command 'save)]} "a procedure that takes a procedure and gives another"
             @elem{@tt{(wrap (command save))}, unless the entry is the part's own})
       (list @tt{derived} "a symbol" @tt{derived} @tt{(documents read)})
       (list @tt{document-view} "a symbol" @elem{a procedure from a @tt{document-pane} to a view: it shows the documents of a kind in place of the text editor} @tt{(documents read)})
       (list @tt{text-decorations} "a symbol" "a procedure of a document's record that gives a list of decorations" @tt{(documents read)})
       (list @tt{change-listener} "a symbol" @elem{a procedure of a @tt{commit}} @tt{(documents read)})
       (list @tt{change-filter} "a symbol" @elem{a procedure of an @tt{edit} and the document's value, that gives a change, or @tt{#f} to refuse it}
             @tt{(documents change)}))]

A command has to be registered before the key, menu item or button that runs it.

@bold{Scopes.} Where an entry applies. When several of one name do, the narrowest is used.

@defthing[#:link-target? #f everywhere scope?]{In every place.}
@defproc[#:link-target? #f (in-kind [name symbol?]) scope?]{In documents of that kind, and of the kinds that have it for a parent.}
@defproc[#:link-target? #f (in-mode [name symbol?] [#:kind kind (or/c #f symbol?) #f]) scope?]{While that mode is on; with @tt{kind}, only in documents of that kind.}
@defproc[#:link-target? #f (in-region [name symbol?] [#:kind kind (or/c #f symbol?) #f]) scope?]{In a region of a document, such as a code block.}
@defproc[#:link-target? #f (in-document [number exact-positive-integer?]) scope?]{In one open document, by its number.}

@bold{Settings and kinds of document}

@defproc[#:link-target? #f (make-setting-spec [name symbol?] [contract flat-contract?] [default any/c] [#:doc doc string?] [#:scopes scopes (listof symbol?)]) any/c]{
A setting, for @tt{register!}. @tt{contract} says which values it may have, and @tt{doc} is what a person reads about it.
@tt{scopes} are the levels it may be set at: @tt{region}, @tt{document}, @tt{mode}, @tt{kind}, @tt{folder} and @tt{everywhere}. Without it, all of them.}

@defproc[#:link-target? #f (make-text-kind [name symbol?] [#:doc doc string?] [#:parent parent symbol? 'text] [#:files files (listof string?) '()]
                                           [#:examples examples (listof string?) '()] [#:empty empty (or/c string? document?) ""]
                                           [#:decode decode (or/c #f (-> bytes? (or/c document? string?))) #f]
                                           [#:encode encode (or/c #f (-> document? (or/c #f bytes?) bytes?)) #f]
                                           [#:read-only? read-only? boolean? #f]) document-kind?]{
A kind of text file. Its documents are texts, so editing, undo and every command for text work in them. @tt{files} are patterns such as @tt{"*.log"}.
@tt{empty} is what a new one has in it. Files are read and written as UTF-8; one in Windows-1252 or UTF-16 keeps its encoding, which the kind does not see.

With @tt{decode} and @tt{encode}, which go together, the file is something else that is shown as a text. @tt{decode} gives the document, or a string that says why the
file cannot be shown. @tt{encode} is given the document and the bytes that were read, or @tt{#f} when it is in no file yet. A document that was not changed is written as it was.
With @tt{read-only?} the document can be looked at and not changed.}

@defproc[#:link-target? #f (make-document-kind [name symbol?]
           [#:empty empty any/c]
           [#:apply apply (-> any/c any/c (values any/c any/c))]
           [#:present present (-> any/c string?)]
           [#:encode encode (-> any/c bytes?)]
           [#:decode decode (-> bytes? any/c)]
           [#:doc doc string?]
           [#:rebase rebase (-> any/c any/c any/c) (lambda (_change _over) #f)]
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
 @item{The empty value and every example are shown, written and read again when the kind is made. What comes back has to be the same, unless
       @tt{round-trip} is @racket['lossy]. A kind that fails this is refused.}
 @item{With @tt{keeps-file?} the bytes of the file are kept: @tt{encode} is given the data and those bytes, or @tt{#f} for a document in no file yet, and
       both procedures may give a string that says why it cannot be done.}
 @item{With @tt{read-only?} the document can be looked at and not changed.}]}

@defproc[#:link-target? #f (kind-value? [v any/c]) boolean?]{Whether @tt{v} is a value of a kind made with @tt{make-document-kind}.}
@defproc[#:link-target? #f (kind-value-data [v kind-value?]) any/c]{The part's data in it.}
@defproc[#:link-target? #f (kind-change [kind symbol?] [data any/c]) change?]{A change to such a document, to commit.}

@; ------------------------------------------------------------------------------------------------
@section[#:tag "commands"]{Commands}

@defproc[#:link-target? #f (make-command [name symbol?] [procedure procedure?] [#:title title string?] [#:help help string?]
           [#:arguments arguments (listof argument?) '()] [#:applies applies (-> context? any/c) always]
           [#:repeatable? repeatable? boolean? #t] [#:open? open? boolean? #f]) command?]{
A command. @tt{procedure} takes the context and then one value for each argument. @tt{title} is what menus and Find a Command show, and
@tt{help} is a sentence about it. The command can be chosen only where @tt{applies} gives a true value. Another part may run it without asking when it is @tt{open?}.}

@defproc[#:link-target? #f (make-argument [name symbol?] [type presentation-type?] [#:prompt prompt (or/c #f string?) #f] [#:default default (or/c #f (-> context? any/c)) #f]
           [#:optional? optional? boolean? #f] [#:from-subject? from-subject? boolean? #f] [#:many? many? boolean? #f]) argument?]{
Something the command needs. The person is asked with @tt{prompt} when it is not given. @tt{default} proposes an answer. With @tt{from-subject?} it is
taken from what the person chose, when that fits. With @tt{many?} the value is a list.}

@bold{Types for arguments:} @tt{text-type}, @tt{string-type}, @tt{number-type}, @tt{boolean-type}, @tt{symbol-type}, @tt{value-type}, @tt{document-handle-type},
@tt{file-to-read-type}, @tt{file-to-write-type}, @tt{folder-to-read-type} and @tt{folder-to-write-type}. An argument of
@tt{document-handle-type} is a handle that opens the document the command was run in, and nobody is asked for it. The value for one of the last four is a grant.
The person chooses it in the system's dialog.

@defproc[#:link-target? #f (invocation-template [command symbol?] [arguments list?]) any/c]{A command with its arguments, for a key.}
@defproc[#:link-target? #f (key-chord [text string?]) any/c]{A key, such as @tt{"Mod+Shift+K"}. @tt{Mod} is Cmd on a Mac and Ctrl elsewhere.}

@bold{What a command is told.} Its context answers these.

@defproc[#:link-target? #f (context? [v any/c]) boolean?]{Whether @tt{v} is a context.}
@defproc[#:link-target? #f (context-value [ctx context?]) any/c]{The value of the document it was run in. For a text this is a document of @tt{rackmac/text}.}
@defproc[#:link-target? #f (context-selection [ctx context?]) (or/c #f (list/c exact-nonnegative-integer? exact-nonnegative-integer?))]{
Where what is chosen begins and ends, the same twice when there is only a caret, and @tt{#f} without a text.}
@defproc[#:link-target? #f (context-document [ctx context?]) (or/c #f exact-positive-integer?)]{
The number of the document it was run in, or @tt{#f}. With a number, the services need the part's own grant. To change the document without one, give the command an argument of @tt{document-handle-type}.}
@defproc[#:link-target? #f (context-view [ctx context?]) any/c]{The view it was run in, or @tt{#f}.}
@defproc[#:link-target? #f (context-subject [ctx context?]) any/c]{What the person had chosen for it to work on.}
@defproc[#:link-target? #f (context-focus [ctx context?]) any/c]{
The value of the one thing in it that the person was at, such as the row of a panel that they clicked, or @tt{#f}.}
@defproc[#:link-target? #f (context-source [ctx context?]) symbol?]{How it was started: @tt{key}, @tt{menu}, @tt{palette}, @tt{toolbar}, @tt{context-menu}, @tt{script}, @tt{replay} or @tt{follow-up}.}
@defproc[#:link-target? #f (context-extend? [ctx context?]) boolean?]{Whether Shift was held.}
@defproc[#:link-target? #f (context-caller [ctx context?]) symbol?]{Who had it run: @tt{person}, @tt{kernel} or the id of a part.}
@defproc[#:link-target? #f (context-setting [ctx context?] [name symbol?]) any/c]{
A setting as it is there. For a setting that is not the part's own it needs @tt{(call (setting name))}.}

@bold{Running other commands.} One of somebody else's has to be open, or the part needs @tt{(call (command name))}.

@defproc[#:link-target? #f (run-named-command [name symbol?] [ctx context?] [argument any/c] ...) any]{Runs it inside the command that is running, and gives its result.}
@defproc[#:link-target? #f (ask-for-command [name symbol?] [ctx context?] [argument any/c] ...) any]{
Has it run after what is running now. This is how work that was started with @tt{start-work} brings its result into a document.}
@defproc[#:link-target? #f (make-invocation [name symbol?] [ctx context?] [#:arguments arguments list? '()]) any/c]{A command to run next: what a command gives as its result to have another follow it.}
@defthing[#:link-target? #f cancelled any/c]{Stands for an answer that the person did not give.}
@defproc[#:link-target? #f (cancelled? [v any/c]) boolean?]{Whether @tt{v} is that.}

@program["docs/guide/parts/brackets/main.rkt"]

@; ------------------------------------------------------------------------------------------------
@section[#:tag "services"]{Services}

A @deftech{service} is a job that one part does for all of Rackmac and another part can take over.

@defproc[#:link-target? #f (call-service [service symbol?] [operation symbol?] [argument any/c] ...) any]{
Asks a service. One that does only one thing is given that operation's name all the same, and does not look at it.
It needs @tt{(call (service name))}, but for @tt{documents} and @tt{history}, whose table is below.}

@defproc*[#:link-target? #f ([(provide-service! [service symbol?] [procedure procedure?]) any]
                             [(provide-service! [service symbol?] [#:operation procedure procedure?] ...) any])]{
Offers to do the job: with one procedure, or with one for each operation, whose name is the keyword. The manifest has to say @tt{(provides (service name))}.
The result is a grant for the value that the service keeps, or @tt{#f} for a service that keeps none.}

@bold{Services a part can provide.} An operation that takes longer than its time, in milliseconds, has failed.

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (bold-row "Service" "What it is given, and what it gives" "Time")
       (list @tt{picker} @elem{A @tt{picking} and a procedure to call with the answer: a @tt{candidate}, a string, or @tt{#f} for none. Gives a view} "200")
       (list @tt{keys} @elem{A state and a list of @tt{key-row}. Gives a hash from a key's name, or @racket['other], to a @tt{key-step}} "100")
       (list @tt{menus} @elem{@tt{menu-bar}: the @tt{menu-heading}s and everything @tt{offered}; gives a list of @tt{menu-section}. @tt{context-menu}: what is offered; gives a list of entries} "100")
       (list @tt{toolbar} @elem{What is @tt{offered}. Gives a list of entries} "100")
       (list @tt{status} @elem{A list of @tt{offered-segment}. Gives the names of those to show, from the start of the line; @racket['message] has to be among them} "100")
       (list @tt{outline} @elem{A list of pairs, each a heading's level and title. Gives a list of @tt{panel-item}, each with the number of its heading, from 0, for a value} "200")
       (list @tt{folders} @elem{A list of grants for folders and a procedure to call, from any thread, with a list of @tt{panel-item}} "200")
       (list @tt{panels} @elem{@tt{place}: a panel's name, where it wants to be, and the layout; gives the layout with it. @tt{view}: a @tt{panel-request}; gives a view} "200")
       (list @tt{editor} @elem{A @tt{pane}. Gives an @tt{element-view}. Its provider also needs @tt{(view elements)}, @tt{(documents read)} and @tt{(documents change)}} "200")
       (list @tt{session} @elem{@tt{keep} and @tt{bring-back}: a list of @tt{place}. Each gives those that stay} "200")
       (list @tt{files} @elem{@tt{open}: a grant for a file; gives its bytes. @tt{save}: the grant and the bytes; returns when the file has them} "60000")
       (list @tt{documents} @elem{@tt{open}, @tt{close}, @tt{read}, @tt{commit}, @tt{commit-one}, @tt{since}, @tt{hand} and @tt{take-back}} "20")
       (list @tt{history} @elem{@tt{undo}, @tt{redo} and @tt{steps}} "20")
       (list @tt{settings} @elem{@tt{open}, @tt{text}, @tt{set}, @tt{remove}, @tt{lines}, @tt{problems}, @tt{hand} and @tt{resume}} "20"))]

An @deftech{entry} of a menu or the toolbar is the key of something that was offered, @racket['separator], or for menus also a @tt{menu-section}.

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
       (list @tt{(settings text)} "the settings as text" @tt{(call (service settings))})
       (list @tt{(settings set name value scope)} "nothing" "the same")
       (list @tt{(settings remove name scope)} "nothing" "the same")
       (list @tt{(settings lines)} "a list of the name, value, scope and line of each setting" "the same")
       (list @tt{(settings problems)} "what is wrong with them, as strings" "the same"))]

A document is named by its number or by a handle. A handle that opens the operation is enough, and no grant is needed: a command gets one as an argument of @tt{document-handle-type}, as the program above does.
@tt{documents take-back}, and @tt{settings open}, @tt{hand} and @tt{resume}, need @tt{(full)}: they are for Rackmac itself.

@bold{For a part that provides a service}

@defproc[#:link-target? #f (current-caller) (or/c #f symbol?)]{Who is calling, by the id of its part, or @tt{#f} on a thread of the part's own.}
@defproc[#:link-target? #f (caller-holds? [request list?]) boolean?]{Whether the caller was given that.}
@defproc[#:link-target? #f (cell-ref [cell any/c]) any/c]{The value that the service keeps. It outlives the part, so another one can go on with it.}
@defproc[#:link-target? #f (cell-swap! [cell any/c] [old any/c] [new any/c]) boolean?]{
Puts @tt{new} in its place when it is still @tt{old}, and otherwise gives @tt{#f}: then read it and try again.}
@defproc[#:link-target? #f (make-document-handle [service symbol?] [value any/c] [operations (listof symbol?)]) document-handle?]{
A handle for one thing of a service that the part provides. Whoever has it may use these operations on it and learns nothing from it.}
@defproc[#:link-target? #f (document-handle? [v any/c]) boolean?]{Whether @tt{v} is a handle.}
@defproc[#:link-target? #f (document-handle-value [handle document-handle?]) any/c]{What it stands for. Only the provider of its service may ask.}
@defproc[#:link-target? #f (document-handle-allows? [handle document-handle?] [operation symbol?]) boolean?]{Whether it opens that operation.}
@defproc[#:link-target? #f (registered [kind symbol?] [number exact-positive-integer?] [document-kind symbol?]) list?]{
For the provider of @tt{documents}: the entries of @tt{change-filter} or @tt{change-listener} that apply to a document, oldest first.}
@defproc[#:link-target? #f (call-registered [entry any/c] [otherwise any/c] [argument any/c] ...) any]{Calls one of those. When it fails, that is reported and the result is @tt{otherwise}.}
@defproc[#:link-target? #f (call-origin) list?]{Who asked for the change that this call makes, the number of the command's run or @tt{#f}, and the time in milliseconds.}
@defproc[#:link-target? #f (tell-settings! [lines list?]) list?]{
For the provider of @tt{settings}: puts these lines in force, each a list of name, value, scope and line, and gives what is wrong with them.}

@; ------------------------------------------------------------------------------------------------
@section[#:tag "outside"]{Files, the network and other programs}

Each of these takes the grant for it first. It is refused when the grant is of another kind, was taken back, or belongs to a part that has ended.

@defproc[#:link-target? #f (file-read [file grant?]) bytes?]{What is in the file. One that is larger than half the memory the part may use is refused.}
@defproc[#:link-target? #f (file-write! [file grant?] [content bytes?]) any]{Writes the whole file. It always is the old one or the new one, never half of each. It needs a grant with @tt{read-write}.}
@defproc[#:link-target? #f (file-facts [file grant?]) (or/c #f hash?)]{Its size in bytes, as @racket['size], and when it was changed, in seconds, as @racket['modified]. @tt{#f} when there is no such file.}
@defproc[#:link-target? #f (file-trash! [file grant?]) void?]{Moves the file to the system's trash. It needs @tt{read-write}, and fails when there is no such file or the system has no trash for it.}
@defproc[#:link-target? #f (file-delete! [file grant?]) any]{Deletes the file for good. It needs @tt{read-write}.}
@defproc[#:link-target? #f (folder-list [folder grant?]) (listof (cons/c string? (or/c 'file 'folder)))]{What is in the folder.}
@defproc[#:link-target? #f (folder-file [folder grant?] [path string?] [mode (or/c #f 'read 'read-write) #f]) grant?]{
A grant for one file in the folder, which need not exist yet. It gives no more than the folder's own, and ends with it.}
@defproc[#:link-target? #f (folder-subfolder [folder grant?] [path string?] [mode (or/c #f 'read 'read-write) #f]) grant?]{The same for a folder in it.}
@defproc[#:link-target? #f (folder-make! [folder grant?]) any]{Makes the folder, and those above it, when it is not there. It needs @tt{read-write}.}
@defproc[#:link-target? #f (folder-rename! [folder grant?] [from string?] [to string?]) any]{
Gives a file in the folder another name, or another place in it. It needs @tt{read-write}, and is refused when the name is taken.}
@defproc[#:link-target? #f (environment-read [variable grant?]) (or/c #f string?)]{The variable's value, or @tt{#f}.}
@defproc[#:link-target? #f (open-with-system [g grant?] [what (or/c string? grant?)]) void?]{
Opens an @tt{http}, @tt{https} or @tt{mailto} link, or a file for which the part has a grant, in the program that the system uses for it. It refuses a file that would run.}

The next three may take long. They are refused in a command itself: use them in @tt{start-work}, and @tt{ask-for-command} when they are done.

@defproc[#:link-target? #f (network-connect [g grant?] [#:tls? tls? boolean? #t]) (values input-port? output-port?)]{
Connects, and gives a port to read from and one to write to. With @tt{tls?} the host has to prove its name. After 30 seconds without an answer it fails.}
@defproc[#:link-target? #f (program-run [g grant?] [arguments (listof string?)] [#:input input bytes? #""] [#:in folder (or/c #f grant?) #f]
           [#:within-ms ms (and/c real? positive?) 60000]) (values exact-integer? bytes? bytes?)]{
Runs the program, and gives its exit code, what it wrote, and what it wrote as errors. No shell reads the arguments. @tt{folder} is a grant for the folder it starts in.
It is ended when its time is over, and fails when it writes more than 16 MB.}
@defproc[#:link-target? #f (clipboard-text [g grant?]) (or/c #f string?)]{The clipboard's text, or @tt{#f} when it has none. It fails after 5 seconds without an answer.}

@program["docs/guide/parts/signature/main.rkt"]

@; ------------------------------------------------------------------------------------------------
@section[#:tag "text"]{rackmac/text}

A document that is a text has the text itself, a @deftech{rope}, and properties of places in it. Positions are counted in characters from 0, and lines from 1.

@defproc[#:link-target? #f (document? [v any/c]) boolean?]{Whether @tt{v} is such a document.}
@defproc[#:link-target? #f (document-text [d document?]) rope?]{Its text.}
@defproc[#:link-target? #f (document-properties [d document?]) property-set?]{Its properties.}
@defproc[#:link-target? #f (make-document [text rope?] [settings (listof list?) '()]) document?]{A document. Each of @tt{settings} is a list of from, to, key and value.}
@defproc[#:link-target? #f (text-change [d document?] [edits (listof list?)] [#:set set (listof list?) '()] [#:remove remove (listof list?) '()]) document-change?]{
A change to @tt{d}. Each edit is a list of from, to and the new text, with the positions of @tt{d} as it is, and no two overlap.
@tt{set} is a list of from, to, key and value, and @tt{remove} one of from, to and key, both with the positions of the text after the edits. Values are plain data.}
@defproc[#:link-target? #f (document-change? [v any/c]) boolean?]{Whether @tt{v} is a change to such a document.}
@defproc[#:link-target? #f (document-change-edits [c document-change?]) (listof list?)]{Its edits, as @tt{text-change} takes them.}
@defproc[#:link-target? #f (change-places [c document-change?]) (listof pair?)]{Where it changes something, each as from and to.}
@defproc[#:link-target? #f (plain-data? [v any/c]) boolean?]{
Whether @tt{v} can be neither changed nor called: numbers, symbols, characters, booleans, keywords, and strings, bytes, lists, vectors and hashes that cannot be changed.}

These are Rally's, unchanged. Its manual for text, @tt{rally/rally-text/scribblings}, says what each takes and gives.

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (bold-row "For" "Names")
       (list "changes of any kind" @tt{change? change-apply change-rebase change-empty?})
       (list "ropes" @tt{rope? empty-rope string->rope bytes->rope rope->string rope->bytes rope-length rope-ref-string})
       (list "lines of a rope" @tt{rope-line-count rope-offset->line rope-line->offset rope-line-end rope-line-string})
       (list "properties" @tt{property-set? empty-property-set property-set-at property-set-in property-set->list property-set-count})
       (list "a table" @tt{text-table? text-table-at text-table-from text-table-to text-table-break text-table-properties text-table-rows text-table-column-count text-table-column-widths text-table-cell-at text-table-cell-ref})
       (list "its rows" @tt{text-table-row? text-table-row-index text-table-row-from text-table-row-to text-table-row-break text-table-row-properties text-table-row-cells})
       (list "its cells" @tt{text-table-cell? text-table-cell-row text-table-cell-column text-table-cell-row-span text-table-cell-column-span text-table-cell-from text-table-cell-to text-table-cell-break text-table-cell-properties}))]

@; ------------------------------------------------------------------------------------------------
@section[#:tag "documents"]{rackmac/documents}

What the service @tt{documents} speaks in.

@defstruct*[#:link-target? #f snapshot ([document exact-positive-integer?] [kind symbol?] [version exact-nonnegative-integer?] [value any/c])]{A document as it was at one moment.}
@defstruct*[#:link-target? #f edit ([document any/c] [base exact-nonnegative-integer?] [change change?] [note hash?])]{
A change to make, for the document at version @tt{base}. @tt{note} is an immutable hash with any of these: @racket['label], a string for the Undo menu; @racket['purpose], which is
@racket['edit], @racket['undo], @racket['redo] or, for a change that is no step of undo, @racket['background]; @racket['typing?], whether it may join the typing before it; and @racket['new-step?], whether typing begins a step all the same, as the first after a save does.}
@defstruct*[#:link-target? #f commit ([document exact-positive-integer?] [version exact-nonnegative-integer?] [change any/c] [inverse any/c] [before any/c] [after any/c]
                                      [note hash?] [by (or/c #f symbol?)] [run (or/c #f exact-integer?)] [time real?])]{
A change that was made. @tt{version} is the document's after it, @tt{inverse} takes it back, and @tt{before} and @tt{after} are the values. @tt{by} is the part that asked.
The last commit of a document is its closing, which has no change and no value after it.}
@defstruct*[#:link-target? #f record ([kind symbol?] [value any/c] [version exact-nonnegative-integer?] [log list?] [logged exact-nonnegative-integer?])]{
What the provider of @tt{documents} keeps for each open document. @tt{log} has its newest commits, newest first.}

@; ------------------------------------------------------------------------------------------------
@section[#:tag "undo"]{rackmac/undo}

For a part that provides @tt{history}. But for @tt{past} the names are Rally's: @tt{history?}, @tt{empty-history}, @tt{history-record}, @tt{history-map}, @tt{history-undo}, @tt{history-redo},
@tt{history-can-undo?}, @tt{history-can-redo?}, @tt{history-undo-step}, @tt{history-redo-step}, @tt{history-current}, @tt{history-steps}, @tt{history-node-label}, @tt{history-node-time} and
@tt{history-node-count}. A history that a part makes has one queue, for the steps whose source is @racket['person].

@defstruct*[#:link-target? #f past ([version exact-nonnegative-integer?] [history history?] [group any/c] [last any/c])]{
What is kept for each document: the version up to which it is recorded, its history, what the last step is grouped by, and the commit that made that step, or @tt{#f}.}

@; ------------------------------------------------------------------------------------------------
@section[#:tag "data"]{rackmac/data}

For a file that holds one list of plain data, such as @tt{part.rktd}, when a part changes one element and leaves the rest as it was written.

@defproc[#:link-target? #f (data? [v any/c]) boolean?]{Whether @tt{v} is a symbol, string, number, boolean or keyword, or a list of such.}
@defproc[#:link-target? #f (read-elements [text string?]) (listof list?)]{
Reads the list. For each element it gives a list of the element, where it begins and ends in the text, in characters from 0, and its line, from 1.
It fails when the text is not one list of plain data, or is larger than 64 KB.}

@; ------------------------------------------------------------------------------------------------
@section[#:tag "views"]{rackmac/views}

A view described as data. A part needs no grant for it.

@defproc[#:link-target? #f (described-view [title string?] [describe (-> description?)] [#:on-event on-event (-> view-event? any) void]) described-view?]{
A view. @tt{describe} gives what it shows. It is asked when the view is first shown, after each event, and after @tt{view-changed!}.
@tt{on-event} is told what the person did. Neither runs on the window's thread. When @tt{describe} fails, the view stays as it was.}
@defproc[#:link-target? #f (described-view? [v any/c]) boolean?]{Whether @tt{v} is one.}
@defproc[#:link-target? #f (view-changed! [view described-view?]) any]{Has the view described again.}
@defproc[#:link-target? #f (drag-description [#:text text (or/c #f string?) #f] [#:html html (or/c #f string?) #f] [#:value value plain-data? #f]
           [#:actions actions (listof (or/c 'move 'copy)) '(move copy)] [#:on-end on-end (or/c #f symbol?) #f]) any/c]{
What a row or a control gives when it is dragged. It is Rally's, without files.}

@bold{What a view is made of.} Each has the keywords of Rally's element of that name whose values are data. For what the person does, a keyword such as @tt{#:action} or @tt{#:on-change} takes a symbol,
and a @tt{view-event} comes back with that symbol as @tt{view-event-id}, the element's @tt{view-event-key}, and @tt{view-event-value}.

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (bold-row "For" "Names")
       (list "places" @tt{row/data column/data form/data})
       (list "controls" @tt{text/data button/data field/data list/data table/data})
       (list "rows and actions" @tt{item action-data})
       (list "a text to edit" @tt{editor/data shared-text shared-text-string shared-text-version shared-text-held shared-text-take shared-text-change text-edited text-selected})
       (list "a grid of cells" @tt{grid/data cell-data cells-edited})
       (list "dragging" @tt{drag-description row-drag-description drop-description dropped}))]

Rally's manual, @tt{rally/rally/scribblings/rally.scrbl}, says what each takes. @tt{docs/ELEMENTS.md} has a whole view as an example.

@bold{Keys.} A part with @tt{(observe-input)} registers a procedure under the kind @tt{input-observer}. It is called with each key after it was pressed, and can neither take it nor change it.

@defproc[#:link-target? #f (key-press? [v any/c]) boolean?]{Whether @tt{v} is a key that was pressed.}
@defproc[#:link-target? #f (key-press-type [k key-press?]) (or/c 'key-down 'key-up)]{Whether it went down or up.}
@defproc[#:link-target? #f (key-press-key [k key-press?]) (or/c char? symbol?)]{Which key, such as @tt{#\a} or @racket['return].}
@defproc[#:link-target? #f (key-press-mods [k key-press?]) (listof symbol?)]{What was held: any of @tt{shift}, @tt{control}, @tt{alt} and @tt{meta}.}

@; ------------------------------------------------------------------------------------------------
@section[#:tag "elements"]{rackmac/elements and rackmac/editor}

Rally's own elements and its text editor, for a part with @tt{(view elements)}.

@defproc[#:link-target? #f (element-view [title string?] [build (-> element?)]) element-view?]{
A view made of elements. @tt{build} runs on the window's thread each time the view is put in a window. Everything it makes is changed on that thread alone:
from a command or from @tt{start-work}, use @tt{signal-post!} or @tt{call-soon}.}
@defproc[#:link-target? #f (element-view? [v any/c]) boolean?]{Whether @tt{v} is one.}

The other names are Rally's. @tt{docs/ELEMENTS.md}, section 5, says which are left out and why. These differ from Rally's:

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (bold-row "Name" "For a part")
       (list @tt{read-picture} "takes the picture's bytes, and no path")
       (list @tt{drag-data} "takes no files")
       (list @tt{request-drag-data} "gives no files"))]

@program["docs/guide/parts/task-list/main.rkt"]

@; ------------------------------------------------------------------------------------------------
@section[#:tag "shell"]{rackmac/shell}

What a part adds to the window with, and what the services of the window are given and give.

@bold{For the window.} Things with the same @tt{group} stand together, and @tt{order} says which comes first.

@defproc[#:link-target? #f (panel [title string?] [place (or/c 'sidebar 'right 'bottom)] [content (or/c view? (-> context? any/c))]
           [#:type type (or/c #f symbol?) #f] [#:current current (or/c #f (-> context? any/c)) #f] [#:activate-on activate-on (or/c 'double 'click) 'double]
           [#:columns columns (or/c #f (listof list?)) #f] [#:empty empty string? "Nothing to show"]) panel?]{
Something beside the documents, which the View menu lists. @tt{content} is a view, or a procedure whose value has the rows for its parts. The procedure is asked after each change while the panel shows, with the
context of the document in front. The options are for rows: @tt{type} is the presentation type whose default command opens one, and the part has to be one that may run it; @tt{current} gives the value whose row is the current one;
@tt{activate-on} says whether one click opens a row or two; each of @tt{columns} is a list of a title and a width or @tt{#f}; and @tt{empty} is what shows when there are none.
The readers are @tt{panel?}, @tt{panel-title}, @tt{panel-place}, @tt{panel-content}, @tt{panel-type}, @tt{panel-current}, @tt{panel-activate-on}, @tt{panel-columns} and @tt{panel-empty}.}
@defstruct*[#:link-target? #f menu-title ([label string?] [order exact-integer?])]{A menu of the menu bar, with @tt{&} before the letter that opens it.}
@defstruct*[#:link-target? #f menu-item ([what any/c] [menu symbol?] [group exact-integer?] [order exact-integer?])]{
A line in a menu. @tt{what} is the name of a command. @tt{menu} is the name of a menu, such as @racket['tools], or @racket['context] for a right click in a document.}
@defstruct*[#:link-target? #f toolbar-item ([what any/c] [icon symbol?] [group exact-integer?] [order exact-integer?])]{A button in the toolbar, with one of Rally's pictures.}
@defstruct*[#:link-target? #f status-segment ([text (-> context? (or/c #f string?))] [command (or/c #f symbol?)] [order exact-integer?])]{
Words in the status line, asked for after each change, or @tt{#f} for none. A click runs @tt{command}.}
@defstruct*[#:link-target? #f settings-item ([label string?] [help (or/c #f string?)] [section string?] [order exact-integer?] [control any/c])]{
A line in Settings for the setting of the same name. It is offered for one kind of document too, unless the setting's scopes are only @racket['everywhere]. @tt{control} is @racket['switch], @racket['text], a list of @racket['number], the least and the most, or a list of @racket['choice] and pairs of a value and its name, or of @racket['choice-of] and a procedure that gives those pairs.}
@defstruct*[#:link-target? #f document-link ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [target string?] [words string?])]{
A link in a text: where it stands, where it leads as it is written there, and the words that show for it. Rackmac decides whether it may open.}
@defstruct*[#:link-target? #f margin-note ([title string?] [words string?] [position exact-nonnegative-integer?] [name (or/c string? #f)])]{
Something said about a place in a document, such as a comment. @tt{title} is who said it, or which note it is, and @tt{name} what your part knows it by.
A command with an argument of the type @tt{margin-note-type} that comes from the subject is offered for a row of the panel Comments.}

@bold{For the services}

@defstruct*[#:link-target? #f candidate ([key exact-nonnegative-integer?] [title string?] [detail (or/c #f string?)] [help (or/c #f string?)])]{
Something to pick. @tt{detail} is a few words beside it, and @tt{help} a sentence shown while it is chosen.}
@defstruct*[#:link-target? #f pick-request ([title string?] [prompt string?] [problem (or/c #f string?)] [candidates (listof candidate?)] [typed? boolean?]
                                            [initial string?])]{
What the picker is asked. @tt{problem} is what was wrong with the answer before. With @tt{typed?}, what is typed is an answer too. @tt{initial} is what the field has at first.}
@defstruct*[#:link-target? #f (picking pick-request) ([find (-> string? (listof candidate?))] [at! (-> (or/c #f candidate?) any)])]{
What the picker is given: a @tt{pick-request} with two procedures. @tt{find} gives the candidates that go with what is typed, the best first. Call @tt{at!} with the
candidate that is highlighted, or @tt{#f}, and a right click there offers the commands that take what it stands for.}
@defstruct*[#:link-target? #f matcher ([title string?] [rank (-> string? (listof string?) (listof (or/c #f real?)))])]{
A way to match what is typed with what can be picked, which the person chooses in Settings by its title. @tt{rank} is given what is typed and all the titles. It gives a
number for each, the best the highest, or @tt{#f} for one that does not match. If it fails, Rackmac's own way is used.}
@defstruct*[#:link-target? #f key-row ([keys (non-empty-listof string?)] [shown (listof string?)] [title string?])]{A key, or several in a row, and the title of the command they run. @tt{shown} is how this system writes them.}
@defstruct*[#:link-target? #f key-step ([state any/c] [keys (or/c #f (non-empty-listof string?))] [hint (or/c #f string?)])]{
What a key does: the state after it, the keys of the row that is run or @tt{#f}, and what the status line says then.}
@defstruct*[#:link-target? #f menu-heading ([name symbol?] [title string?])]{A menu of the menu bar.}
@defstruct*[#:link-target? #f offered ([key exact-nonnegative-integer?] [kind (or/c 'command 'document 'edit 'panel)] [name symbol?] [title string?] [menu (or/c #f symbol?)] [group real?])]{
Something for a menu or the toolbar. @tt{menu} is the one it asks to be in. Those with the same @tt{group} belong together.}
@defstruct*[#:link-target? #f offered-segment ([name symbol?] [clicks? boolean?])]{
Something for the status line, by the name it was registered with. What it says is not told. @tt{clicks?} says whether a click runs something.}
@defstruct*[#:link-target? #f menu-section ([title string?] [entries list?])]{A menu with its entries.}
@defstruct*[#:link-target? #f derived ([compute (-> any/c any/c)] [pause exact-nonnegative-integer?])]{
Something worked out from a document's value in the background, once nothing has changed for @tt{pause} milliseconds. It is found in @tt{document-record-derived}, under the entry's name.}
@defproc[#:link-target? #f (document-record-kind [record any/c]) symbol?]{The kind of an open document, for @tt{text-outline} and @tt{text-decorations}, which are given its record.}
@defproc[#:link-target? #f (document-record-value [record any/c]) any/c]{Its value.}
@defproc[#:link-target? #f (document-record-derived [record any/c]) hash?]{What was worked out from it.}
@defstruct*[#:link-target? #f outline-entry ([level exact-positive-integer?] [title string?] [position exact-nonnegative-integer?])]{A heading, and where it is in the text.}
@defstruct*[#:link-target? #f panel-item ([key any/c] [cells (listof string?)] [value any/c] [children list?] [open? boolean?])]{
A row for a side panel. @tt{cells} are its words, the title first. @tt{value} is what commands are given for it. @tt{children} are the rows below it, which show at first when it is @tt{open?}.}
@defstruct*[#:link-target? #f panel-row ([key any/c] [cells (listof string?)] [children list?] [open? boolean?] [opens? boolean?])]{A row as the service @tt{panels} is given it. @tt{opens?} says whether opening it does something.}
@defstruct*[#:link-target? #f panel-request ([title string?] [columns (or/c #f list?)] [activate-on (or/c 'double 'click)] [empty string?] [rows any/c] [source any/c] [at any/c] [chosen any/c]
                                             [finding? any/c] [open (-> any/c any)])]{
What @tt{panels} is asked to draw. @tt{rows}, @tt{source}, @tt{at}, @tt{chosen} and @tt{finding?} are signals. The view sets @tt{at}, the key of the row the keyboard is at, and @tt{chosen}, the set of the chosen rows' keys.
@tt{open} does what opening the row with a key does.}
@defstruct*[#:link-target? #f pane ([view any/c] [text any/c] [selection any/c] [decorations any/c] [font any/c] [wrap? any/c] [line-spacing any/c] [read-only? any/c] [scroll (-> any/c)] [edit! (-> list? any)]
                                    [replace! (-> list? any)] [selected! (-> any/c any)] [scrolled! (-> any/c any)] [zoom! (-> real? any)] [attach! (-> any/c any)])]{
What @tt{editor} is given for one view of a text. From @tt{text} to @tt{read-only?} they are signals. The procedures say what the person did: @tt{edit!} and @tt{replace!} take a list of edits, and the second makes a step of undo of its own.
@tt{attach!} is given the element that has the text, once.}
@defstruct*[#:link-target? #f place ([view exact-positive-integer?] [path string?] [ranges (non-empty-listof pair?)] [main exact-nonnegative-integer?] [scroll any/c])]{
A file that is open in a view, for @tt{session}: what is selected in it, which range is the main one, and how far down it is.}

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
