#lang scribble/manual
@(require "program.rkt")
@(define (keys mac other) (list (tt mac) " (" (tt other) " on Windows and Linux)"))
@(define (menu . names) (apply bold names))

@title{Making a part for Rackmac}
@author["marctjones"]

A @deftech{part} is a small program that changes Rackmac: a command, a key, a kind of file, or another way to do something
that Rackmac does already. Other programs call this an extension. Everything Rackmac itself does with your documents is
done by parts too, and yours are loaded in the same way.

You write a part while Rackmac runs. Nothing has to be installed and nothing has to be started again.

Each section begins with something to do and shows the whole program. The programs are files in the folder
@tt{docs/guide/parts} of Rackmac's repository, and you can copy them.

@table-of-contents[]

@; ------------------------------------------------------------------------------------------------
@section[#:tag "first"]{Your first command}

@itemlist[#:style 'ordered
 @item{Choose @menu{Tools > New Command…}. Rackmac asks what the command is called. Type @tt{Capitals} and press Return.}
 @item{A new tab opens with a program in it. It works already. Choose @menu{Tools > Load This Part}, or press
       @keys["Cmd+Shift+R" "Ctrl+Shift+R"].}
 @item{A message says: @italic{Your part “capitals” is on.}}
 @item{Open a document, select a few words, press @keys["Cmd+Shift+P" "Ctrl+Shift+P"] to find a command, type @tt{Capitals}
       and press Return.}]

The words are in capitals now. @menu{Edit > Undo} takes that back in one step.

This is the program that Rackmac wrote for you:

@program["docs/guide/parts/capitals/main.rkt"]

You only need to understand four things to make it yours.

@itemlist[
 @item{A line that begins with @tt{;} is a note for people. Rackmac skips it.}
 @item{@tt{(define-command (capitals ctx) …)} makes a command. @tt{ctx}, the context, says where it was run. The text in quotation marks says what the
       command does, and shows while you look for a command.}
 @item{@tt{#:title "Capitals"} is the name you see when you look for the command. Without it the name is made of @tt{capitals}.}
 @item{The last line is what happens: @tt{(selected-text ctx)} is the words that are selected, @tt{(string-upcase …)} makes capitals of them, and
       @tt{replace-selection!} puts those in their place.}]

Rackmac helps with the names. From the second letter on it offers those that fit: Return or Tab puts in the one that is marked, and Escape closes the list. With the caret in a name,
@menu{Format > Show Documentation}, or F1, says how it is used and what it does, and @menu{Format > Show Definition}, or F12, goes to where it is defined.

@subsection{Change it}

In the tab with the program, replace @tt{(string-upcase (selected-text ctx))} with this:

@verbatim{(string-append "“" (selected-text ctx) "”")}

Leave the caret there and choose @menu{Tools > Run This Definition}, or press @keys["Cmd+Alt+Return" "Ctrl+Alt+Enter"]. The same command puts
quotation marks round the words now. Nothing was loaded again and nothing was asked: you ran it yourself, in a part of your own
(@secref{live}).

To keep the change, press @keys["Cmd+Shift+R" "Ctrl+Shift+R"]. That saves the part and loads it. What you write in Rackmac is your own, so nothing is asked.
A part that somebody gave you, or whose files another program has changed, is asked about before any of it runs (@secref{permissions}).

@tt{#lang rackmac/part} has to be the first line of the file, written exactly like this.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "asking"]{Asking for something, and a key}

@itemlist[#:style 'ordered
 @item{Make a command with @menu{Tools > New Command…} and call it @tt{Brackets}.}
 @item{Replace the whole program with the one below, and load it.}
 @item{Select a word in a document and press @keys["Cmd+Shift+J" "Ctrl+Shift+J"]. Rackmac asks what to put in brackets. Type
       something and press Return.}]

@program["docs/guide/parts/brackets/main.rkt"]

A command says what it needs after @tt{ctx}, each as a name and a type, and Rackmac asks for what it does not have yet. The command itself never
asks and never waits. By the time it runs, it has everything.

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (list @bold{Type} @bold{What the command is given})
       (list @tt{document-handle-type} "the document you are in, without asking")
       (list @tt{string-type} "text")
       (list @tt{number-type} "a number")
       (list @tt{boolean-type} "yes or no")
       (list @tt{(one-of-type "order" '("A to Z" "Z to A"))} "one of these texts, picked from a list")
       (list @elem{@tt{file-to-read-type}, @tt{folder-to-read-type}} "a file or a folder to read, which you choose in the system's dialog")
       (list @elem{@tt{file-to-write-type}, @tt{folder-to-write-type}} "the same, to write as well"))]

A file or a folder that you choose is given as a @tech{grant}: the command can use that one and no other, and the part need not ask for access to it beforehand
(@secref{access}).

A title ends in @tt{…} when the command asks for something, so that you know it before you choose it.

@tt{#:applies in-text?} has the command grey where there is no text.

@bold{Keys.} @tt{#:key "Mod+Shift+J"} names the keys. @tt{Mod} is Cmd on a Mac and Ctrl elsewhere; the others are
@tt{Shift} and @tt{Alt}. @racket[(bind-key! "Mod+Alt+U" 'undo)] gives a key to a command that is there already. Choose a key that
nothing uses. When a command of Rackmac's or of another part has it, yours is there without a key, and a message says which command has it. To take
the key over, put @tt{(replace (key-binding "Mod+Shift+J"))} into the @tt{needs} of @tt{part.rktd}.

@bold{Menus.} People find the command with @keys["Cmd+Shift+P" "Ctrl+Shift+P"] or by its key. It can be in a menu and in the toolbar too
(@secref{window}).

@; ------------------------------------------------------------------------------------------------
@section[#:tag "document"]{Reading and changing the document}

@tt{selected-text}, @tt{caret-position} and @tt{whole-text} read the document that the command is run in. @tt{replace-selection!}, @tt{insert-text!} and
@racket[(replace-text! ctx from to words)] change it. For most commands that is all you need.

Below them is a longer way, which @tt{define-command} uses too. You need it for documents that are no plain text, for many edits in one step, and for formatting. A command then
says that it is given the document: @racket[(make-command 'name run #:title "…" #:help "…" #:arguments (list (make-argument 'document document-handle-type)))], which
@racket[(register! 'command 'name …)] adds, and @tt{run} is called with @tt{context} and @tt{document}. It does four things.

@itemlist[#:style 'ordered
 @item{@bold{Read.} @racket[(call-service 'documents 'read document)] gives the document as it is at this moment. It never changes
       after that, whatever you type meanwhile. @tt{snapshot-value} is what is in it, and @tt{snapshot-version} is a number
       that says which moment it was.}
 @item{@bold{Find the place.} @tt{(context-selection context)} gives two positions, where the selection starts and where it ends. They are the same when only
       the caret is there. Position 0 is before the first letter.}
 @item{@bold{Say what changes.} An edit is @tt{(list from to words)}: put @tt{words} in place of what is between the two
       positions. @tt{(text-change content edits)} takes a list of them. All positions are those of the text as you read
       it, so you never have to work out how one edit moves the next. Two edits may not overlap.}
 @item{@bold{Hand it in.} @tt{(call-service 'documents 'commit-one document (snapshot-version now) … )} makes the change. The
       last part, @racket[(hasheq 'label "Capitals")], is the name of the step for Undo.}]

@bold{Undo.} All that one command changes is one step, whatever it does. So hand in a list of a hundred edits as one change,
not as a hundred changes. If the command fails halfway or you stop it, what it had changed is taken back.

@bold{What a command can reach.} It is given the document you are in, and that is all it can read or change. To see the other open
documents, a part has to ask (@secref{access}).

@subsection[#:tag "before-saving"]{Changing a text before it is saved}

@program["studies/small-extensions/rackmac/trim-on-save/main.rkt"]

This part takes away the blanks at the ends of lines whenever you save. The procedure is given the words of the text and gives those to save. What it changed is a step of its own for Undo, and the caret stays
where it was. It works for notes, programs and other files that are plain text. If the procedure fails, the text is saved as it was.

@subsection[#:tag "mark-pattern"]{Showing a word in another look}

@program["studies/small-extensions/rackmac/mark-todo/main.rkt"]

This part shows each TODO in bold, in the color that Rackmac uses for warnings. A pattern is a string or a regular expression. Next to @tt{#:color} and @tt{#:weight} there are @tt{#:background},
@tt{#:slant}, @tt{#:underline} and @tt{#:strike}.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "access"]{Asking for access}

@itemlist[#:style 'ordered
 @item{With any program, save a text file named @tt{signature.txt} in your Documents folder.}
 @item{Make a command called @tt{Signature}, and replace its program with the one below.}
 @item{Beside @tt{main.rkt}, in the same folder, is a file @tt{part.rktd}. Open it with @menu{File > Open…} and put in what
       is shown here. Save it. The folder is in the list at @secref{where}. You can leave this step out: @menu{Load This Part} sees the request in the program, and adds it to
       @tt{part.rktd} for you.}
 @item{Go back to the program and load it. The first time you use the command, a window asks whether it may read the file. Press @menu{Allow}, and the command does its work.}]

@program["docs/guide/parts/signature/part.rktd"]
@program["docs/guide/parts/signature/main.rkt"]

A part can reach nothing outside Rackmac that it did not ask for: no file, no other program, no web page. It asks in
@tt{part.rktd}, and you are asked, in plain words, when the part first uses it. You get it in the program by writing the same request again:

@verbatim{(granted '(file "~/Documents/signature.txt" read))}

@menu{Load This Part} adds to @tt{part.rktd} what it finds in the program: each @tt{granted}, each command of others that the part runs or gives a key, and what the part steps in for.
It does not add @tt{(full)}, or the taking of a name that is somebody else's. Whoever you give the part to sees all of that before it runs.

The value you get is called a @deftech{grant}. @tt{file-read} takes the grant and not the name of a file. That is why the
part can read this file and no other.

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (list @bold{Request} @bold{What it gives} @bold{Used with})
       (list @tt{(file "~/Documents/a.txt" read)} "one file; read-write to change or delete it too" @tt{file-read file-write! file-facts file-trash! file-delete!})
       (list @tt{(folder "~/Documents/Notes" read)} "all in a folder; read-write to change and delete too" @tt{folder-list folder-file folder-subfolder folder-make! folder-rename!})
       (list @tt{(network "example.com" 443)} "one place on the network" @tt{network-connect})
       (list @tt{(program "/usr/bin/git")} "one program, which can do all that you can. With a name alone, as in (program \"git\"), you are asked where it is" @tt{program-run program-start})
       (list @tt{(environment "HOME")} "one environment variable" @tt{environment-read})
       (list @tt{(clipboard-read)} "what you copied, in any program" @tt{clipboard-text})
       (list @tt{(open-with-system)} "opening links and files in other programs" @tt{open-with-system})
       (list @tt{(notes tasks)} "the files of the part's own kinds in your folders of notes, to show and change their tasks in Today, remind of times and move headings; and the tasks, headings and properties in all your notes" @tt{text-tasks text-sections text-archives})
       (list @tt{(notes names)} "the names of your notes and of the headings in them, for a link that leads there" @tt{rackmac/notes})
       (list @tt{(documents titles)} "the names of the open documents; read or change for what is in them and in your settings" @tt{call-service})
       (list @tt{(call (command undo))} "running a command that is not the part's own" @tt{run-named-command ask-for-command})
       (list @tt{(view elements)} "drawing its own controls, which reach past its own place" @secref{showing})
       (list @tt{(observe-input)} "everything you type" "the kernel's manual")
       (list @tt{(full)} "everything: Rackmac cannot hold the part to a list" "the kernel's manual"))]

A place is written in full, or from your own folder as @tt{~/Documents/…}. Ask for as little as you can: whoever turns the part on reads the list.

@bold{When the part changes, it asks again.} What you allow is this part with exactly these files in it. Rackmac says what is
new in the list.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "format"]{A kind of text file}

@itemlist[#:style 'ordered
 @item{Make a command called @tt{Task List}, replace its program with this one, and load it.}
 @item{With any program, save an empty text file named @tt{work.tasks}, and open it in Rackmac.}
 @item{Type the lines @tt{Today:} and @tt{[ ] Call the printer}. Choose @menu{View > Outline}: the heading shows there, and a
       click on it takes you to it.}
 @item{With the caret in the second line, press @keys["Cmd+Shift+K" "Ctrl+Shift+K"]. The task is marked with an x. The same
       key takes the mark off.}]

@program["docs/guide/parts/task-list/main.rkt"]

@itemlist[
 @item{@tt{make-text-kind} makes the kind. @tt{#:files} says which files are of this kind, and @tt{#:examples} holds a text or two that Rackmac
       tries when the part is loaded. The file stays plain text that any program can open. Typing, Find, Undo and saving
       work without another line from you.}
 @item{@racket[(in-kind 'task-list)] is where something holds. With @tt{#:scope here}, the command and its key are there in these
       files and nowhere else, so the key can mean something different in your notes.}
 @item{@tt{text-outline} gives the headings, each as @tt{(outline-entry level title position)}. From them Rackmac also collapses a section of a text to its heading. It is asked at every key while the
       outline shows, so it should be quick.}]

For something that takes longer to work out, such as colours for a long text, a part works out a @tt{derived} value when you pause, and
@tt{text-decorations} show it. The part’s code runs as that part. Both see every document of the kind, so the part has to ask for
@tt{(documents read)}. Rackmac's Markdown works this way (@tt{rackmac-parts/markdown}). A copy of that part carries its kind, look, and commands.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "long"]{Work that takes a while}

@itemlist[#:style 'ordered
 @item{Make a command called @tt{Quotation}. Put the two files below in its folder and load it. The window says: @italic{This one
       also asks to:} read what you copied, in any program.}
 @item{Copy a few lines in any program, go to a note and run @menu{Paste as Quotation}.}]

@program["docs/guide/parts/quotation/part.rktd"]
@program["docs/guide/parts/quotation/main.rkt"]

You can go on typing whatever a part does, because a command has to be quick. One that has not ended after two
seconds is ended by Rackmac, and what it changed is taken back. The network, other programs and the clipboard can take
longer than that, so @tt{network-connect}, @tt{program-run}, @tt{program-write!} and @tt{clipboard-text} are refused in a command itself.

@itemlist[
 @item{@tt{(start-work (lambda () …))} does something beside your typing, and the command goes on at once. A part may have
       four of these at a time.}
 @item{@racket[(ask-for-command 'insert-quotation context document words)] runs a command when the work is done. You have gone on typing in the meantime,
       so that command reads the document again before it changes it.}
 @item{@menu{Help > Stop the Running Command}, or @keys["Cmd+." "Ctrl+."], ends a command while it runs, with the work it
       started. Work goes on when its command has ended by itself, so give it an end of its own. The programs that parts have running
       are ended too, whenever they were started.}]

@; ------------------------------------------------------------------------------------------------
@section[#:tag "window"]{A panel, a menu item and a button}

@itemlist[#:style 'ordered
 @item{Make a command called @tt{Tally}, replace its program with this one, and load it.}
 @item{Choose @menu{View > Tally}. The panel opens at the right. Press @menu{One More} in it.}
 @item{Choose @menu{Tools > Count One More}, or press the new button in the toolbar. The number in the panel goes up.}]

@program["docs/guide/parts/tally/main.rkt"]

@itemlist[
 @item{@bold{The panel.} @racket[(panel "Tally" 'right tally)] has a title, a place and what it shows. The place is @racket['sidebar], @racket['right] or
       @racket['bottom]. The @menu{View} menu lists every panel. This one shows a view as data: @tt{describe} says what is in it now, @tt{happened} is told
       which button was pressed, and @tt{view-changed!} has it described again (@secref{showing}).}
 @item{@bold{A panel of rows} needs no view. Give @tt{panel} a procedure of the context instead: each part of the value it gives, such as each thing in a list, is a row.
       It sees the document in front and no other. Copy and finding work in the rows without another line from you.}
 @item{@bold{The menu item.} @racket[(menu-item 'count-one 'tools 50 10)] names the command, the menu, a group and a place in the group. The menus are
       @racket['file], @racket['edit], @racket['view], @racket['format] in notes, @racket['tools], and @racket['context] for a right click in a document.
       To have a menu of your own, register a @tt{menu-title} under the kind @tt{menu}.}
 @item{@bold{The button.} @racket[(toolbar-item 'count-one 'add 50 10)] names the command and one of Rally's pictures.}]

Register the command first, and then what runs it. All of this goes away when the part is turned off.

@tt{rackmac/shell} has two more: @tt{status-segment}, for words in the status line, and @tt{settings-item}, for a line in Settings that changes a setting of the part's own.
What each takes is in the reference.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "replace"]{Taking the place of something in Rackmac}

The list you find a command in is a part as well, called the picker. Here is another one. It is shorter than Rackmac's and
finds only titles that have your words in them just as you typed them.

@itemlist[#:style 'ordered
 @item{Make a command called @tt{Plain Picker}, put these two files in its folder, and load it. The window says:
       @italic{This one also asks to:} stand in for the picker, which sees all that the picker is given.}
 @item{Choose @menu{Tools > Parts…}. Under @menu{In Place of Rackmac's Own}, choose @tt{plain-picker} for the picker.}
 @item{Press @keys["Cmd+Shift+P" "Ctrl+Shift+P"]. Your picker opens.}
 @item{To go back, choose @menu{Rackmac's own} in the same place.}]

@program["studies/redesign/plain-picker/part.rktd"]
@program["studies/redesign/plain-picker/main.rkt"]

@tt{(provides (service picker))} in @tt{part.rktd} asks to do this work, and @tt{provide-service!} does it. Loading the part
does not put it in place: you choose that in the Parts window, and you can change your mind there.

If your part fails three times within a minute, Rackmac uses its own again until the next start. Two services hold something you would not want to lose: @tt{documents},
which has every open document, and @tt{history}, which has all that you can undo. A part in their place is @italic{on trial}. Rackmac keeps what was there before until you
press @menu{Keep}, and @menu{Go Back} brings it back.

These can be replaced: @tt{picker}, @tt{asker}, @tt{keys}, @tt{menus}, @tt{toolbar}, @tt{panels}, @tt{outline}, @tt{folders}, @tt{today},
@tt{editor}, @tt{status}, @tt{files}, @tt{session}, @tt{settings}, @tt{documents} and @tt{history}. What each is given and has to answer is in
@tt{docs/SERVICES.md}. The best start is Rackmac's own part for it, in @tt{rackmac-parts}.

@subsection[#:tag "group"]{A key for several commands}

When your commands belong together, one key can show all of them, each with a letter. Name the group and give it the key:

@verbatim|{
(register! 'command-group 'lines (command-group "Lines" '(sort-lines join-lines)))
(register! 'key-binding (key-chord "Mod+Alt+L") (invocation-template 'show-command-group '(lines)))
}|

Rackmac finds the letters in the titles. If @tt{sort-lines} has the argument
@tt{(make-argument 'order (one-of-type "order" '("A to Z" "Z to A")))}, the menu shows the order too, and @tt{1} changes it. What was chosen last is
there again the next time. @tt{command-group} is in @tt{rackmac/shell}.

@subsection[#:tag "recorded"]{A command from a recording}

You can have the first version of a command written for you.

@itemlist[#:style 'ordered
 @item{Choose @menu{Tools > Record Actions}, and do once what the command is to do. Use the keys to move, since the mouse is not recorded.}
 @item{Choose @menu{Tools > Stop Recording}, and try it with @menu{Tools > Play Recording}.}
 @item{Choose @menu{Tools > Save Recording as a Command…} and give it a name. The part opens, with a line for each step:}]

@verbatim|{
(define (run context document)
  (define (do command . values) (apply run-named-command command context values))
  (do 'move-caret 'row-start)
  (do 'type-at-caret "- ")
  (do 'move-caret 'down)
  (void))
}|

Change what you like, and choose @menu{Tools > Load This Part}. A line that is commented out gives it a key, and another a button in the toolbar. Any part can use
@tt{type-at-caret}, @tt{move-caret} and @tt{delete-at-caret} when its manifest asks for them, as the saved one does.

@subsection[#:tag "one-definition"]{Changing one definition of Rackmac's own}

To change something small in a part of Rackmac's own, change the one definition that does it. All else of the part stays Rackmac's own, and is updated with Rackmac.

@itemlist[#:style 'ordered
 @item{Find the definition. @menu{Tools > What Does This Do?} shows the source of a command or a key, and the Parts window has @menu{Show Program} for each of Rackmac's own parts. F12 goes from a
  name to its definition.}
 @item{Put the caret in it, and choose @menu{Tools > Change This Definition}. A file of your own opens, with the definition as it is. Nothing has changed yet.}
 @item{Change it, and choose @menu{Tools > Load This Part}. The question says that your version takes the place of Rackmac's own part.}]

The definition can use every name that the program has which it comes from, and you may put a helper or a @tt{(require ...)} beside it. It has to define the same name. You can change several definitions
of a part, each in its own file.

The Parts window lists what you changed. @menu{Compare} shows your version beside Rackmac's own, and @menu{Take Back} has Rackmac's own again. So has @menu{Tools > Use Rackmac's Own Definition}, with your version in front. When a new Rackmac changed the same definition,
Rackmac's own part is used and a message says so: compare the two there, and then choose @menu{Keep Mine} or @menu{Take Back}. In safe mode none of your changes is used.

@subsection[#:tag "round"]{Going round a command or a function}

A part can step in before and after something that Rackmac does, without a copy of it.

@verbatim|{
(wrap-command! 'paste-text
  (lambda (next ctx document from to words)
    (next ctx document from to (string-replace words "\u00A0" " "))))
}|

The first argument, @tt{next}, does what was done before, and the others are what the command was given. The part decides whether to call @tt{next}, with what, and what comes after it.

@racket[(wrap-function! 'markdown "look.rkt" 'heading-look (lambda (next . arguments) …))] does the same for any function that is defined at the top of a
program in one of Rackmac's own parts: the part, the file, and the name. Rackmac loads its own part once more, in a form that can be changed, when yours is the first that steps in there.
What your part steps in for ends when it is turned off.

This works for a function that makes controls of the window too, when your part has @tt{(require rackmac/elements)}. Yours then runs on the window's own thread, so it has to be quick.

@subsection[#:tag "copy"]{Changing a copy of a whole part}

To change much of a part, change a copy of it. This works for every part that Rackmac is made of, also for those that
only add commands.

@itemlist[#:style 'ordered
 @item{Choose @menu{Tools > Customize a Copy…} and pick the part. Its files are copied to your parts folder, and the main one opens. Nothing has changed yet.}
 @item{Change it, and choose @menu{Tools > Load This Part}. The question says that your copy takes the place of Rackmac's own part.}
 @item{Your copy is used from then on, also after the next start.}
 @item{To have Rackmac's own back, turn your copy off in the Parts window.}]

If your copy cannot be loaded, Rackmac's own goes on. If it fails too often, Rackmac's own takes over. The line @tt{(copy-of "…")} in @tt{part.rktd} says which version of
Rackmac's part yours was made from: leave it as it is. When a new Rackmac brings another version of that part, the Parts window says so. Yours is still used, without what is new.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "showing"]{Two ways to show something}

The plain picker shows a field and a list, and yet it draws nothing. There are two ways to do that.

@bold{A view as data} is a description: a column with a field and a list in it. @tt{(require rackmac/views)} has the words for
it, and every part may use them. You give @tt{described-view} a title, a procedure that describes what to show now, and one that is told
what the person did. After each thing the person does, the view is described again. It cannot make the window hang, and Stop
works on it.

@bold{A view of elements} is drawn by your part, with Rally, the toolkit that Rackmac is built on. It can do anything a
window can: move the caret in a list while you type in a field, or draw a chart. It needs the request @tt{(view elements)}, and the window that asks you says why that matters: its
controls can cover the rest of the window, take over the keyboard, get what you paste, and replace what you copied, and they can make the window hang, which Stop cannot end. Rackmac's own picker is one:

@program["rackmac-parts/picker/main.rkt"]

Begin with data. Go over to elements when there is something you cannot describe. What the two libraries have is listed in
@tt{docs/ELEMENTS.md}.

Either kind can be shown in a panel of the part's own (@secref{window}), or where the part takes the place of something, such as the picker.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "who"]{What does this do?}

Choose @menu{Tools > What Does This Do?} and type a command, a key, a setting, a part, or a name you saw in a program. The window that opens says what it does, which part
made it, and which others change it, stand in for it or give it a key. @menu{Show Source} opens the file at the line where that is written, also in Rackmac's own parts, which
are good examples. For a part it lists all that the part adds; @menu{What It Adds} in the Parts window shows the same.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "console"]{Trying something out}

Choose @menu{Tools > Racket Console…}. What you type there runs when you press Return, and what it gives stands below it. @menu{Runs in} says where:

@itemlist[
 @item{@menu{Racket} is a Racket of its own, apart from Rackmac. It cannot reach your files, the network or other programs.}
 @item{@menu{The part language} is what a part has that was given nothing. A command that you register there works, until you close the window.}
 @item{Each of your own parts that is on. You have the names of its main file there, also those that it does not provide, and what you allowed it. Try a
       procedure of yours with a few values, or look at what it keeps.}]

@menu{Stop}, or ⌘., ends what runs. In a part, what you defined stays until the part is loaded again; Racket itself starts again without it.

@subsection[#:tag "live"]{Changing a part while it goes on}

With a program of a part of yours in front, @menu{Tools > Run This Definition}, or @keys["Cmd+Alt+Return" "Ctrl+Alt+Enter"], runs the definition at the caret inside the part. With words selected
it runs those, and shows what they give. The file need not be saved.

@itemlist[
 @item{All that uses the function uses the new one from then on: a command, a key, a panel that is open. What the part keeps in its variables stays.}
 @item{A command made with @tt{define-command} gets its new title, help and key as well.}
 @item{A mistake is told with its line, and the part goes on as it was.}
 @item{@tt{start} is not run again. For what it does, load the part.}]

It works in your version of one of Rackmac's own definitions too (@secref{one-definition}), once that is loaded.

The Parts window lists what you changed so under the part. @menu{Compare} shows it beside what the part had when it was loaded, and @menu{Take Back} has that again. All of it is gone when the part is
loaded again, so load it to keep what is in the file.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "checks"]{Checking that it still works}

A part can say what is expected of it. Then you can change it and see at once whether it still does the rest.

@program["docs/guide/parts/checked/main.rkt"]

Choose @menu{Tools > Check This Part} with a file of the part in front. It saves and loads the part, as @menu{Load This Part} does, and runs its
checks. The panel @menu{Checks} lists each with its result, and a click goes to it in the program.

@itemlist[
 @item{@racket[part-check] is for a procedure of yours: @racket[(expect is wanted)] says what the first should be. The check ends at the first that is another.}
 @item{@racket[command-check] is for a command: the text of a document, and what it should be afterwards. @tt{#:select} says what is selected in it, from which
       letter to which, and @tt{#:arguments} what the command would otherwise ask for. The command runs in a document of its own, which no tab shows and
       nothing keeps.}]

A check runs with what your part may do, no more and no less. One that writes a file really writes it.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "slow"]{Finding out why it is slow, or not asked}

Choose @menu{Tools > Follow the Next Command}, and then the command: with its key, in a menu or in Find a Command. The panel @menu{Followed Command} lists what it called, in the
order it did: whose code that was, how long it took, and how long without what it called itself. So a listener or a service of yours that is missing in the list was not asked.
Below stand the functions in which the time went, also those inside your part. A double click on one shows it in its program. These times are about right, not exact: they come from
looking at the command a thousand times a second.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "permissions"]{What you are asked, and how often}

A part works with the documents you use it in, and that is never asked. You are asked when it first does one of these:

@itemlist[
 @item{read or change a file that is neither in a folder of notes nor open;}
 @item{connect to another computer, or open a link;}
 @item{start another program;}
 @item{read the clipboard or an environment variable, which can have passwords in them;}
 @item{be turned on with full access.}]

A command that has to ask stops, and what it had changed is put back. It runs again when you press @menu{Allow}. Work that goes on by itself waits, and a bar at the top of the window says so.

Choose @menu{Tools > Parts…} and look under @menu{When Parts Ask You} to say how often: each time, once for each part, only tell me, or never. You can choose for everything, and for each kind. Parts that are not your own have a line too, which starts as
@menu{Ask each time}. With each part you see what you allowed it, and @menu{Ask Again} forgets that.

A part is your own when you made it here. When another program changes its files, you are asked before it is turned on. If that was you, in another editor, tick @menu{This is my own part}, and you are not asked about that part again.

These questions help you to know what a part does.

@subsection[#:tag "apart"]{A part that somebody else made}

It runs in a program of its own, which the system keeps from your files, other programs and the network. Rackmac does for it what you allowed, and nothing else. You use it as any other part.

Whoever writes a part need not do anything for this. But some things work only inside Rackmac: @tt{(view elements)}, kinds of text files, settings, taking the place of something, going round a command or a function, @tt{(full)}, and a command that is asked for
a document or a place in one. The window that asks about the part says so when it is one of these. You can tick @menu{Run it inside Rackmac}. It can then get at all that you can if it is written to harm you, so do that only when you trust who made it. So is it with
@menu{This is my own part}.

On a system that has no way to keep a program apart, the window says that the part runs inside Rackmac.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "wrong"]{When something goes wrong}

Choose @menu{Tools > Parts…}. Under @menu{Your Parts}, each part says how it is, with its last problem. @menu{Go to Line} opens its program where that was.

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (list @bold{It says} @bold{What to do})
       (list "on" "Nothing.")
       (list "on, and its files have changed since" "Load Again takes the files as they are now.")
       (list "not allowed yet" "Turn On… asks you.")
       (list "not on yet" "Turn On loads it.")
       (list "could not be loaded" "Read the last problem. The version from before, if there was one, is still on.")
       (list "turned off by Rackmac, because it failed too often" "Change it and load it again.")
       (list "off in safe mode" "Help > Restart Normally."))]

What fails while a part runs also shows in the Activity Log: @menu{View > Activity Log}. The newest is first, with the part, how serious it is and
the time. What took too long or was refused is there too, for your own parts. A double-click shows all of it, and can turn the part off.
Your part writes there too: @racket[(log-info "~a files" n)], and @tt{log-warning} and @tt{log-error}, which Racket's own log also gets.

@bold{First mistakes.}

@itemlist[
 @item{@italic{does not begin with the line #lang rackmac/part}: that has to be the very first line, with nothing before it.}
 @item{@italic{unbound identifier}: a word is misspelt, or its library is not in @tt{require}. @tt{string-join} and
       @tt{string-split}, for example, need @tt{racket/string}. Some of Racket is left out on purpose: a part has
       @tt{start-work} and no @tt{thread}, and @tt{file-read} and no @tt{open-input-file}.}
 @item{@italic{a part may require only a library on its list, or a file of its own}: the list is @tt{racket/list},
       @tt{racket/math}, @tt{racket/string}, @tt{racket/match}, @tt{racket/set}, @tt{rackmac/documents}, @tt{rackmac/text},
       @tt{rackmac/undo}, @tt{rackmac/data}, @tt{rackmac/views}, @tt{rackmac/shell}, and with @tt{(view elements)} also
       @tt{rackmac/elements} and @tt{rackmac/editor}. A file of your own in the same folder is written
       @tt{(require "words.rkt")}.}
 @item{@italic{expected: ) to close (}: a bracket is missing. It is nearly always at the end of the piece you changed last.}
 @item{Nothing happens: is the part on? Is the command one that applies here? Is the key taken by something else?}]

@bold{If Rackmac does not start properly} because of a part, it starts in safe mode the next time. Only its own parts are on then, and the
Parts window lets you turn yours off or change it. You can also choose @menu{Help > Restart in Safe Mode}.

@; ------------------------------------------------------------------------------------------------
@section[#:tag "where"]{Where parts are, and what is in one}

Each part is a folder in Rackmac's own folder:

@itemlist[
 @item{macOS: @tt{~/Library/Application Support/Rackmac/parts}}
 @item{Windows: @tt{%APPDATA%\Rackmac\parts}}
 @item{Linux: @tt{~/.config/Rackmac/parts}}]

To take a part someone gave you, put its folder there and turn it on in the Parts window. Look at what it asks for. Until
Rackmac can run a part in a process of its own, take parts only from people you trust.

@tt{part.rktd} says what the part is. It is data and is never run:

@verbatim{
(part 1
 (id my-part)                              ; small letters, digits and hyphens
 (provides (service picker))               ; what it can stand in for
 (needs (clipboard-read) (view elements))  ; what it asks for
 (main "main.rkt"))                        ; the file that is run; main.rkt when left out
}

Only @tt{id} has to be there. The other files are programs, all in the folder itself and each beginning with @tt{#lang rackmac/part}.

The main file runs from top to bottom when the part is turned on. One that defines a procedure @tt{start} has it called after that, with all that was allowed.

What a part keeps in its own variables is gone when it is loaded again. What matters belongs in a document or a file.

@; ------------------------------------------------------------------------------------------------
@section{Everything a part can add}

@tt{(register! kind name value)} adds something, and it goes away with the part. @tt{#:scope} says where it holds:
@tt{everywhere}, @racket[(in-kind 'markdown)], @tt{(in-mode …)} or @tt{(in-document …)}.

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (list @bold{Kind} @bold{Value} @bold{For})
       (list @tt{command} @tt{make-command} "something a person can do")
       (list @tt{key-binding} @tt{invocation-template} "a key that runs a command")
       (list @tt{setting} @tt{make-setting-spec} "a setting, read with context-setting")
       (list @tt{document-kind} @elem{@tt{make-text-kind}, @tt{make-document-kind}} "a kind of file")
       (list @tt{panel} @tt{panel} "something beside the documents")
       (list @tt{menu-item} @tt{menu-item} "a command in a menu")
       (list @tt{menu} @tt{menu-title} "a menu in the menu bar")
       (list @tt{toolbar-item} @tt{toolbar-item} "a button in the toolbar")
       (list @tt{status-segment} @tt{status-segment} "words in the status line")
       (list @tt{settings-item} @tt{settings-item} "a line in Settings")
       (list @tt{text-outline} "a procedure that gives outline-entry values" "headings")
       (list @tt{text-pages} "a procedure that gives a paper-look or #f" "pages with margins, headers and footers")
       (list @tt{paper-sections} "a procedure that gives a list of paper-section" "parts that are printed on paper of their own")
       (list @tt{edge-decorations} "a procedure that gives decorations for the document of a header or footer" "their fonts, colours and pictures")
       (list @tt{paper-notes} "a procedure that gives a list of marks and words" "endnotes, which are printed after the text")
       (list @tt{page-feet} "a procedure that gives a hash of names and documents" "footnotes, at the foot of the page that has their mark")
       (list @tt{margin-typing} "a procedure that gives a change of the document" "typing in a header, a footer or a footnote where it stands")
       (list @tt{text-links} "a procedure that gives a document-link or #f" "links that open with a click")
       (list @tt{text-tasks} @tt{task-format} "the tasks of a kind of file, in Today, and reminders of its times")
       (list @tt{text-sections} @tt{section-format} "moving a heading to another place or file")
       (list @tt{line-break} "a procedure that gives a line-break or #f" "what Enter does, such as in a list")
       (list @tt{text-archives} @tt{archive-format} "archiving what is finished")
       (list @tt{derived} @tt{derived} "something worked out from a document when you pause")
       (list @tt{text-decorations} "a procedure that gives decorations" "how a text looks; needs rackmac/editor")
       (list @tt{change-listener} "a procedure of a commit" "being told of changes")
       (list @tt{change-filter} "a procedure of an edit and the document's value" "looking at a change before it is made"))]

@tt{derived}, @tt{text-decorations}, @tt{text-pages}, @tt{line-break} and @tt{change-listener} need @tt{(documents read)}, and @tt{change-filter} needs
@tt{(documents change)}. A name that another part has already cannot be taken without a request to replace it.

Every name that a part can use is in the reference, @tt{docs/guide/reference.scrbl}. How to work on Rackmac itself is in the
other guide, @tt{docs/guide/rackmac.scrbl}.
