#lang scribble/manual

@title{Working on Rackmac}
@author["marctjones"]

This guide is for people who change Rackmac itself. If you want to add a command or replace something for your own use, you
do not need it: read @italic{Making a part for Rackmac} (@tt{docs/guide/parts.scrbl}) first. It is also the best
introduction to the code, since most of Rackmac's own features are written the same way.

@table-of-contents[]

@section{Running it from the source}

You need Racket 9.3 and Rust's @tt{cargo}. Once after cloning, and again after a pull that moves @tt{rally/}:

@verbatim{
git submodule update --init
cargo build --release --locked --manifest-path rally/native/rally-skia/Cargo.toml
raco make rackmac-shell/main.rkt rally/rally/platform/private/files-macos.rkt
}

The second file is @tt{files-unix.rkt} on Linux and @tt{files-windows.rkt} on Windows. There, build @tt{rally-sandbox} in the same way as @tt{rally-skia}.

Then, with files to open if you like:

@verbatim{racket rackmac-shell/main.rkt [--safe] [file ...]}

It uses your own settings and your own parts. @tt{--safe} starts it with only its own parts.

@section{The four pieces}

@verbatim{
rackmac-shell      the window: tabs, menus, panels, files, Settings, the Parts window
rackmac-parts      the parts that come with Rackmac, in #lang rackmac/part
rackmac-elements   what a part may draw with
rackmac-kernel     documents, names, commands, grants, loading parts, Stop; no window
rally/             the toolkit, a repository of its own (a submodule)
}

A piece knows those below it and never those above it. The kernel holds documents, names, and Stop, and has no window. The shell is the window. A part’s code runs as that part, with the grants it was given. A part reads a document and draws its look through those grants. A feature’s kind, look, and commands live in the part that owns them, and a copy of the part carries that code. The
parts are not required by anything: the loader reads them when Rackmac starts.

@itemlist[
 @item{@bold{The kernel} holds one table of names, the @italic{registry}. Everything that can be replaced is an entry in it: a kind
       (such as @tt{command}), a name, a value, a scope that says where it holds, and an owner. It loads parts, hands them their
       grants, and ends one that hangs. A thing belongs in the kernel only if a part that replaced it could give itself anything, or if a person needs it
       to get back from a mistake.}
 @item{@bold{The parts} do the work: @tt{documents}, @tt{history} (Undo), @tt{settings}, @tt{text}, @tt{editor} (with Find),
       @tt{files}, @tt{session}, @tt{folders}, @tt{outline}, @tt{today}, @tt{panels}, @tt{keys}, @tt{menus} and @tt{picker}. Each provides a
       @italic{service}, a name with a contract that another part can take over; @tt{text} only adds commands.}
 @item{@bold{The elements} are three libraries: views described as data, Rally's elements, and the text view. Each name in them was
       looked at before it was passed on, because an element can reach the whole window.}
 @item{@bold{The shell} is the program with the window. It keeps what is open in one immutable value, the @italic{workspace}, and
       everything on screen is computed from it. It declares the services that need a window and starts the parts.}]

The format libraries (@tt{rackmac-markdown}, @tt{rackmac-notes}, @tt{rackmac-docx}, @tt{rackmac-sheets}, @tt{rackmac-pptx}, @tt{rackmac-odf}, @tt{rackmac-rtf}, @tt{rackmac-compound}, @tt{rackmac-old-office}, @tt{rackmac-iwork}, @tt{rackmac-docling}, @tt{rackmac-mail}, @tt{rackmac-pdf}, @tt{rackmac-svg}, @tt{rackmac-flow}, @tt{rackmac-slides}, @tt{rackmac-mdslides}, @tt{rackmac-lens}) read
and write files. They need no part of the editor, so any Racket program can use them.

The old core is gone from this branch. The tag @tt{old-core} still has that tree.

@section{What happens when you press a key}

Following one key through the code shows how the pieces fit.

@itemlist[#:style 'ordered
 @item{Rally's text view gets the key and asks the pane it is in (@tt{rackmac-shell/text-pane.rkt}) to make an edit.}
 @item{The shell puts the edit in the document's queue (@tt{rackmac-shell/typing.rkt}, @tt{waiting.rkt}), and in its turn the command @tt{edit-text} runs with the
       document and the edit. All that a person does is a command, so
       that it can be found, given another key, or replaced.}
 @item{The kernel's loop runs the command, one at a time, with a limit on how long it may take (@tt{rackmac-kernel/private/loop.rkt}).}
 @item{The command changes the document. The kernel holds the documents. The built tree still sends the change through the service @tt{documents}; the design is that the kernel holds the document.}
 @item{It tells the listeners. The history part records the step for Undo. The workspace follows
       (@tt{rackmac-shell/workspace.rkt}), and what is on screen is computed again.}
 @item{What takes longer, such as how a Markdown note looks, is worked out by the part that owns that feature, when you pause.}]

So a change is made in one place, the old value is still there for Undo, and nothing waits for something slow. When a slow command holds the loop, the
window waits about a frame for its edit. Then it shows the text with the edits that wait for their turn, @tt{shown-signal}, and goes on. They are moved past what
others change meanwhile, and the copy of unsaved work has them. Commands see the document without them, and one that is asked for later comes after them.

@section{Where a change belongs}

Take the first line that fits.

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (list @bold{You want to} @bold{Look in})
       (list "add a command, a key or a kind of text" @elem{a part; see @tt{docs/guide/parts.scrbl}})
       (list "change how something works that a part does" @elem{that part in @tt{rackmac-parts}})
       (list "change Markdown: its look, its commands" @elem{@tt{rackmac-parts/markdown}. A copy of that part carries them})
       (list "read or write a file format" @elem{its library, such as @tt{rackmac-docx}})
       (list "add a panel, a menu item, a button or a line in Settings" @elem{a part, or for the window's own @tt{panel.rkt}, @tt{menus.rkt} and @tt{settings.rkt} in @tt{rackmac-shell}})
       (list "let parts draw with something new" @elem{@tt{rackmac-elements}, and the list in @tt{docs/ELEMENTS.md}})
       (list "let parts add a new kind of thing" @elem{@tt{rackmac-shell/entries.rkt}, with its struct})
       (list "make a control, or change how one looks" "Rally, in its own repository")
       (list "change who may do what, or how Stop works" @elem{@tt{rackmac-kernel}, after reading @tt{docs/KERNEL.md} §9 and §10}))]

If a feature can be a part, make it one. It can then be replaced, turned off by whoever does not want it, and can break nothing else.

@section{How the code is written}

@itemlist[
 @item{@bold{Values do not change.} Data is an immutable struct, list or hash. State that changes is in few, known places: the registry, the kept
       cells, the workspace's signal.}
 @item{@bold{Contracts at the edge.} What a module gives others is in @tt{(provide (contract-out …))} with a contract that says something. Inside, plain
       functions. A part has no contracts: the kernel checks what crosses.}
 @item{@bold{Entries, not lists.} The shell's own menu items, panels and commands are registered like anyone's. Do not write a list of them
       somewhere else.}
 @item{@bold{Functions first}, a macro only for what a function cannot do, and classes nowhere.}
 @item{@bold{Short modules.} Each begins with a comment that says what it is for. Other comments say why, not what.}
 @item{@bold{Fix the cause.} If Rally is wrong, it is put right in Rally. A workaround gets an issue with the label @tt{tech-debt}.}
 @item{@bold{All three systems.} macOS, Windows and Linux count the same. Write @tt{Mod} for Cmd or Ctrl.}
 @item{@bold{No new dependency} beyond Racket's own distribution without asking Marc.}]

Which data structure to use for what, with examples, is in @tt{docs/DATA-IDIOMS.md}. What people see and press follows @tt{docs/PRODUCT.md},
“The interface”.

@section{A shipped part, step by step}

@itemlist[#:style 'ordered
 @item{Read a small one: @tt{rackmac-parts/session} is five lines, and @tt{rackmac-parts/outline} is a little more.}
 @item{Make the folder @tt{rackmac-parts/@italic{name}} with @tt{part.rktd} and @tt{main.rkt}. Its manifest is its approval, so ask for no more than it needs.}
 @item{If it takes over work that the shell does, the shell declares a service for it with @tt{make-service-slot}: a contract, a time limit, and a sentence that
       says what it is. What the two exchange is plain data, with its structs in @tt{rackmac-shell/entries.rkt}.}
 @item{Add its name to the list in @tt{rackmac-shell/start.rkt}, and to @tt{parts} in @tt{rackmac-parts/info.rkt}, so that @tt{raco} leaves it to the loader.}
 @item{@tt{raco make} does not compile a part. A mistake in one shows when it is loaded.}]

@section{Building, and handing in}

@itemlist[
 @item{Compile what you changed: @tt{nice raco make -j 2 @italic{files}}.}
 @item{Work on a branch from @tt{develop}, and merge into @tt{develop}. @tt{main} moves when Marc says so. Tests run when Marc asks.}
 @item{Commits are small. The first line says what changed and names the issue; the rest says why.}
 @item{Compare the time of a key with the results before when you change what a key goes through:
       @tt{racket rackmac-shell/bench/key.rkt}. It opens no window.}]

The rest of the working rules are in @tt{docs/DEVELOPMENT.md}.

To build these pages, and the kernel's manual:

@verbatim{
racket -S . -l- raco scribble ++main-xref-in --dest @italic{folder} docs/guide/parts.scrbl docs/guide/rackmac.scrbl docs/guide/reference.scrbl docs/guide/outline.scrbl
racket -S . -l- raco scribble ++main-xref-in --dest @italic{folder} rackmac-kernel/scribblings/rackmac-kernel.scrbl
}

@section{Where to read on}

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ())
 (list (list @bold{Page} @bold{What it answers})
       (list @tt{docs/PRODUCT.md} "who Rackmac is for, and the rules for what people see")
       (list @tt{docs/REDESIGN.md} "the design, why it is this way, and the order of building")
       (list @tt{docs/KERNEL.md} "how the kernel works, piece by piece")
       (list @tt{docs/SERVICES.md} "each service that can be replaced")
       (list @tt{docs/ELEMENTS.md} "what parts draw with")
       (list @tt{docs/ASSISTANT.md} "what the assistant may do, and what leaves the computer")
       (list @tt{docs/CLAUDE-CODE.md} "what Claude Code can read and offer from outside, and what it cannot")
       (list @tt{docs/PRESENTATIONS.md} "how everything has a text form")
       (list @tt{docs/DECISIONS.md} "what Marc decided, when and why"))]
