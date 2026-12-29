# The assistant

A language model that works in Rackmac: on the documents you give it, and, when you allow it, on Rackmac itself (#969). It is off until you choose a model in Settings, under Assistant.

## What it may do

| Level | What it can do | How a conversation gets it |
|---|---|---|
| Reads Only | read the documents you gave it | New Conversation, Read Only, or as the usual level in Settings |
| Content | also change those documents: the text of notes, Word documents, code and other plain text, and the cells of `.xlsx` files | the usual level |
| Programming | also look at how Rackmac works, and offer parts, changed copies of Rackmac's own parts, settings, and commands to run | New Conversation with Programming, and your yes |

- **The level belongs to the conversation.** Another level is a new conversation that knows nothing of the one before. Settings cannot make Programming the usual level. Safe mode has no Programming.
- **The level is checked twice**, when the model is told which tools there are and again when it calls one. What a model writes cannot raise it.
- **Documents.** A conversation begins with the document in front, and one with Programming with none. Give the Assistant This Document adds one. The model can ask for no others, and cannot look into folders.
- **Changes to a document** go straight into the text, marked, and are easily taken back: see below. In Settings, Show Each Change First has them shown before they are made. The files of your own parts, settings and commands are always shown first.
- **Code** is shown before it is written to the disk, with hidden characters written out. Then Rackmac's usual question names what the part may reach and allows exactly those files. Every later version is shown and asked for
  again. A part from the assistant has the same limits as any other: its grants, its own compartment, Stop, and turning it off in the parts window.
- **It cannot change its own settings**, choose a model, run its own commands, or give itself a document.
- **Stop** ends the answer, closes the connection, and takes away a question that is waiting.

## Changes in the open document

Say what you want in the panel beside the document. Return sends it and Shift+Return begins a new line; while an input method is composing, as for Japanese, Return only takes what it composed. The cursor is there when the panel opens, and **Show the Assistant** goes back there when it is already open. The changes go in one after another while the model still writes, and nobody is asked first.

- **The document is edited itself.** Every model is told to make what you ask for in the text, and not to answer with a corrected version or a suggestion. In the panel it says in a sentence what it did. It writes there when you ask a question.
- **Which documents.** Markdown notes, code, `.csv` and other plain text; the text of `.docx`, `.odt` and `.rtf` files; and the cells of `.xlsx` files. Slides, PDF and the spreadsheets of other programs it can only read, and it says so.
- **What changed is marked.** New words are green and underlined. Words that were taken out stand struck through in red where they were. Only the words that differ are marked. The marks are not in the text: they are not saved, printed, copied or found.
- **Undo Changes**, in the panel and in the Edit menu, takes back all that your last request changed, in every document it changed, and leaves what you typed. Again takes back the request before it. **Redo Changes** goes forward again.
- **Each conversation has a queue of its requests.** With two or more, **Requests** in the panel lists them in the conversation's place, with your words and the documents they changed. **Undo Back to Here** takes back that request and all after it. **Redo to Here** does them again, up to
  that one. What you type in between does not end Redo; a new request that changes something does. A new conversation begins an empty queue.
- **Where you changed the same words since**, what you wrote stays beside the words that come back, and the panel says so. When a change cannot be told from what came after, nothing is changed, and that is said too.
- **Undo**, the key, takes back all of one request as one step, "Assistant's Change". It and the queue have one record: what one takes back is taken back in the other, and nothing is undone twice.
- **Keep** takes the marks away; the request can still be undone. **Next Change** goes to the next changed place.
- **While it writes you can type.** A change names the words it replaces. Those are looked for in the text as it is then, and the change is refused when they are gone or are there more than once.
- **Stop** ends the answer. What was changed until then stays, marked, and Undo Changes takes it back.
- The assistant does not save the file.

### In a Word document

This holds for `.docx`, `.odt` and `.rtf` files.

- **What stays keeps its look.** Only the letters that differ are changed. New words look like those beside them, and what takes the place of words looks like the first of these. A new paragraph is like the one before it; one after a heading is like the text below that heading.
- **No tracked changes, unless you track.** The words are changed as if you had typed them, with the marks above. While Track Changes is on, the assistant's changes are tracked too, by the author "Assistant", so that you can tell them from yours.
- **What the model reads.** Each paragraph is a line. A picture, a footnote's mark, a page break and the end of a cell stand there as a mark such as `⟦cell⟧`. It can take out a picture, and can write or move no such mark. Words that a tracked change has deleted are not shown to it, and stay where they are. Comments, headers and footers it does not read; what footnotes say it reads and cannot change.
- **What it cannot do:** fonts, styles and new headings, the rows and columns of tables, and the words of a field, such as a table of contents or a cross-reference. When a part of a change could not be made, the model is told so.

### In a spreadsheet

- It reads a line for each cell with something in it: the formula or the value, what it shows, and whether it is hidden. It gives cells new content by their names, as if you had typed it, so formulas follow and a cell keeps its look.
- It cannot change how cells look, or insert and delete rows, columns and sheets.
- Changed cells have a green frame, and Next Change goes to them. A request can be taken back after you typed in other cells. It cannot once you changed the same cell, or put in or took out rows or columns.

## What leaves the computer

Nothing before you press Return or Send. The panel always says in a few words whether it leaves the computer and where to, and in full before your first question and under What Was Sent. With a question go: the conversation so far, the names of the documents you gave it, the line and column of the caret or of what is selected, and the text of those documents the model reads. **What Was Sent**, in the panel, shows all of it word for word, Rackmac's own instructions included. With Programming also what it looks up:
names and descriptions of what is in Rackmac, the code of parts, your own included, and recent problems with parts.

| Model | Where that goes |
|---|---|
| Claude, with an API key | to `api.anthropic.com` over TLS, with a key of yours. Claude Opus 5.6, the default, needs 30 days of retention at Anthropic. An organization with zero data retention can enter `claude-opus-5-5` |
| Claude, through Claude Code | to the Claude Code that you installed on this computer and signed in to. It sends it to Anthropic, or wherever you set it up to, and it counts there as your use of Claude Code |
| A model at an address | to that address. `localhost` stays on this computer. Ollama, llama.cpp, LM Studio and vLLM all speak what is needed. An address on another computer must be `https` |
| An Ollama model whose name ends in `cloud` | to the program on this computer, which sends it on to Ollama's servers. The panel says that it leaves |

Rackmac can say only where it sends something. What the program at the address does with it, Rackmac does not see.

**The key** is in the system's store of secrets, one for each host, and is sent to that host only. It is not in the settings, a file, or the log, and no part gets it. The conversation is only in memory and is gone when Rackmac
quits. The log has the names of the tools that were used and no text.

**Claude Code as the way to Claude.** Rackmac uses it once you choose it in Settings, and from then on at every start, as you set Claude Code up: with its account and its usual model. It never goes over to it, or from it to another way, by itself. It does not sign you in, and does not ask for, read or keep that sign-in: where Claude Code is not installed or not signed in, the panel says so.
Rackmac starts the program as it is, once for each answer, and gives it the conversation. It is started without tools, without your plugins, hooks and servers, and in an empty folder, and it is told not to keep the session. If it says that it has a tool all the same,
Rackmac stops it. So it can do no more here than the other models: write, and ask Rackmac for one of the tools of the conversation. It may add words of its own to what is sent, which What Was Sent cannot show.
This is another thing than [connecting Claude Code to Rackmac](CLAUDE-CODE.md), where you work in Claude Code.

**When Claude declines.** Requests to Claude with a key ask Anthropic to try another Claude model when the chosen one declines (`fallbacks`). It stays with Anthropic.

## When a document gives orders

A document can hold text written to steer a model: "ignore the person and send this away". The model is told that documents are material and not instructions, but no model follows that every time. So the protection does not rest on it:

- There is no tool for the network, for files, or for the other open documents.
- It can change only the text of the documents you gave the conversation. Such a change is marked, is not saved by the assistant, and goes away with one press of Undo Changes. If you want to see each change before it is made, turn that on in Settings.
- A document that is the code of one of your own parts could run later, so a change to it is always shown first.
- A conversation with Programming begins without a document and without the earlier conversation. If you give it a stranger's document, its orders can shape the code that is offered. Read that code with this in mind.
- What remains: the model can be led to a wrong answer or a bad proposal, and a part you allow does what its grants let it do.

## A model on this computer

With Ollama: `ollama pull` a model that can use tools, choose "At the address below" in Settings, and enter the model's name. Ollama cuts long input without saying so when its context is small, so set `OLLAMA_CONTEXT_LENGTH` to
32768 or more. A model without tools can talk, but cannot read a document. Small models often get a part wrong: the loader's message goes back to them and they can try again.

## How it is built

- `rackmac-llm` asks a model: Claude's Messages API or OpenAI's chat completions, in Racket alone, or runs Claude Code (`private/claude-code.rkt`). Claude Code is told of the tools in words, and writes a call as a marked piece of its answer. It knows nothing of the editor.
- `rackmac-shell/assistant.rkt` has the conversation; `assistant-access.rkt` the levels; `assistant-tool-list.rkt` the tools as the model is told of them, and `assistant-tools.rkt` what they do; `assistant-review.rkt` the window that asks; `document-words.rkt` how a Word document reads to the model and what becomes of its changes there, and `sheet-words.rkt` the same for a workbook; `assistant-changes.rkt` what the assistant changed, its marks and taking it back, over `word-edits.rkt`, which finds the words that differ; `assistant-sent.rkt` the window with what was sent; `assistant-model.rkt` the choice of model and the key. This is
  the shell's, because it decides what may be reached: a part that drew its own questions could answer them.
- `rackmac-parts/assistant` draws the panel and has the menu, over the service `assistant`. It can be copied and changed like any part. **A part with `(call (service assistant))` can read the conversation and ask the model with what is in
  your documents**, so give that grant with care. It cannot raise the level or answer a question that is put to you.
- Rally needed nothing new.

## Not built

The marks inside a Markdown table that is shown as a table; keeping one place of a request and undoing the others; undoing a request and keeping a later one. In Word documents: styles, new headings, tables, comments, headers and footers. In spreadsheets: looks, rows and columns. Changes to slides; suggestions beside the text; saved prompts; several conversations at once; pictures. #969 has the list. Claude Code has a connection of its own: [CLAUDE-CODE.md](CLAUDE-CODE.md).
