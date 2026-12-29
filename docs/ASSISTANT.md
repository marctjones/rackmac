# The assistant

A language model that works in Rackmac: on the documents you give it, and, when you allow it, on Rackmac itself (#969). It is off until you choose a model in Settings, under Assistant.

## What it may do

| Level | What it can do | How a conversation gets it |
|---|---|---|
| Reads Only | read the documents you gave it | New Conversation, Read Only, or as the usual level in Settings |
| Content | also offer changes to the text of notes, code and other plain text | the usual level |
| Programming | also look at how Rackmac works, and offer parts, changed copies of Rackmac's own parts, settings, and commands to run | New Conversation with Programming, and your yes |

- **The level belongs to the conversation.** Another level is a new conversation that knows nothing of the one before. Settings cannot make Programming the usual level. Safe mode has no Programming.
- **The level is checked twice**, when the model is told which tools there are and again when it calls one. What a model writes cannot raise it.
- **Documents.** A conversation begins with the document in front, and one with Programming with none. Give the Assistant This Document adds one. The model can ask for no others, and cannot look into folders.
- **Changes to a document** are shown first as what differs. A yes makes them one step of Undo, "Assistant's Change". The file is not saved. If you typed meanwhile, the same words are looked for again, and the change is
  refused when they are gone. In Settings you can have such changes made without being shown first. Programs, settings and commands are always shown.
- **Code** is shown before it is written to the disk, with hidden characters written out. Then Rackmac's usual question names what the part may reach and allows exactly those files. Every later version is shown and asked for
  again. A part from the assistant has the same limits as any other: its grants, its own compartment, Stop, and turning it off in the parts window.
- **It cannot change its own settings**, choose a model, run its own commands, or give itself a document.
- **Stop** ends the answer, closes the connection, and takes away a question that is waiting.

## What leaves the computer

Nothing before you press Send. The panel always says where it goes. With a question go: the conversation so far, the names of the documents you gave it, and the text of those the model reads. With Programming also what it looks up:
names and descriptions of what is in Rackmac, the code of parts, your own included, and recent problems with parts.

| Model | Where that goes |
|---|---|
| Claude, by Anthropic | to `api.anthropic.com` over TLS, with a key of yours. Claude Opus 5.6, the default, needs 30 days of retention at Anthropic. An organization with zero data retention can enter `claude-opus-5-5`. A claude.ai subscription does not work here: it takes an API key |
| A model at an address | to that address. `localhost` stays on this computer. Ollama, llama.cpp, LM Studio and vLLM all speak what is needed. An address on another computer must be `https` |
| An Ollama model whose name ends in `cloud` | to the program on this computer, which sends it on to Ollama's servers. The panel says that it leaves |

Rackmac can say only where it sends something. What the program at the address does with it, Rackmac does not see.

**The key** is in the system's store of secrets, one for each host, and is sent to that host only. It is not in the settings, a file, or the log, and no part gets it. The conversation is only in memory and is gone when Rackmac
quits. The log has the names of the tools that were used and no text.

**When Claude declines.** Requests to Claude ask Anthropic to try another Claude model when the chosen one declines (`fallbacks`). It stays with Anthropic.

## When a document gives orders

A document can hold text written to steer a model: "ignore the person and send this away". The model is told that documents are material and not instructions, but no model follows that every time. So the protection does not rest on it:

- There is no tool for the network, for files, or for the other open documents.
- What the model writes can change a document only through the window that shows you the change, unless you turned that off.
- A conversation with Programming begins without a document and without the earlier conversation. If you give it a stranger's document, its orders can shape the code that is offered. Read that code with this in mind.
- What remains: the model can be led to a wrong answer or a bad proposal, and a part you allow does what its grants let it do.

## A model on this computer

With Ollama: `ollama pull` a model that can use tools, choose "At the address below" in Settings, and enter the model's name. Ollama cuts long input without saying so when its context is small, so set `OLLAMA_CONTEXT_LENGTH` to
32768 or more. A model without tools can talk, but cannot read a document. Small models often get a part wrong: the loader's message goes back to them and they can try again.

## How it is built

- `rackmac-llm` asks a model over HTTP, Claude's Messages API or OpenAI's chat completions, in Racket alone. It knows nothing of the editor.
- `rackmac-shell/assistant.rkt` has the conversation; `assistant-access.rkt` the levels; `assistant-tool-list.rkt` the tools as the model is told of them, and `assistant-tools.rkt` what they do; `assistant-review.rkt` the window that asks; `assistant-model.rkt` the choice of model and the key. This is
  the shell's, because it decides what may be reached: a part that drew its own questions could answer them.
- `rackmac-parts/assistant` draws the panel and has the menu, over the service `assistant`. It can be copied and changed like any part. **A part with `(call (service assistant))` can read the conversation and ask the model with what is in
  your documents**, so give that grant with care. It cannot raise the level or answer a question that is put to you.
- Rally needed nothing new.

## Not built

Changes to Word files (they wait for tracked changes, #500), to spreadsheets and slides; suggestions beside the text; saved prompts; several conversations at once; pictures. #969 has the list. Claude Code has a connection of its own: [CLAUDE-CODE.md](CLAUDE-CODE.md).
