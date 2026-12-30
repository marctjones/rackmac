# Claude Code and Rackmac

Claude Code, or another program with a model that speaks the Model Context Protocol, can read what is open in Rackmac and offer you new parts for it (#969). It is off until you turn it on. For the panel inside Rackmac see [ASSISTANT.md](ASSISTANT.md).

## Turning it on

1. Choose **Tools > Claude Code Connection…** and **Turn On**. The window then has a bar that says so, with the names of the programs that are in and the button **Turn Off**.
2. Once on each computer, enter the command that Rackmac shows in a terminal, and start Claude Code anew. **Copy Command** copies it. In an installed Rackmac it is `claude mcp add --scope user rackmac -- PROGRAM --mcp`, and from the source `… -- racket …/rackmac-shell/mcp.rkt`.
3. When Claude Code first uses Rackmac, Rackmac asks whether to let it in: **Read Only**, **Read and Offer Parts**, or **Refuse**. The answer holds until the connection is turned off or Claude Code is started anew.

It is off again whenever Rackmac starts. No setting keeps it on, so that nothing else can.

## What it may do

| Answer | What the program can do |
|---|---|
| Read Only | list the open documents, with their files; read each whole, with what is not saved yet; read what Rackmac's window shows, and wait for a change there |
| Read and Offer Parts | also look at how Rackmac works, read the code of parts, your own included, and recent problems in them; offer a new part, a new version of one of yours, or a changed copy of one of Rackmac's own |

- **An offer** is shown to you as one of the assistant's is, in the same windows: first the code, or what differs, with who offers it; then what the part may reach. Nothing is on the disk before the first yes, or on before the second. Every later version is asked for again.
- **One offer at a time.** A second one is turned away while you look at the first, so none can change under your pointer. After three in a row that you do not allow, Rackmac shows no more until you turn the connection off and on again.
- **Stop**, Escape and Turn Off take an open question away.
- **It cannot** change a document, press a button, choose a menu, run a command, change a setting, or run code. There are no requests for these, whatever you answered. The windows that ask you, and Settings, are not among those it can read.

## What leaves the computer

Rackmac sends nothing itself. What the program reads goes to the model that it uses: for Claude Code that is Anthropic, or wherever you set it up to be. The question says this before you turn the connection on. **It covers all that is open**, and not one document that you picked, as in the assistant's panel: close what the program is not to see. The panel's conversation is in the window too, when it shows. What a password's field holds is never given.

The log has the names of the tools that were used, and no text.

## What protects you, and what does not

- **Programs on this computer only.** The connection listens on `127.0.0.1`. The first line has to have a token of 256 random bits, made anew each time, from a file that only you can read, in Rackmac's own folder. No part can be given that folder, but one that you allowed everything, `(full)`, reads it as you can.
- **The name that a program gives proves nothing.** Any program that runs as you can read the file and call itself `claude-code`. The question is there so that nothing comes in unnoticed: refuse it when you did not just start something.
- **Your answer is for one start of one program.** Rally gives the program that you let in a pass, which `mcp.rkt` keeps while it runs. The next start is asked about again, and so is another program that gives the same name.
- **It is no wall against a program that runs as you.** Claude Code has its own tools for files and commands, which Claude Code asks you about. What it may do with those, Rackmac does not decide.
- **A document can hold text written to steer a model.** Each answer says that what follows is data, which helps and is no guarantee. So the protection is that nothing is changed without your yes. What remains: the model can be led to a wrong answer, to a bad offer, or to use what it read with Claude Code's own tools. Read the code of an offer with this in mind.

## What does not work

- **A Flatpak** keeps its files and network apart from other programs. Rackmac says so in place of turning the connection on.

## How it is built

- `rackmac-shell/claude-code.rkt` has the command, the questions and what a program can ask for; `claude-code-bar.rkt` the bar; `mcp.rkt` the program that Claude Code starts, which loads no window.
- `assistant-tool-list.rkt` has the tools of the assistant and of this connection as data. `assistant-tools.rkt` does what they say, so there is one way for a model to offer a part.
- It is Rally's door (`rally/door`) with Rackmac's own requests and, by `#:window-access 'read`, those of Rally's that read the window; the one that acts is not there. `claude-code-tools.rkt` says what those are, for both sides.
- `rackmac-shell/tests/claude-code-test.rkt` comes in as a program would, and tries what must not work.

## Not built

Offering changes to documents. The question whether to let a program in stays when that program has gone, since it is the system's own alert; an answer to it does nothing then. The question about an offer goes with the program.
