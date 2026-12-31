# A stranger's part in a program of its own

_Design of 2026-12-31 (#911, #860), after the owner's choice of that day ([DECISIONS.md](DECISIONS.md), entry 48). The last section says what is built._

## 1. What it is for

A compartment inside Rackmac stops mistakes. It does not stop somebody who looks for a hole in Racket, in Rally or in the kernel, and whoever finds one has all that the person has. So a part
that somebody else made runs in a program of its own, which the system's sandbox keeps from files, other programs and the network. It asks Rackmac for each thing, and Rackmac does what the person allowed.

The person's own parts and those that ship with Rackmac are not touched by this. They stay inside and can change anything live.

## 2. The same part runs in both places

An author writes a part as [the guide](guide/parts.scrbl) says. Nothing in it says where it runs. There are two halves:

- **The program apart** (`rackmac-shell/apart/program.rkt`) is a Racket with the kernel, without Rackmac's window or any document. It loads the part into its own kernel, as Rackmac would, and reads what the part has registered there.
- **The stand-in** (`rackmac-shell/apart/stand-in.rkt`) runs in Rackmac under the part's name, with the part's grants and limits. For each entry of the part it registers one that hands the call to the program apart. So the Parts window,
  Find a Command, menus, keys, Undo, Stop, questions about permissions and turning the part off need to know nothing of it.

Between them is Rally's `rally/extensions`, which starts the program in the sandbox, checks each message, draws views that come as data, and ends a program that takes too much memory or talks nonsense.

**A command.** Rackmac finds the arguments, as always. The stand-in sends their values, and what the command may see: the text of the document it is run in, its version, its kind and what is selected. While the part works, the command's own thread in Rackmac answers
what it asks. So each change is made in that run: it is one step for Undo, Stop ends it, and two seconds are the limit as for any command.

**A door**, such as `file-read`. The program apart has no files. Its `file-read` sends the request that the grant is for, and the stand-in uses the part's real grant for that request. A request that the part was not given has none, whatever the program says. The person is asked
at the first use, as for any part.

**A panel** is a view as data. Rally draws it, and sends back what the person does in it.

## 3. What cannot be done from there

Drawing, controls of its own, kinds of documents, taking the place of a service, going round a command or a function, hooks, open connections and programs that run on. A part that needs one of these says so when it is loaded. The person can then have it
run inside Rackmac, after a warning that Rackmac cannot protect them from it there, or leave it off.

## 4. Which parts run apart

One that Rackmac did not write, and that the person has not called their own (`question-whose` is `other`). The question before it is turned on says that it runs apart. "This is my own part" and "Run it inside Rackmac" are the two ways in, and both are the person's.
What they chose is kept with the approval, for exactly these files. On a system without a sandbox a stranger's part does not run apart, and the question says that.

## 5. What is built

All of the above, since 2026-12-31. `rackmac-shell/tests/parts-apart-test.rkt` runs parts so without a window, and `tests/real-window/packaged-parts-test.rkt` does in the packaged application. The first starts, in place of a part, a program that tries to read and
write other files, to list the home folder, to connect and to start a program. None of it works.

- **What crosses.** Commands with their arguments (words, numbers, yes or no, a choice from a fixed list), keys, menus, menu items, toolbar buttons and panels as data. The text in front, what is selected, and changes of both text and properties. The doors for files, folders, the environment, the clipboard,
  connections, links and programs that run to their end. `start-work` and `ask-for-command`.
- **What does not** is said when the part is loaded, by `lacks-apart` for its requests and by the program apart for what it registers. Its approval is then taken back, so that the person is asked again and can let it run inside.
- **Org** (`extensions/org`), which people get as a zip file, needs to be let run inside: it has a kind of document, draws, and takes keys of Rackmac's. The window that asks marks what works only inside, and has the tick for it above the buttons.
- **Checks that a part has written in it** (`part-check`) are not run there. They are for whoever writes the part, and it is then their own.
- **A text** longer than 3 MB is not sent. The command says so.
- **An approval from before** is asked for again when the part has something that it can have only inside.
- **Time and memory**: about 0.8 s until its commands are there, for which Rackmac does not wait, and about 130 MB for each part.
- **In the packaged application** the program is the Racket that `raco rally-bundle` puts there for extensions. Rally has no public way for Rackmac to say so ([RALLY-USE.md](RALLY-USE.md), section 6).

Open: a record of where a part came from (#860), and installing one from a file (#687).
