# Ten small extensions, for Emacs and for Rackmac

The same ten changes, written the way each program expects them (2026-12-29). They measure how much ceremony an extension of Rackmac's takes.
`emacs -Q --batch -l check.el` tries the Emacs ones (Emacs 29.3); `rackmac-shell/tests/small-extensions-test.rkt` loads and tries Rackmac's.

| | What it does | Emacs, lines | Rackmac, lines | Rackmac asks for |
|---|---|---|---|---|
| `quote-words` | Quotation marks round the selected words | 4 | 4 | nothing |
| `insert-date` | Today's date, with a key | 5 | 6 | nothing |
| `double-line` | The line once more, with a key | 8 | 9 | nothing |
| `as-steps` | A number before each selected line | 7 | 8 | nothing |
| `say-count` | Says how many words are selected | 4 | 5 | nothing |
| `trim-on-save` | No blanks at the ends of lines when saving | 1 | 3 | to change every open document |
| `plain-paste` | Ordinary blanks for non-breaking ones when pasting | 3 | 5 | to step in round Paste |
| `undo-key` | Another key for Undo | 1 | 2 | to use Undo |
| `mark-todo` | TODO in bold red | 3 | 3 | to read every open document |
| `short-outline` | Two levels of headings in the outline, by going round a function | 3 | 4 | to step in round that function |
| **All** | | **39** | **49** | |

Lines that are not empty. Rackmac's have `#lang rackmac/part`, one line each. Load This Part writes what is asked for.

**What the short forms save.** The programs of the guide, without comments, before and after: `capitals` 18 and 5 lines, `brackets` 21 and 7, `signature` 19 and 6 (and its manifest no longer has to be written).

**Steps**

| | Emacs | Rackmac |
|---|---|---|
| Have a new one | Write it in the init file, evaluate it | New Command and its name, write it, Load This Part |
| Change it, and use the change now | Change it, `C-M-x` | Change it, Run This Definition |
| Have the change at the next start | Save the file | Load This Part |
| Go back to what was there | Evaluate the old definition, or `advice-remove` | Take Back in the Parts window |

**What still takes more in Rackmac.** Emacs has a function that takes away the blanks at the ends of lines, so `trim-on-save` is one line there. Rackmac's part has to say what is taken away.
On 2026-12-30 `before-saving!` and `mark-pattern!` were added; before, `trim-on-save` took 11 lines, `mark-todo` 7, and all ten 61.
