# A trial of Rally's language on pieces of Rackmac

_2026-12-31, on the branch `claude/project-thread-qdkj9s` only. Not for `develop` until Marc says so. Rackmac's Rally is 0.74 here; the probes were run on 0.76 too._

| Piece | Where |
|---|---|
| The Settings window | `rackmac-shell/settings-window.rkt` (as it was: `settings-window-before.rkt`) |
| The permission question and its bar | `rackmac-shell/permission-window.rkt` |
| The panel Calendar, a part | `rackmac-parts/calendar/main.rkt` |
| A panel as somebody would write it, both ways | `matters-now/`, `matters-in-the-language/` |
| The language's forms for parts, `(require rackmac/live)` | `rackmac-elements/live-forms.rkt`, `live-running.rkt`, copies of Rally's with what differs marked HAND; `passed.rkt`, `passed-names.rkt` |

- `raco test matters-test.rkt`: the same steps on both panels.
- `racket live-probe.rkt matters-now` (or `matters-in-the-language`): what Run This Definition does with a panel that is shown.
- `racket speed.rkt`: both ways in one process, in turn.
- `racket probes/run.rkt probes/define-values.rkt`: mistakes, and what the language says of them.

The windows and the calendar pass their tests as those were: `settings-test`, `permission-window-test`, `days-test`. Nothing was tried in a real window, nor on macOS or Windows.
