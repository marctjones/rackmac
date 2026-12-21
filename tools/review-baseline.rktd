;; raco review's counts by (file kind), the baseline for tools/idiom-report.rkt. Regenerate with
;; `racket tools/idiom-report.rkt --write-baseline` after fixing findings, never to hide new ones.
(("rackmac-markdown/ast.rkt" "warning: identifier '_' is never used" 121)
 ("rackmac-markdown/ast.rkt"
  "warning: identifier '_' provided but not defined"
  1)
 ("rackmac-markdown/blocks.rkt" "warning: identifier '_' is never used" 28)
 ("rackmac-markdown/blocks.rkt"
  "warning: identifier '_' shadows an earlier binding"
  4)
 ("rackmac-markdown/blocks.rkt"
  "warning: require \"ast.rkt\" should come before \"chars.rkt\""
  1)
 ("rackmac-markdown/blocks.rkt"
  "warning: require \"inlines.rkt\" should come before \"refs.rkt\""
  1)
 ("rackmac-markdown/blocks.rkt"
  "warning: require \"racket/list\" should come before \"racket/string\""
  1)
 ("rackmac-markdown/blocks.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac-markdown/blocks.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  3)
 ("rackmac-markdown/chars.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-markdown/edits.rkt" "warning: identifier '_' is never used" 16)
 ("rackmac-markdown/edits.rkt"
  "warning: identifier '_' provided but not defined"
  3)
 ("rackmac-markdown/edits.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac-markdown/edits.rkt"
  "warning: require \"../rackmac-text/edits.rkt\" should come before \"inlines.rkt\""
  1)
 ("rackmac-markdown/edits.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac-markdown/edits.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  3)
 ("rackmac-markdown/headings.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-markdown/html.rkt"
  "warning: require \"racket/list\" should come before \"racket/string\""
  1)
 ("rackmac-markdown/html.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac-markdown/info.rkt" "warning: identifier '_' is never used" 7)
 ("rackmac-markdown/inlines.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac-markdown/inlines.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac-markdown/layout.rkt" "warning: identifier '_' is never used" 3)
 ("rackmac-markdown/layout.rkt"
  "warning: identifier '_' shadows an earlier binding"
  3)
 ("rackmac-markdown/layout.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-markdown/layout.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac-markdown/layout.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  5)
 ("rackmac-markdown/lines.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac-markdown/links.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac-markdown/links.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac-markdown/links.rkt"
  "warning: require \"net/uri-codec\" should come before \"racket/path\""
  1)
 ("rackmac-markdown/links.rkt"
  "warning: require \"racket/list\" should come before \"racket/string\""
  1)
 ("rackmac-markdown/main.rkt"
  "warning: identifier '_' provided but not defined"
  34)
 ("rackmac-markdown/main.rkt"
  "warning: mandatory domain parens should be square"
  6)
 ("rackmac-markdown/main.rkt"
  "warning: optional domain parens should be square"
  6)
 ("rackmac-markdown/parser.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac-markdown/parser.rkt"
  "warning: identifier '_' shadows an earlier binding"
  4)
 ("rackmac-markdown/parser.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac-markdown/pdf.rkt"
  "warning: flatten this if expression into a cond expression"
  1)
 ("rackmac-markdown/pdf.rkt" "warning: identifier '_' is never used" 3)
 ("rackmac-markdown/pdf.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac-markdown/pdf.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac-markdown/runs.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-markdown/serialize.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac-markdown/tests/bench.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac-markdown/tests/doc-gen.rkt"
  "warning: flatten this if expression into a cond expression"
  1)
 ("rackmac-markdown/tests/doc-gen.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-markdown/tests/edits-test.rkt"
  "warning: flatten this if expression into a cond expression"
  2)
 ("rackmac-markdown/tests/edits-test.rkt"
  "warning: identifier '_' is never used"
  8)
 ("rackmac-markdown/tests/edits-test.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac-markdown/tests/edits-test.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac-markdown/tests/incremental-test.rkt"
  "warning: identifier '_' is never used"
  5)
 ("rackmac-markdown/tests/incremental-test.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac-markdown/tests/incremental-test.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-markdown/tests/incremental-test.rkt"
  "warning: require \"../inlines.rkt\" should come before \"../parser.rkt\""
  1)
 ("rackmac-markdown/tests/incremental-test.rkt"
  "warning: require \"ext-corpus.rkt\" should come before \"notes-gen.rkt\""
  1)
 ("rackmac-markdown/tests/incremental-test.rkt"
  "warning: require \"racket/runtime-path\" should come before \"racket/string\""
  1)
 ("rackmac-markdown/tests/index-test.rkt"
  "warning: require \"../index.rkt\" should come before \"../main.rkt\""
  1)
 ("rackmac-markdown/tests/index-test.rkt"
  "warning: require \"doc-gen.rkt\" should come before \"ext-corpus.rkt\""
  1)
 ("rackmac-markdown/tests/keystroke-test.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-markdown/tests/layout-test.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac-markdown/tests/layout-test.rkt"
  "warning: require \"../layout.rkt\" should come before \"../main.rkt\""
  1)
 ("rackmac-markdown/tests/layout-test.rkt"
  "warning: require \"doc-gen.rkt\" should come before \"ext-corpus.rkt\""
  1)
 ("rackmac-markdown/tests/layout-test.rkt"
  "warning: this cond expression does not have an else clause"
  2)
 ("rackmac-markdown/tests/notes-gen.rkt"
  "warning: identifier '_' is never used"
  5)
 ("rackmac-markdown/tests/notes-gen.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-markdown/tests/notes-gen.rkt"
  "warning: require \"racket/list\" should come before \"racket/string\""
  1)
 ("rackmac-markdown/tests/oracle-writer.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac-markdown/tests/pathological-test.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac-markdown/tests/pathological-test.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-markdown/tests/pathological-test.rkt"
  "warning: require \"racket/list\" should come before \"racket/string\""
  1)
 ("rackmac-markdown/tests/pathological-test.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac-markdown/tests/pdf-test.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac-markdown/tests/pdf-test.rkt"
  "warning: require \"../layout.rkt\" should come before \"../main.rkt\""
  1)
 ("rackmac-markdown/tests/pdf-test.rkt"
  "warning: require \"file/gunzip\" should come before \"rackunit\""
  1)
 ("rackmac-markdown/tests/positions-test.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac-markdown/tests/positions-test.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-markdown/tests/positions-test.rkt"
  "warning: require \"../ast.rkt\" should come before \"../main.rkt\""
  1)
 ("rackmac-markdown/tests/positions-test.rkt"
  "warning: require \"racket/runtime-path\" should come before \"racket/string\""
  1)
 ("rackmac-markdown/tests/pure-reparse-test.rkt"
  "warning: identifier '_' is never used"
  9)
 ("rackmac-markdown/tests/pure-reparse-test.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-markdown/tests/pure-reparse-test.rkt"
  "warning: require \"../inlines.rkt\" should come before \"../parser.rkt\""
  1)
 ("rackmac-markdown/tests/pure-reparse-test.rkt"
  "warning: require \"ext-corpus.rkt\" should come before \"notes-gen.rkt\""
  1)
 ("rackmac-markdown/tests/pure-reparse-test.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac-markdown/tests/reparse-check.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac-markdown/tests/reparse-check.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-markdown/tests/runs-test.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac-markdown/tests/runs-test.rkt"
  "warning: require \"ext-corpus.rkt\" should come before \"notes-gen.rkt\""
  1)
 ("rackmac-markdown/tests/serialize-test.rkt"
  "warning: require \"doc-gen.rkt\" should come before \"ext-corpus.rkt\""
  1)
 ("rackmac-markdown/tests/serialize-test.rkt"
  "warning: require \"ext-corpus.rkt\" should come before \"skeleton.rkt\""
  1)
 ("rackmac-markdown/tests/serialize-test.rkt"
  "warning: require \"racket/file\" should come before \"racket/runtime-path\""
  1)
 ("rackmac-markdown/tests/skeleton.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-markdown/tests/skeleton.rkt"
  "warning: require \"../inlines.rkt\" should come before \"../main.rkt\""
  1)
 ("rackmac-markdown/tests/spec-test.rkt"
  "warning: require \"racket/runtime-path\" should come before \"racket/string\""
  1)
 ("rackmac-markdown/tests/spec/extract-gfm-examples.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac-markdown/tests/spec/extract-gfm-examples.rkt"
  "warning: require \"racket/list\" should come before \"racket/string\""
  1)
 ("rackmac-markdown/tests/window-test.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac-markdown/tests/window-test.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac-text/bench/bench.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac-text/bench/bench.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-text/bench/bench.rkt"
  "warning: require \"racket/format\" should come before \"racket/list\""
  1)
 ("rackmac-text/changes.rkt" "error: identifier '_' is already defined" 1)
 ("rackmac-text/changes.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac-text/changes.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-text/decorations.rkt" "error: identifier '_' is already defined" 1)
 ("rackmac-text/decorations.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-text/decorations.rkt"
  "warning: require \"changes.rkt\" should come before \"rangeset.rkt\""
  1)
 ("rackmac-text/edits.rkt"
  "warning: mandatory domain parens should be square"
  1)
 ("rackmac-text/edits.rkt"
  "warning: optional domain parens should be square"
  1)
 ("rackmac-text/info.rkt" "warning: identifier '_' is never used" 8)
 ("rackmac-text/main.rkt"
  "warning: require \"changes.rkt\" should come before \"rope.rkt\""
  1)
 ("rackmac-text/main.rkt"
  "warning: require \"decorations.rkt\" should come before \"properties.rkt\""
  1)
 ("rackmac-text/main.rkt"
  "warning: require \"history.rkt\" should come before \"markers.rkt\""
  1)
 ("rackmac-text/main.rkt"
  "warning: require \"multi.rkt\" should come before \"state.rkt\""
  1)
 ("rackmac-text/markers.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac-text/multi.rkt" "error: identifier '_' is already defined" 1)
 ("rackmac-text/multi.rkt"
  "warning: require \"changes.rkt\" should come before \"rope.rkt\""
  1)
 ("rackmac-text/multi.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac-text/properties.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac-text/properties.rkt"
  "warning: require \"changes.rkt\" should come before \"rangeset.rkt\""
  1)
 ("rackmac-text/rangeset.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac-text/rope.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac-text/rope.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac-text/state.rkt" "warning: identifier '_' is never used" 3)
 ("rackmac-text/state.rkt"
  "warning: require \"changes.rkt\" should come before \"rope.rkt\""
  1)
 ("rackmac-text/state.rkt"
  "warning: require \"decorations.rkt\" should come before \"properties.rkt\""
  1)
 ("rackmac-text/tests/changes-test.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac-text/tests/changes-test.rkt"
  "warning: require \"../changes.rkt\" should come before \"../rope.rkt\""
  1)
 ("rackmac-text/tests/changes-test.rkt"
  "warning: require \"racket/list\" should come before \"rackunit\""
  1)
 ("rackmac-text/tests/gen.rkt"
  "warning: require \"racket/list\" should come before \"racket/string\""
  1)
 ("rackmac-text/tests/gen.rkt"
  "warning: require \"racket/string\" should come before \"rackunit\""
  1)
 ("rackmac-text/tests/gen.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac-text/tests/layer3-test.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac-text/tests/layer3-test.rkt"
  "warning: require \"../changes.rkt\" should come before \"../rope.rkt\""
  1)
 ("rackmac-text/tests/layer3-test.rkt"
  "warning: require \"../decorations.rkt\" should come before \"../rangeset.rkt\""
  1)
 ("rackmac-text/tests/layer3-test.rkt"
  "warning: require \"racket/list\" should come before \"rackunit\""
  1)
 ("rackmac-text/tests/layer3-test.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac-text/tests/markers-test.rkt"
  "warning: identifier '_' is never used"
  5)
 ("rackmac-text/tests/markers-test.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-text/tests/markers-test.rkt"
  "warning: require \"../changes.rkt\" should come before \"../rope.rkt\""
  1)
 ("rackmac-text/tests/markers-test.rkt"
  "warning: require \"../history.rkt\" should come before \"../markers.rkt\""
  1)
 ("rackmac-text/tests/markers-test.rkt"
  "warning: require \"racket/list\" should come before \"rackunit\""
  1)
 ("rackmac-text/tests/markers-test.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac-text/tests/multi-test.rkt"
  "warning: identifier '_' is never used"
  15)
 ("rackmac-text/tests/multi-test.rkt"
  "warning: require \"racket/list\" should come before \"rackunit\""
  1)
 ("rackmac-text/tests/rope-test.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac-text/tests/rope-test.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-text/tests/rope-test.rkt"
  "warning: require \"racket/list\" should come before \"rackunit\""
  1)
 ("rackmac-text/tests/state-test.rkt"
  "warning: identifier '_' is never used"
  16)
 ("rackmac-text/tests/state-test.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac-text/tests/state-test.rkt"
  "warning: require \"racket/list\" should come before \"rackunit\""
  1)
 ("rackmac/annotations.rkt" "warning: identifier '_' is never used" 5)
 ("rackmac/annotations.rkt"
  "warning: require \"buffer-caret.rkt\" should come before \"patch.rkt\""
  1)
 ("rackmac/annotations.rkt"
  "warning: require \"date-text.rkt\" should come before \"mode.rkt\""
  1)
 ("rackmac/annotations.rkt"
  "warning: require \"hook.rkt\" should come before \"settings.rkt\""
  1)
 ("rackmac/annotations.rkt"
  "warning: require \"mode.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/api.rkt" "warning: identifier '_' provided but not defined" 205)
 ("rackmac/api.rkt" "warning: mandatory domain parens should be square" 19)
 ("rackmac/api.rkt" "warning: optional domain parens should be square" 19)
 ("rackmac/api.rkt" "warning: prefer racket/contract/base if possible" 1)
 ("rackmac/app.rkt" "warning: potentially unused require at phase 0" 7)
 ("rackmac/app.rkt"
  "warning: require \"appearance.rkt\" should come before \"hook.rkt\""
  1)
 ("rackmac/app.rkt"
  "warning: require \"eval.rkt\" should come before \"saving.rkt\""
  1)
 ("rackmac/app.rkt"
  "warning: require \"hook.rkt\" should come before \"theme.rkt\""
  1)
 ("rackmac/app.rkt"
  "warning: require \"lang-plain-text.rkt\" should come before \"ui/settings-dialog.rkt\""
  1)
 ("rackmac/app.rkt"
  "warning: require \"no-front.rkt\" should come after \"racket/class\""
  1)
 ("rackmac/appearance.rkt" "warning: identifier '_' is never used" 3)
 ("rackmac/appearance.rkt" "warning: potentially unused require at phase 0" 1)
 ("rackmac/appearance.rkt"
  "warning: require \"command.rkt\" should come before \"frame.rkt\""
  1)
 ("rackmac/appearance.rkt"
  "warning: require \"editor.rkt\" should come before \"hook.rkt\""
  1)
 ("rackmac/appearance.rkt"
  "warning: require \"ffi/unsafe\" should come before \"racket/gui/base\""
  1)
 ("rackmac/appearance.rkt"
  "warning: require \"ffi/unsafe/atomic\" should come before \"ffi/unsafe/objc\""
  1)
 ("rackmac/appearance.rkt"
  "warning: require \"hook.rkt\" should come before \"theme.rkt\""
  1)
 ("rackmac/basic-document.rkt" "warning: identifier '_' is never used" 9)
 ("rackmac/basic-document.rkt"
  "warning: identifier '_' shadows an earlier binding"
  9)
 ("rackmac/basic-document.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/basic-document.rkt"
  "warning: require \"document-view.rkt\" should come before \"document.rkt\""
  1)
 ("rackmac/basic-document.rkt"
  "warning: require \"editor.rkt\" should come before \"hook.rkt\""
  1)
 ("rackmac/basic-document.rkt"
  "warning: require \"fileio.rkt\" should come before \"mode.rkt\""
  1)
 ("rackmac/basic-document.rkt"
  "warning: require \"hook.rkt\" should come before \"panel.rkt\""
  1)
 ("rackmac/basic-document.rkt"
  "warning: require \"mode.rkt\" should come before \"ui/panel-view.rkt\""
  1)
 ("rackmac/buffer-api.rkt" "warning: identifier '_' is never used" 16)
 ("rackmac/buffer-api.rkt"
  "warning: identifier '_' provided but not defined"
  25)
 ("rackmac/buffer-api.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac/buffer-api.rkt"
  "warning: mandatory domain parens should be square"
  48)
 ("rackmac/buffer-api.rkt"
  "warning: optional domain parens should be square"
  48)
 ("rackmac/buffer-api.rkt" "warning: potentially unused require at phase 0" 2)
 ("rackmac/buffer-api.rkt"
  "warning: prefer racket/contract/base if possible"
  1)
 ("rackmac/buffer-api.rkt"
  "warning: require \"buffer-caret.rkt\" should come before \"buffer.rkt\""
  1)
 ("rackmac/buffer-api.rkt"
  "warning: require \"document-view.rkt\" should come before \"document.rkt\""
  1)
 ("rackmac/buffer-api.rkt"
  "warning: require \"document.rkt\" should come before \"hook.rkt\""
  1)
 ("rackmac/buffer-api.rkt"
  "warning: require \"extension-budget.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/buffer-api.rkt"
  "warning: require \"mode.rkt\" should come before \"text-lib.rkt\""
  1)
 ("rackmac/buffer-api.rkt"
  "warning: require \"owner.rkt\" should come before \"text-lib.rkt\""
  1)
 ("rackmac/buffer-api.rkt"
  "warning: require \"racket/list\" should come before \"racket/string\""
  1)
 ("rackmac/buffer-api.rkt"
  "warning: require \"text-engine/engine-extensions.rkt\" should come before \"text-engine/view-kinds.rkt\""
  1)
 ("rackmac/buffer-api.rkt"
  "warning: require \"text-engine/structure-install.rkt\" should come after \"racket/draw\""
  1)
 ("rackmac/buffer-api.rkt"
  "warning: require \"text-engine/structure-install.rkt\" should come before \"text-engine/structure.rkt\""
  1)
 ("rackmac/buffer-api.rkt"
  "warning: require \"text-lib.rkt\" should come before \"ui/tokens.rkt\""
  1)
 ("rackmac/buffer-caret.rkt"
  "warning: require \"document-view.rkt\" should come before \"document.rkt\""
  1)
 ("rackmac/buffer.rkt" "warning: identifier '_' is never used" 8)
 ("rackmac/buffer.rkt"
  "warning: require \"command.rkt\" should come before \"document.rkt\""
  1)
 ("rackmac/buffer.rkt"
  "warning: require \"document.rkt\" should come before \"fileio.rkt\""
  1)
 ("rackmac/buffer.rkt"
  "warning: require \"fileio.rkt\" should come before \"hook.rkt\""
  1)
 ("rackmac/buffer.rkt"
  "warning: require \"hook.rkt\" should come before \"mode.rkt\""
  1)
 ("rackmac/buffer.rkt"
  "warning: require \"racket/file\" should come before \"racket/list\""
  1)
 ("rackmac/buffer.rkt"
  "warning: require \"racket/list\" should come before \"racket/string\""
  1)
 ("rackmac/buffer.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/builtin-extensions.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac/builtin-extensions.rkt"
  "warning: identifier '_' provided but not defined"
  3)
 ("rackmac/builtin-extensions.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/cheatsheet.rkt"
  "warning: require \"buffer.rkt\" should come before \"platform.rkt\""
  1)
 ("rackmac/command.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac/command.rkt" "warning: prefer syntax/parse/pre if possible" 1)
 ("rackmac/command.rkt"
  "warning: require \"definition-site.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/command.rkt"
  "warning: require \"hook.rkt\" should come before \"keymap.rkt\""
  1)
 ("rackmac/command.rkt"
  "warning: require \"owner.rkt\" should come before \"platform.rkt\""
  1)
 ("rackmac/command.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/context-menu.rkt"
  "warning: require \"definition-site.rkt\" should come before \"mode.rkt\""
  1)
 ("rackmac/context-menu.rkt"
  "warning: require \"hook.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/definition-site.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac/definition-site.rkt"
  "warning: require (for-syntax ...) should come before all others, except for-label"
  1)
 ("rackmac/document-kind.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/document-kind.rkt"
  "warning: require \"document.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/document-kind.rkt"
  "warning: require \"owner.rkt\" should come before \"platform.rkt\""
  1)
 ("rackmac/document-kind.rkt"
  "warning: require \"platform.rkt\" should come before \"settings.rkt\""
  1)
 ("rackmac/document.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac/editor.rkt" "warning: potentially unused require at phase 0" 2)
 ("rackmac/editor.rkt"
  "warning: require \"buffer-caret.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/editor.rkt"
  "warning: require \"command.rkt\" should come before \"document-view.rkt\""
  1)
 ("rackmac/editor.rkt"
  "warning: require \"document-view.rkt\" should come before \"modes.rkt\""
  1)
 ("rackmac/editor.rkt"
  "warning: require \"racket/path\" should come before \"racket/string\""
  1)
 ("rackmac/editor.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac/eval.rkt" "warning: identifier '_' is never used" 4)
 ("rackmac/eval.rkt" "warning: identifier '_' shadows an earlier binding" 4)
 ("rackmac/eval.rkt" "warning: potentially unused require at phase 0" 2)
 ("rackmac/eval.rkt"
  "warning: require \"builtin-extensions.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/eval.rkt"
  "warning: require \"hook.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/eval.rkt"
  "warning: require \"owner.rkt\" should come before \"platform.rkt\""
  1)
 ("rackmac/eval.rkt"
  "warning: require \"racket/list\" should come before \"racket/port\""
  1)
 ("rackmac/eval.rkt"
  "warning: require \"racket/path\" should come before \"racket/string\""
  1)
 ("rackmac/eval.rkt"
  "warning: require (for-syntax ...) should come before all others, except for-label"
  1)
 ("rackmac/ext/base/commands.rkt" "warning: identifier '_' is never used" 62)
 ("rackmac/ext/base/commands.rkt"
  "warning: identifier '_' provided but not defined"
  5)
 ("rackmac/ext/base/commands.rkt"
  "warning: potentially unused require at phase 0"
  5)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../appearance.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../buffer-api.rkt\" should come before \"../../buffer.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../buffer.rkt\" should come before \"../../document.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../definition-site.rkt\" should come before \"../../paste-dispatch.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../document-kind.rkt\" should come after \"syntax/location\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"../../show-definition.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../document-view.rkt\" should come before \"../../ui/projection-copy.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../hook.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../fileio.rkt\" should come before \"../../fuzzy.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../frame.rkt\" should come before \"../../picker.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../fuzzy.rkt\" should come before \"../../owner.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../hook.rkt\" should come before \"../../mode.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../list-search.rkt\" should come before \"../../loader-info.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../loader-info.rkt\" should come before \"../../saving.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../modes.rkt\" should come before \"../../platform.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../picker.rkt\" should come before \"../../theme.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../platform.rkt\" should come before \"../../quick-open.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../settings.rkt\" should come before \"../../ui/palette.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"../../ui/projection-copy.rkt\" should come before \"projection-commands.rkt\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: require \"racket/file\" should come before \"racket/string\""
  1)
 ("rackmac/ext/base/commands.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/ext/base/main.rkt"
  "warning: potentially unused require at phase 0"
  8)
 ("rackmac/ext/base/main.rkt"
  "warning: require \"context-defaults.rkt\" should come before \"status-defaults.rkt\""
  1)
 ("rackmac/ext/base/main.rkt"
  "warning: require \"projection-commands.rkt\" should come before \"toolbar-file.rkt\""
  1)
 ("rackmac/ext/base/main.rkt"
  "warning: require \"status-defaults.rkt\" should come before \"toolbar-defaults.rkt\""
  1)
 ("rackmac/ext/base/projection-commands.rkt"
  "warning: require \"../../buffer-api.rkt\" should come before \"../../context-menu.rkt\""
  1)
 ("rackmac/ext/base/projection-commands.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../projection.rkt\""
  1)
 ("rackmac/ext/base/projection-commands.rkt"
  "warning: require \"../../context-menu.rkt\" should come before \"../../editor.rkt\""
  1)
 ("rackmac/ext/base/read-only-status.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../hook.rkt\""
  1)
 ("rackmac/ext/base/read-only-status.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../status.rkt\""
  1)
 ("rackmac/ext/base/shortcuts-file.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac/ext/base/shortcuts-file.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/base/shortcuts-file.rkt"
  "warning: require \"../../definition-site.rkt\" should come before \"../../platform.rkt\""
  1)
 ("rackmac/ext/base/shortcuts-file.rkt"
  "warning: require \"../../hook.rkt\" should come before \"../../owner.rkt\""
  1)
 ("rackmac/ext/base/shortcuts-file.rkt"
  "warning: require \"../../keymap.rkt\" should come before \"../../keymap/shape.rkt\""
  1)
 ("rackmac/ext/base/shortcuts-file.rkt"
  "warning: require \"../../keymap/shape.rkt\" should come before \"../../settings/grammar.rkt\""
  1)
 ("rackmac/ext/base/shortcuts-file.rkt"
  "warning: require \"../../patch.rkt\" should come before \"../../show-definition.rkt\""
  1)
 ("rackmac/ext/base/shortcuts-file.rkt"
  "warning: require \"../../show-definition.rkt\" should come before \"../../text-first.rkt\""
  1)
 ("rackmac/ext/base/status-defaults.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac/ext/base/status-defaults.rkt"
  "warning: require \"../../buffer-caret.rkt\" should come after \"racket/string\""
  1)
 ("rackmac/ext/base/status-defaults.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../fileio.rkt\""
  1)
 ("rackmac/ext/base/status-defaults.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../status.rkt\""
  1)
 ("rackmac/ext/base/status-defaults.rkt"
  "warning: require \"../../fileio.rkt\" should come before \"../../theme.rkt\""
  1)
 ("rackmac/ext/base/status-defaults.rkt"
  "warning: require \"../../hook.rkt\" should come before \"../../mode.rkt\""
  1)
 ("rackmac/ext/base/toolbar-defaults.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"../../toolbar.rkt\""
  1)
 ("rackmac/ext/base/toolbar-file.rkt"
  "warning: identifier '_' is never used"
  2)
 ("rackmac/ext/base/toolbar-file.rkt"
  "warning: potentially unused require at phase 0"
  3)
 ("rackmac/ext/base/toolbar-file.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../toolbar.rkt\""
  1)
 ("rackmac/ext/base/toolbar-file.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../platform.rkt\""
  1)
 ("rackmac/ext/base/toolbar-file.rkt"
  "warning: require \"../../patch.rkt\" should come before \"../../text-first.rkt\""
  1)
 ("rackmac/ext/base/toolbar-file.rkt"
  "warning: require \"../../toolbar.rkt\" should come before \"../../toolbar/shape.rkt\""
  1)
 ("rackmac/ext/clipboard-history/clipboard-history.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac/ext/clipboard-history/main.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/code-languages/api.rkt"
  "warning: mandatory domain parens should be square"
  1)
 ("rackmac/ext/code-languages/api.rkt"
  "warning: optional domain parens should be square"
  1)
 ("rackmac/ext/code-languages/api.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/code-languages/colorers.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/code-languages/colorers.rkt"
  "warning: identifier '_' shadows an earlier binding"
  3)
 ("rackmac/ext/code-languages/colorers.rkt"
  "warning: require \"../../owner.rkt\" should come before \"../../text-lib.rkt\""
  1)
 ("rackmac/ext/code-languages/colors.rkt"
  "warning: identifier '_' is never used"
  2)
 ("rackmac/ext/code-languages/colors.rkt"
  "warning: require \"../../text-engine/dirty-regions.rkt\" should come before \"../../text-engine/view-kinds.rkt\""
  1)
 ("rackmac/ext/code-languages/colors.rkt"
  "warning: require \"../../text-engine/engine-extensions.rkt\" should come before \"../../text-lib.rkt\""
  1)
 ("rackmac/ext/code-languages/lang-code-engine.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/code-languages/lang-code-engine.rkt"
  "warning: require \"../../backup-restorers.rkt\" should come before \"../../lang-plain-text.rkt\""
  1)
 ("rackmac/ext/code-languages/lang-code-engine.rkt"
  "warning: require \"../../buffer.rkt\" should come before \"highlight.rkt\""
  1)
 ("rackmac/ext/code-languages/lang-code-engine.rkt"
  "warning: require \"../../hook.rkt\" should come before \"../../mode.rkt\""
  1)
 ("rackmac/ext/code-languages/lang-code-engine.rkt"
  "warning: require \"../../text-lib.rkt\" should come before \"worker.rkt\""
  1)
 ("rackmac/ext/code-languages/lang-code-engine.rkt"
  "warning: require \"colorers.rkt\" should come before \"colors.rkt\""
  1)
 ("rackmac/ext/code-languages/main.rkt"
  "warning: identifier '_' provided but not defined"
  5)
 ("rackmac/ext/code-languages/main.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/code-languages/main.rkt"
  "warning: require \"highlight.rkt\" should come before \"worker.rkt\""
  1)
 ("rackmac/ext/code-languages/worker.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac/ext/code-languages/worker.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/comments/annotation-panel.rkt"
  "warning: identifier '_' is never used"
  6)
 ("rackmac/ext/comments/annotation-panel.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/comments/annotation-panel.rkt"
  "warning: require \"../../buffer-api.rkt\" should come before \"../../document-kind.rkt\""
  1)
 ("rackmac/ext/comments/annotation-panel.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../panels.rkt\""
  1)
 ("rackmac/ext/comments/annotation-panel.rkt"
  "warning: require \"../../date-text.rkt\" should come before \"../../fileio.rkt\""
  1)
 ("rackmac/ext/comments/annotation-panel.rkt"
  "warning: require \"../../fileio.rkt\" should come before \"../../hook.rkt\""
  1)
 ("rackmac/ext/comments/annotation-panel.rkt"
  "warning: require \"racket/file\" should come before \"racket/path\""
  1)
 ("rackmac/ext/comments/annotation-panel.rkt"
  "warning: require \"racket/path\" should come before \"racket/string\""
  1)
 ("rackmac/ext/comments/main.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/docling/docling-document.rkt"
  "warning: require \"../../hook.rkt\" should come before \"../../text-engine/view.rkt\""
  1)
 ("rackmac/ext/docling/docling-document.rkt"
  "warning: require \"../../text-engine/document.rkt\" should come before \"../../text-lib.rkt\""
  1)
 ("rackmac/ext/docling/docling-document.rkt"
  "warning: require \"../../text-engine/view.rkt\" should come before \"docling-page.rkt\""
  1)
 ("rackmac/ext/docling/docling-edit.rkt"
  "warning: identifier '_' provided but not defined"
  3)
 ("rackmac/ext/docling/docling-edit.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/docling/docling-edit.rkt"
  "warning: require \"../../text-engine/document.rkt\" should come before \"../../text-engine/view.rkt\""
  1)
 ("rackmac/ext/docling/docling-edit.rkt"
  "warning: require \"../../text-engine/view.rkt\" should come before \"docling-document.rkt\""
  1)
 ("rackmac/ext/docling/docling-edit.rkt"
  "warning: require \"docling-document.rkt\" should come before \"docling-kinds.rkt\""
  1)
 ("rackmac/ext/docling/docling-edit.rkt"
  "warning: require \"docling-kinds.rkt\" should come before \"docling-page.rkt\""
  1)
 ("rackmac/ext/docling/docling-edit.rkt"
  "warning: require \"docling-page.rkt\" should come before \"model/floats.rkt\""
  1)
 ("rackmac/ext/docling/docling-edit.rkt"
  "warning: require \"model/floats.rkt\" should come before \"model/structure.rkt\""
  1)
 ("rackmac/ext/docling/docling-edit.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/docling/docling-kinds.rkt"
  "warning: identifier '_' is never used"
  26)
 ("rackmac/ext/docling/docling-kinds.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/docling/docling-kinds.rkt"
  "warning: require \"../../buffer-api.rkt\" should come before \"../../hook.rkt\""
  1)
 ("rackmac/ext/docling/docling-kinds.rkt"
  "warning: require \"../../hook.rkt\" should come before \"docling-picture.rkt\""
  1)
 ("rackmac/ext/docling/docling-kinds.rkt"
  "warning: require \"../../text-engine/view-kinds.rkt\" should come before \"../../text-lib.rkt\""
  1)
 ("rackmac/ext/docling/docling-kinds.rkt"
  "warning: require \"../../text-lib.rkt\" should come before \"../../ui/tokens.rkt\""
  1)
 ("rackmac/ext/docling/docling-kinds.rkt"
  "warning: require \"docling-picture.rkt\" should come before \"docling-table.rkt\""
  1)
 ("rackmac/ext/docling/docling-kinds.rkt"
  "warning: require \"racket/math\" should come before \"racket/string\""
  1)
 ("rackmac/ext/docling/docling-open.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/docling/docling-open.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/docling/docling-open.rkt"
  "warning: require \"racket/file\" should come before \"racket/path\""
  1)
 ("rackmac/ext/docling/docling-open.rkt"
  "warning: require \"racket/list\" should come before \"racket/string\""
  1)
 ("rackmac/ext/docling/docling-page.rkt" "warning: avoid lambda _" 1)
 ("rackmac/ext/docling/docling-page.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/ext/docling/docling-page.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/docling/docling-page.rkt"
  "warning: require \"../../doc-style.rkt\" should come before \"../../text-engine/live-docs.rkt\""
  1)
 ("rackmac/ext/docling/docling-page.rkt"
  "warning: require \"../../hook.rkt\" should come before \"model/model.rkt\""
  1)
 ("rackmac/ext/docling/docling-page.rkt"
  "warning: require \"../../text-engine/engine-extensions.rkt\" should come before \"../../text-engine/mark-style.rkt\""
  1)
 ("rackmac/ext/docling/docling-page.rkt"
  "warning: require \"../../text-engine/mark-style.rkt\" should come before \"../../text-engine/view-kinds.rkt\""
  1)
 ("rackmac/ext/docling/docling-page.rkt"
  "warning: require \"../../text-engine/view-kinds.rkt\" should come before \"../../text-lib.rkt\""
  1)
 ("rackmac/ext/docling/docling-page.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/docling/docling-picture.rkt"
  "warning: require \"net/base64\" should come before \"racket/string\""
  1)
 ("rackmac/ext/docling/docling-source-page.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/docling/docling-source-page.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/docling/docling-source-page.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/docling/docling-table.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/docling/docling-table.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac/ext/docling/docling-table.rkt"
  "warning: require \"../../ui/gfx.rkt\" should come before \"model/model.rkt\""
  1)
 ("rackmac/ext/docling/docling-table.rkt"
  "warning: require \"racket/math\" should come before \"racket/string\""
  1)
 ("rackmac/ext/docling/docling-table.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: identifier '_' is never used"
  8)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"../../annotations.rkt\" should come before \"../../editor.rkt\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"../../document-view.rkt\" should come before \"../../headings.rkt\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"../../hook.rkt\" should come before \"docling-kv.rkt\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"../../text-engine/document.rkt\" should come before \"docling-document.rkt\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"docling-document.rkt\" should come before \"docling-kinds.rkt\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"docling-edit.rkt\" should come before \"model/format.rkt\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"docling-kinds.rkt\" should come before \"docling-page.rkt\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"docling-kv.rkt\" should come before \"docling-picture.rkt\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"docling-picture.rkt\" should come before \"docling-table.rkt\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"model/check.rkt\" should come before \"model/floats.rkt\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"model/floats.rkt\" should come before \"model/structure.rkt\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"model/structure.rkt\" should come before \"model/sync.rkt\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"racket/date\" should come before \"racket/path\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: require \"racket/path\" should come before \"racket/string\""
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/ext/docling/docling-view.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: identifier '_' is never used"
  18)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: potentially unused require at phase 0"
  4)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: require \"../../annotations.rkt\" should come before \"../../keymap.rkt\""
  1)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: require \"../../backup-restorers.rkt\" should come before \"../../lang-plain-text.rkt\""
  1)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../mode.rkt\""
  1)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"docling-open.rkt\""
  1)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: require \"../../editor.rkt\" should come before \"model/check.rkt\""
  1)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: require \"../../keymap.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: require \"../../lang-plain-text.rkt\" should come before \"../../text-engine/structure.rkt\""
  1)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: require \"docling-edit.rkt\" should come before \"docling-view.rkt\""
  1)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: require \"docling-open.rkt\" should come before \"docling-source-page.rkt\""
  1)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: require \"model/check.rkt\" should come before \"model/model.rkt\""
  1)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: require \"model/model.rkt\" should come before \"model/structure.rkt\""
  1)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: require \"racket/gui/base\" should come before \"racket/string\""
  1)
 ("rackmac/ext/docling/lang-docling.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/ext/docling/main.rkt"
  "warning: potentially unused require at phase 0"
  19)
 ("rackmac/ext/docling/model/check.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/docling/model/check.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/docling/model/floats.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/docling/model/format.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/ext/docling/model/format.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/docling/model/json.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac/ext/docling/model/json.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/docling/model/json.rkt"
  "warning: require \"racket/list\" should come before \"racket/string\""
  1)
 ("rackmac/ext/docling/model/json.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac/ext/docling/model/markers.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/docling/model/markers.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/docling/model/model.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac/ext/docling/model/model.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/docling/model/structure.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/docling/model/structure.rkt"
  "warning: require \"markers.rkt\" should come before \"sync.rkt\""
  1)
 ("rackmac/ext/docling/model/sync.rkt"
  "warning: flatten this if expression into a cond expression"
  1)
 ("rackmac/ext/docling/model/sync.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac/ext/docling/model/sync.rkt"
  "warning: identifier '_' shadows an earlier binding"
  4)
 ("rackmac/ext/docling/model/sync.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/docling/model/sync.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/ext/docling/model/sync.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/docling/model/table.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/ext/docling/model/table.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/docling/model/table.rkt"
  "warning: require \"../../../table/formats.rkt\" should come before \"json.rkt\""
  1)
 ("rackmac/ext/export/main.rkt"
  "warning: potentially unused require at phase 0"
  3)
 ("rackmac/ext/export/office.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac/ext/export/office.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/export/office.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"../../editor.rkt\""
  1)
 ("rackmac/ext/export/office.rkt"
  "warning: require \"../../platform.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/export/office.rkt"
  "warning: require \"../../settings.rkt\" should come before \"pandoc.rkt\""
  1)
 ("rackmac/ext/export/office.rkt"
  "warning: require \"racket/file\" should come before \"racket/string\""
  1)
 ("rackmac/ext/export/office.rkt"
  "warning: require \"racket/path\" should come before \"racket/port\""
  1)
 ("rackmac/ext/export/pandoc.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac/ext/export/pandoc.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/export/pandoc.rkt"
  "warning: require \"racket/port\" should come before \"racket/string\""
  1)
 ("rackmac/ext/export/pdf-export.rkt"
  "warning: identifier '_' is never used"
  2)
 ("rackmac/ext/export/pdf-export.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"../../ui/tokens.rkt\""
  1)
 ("rackmac/ext/export/pdf-export.rkt"
  "warning: require \"../../platform.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/export/pdf-export.rkt"
  "warning: require \"../../text-engine/document.rkt\" should come before \"office.rkt\""
  1)
 ("rackmac/ext/export/pdf-export.rkt"
  "warning: require \"racket/string\" should come before \"racket/system\""
  1)
 ("rackmac/ext/find/find-bar.rkt" "warning: identifier '_' is never used" 30)
 ("rackmac/ext/find/find-bar.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/find/find-bar.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../frame.rkt\""
  1)
 ("rackmac/ext/find/find-bar.rkt"
  "warning: require \"../../document.rkt\" should come before \"../../input.rkt\""
  1)
 ("rackmac/ext/find/find-bar.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../search.rkt\""
  1)
 ("rackmac/ext/find/find-bar.rkt"
  "warning: require \"../../hook.rkt\" should come before \"find-highlight.rkt\""
  1)
 ("rackmac/ext/find/find-bar.rkt"
  "warning: require \"../../list-search.rkt\" should come before \"../../projection.rkt\""
  1)
 ("rackmac/ext/find/find-bar.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/find/find-highlight.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/find/find-marks.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac/ext/find/find-marks.rkt"
  "warning: require \"../../text-engine/engine-extensions.rkt\" should come before \"../../text-lib.rkt\""
  1)
 ("rackmac/ext/find/main.rkt"
  "warning: identifier '_' provided but not defined"
  4)
 ("rackmac/ext/find/main.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/find/main.rkt"
  "warning: require \"find-bar.rkt\" should come before \"find-marks.rkt\""
  1)
 ("rackmac/ext/library/api.rkt"
  "warning: identifier '_' provided but not defined"
  5)
 ("rackmac/ext/library/api.rkt"
  "warning: mandatory domain parens should be square"
  1)
 ("rackmac/ext/library/api.rkt"
  "warning: optional domain parens should be square"
  1)
 ("rackmac/ext/library/api.rkt"
  "warning: require \"folders.rkt\" should come before \"index-api.rkt\""
  1)
 ("rackmac/ext/library/db-lazy.rkt"
  "error: identifier '_' is already defined"
  2)
 ("rackmac/ext/library/db-lazy.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac/ext/library/db-lazy.rkt"
  "warning: identifier '_' provided but not defined"
  13)
 ("rackmac/ext/library/db-lazy.rkt"
  "warning: require (for-syntax ...) should come before all others, except for-label"
  1)
 ("rackmac/ext/library/drop-link.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/library/drop-link.rkt"
  "warning: require \"../../buffer-api.rkt\" should come after \"racket/path\""
  1)
 ("rackmac/ext/library/drop-link.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../frame.rkt\""
  1)
 ("rackmac/ext/library/drop-link.rkt"
  "warning: require \"../../frame.rkt\" should come before \"index.rkt\""
  1)
 ("rackmac/ext/library/drop-link.rkt"
  "warning: require \"index.rkt\" should come before \"wiki.rkt\""
  1)
 ("rackmac/ext/library/drop-link.rkt"
  "warning: require \"racket/list\" should come before \"racket/string\""
  1)
 ("rackmac/ext/library/folders.rkt" "warning: identifier '_' is never used" 4)
 ("rackmac/ext/library/folders.rkt"
  "warning: potentially unused require at phase 0"
  3)
 ("rackmac/ext/library/folders.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/library/folders.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../frame.rkt\""
  1)
 ("rackmac/ext/library/folders.rkt"
  "warning: require \"../../fuzzy.rkt\" should come before \"../../picker.rkt\""
  1)
 ("rackmac/ext/library/folders.rkt"
  "warning: require \"racket/class\" should come before \"racket/file\""
  1)
 ("rackmac/ext/library/folders.rkt"
  "warning: require \"racket/file\" should come before \"racket/path\""
  1)
 ("rackmac/ext/library/folders.rkt"
  "warning: require \"racket/path\" should come before \"racket/string\""
  1)
 ("rackmac/ext/library/heading-keywords.rkt"
  "warning: require \"../../../rackmac-markdown/ast.rkt\" should come before \"../../owner.rkt\""
  1)
 ("rackmac/ext/library/heading-keywords.rkt"
  "warning: require \"../../hook.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/library/index-api.rkt"
  "warning: identifier '_' provided but not defined"
  39)
 ("rackmac/ext/library/index-api.rkt"
  "warning: mandatory domain parens should be square"
  6)
 ("rackmac/ext/library/index-api.rkt"
  "warning: optional domain parens should be square"
  6)
 ("rackmac/ext/library/index-api.rkt"
  "warning: require \"folders.rkt\" should come before \"index.rkt\""
  1)
 ("rackmac/ext/library/index-facts.rkt"
  "warning: identifier '_' is never used"
  2)
 ("rackmac/ext/library/index-facts.rkt"
  "warning: require \"../../../rackmac-markdown/headings.rkt\" should come before \"../../../rackmac-markdown/main.rkt\""
  1)
 ("rackmac/ext/library/index-facts.rkt"
  "warning: require \"racket/path\" should come before \"racket/string\""
  1)
 ("rackmac/ext/library/index.rkt" "warning: identifier '_' is never used" 14)
 ("rackmac/ext/library/index.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/library/index.rkt"
  "warning: require \"../../../rackmac-markdown/ast.rkt\" should come before \"heading-keywords.rkt\""
  1)
 ("rackmac/ext/library/index.rkt"
  "warning: require \"../../fileio.rkt\" should come before \"../../platform.rkt\""
  1)
 ("rackmac/ext/library/index.rkt"
  "warning: require \"../../hook.rkt\" should come before \"db-lazy.rkt\""
  1)
 ("rackmac/ext/library/index.rkt"
  "warning: require \"../../note-source.rkt\" should come before \"index-facts.rkt\""
  1)
 ("rackmac/ext/library/index.rkt"
  "warning: require \"index-facts.rkt\" should come before \"watch.rkt\""
  1)
 ("rackmac/ext/library/index.rkt"
  "warning: require \"racket/class\" should come before \"racket/file\""
  1)
 ("rackmac/ext/library/index.rkt"
  "warning: require \"racket/file\" should come before \"racket/path\""
  1)
 ("rackmac/ext/library/index.rkt"
  "warning: require \"racket/path\" should come before \"racket/string\""
  1)
 ("rackmac/ext/library/linked-from.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/library/linked-from.rkt"
  "warning: require \"../../buffer-api.rkt\" should come after \"racket/list\""
  1)
 ("rackmac/ext/library/linked-from.rkt"
  "warning: require \"../../document-view.rkt\" should come before \"../../editor.rkt\""
  1)
 ("rackmac/ext/library/linked-from.rkt"
  "warning: require \"../../editor.rkt\" should come before \"ui/outline.rkt\""
  1)
 ("rackmac/ext/library/linked-from.rkt"
  "warning: require \"racket/path\" should come before \"racket/string\""
  1)
 ("rackmac/ext/library/main.rkt"
  "warning: potentially unused require at phase 0"
  21)
 ("rackmac/ext/library/main.rkt"
  "warning: require \"saved-searches.rkt\" should come before \"wiki.rkt\""
  1)
 ("rackmac/ext/library/main.rkt"
  "warning: require \"ui/sidebar.rkt\" should come before \"ui/start-screen.rkt\""
  1)
 ("rackmac/ext/library/new-note.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac/ext/library/new-note.rkt"
  "warning: potentially unused require at phase 0"
  3)
 ("rackmac/ext/library/new-note.rkt"
  "warning: require \"../../buffer-api.rkt\" should come after \"racket/gui/base\""
  1)
 ("rackmac/ext/library/new-note.rkt"
  "warning: require \"../../command.rkt\" should come before \"folders.rkt\""
  1)
 ("rackmac/ext/library/new-note.rkt"
  "warning: require \"racket/file\" should come before \"racket/path\""
  1)
 ("rackmac/ext/library/new-note.rkt"
  "warning: require \"racket/list\" should come before \"racket/string\""
  1)
 ("rackmac/ext/library/new-note.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/library/open-recent.rkt"
  "warning: identifier '_' is never used"
  8)
 ("rackmac/ext/library/open-recent.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/library/open-recent.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../frame.rkt\""
  1)
 ("rackmac/ext/library/open-recent.rkt"
  "warning: require \"../../frame.rkt\" should come before \"recents.rkt\""
  1)
 ("rackmac/ext/library/outline.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac/ext/library/outline.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/library/outline.rkt"
  "warning: require \"../../document-view.rkt\" should come before \"../../panel.rkt\""
  1)
 ("rackmac/ext/library/outline.rkt"
  "warning: require \"../../panel.rkt\" should come before \"ui/outline.rkt\""
  1)
 ("rackmac/ext/library/recents.rkt"
  "warning: require \"../../buffer-caret.rkt\" should come before \"../../store.rkt\""
  1)
 ("rackmac/ext/library/saved-searches.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/library/saved-searches.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/library/saved-searches.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../text-first.rkt\""
  1)
 ("rackmac/ext/library/saved-searches.rkt"
  "warning: require \"folders.rkt\" should come before \"index.rkt\""
  1)
 ("rackmac/ext/library/saved-searches.rkt"
  "warning: require \"racket/date\" should come before \"racket/file\""
  1)
 ("rackmac/ext/library/saved-searches.rkt"
  "warning: require \"racket/file\" should come before \"racket/string\""
  1)
 ("rackmac/ext/library/search-ui.rkt"
  "warning: identifier '_' is never used"
  6)
 ("rackmac/ext/library/search-ui.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/library/search-ui.rkt"
  "warning: require \"../../buffer-api.rkt\" should come after \"racket/gui/base\""
  1)
 ("rackmac/ext/library/search-ui.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../ui/layout.rkt\""
  1)
 ("rackmac/ext/library/search-ui.rkt"
  "warning: require \"../../document-view.rkt\" should come before \"../../owner.rkt\""
  1)
 ("rackmac/ext/library/search-ui.rkt"
  "warning: require \"../../ui/controls/list.rkt\" should come before \"folders.rkt\""
  1)
 ("rackmac/ext/library/search-ui.rkt"
  "warning: require \"../../ui/controls/look.rkt\" should come before \"../../ui/controls/simple.rkt\""
  1)
 ("rackmac/ext/library/search-ui.rkt"
  "warning: require \"../../ui/controls/simple.rkt\" should come before \"../../ui/controls/text-field.rkt\""
  1)
 ("rackmac/ext/library/search-ui.rkt"
  "warning: require \"folders.rkt\" should come before \"index.rkt\""
  1)
 ("rackmac/ext/library/search-ui.rkt"
  "warning: require \"index.rkt\" should come before \"search.rkt\""
  1)
 ("rackmac/ext/library/search.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac/ext/library/search.rkt"
  "warning: require \"../../fileio.rkt\" should come before \"saved-searches.rkt\""
  1)
 ("rackmac/ext/library/search.rkt"
  "warning: require \"racket/file\" should come before \"racket/string\""
  1)
 ("rackmac/ext/library/sidebar.rkt" "warning: identifier '_' is never used" 14)
 ("rackmac/ext/library/sidebar.rkt"
  "warning: identifier '_' shadows an earlier binding"
  2)
 ("rackmac/ext/library/sidebar.rkt"
  "warning: require \"../../buffer-caret.rkt\" should come before \"../../ui/context-menu.rkt\""
  1)
 ("rackmac/ext/library/sidebar.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../panel.rkt\""
  1)
 ("rackmac/ext/library/sidebar.rkt"
  "warning: require \"../../context-menu.rkt\" should come before \"../../input.rkt\""
  1)
 ("rackmac/ext/library/sidebar.rkt"
  "warning: require \"../../input.rkt\" should come before \"../../platform.rkt\""
  1)
 ("rackmac/ext/library/sidebar.rkt"
  "warning: require \"../../panel.rkt\" should come before \"linked-from.rkt\""
  1)
 ("rackmac/ext/library/sidebar.rkt"
  "warning: require \"../../platform.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/library/sidebar.rkt"
  "warning: require \"../../ui/bench-list.rkt\" should come before \"ui/sidebar.rkt\""
  1)
 ("rackmac/ext/library/sidebar.rkt"
  "warning: require \"../../ui/context-menu.rkt\" should come before \"ui/outline.rkt\""
  1)
 ("rackmac/ext/library/sidebar.rkt"
  "warning: require \"linked-from.rkt\" should come before \"outline.rkt\""
  1)
 ("rackmac/ext/library/sidebar.rkt"
  "warning: require \"open-recent.rkt\" should come before \"recents.rkt\""
  1)
 ("rackmac/ext/library/sidebar.rkt"
  "warning: require \"racket/file\" should come before \"racket/path\""
  1)
 ("rackmac/ext/library/sidebar.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/ext/library/sidebar.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/library/start-screen.rkt"
  "warning: identifier '_' is never used"
  6)
 ("rackmac/ext/library/start-screen.rkt"
  "warning: potentially unused require at phase 0"
  3)
 ("rackmac/ext/library/start-screen.rkt"
  "warning: require \"../../buffer-caret.rkt\" should come after \"racket/string\""
  1)
 ("rackmac/ext/library/start-screen.rkt"
  "warning: require \"../../buffer-caret.rkt\" should come before \"../../smoke-registry.rkt\""
  1)
 ("rackmac/ext/library/start-screen.rkt"
  "warning: require \"../../command.rkt\" should come before \"open-recent.rkt\""
  1)
 ("rackmac/ext/library/start-screen.rkt"
  "warning: require \"../../input.rkt\" should come before \"../../platform.rkt\""
  1)
 ("rackmac/ext/library/start-screen.rkt"
  "warning: require \"../../owner.rkt\" should come before \"ui/start-screen.rkt\""
  1)
 ("rackmac/ext/library/start-screen.rkt"
  "warning: require \"../../platform.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/library/start-screen.rkt"
  "warning: require \"open-recent.rkt\" should come before \"recents.rkt\""
  1)
 ("rackmac/ext/library/start-screen.rkt"
  "warning: require \"racket/file\" should come before \"racket/list\""
  1)
 ("rackmac/ext/library/ui/outline.rkt"
  "warning: identifier '_' is never used"
  12)
 ("rackmac/ext/library/ui/outline.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac/ext/library/ui/outline.rkt"
  "warning: require \"../../../projection.rkt\" should come before \"../../../ui/bench-list.rkt\""
  1)
 ("rackmac/ext/library/ui/outline.rkt"
  "warning: require \"../../../ui/bench-list.rkt\" should come before \"../../../ui/layout.rkt\""
  1)
 ("rackmac/ext/library/ui/outline.rkt"
  "warning: require \"../../../ui/layout.rkt\" should come before \"../../../ui/tokens.rkt\""
  1)
 ("rackmac/ext/library/ui/outline.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/ext/library/ui/sidebar.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/library/ui/sidebar.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/library/ui/sidebar.rkt"
  "warning: require \"../../../command.rkt\" should come before \"../../../theme.rkt\""
  1)
 ("rackmac/ext/library/ui/sidebar.rkt"
  "warning: require \"../../../theme.rkt\" should come before \"../../../ui/layout.rkt\""
  1)
 ("rackmac/ext/library/ui/sidebar.rkt"
  "warning: require \"../../../ui/icons.rkt\" should come before \"../../../ui/tokens.rkt\""
  1)
 ("rackmac/ext/library/ui/start-screen.rkt"
  "warning: flatten this if expression into a cond expression"
  1)
 ("rackmac/ext/library/ui/start-screen.rkt"
  "warning: identifier '_' is never used"
  10)
 ("rackmac/ext/library/ui/start-screen.rkt"
  "warning: require \"../../../theme.rkt\" should come before \"../../../ui/layout.rkt\""
  1)
 ("rackmac/ext/library/ui/start-screen.rkt"
  "warning: require \"../../../ui/layout.rkt\" should come before \"../../../ui/tokens.rkt\""
  1)
 ("rackmac/ext/library/watch.rkt" "warning: identifier '_' is never used" 3)
 ("rackmac/ext/library/watch.rkt"
  "warning: require \"../../owner.rkt\" should come before \"folders.rkt\""
  1)
 ("rackmac/ext/library/watch.rkt"
  "warning: require \"racket/gui/base\" should come before \"racket/list\""
  1)
 ("rackmac/ext/library/wiki-ui.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac/ext/library/wiki-ui.rkt"
  "warning: potentially unused require at phase 0"
  5)
 ("rackmac/ext/library/wiki-ui.rkt"
  "warning: require \"../../../rackmac-markdown/links.rkt\" should come before \"../../owner.rkt\""
  1)
 ("rackmac/ext/library/wiki-ui.rkt"
  "warning: require \"../../buffer-api.rkt\" should come after \"racket/gui/base\""
  1)
 ("rackmac/ext/library/wiki-ui.rkt"
  "warning: require \"../../editor.rkt\" should come before \"new-note.rkt\""
  1)
 ("rackmac/ext/library/wiki-ui.rkt"
  "warning: require \"../../owner.rkt\" should come before \"../../picker.rkt\""
  1)
 ("rackmac/ext/library/wiki-ui.rkt"
  "warning: require \"folders.rkt\" should come before \"index.rkt\""
  1)
 ("rackmac/ext/library/wiki-ui.rkt"
  "warning: require \"index.rkt\" should come before \"wiki.rkt\""
  1)
 ("rackmac/ext/library/wiki-ui.rkt"
  "warning: require \"racket/file\" should come before \"racket/path\""
  1)
 ("rackmac/ext/library/wiki-ui.rkt"
  "warning: require \"racket/path\" should come before \"racket/string\""
  1)
 ("rackmac/ext/library/wiki.rkt" "warning: identifier '_' is never used" 3)
 ("rackmac/ext/library/wiki.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac/ext/library/wiki.rkt"
  "warning: require \"../../settings.rkt\" should come before \"index-facts.rkt\""
  1)
 ("rackmac/ext/library/wiki.rkt"
  "warning: require \"index-facts.rkt\" should come before \"index.rkt\""
  1)
 ("rackmac/ext/library/wiki.rkt"
  "warning: require \"net/uri-codec\" should come before \"racket/path\""
  1)
 ("rackmac/ext/library/wiki.rkt"
  "warning: require \"racket/path\" should come before \"racket/string\""
  1)
 ("rackmac/ext/markdown/api.rkt"
  "warning: identifier '_' provided but not defined"
  178)
 ("rackmac/ext/markdown/lang-markdown-engine.rkt"
  "warning: identifier '_' is never used"
  2)
 ("rackmac/ext/markdown/lang-markdown-engine.rkt"
  "warning: potentially unused require at phase 0"
  7)
 ("rackmac/ext/markdown/lang-markdown-engine.rkt"
  "warning: require \"../../../rackmac-markdown/links.rkt\" should come before \"../../inline-format.rkt\""
  1)
 ("rackmac/ext/markdown/lang-markdown-engine.rkt"
  "warning: require \"../../../rackmac-markdown/main.rkt\" should come before \"../../smoke-registry.rkt\""
  1)
 ("rackmac/ext/markdown/lang-markdown-engine.rkt"
  "warning: require \"../../backup-restorers.rkt\" should come before \"../../editor.rkt\""
  1)
 ("rackmac/ext/markdown/lang-markdown-engine.rkt"
  "warning: require \"../../buffer.rkt\" should come before \"md-view.rkt\""
  1)
 ("rackmac/ext/markdown/lang-markdown-engine.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"../../keymap.rkt\""
  1)
 ("rackmac/ext/markdown/lang-markdown-engine.rkt"
  "warning: require \"../../inline-format.rkt\" should come before \"md-format.rkt\""
  1)
 ("rackmac/ext/markdown/lang-markdown-engine.rkt"
  "warning: require \"../../keymap.rkt\" should come before \"../../lang-plain-text.rkt\""
  1)
 ("rackmac/ext/markdown/lang-markdown-engine.rkt"
  "warning: require \"../../lang-plain-text.rkt\" should come before \"../../mode.rkt\""
  1)
 ("rackmac/ext/markdown/lang-markdown-engine.rkt"
  "warning: require \"../../smoke-registry.rkt\" should come before \"md-engine-view.rkt\""
  1)
 ("rackmac/ext/markdown/lang-markdown-engine.rkt"
  "warning: require \"md-engine-edit.rkt\" should come before \"md-engine-folds.rkt\""
  1)
 ("rackmac/ext/markdown/lang-markdown-engine.rkt"
  "warning: require \"md-engine-folds.rkt\" should come before \"md-engine-styles.rkt\""
  1)
 ("rackmac/ext/markdown/lang-markdown-engine.rkt"
  "warning: require \"md-format.rkt\" should come before \"md-spell-mask.rkt\""
  1)
 ("rackmac/ext/markdown/main.rkt"
  "warning: potentially unused require at phase 0"
  22)
 ("rackmac/ext/markdown/main.rkt"
  "warning: require \"lang-markdown-engine.rkt\" should come before \"outline-structure.rkt\""
  1)
 ("rackmac/ext/markdown/main.rkt"
  "warning: require \"md-doc.rkt\" should come before \"md-engine-view.rkt\""
  1)
 ("rackmac/ext/markdown/main.rkt"
  "warning: require \"md-engine-edit.rkt\" should come before \"md-structure.rkt\""
  1)
 ("rackmac/ext/markdown/main.rkt"
  "warning: require \"md-heading-state.rkt\" should come before \"md-table-model.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-edit.rkt"
  "warning: identifier '_' is never used"
  6)
 ("rackmac/ext/markdown/md-engine-edit.rkt"
  "warning: identifier '_' shadows an earlier binding"
  6)
 ("rackmac/ext/markdown/md-engine-edit.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/markdown/md-engine-edit.rkt"
  "warning: require \"../../../rackmac-markdown/main.rkt\" should come before \"md-engine-styles.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-edit.rkt"
  "warning: require \"../../text-engine/caret-stops.rkt\" should come before \"../../text-engine/view-kinds.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-edit.rkt"
  "warning: require \"../../text-engine/edit-planners.rkt\" should come before \"../../text-engine/view.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-edit.rkt"
  "warning: require \"../../text-engine/view-kinds.rkt\" should come before \"../../text-lib.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-edit.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/ext/markdown/md-engine-edit.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  3)
 ("rackmac/ext/markdown/md-engine-folds.rkt"
  "warning: identifier '_' is never used"
  25)
 ("rackmac/ext/markdown/md-engine-folds.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/markdown/md-engine-folds.rkt"
  "warning: require \"../../../rackmac-markdown/main.rkt\" should come before \"../../ui/tokens.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-folds.rkt"
  "warning: require \"../../hook.rkt\" should come before \"md-engine-styles.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-folds.rkt"
  "warning: require \"../../text-engine/engine-extensions.rkt\" should come before \"../../text-engine/view.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-folds.rkt"
  "warning: require \"../../text-engine/layout.rkt\" should come before \"../../text-lib.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-folds.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/markdown/md-engine-inline.rkt"
  "warning: identifier '_' is never used"
  8)
 ("rackmac/ext/markdown/md-engine-inline.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/markdown/md-engine-inline.rkt"
  "warning: require \"../../../rackmac-markdown/links.rkt\" should come before \"md-engine-styles.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-inline.rkt"
  "warning: require \"../../../rackmac-markdown/main.rkt\" should come before \"../../text-engine/structure.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-inline.rkt"
  "warning: require \"../../document-view.rkt\" should come before \"../../platform.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-inline.rkt"
  "warning: require \"../../text-engine/engine-extensions.rkt\" should come before \"../../text-engine/view-kinds.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-inline.rkt"
  "warning: require \"../../text-engine/structure.rkt\" should come before \"../../text-engine/view.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-inline.rkt"
  "warning: require \"../../text-engine/view-kinds.rkt\" should come before \"../../ui/tokens.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-inline.rkt"
  "warning: require \"net/uri-codec\" should come before \"racket/list\""
  1)
 ("rackmac/ext/markdown/md-engine-inline.rkt"
  "warning: require \"racket/list\" should come before \"racket/math\""
  1)
 ("rackmac/ext/markdown/md-engine-inline.rkt"
  "warning: require \"racket/math\" should come before \"racket/path\""
  1)
 ("rackmac/ext/markdown/md-engine-inline.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac/ext/markdown/md-engine-styles.rkt" "warning: avoid lambda _" 3)
 ("rackmac/ext/markdown/md-engine-styles.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/ext/markdown/md-engine-styles.rkt"
  "warning: identifier '_' provided but not defined"
  8)
 ("rackmac/ext/markdown/md-engine-styles.rkt"
  "warning: identifier '_' shadows an earlier binding"
  2)
 ("rackmac/ext/markdown/md-engine-styles.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/markdown/md-engine-styles.rkt"
  "warning: require \"../../../rackmac-markdown/main.rkt\" should come before \"../../text-engine/note-view.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-styles.rkt"
  "warning: require \"../../hook.rkt\" should come before \"../../text-engine/live-docs.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-styles.rkt"
  "warning: require \"../../owner.rkt\" should come before \"md-heading-state.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-styles.rkt"
  "warning: require \"../../text-engine/engine-extensions.rkt\" should come before \"../../text-engine/mark-style.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-styles.rkt"
  "warning: require \"../../text-engine/line-decorations.rkt\" should come before \"../../text-engine/structure.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-styles.rkt"
  "warning: require \"../../text-engine/mark-style.rkt\" should come before \"../../text-engine/view-kinds.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-styles.rkt"
  "warning: require \"../../text-engine/view-kinds.rkt\" should come before \"../../text-lib.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-styles.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac/ext/markdown/md-engine-view.rkt"
  "warning: identifier '_' is never used"
  2)
 ("rackmac/ext/markdown/md-engine-view.rkt"
  "warning: require \"../../text-engine/note-view.rkt\" should come before \"../../text-engine/view.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-view.rkt"
  "warning: require \"../../text-engine/view.rkt\" should come before \"../../text-lib.rkt\""
  1)
 ("rackmac/ext/markdown/md-engine-view.rkt"
  "warning: require \"md-engine-edit.rkt\" should come before \"md-engine-styles.rkt\""
  1)
 ("rackmac/ext/markdown/md-fold.rkt" "warning: identifier '_' is never used" 4)
 ("rackmac/ext/markdown/md-fold.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"../../editor.rkt\""
  1)
 ("rackmac/ext/markdown/md-format.rkt"
  "warning: identifier '_' is never used"
  12)
 ("rackmac/ext/markdown/md-format.rkt"
  "warning: potentially unused require at phase 0"
  3)
 ("rackmac/ext/markdown/md-format.rkt"
  "warning: require \"../../../rackmac-markdown/main.rkt\" should come before \"md-view.rkt\""
  1)
 ("rackmac/ext/markdown/md-format.rkt"
  "warning: require \"../../buffer-api.rkt\" should come after \"racket/gui/base\""
  1)
 ("rackmac/ext/markdown/md-format.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"md-view-commands.rkt\""
  1)
 ("rackmac/ext/markdown/md-links-open.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/markdown/md-links-open.rkt"
  "warning: require \"../../../rackmac-markdown/links.rkt\" should come before \"../../platform.rkt\""
  1)
 ("rackmac/ext/markdown/md-links-open.rkt"
  "warning: require \"net/sendurl\" should come before \"racket/gui/base\""
  1)
 ("rackmac/ext/markdown/md-links-open.rkt"
  "warning: require \"racket/gui/base\" should come before \"racket/system\""
  1)
 ("rackmac/ext/markdown/md-lists.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/markdown/md-lists.rkt"
  "warning: require \"../../../rackmac-markdown/main.rkt\" should come before \"../../keymap.rkt\""
  1)
 ("rackmac/ext/markdown/md-lists.rkt"
  "warning: require \"../../buffer.rkt\" should come before \"md-view.rkt\""
  1)
 ("rackmac/ext/markdown/md-spell-mask.rkt"
  "warning: require \"../../../rackmac-markdown/main.rkt\" should come before \"md-doc.rkt\""
  1)
 ("rackmac/ext/markdown/md-structure.rkt"
  "warning: identifier '_' is never used"
  2)
 ("rackmac/ext/markdown/md-structure.rkt"
  "warning: require \"../../../rackmac-markdown/headings.rkt\" should come before \"../../text-engine/structure.rkt\""
  1)
 ("rackmac/ext/markdown/md-structure.rkt"
  "warning: require \"../../text-engine/structure.rkt\" should come before \"../../text-lib.rkt\""
  1)
 ("rackmac/ext/markdown/md-table-model.rkt"
  "warning: identifier '_' provided but not defined"
  1)
 ("rackmac/ext/markdown/md-tables.rkt"
  "warning: identifier '_' is never used"
  11)
 ("rackmac/ext/markdown/md-tables.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/markdown/md-tables.rkt"
  "warning: require \"../../../rackmac-markdown/main.rkt\" should come before \"md-lists.rkt\""
  1)
 ("rackmac/ext/markdown/md-tables.rkt"
  "warning: require \"md-lists.rkt\" should come before \"md-table-model.rkt\""
  1)
 ("rackmac/ext/markdown/md-tables.rkt"
  "warning: require \"md-table-model.rkt\" should come before \"md-view-commands.rkt\""
  1)
 ("rackmac/ext/markdown/md-toolbar.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/markdown/md-toolbar.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../editor.rkt\""
  1)
 ("rackmac/ext/markdown/md-toolbar.rkt"
  "warning: require \"md-format.rkt\" should come before \"md-view-commands.rkt\""
  1)
 ("rackmac/ext/markdown/md-view-commands.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"md-view.rkt\""
  1)
 ("rackmac/ext/markdown/md-view.rkt"
  "warning: require \"../../buffer.rkt\" should come before \"../../text-engine/note-view.rkt\""
  1)
 ("rackmac/ext/markdown/md-view.rkt"
  "warning: require \"../../text-engine/note-view.rkt\" should come before \"md-engine-view.rkt\""
  1)
 ("rackmac/ext/markdown/outline-structure.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/ext/markdown/outline-structure.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/markdown/outline-structure.rkt"
  "warning: require \"../../../rackmac-markdown/main.rkt\" should come before \"md-outline.rkt\""
  1)
 ("rackmac/ext/markdown/outline-structure.rkt"
  "warning: require \"../../buffer-api.rkt\" should come after \"racket/list\""
  1)
 ("rackmac/ext/markdown/outline-structure.rkt"
  "warning: require \"md-outline.rkt\" should come before \"md-view-commands.rkt\""
  1)
 ("rackmac/ext/markdown/pipe-table-format.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac/ext/markdown/pipe-table-format.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/markdown/pipe-table-format.rkt"
  "warning: require \"../../table/formats.rkt\" should come before \"pipe-table.rkt\""
  1)
 ("rackmac/ext/markdown/pipe-table.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/ext/matters.rkt" "warning: identifier '_' is never used" 3)
 ("rackmac/ext/matters.rkt" "warning: potentially unused require at phase 0" 1)
 ("rackmac/ext/matters.rkt"
  "warning: require \"library/api.rkt\" should come before \"markdown/api.rkt\""
  1)
 ("rackmac/ext/matters.rkt"
  "warning: require \"racket/file\" should come before \"racket/string\""
  1)
 ("rackmac/ext/publishing/lang-pollen.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac/ext/publishing/lang-pollen.rkt"
  "warning: require \"../../buffer-api.rkt\" should come before \"pollen-detect.rkt\""
  1)
 ("rackmac/ext/publishing/lang-pollen.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../mode.rkt\""
  1)
 ("rackmac/ext/publishing/lang-pollen.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/ext/publishing/lang-scribble.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/publishing/lang-scribble.rkt"
  "warning: require \"../../buffer-api.rkt\" should come before \"../../editor.rkt\""
  1)
 ("rackmac/ext/publishing/lang-scribble.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../keymap.rkt\""
  1)
 ("rackmac/ext/publishing/lang-scribble.rkt"
  "warning: require \"../../keymap.rkt\" should come before \"../../mode.rkt\""
  1)
 ("rackmac/ext/publishing/main.rkt"
  "warning: potentially unused require at phase 0"
  8)
 ("rackmac/ext/publishing/pollen-detect.rkt"
  "warning: identifier '_' is never used"
  5)
 ("rackmac/ext/publishing/pollen-detect.rkt"
  "warning: require \"compiler/find-exe\" should come before \"racket/string\""
  1)
 ("rackmac/ext/publishing/pollen-server.rkt"
  "warning: identifier '_' is never used"
  6)
 ("rackmac/ext/publishing/preview-sanitize.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/ext/publishing/preview-sanitize.rkt"
  "warning: require \"file/sha1\" should come before \"xml\""
  1)
 ("rackmac/ext/publishing/preview-sanitize.rkt"
  "warning: require \"net/base64\" should come before \"racket/string\""
  1)
 ("rackmac/ext/publishing/preview-sanitize.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/publishing/publish-settings.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/ext/publishing/scribble-build.rkt"
  "warning: flatten this if expression into a cond expression"
  1)
 ("rackmac/ext/publishing/scribble-build.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/ext/publishing/scribble-build.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/publishing/scribble-build.rkt"
  "warning: require \"compiler/find-exe\" should come before \"racket/runtime-path\""
  1)
 ("rackmac/ext/publishing/scribble-build.rkt"
  "warning: require \"racket/runtime-path\" should come before \"racket/string\""
  1)
 ("rackmac/ext/publishing/scribble-build.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac/ext/publishing/scribble-preview.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/publishing/scribble-preview.rkt"
  "warning: require \"racket/file\" should come before \"racket/path\""
  1)
 ("rackmac/ext/publishing/scribble-worker.rkt"
  "warning: identifier '_' is never used"
  10)
 ("rackmac/ext/publishing/scribble-worker.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/publishing/scribble-worker.rkt"
  "warning: require \"racket/list\" should come before \"racket/path\""
  1)
 ("rackmac/ext/publishing/scribble-worker.rkt"
  "warning: require \"racket/path\" should come before \"racket/sandbox\""
  1)
 ("rackmac/ext/session-and-file-changes/compare.rkt"
  "warning: identifier '_' is never used"
  5)
 ("rackmac/ext/session-and-file-changes/compare.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/session-and-file-changes/compare.rkt"
  "warning: require \"../../fileio.rkt\" should come before \"../../mode.rkt\""
  1)
 ("rackmac/ext/session-and-file-changes/compare.rkt"
  "warning: require \"racket/file\" should come before \"racket/string\""
  1)
 ("rackmac/ext/session-and-file-changes/external-change.rkt"
  "warning: identifier '_' is never used"
  5)
 ("rackmac/ext/session-and-file-changes/external-change.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/session-and-file-changes/external-change.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../recovery.rkt\""
  1)
 ("rackmac/ext/session-and-file-changes/external-change.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../hook.rkt\""
  1)
 ("rackmac/ext/session-and-file-changes/main.rkt"
  "warning: potentially unused require at phase 0"
  4)
 ("rackmac/ext/session-and-file-changes/main.rkt"
  "warning: require \"compare.rkt\" should come before \"external-change.rkt\""
  1)
 ("rackmac/ext/session-and-file-changes/main.rkt"
  "warning: require \"external-change.rkt\" should come before \"session.rkt\""
  1)
 ("rackmac/ext/session-and-file-changes/session.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac/ext/session-and-file-changes/session.rkt"
  "warning: require \"../../buffer-caret.rkt\" should come before \"../../recovery.rkt\""
  1)
 ("rackmac/ext/session-and-file-changes/session.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../hook.rkt\""
  1)
 ("rackmac/ext/session-and-file-changes/session.rkt"
  "warning: require \"../../platform.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/session-and-file-changes/session.rkt"
  "warning: require \"../../recovery.rkt\" should come before \"../../store.rkt\""
  1)
 ("rackmac/ext/session-and-file-changes/ui/change-banner.rkt"
  "warning: identifier '_' is never used"
  5)
 ("rackmac/ext/session-and-file-changes/ui/change-banner.rkt"
  "warning: require \"../../../ui/controls/main.rkt\" should come before \"../../../ui/layout.rkt\""
  1)
 ("rackmac/ext/spelling/main.rkt"
  "warning: identifier '_' provided but not defined"
  3)
 ("rackmac/ext/spelling/main.rkt"
  "warning: potentially unused require at phase 0"
  3)
 ("rackmac/ext/spelling/main.rkt"
  "warning: require \"spell-marks.rkt\" should come before \"spell.rkt\""
  1)
 ("rackmac/ext/spelling/spell-checker.rkt"
  "warning: identifier '_' is never used"
  2)
 ("rackmac/ext/spelling/spell-engine.rkt"
  "warning: require \"../../buffer.rkt\" should come before \"../../editor.rkt\""
  1)
 ("rackmac/ext/spelling/spell-engine.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/spelling/spell-engine.rkt"
  "warning: require \"../../hook.rkt\" should come before \"spell-checker.rkt\""
  1)
 ("rackmac/ext/spelling/spell-engine.rkt"
  "warning: require \"../../text-engine/caret-stops.rkt\" should come before \"../../text-engine/view.rkt\""
  1)
 ("rackmac/ext/spelling/spell-engine.rkt"
  "warning: require \"../../text-engine/dirty-regions.rkt\" should come before \"spell-worker.rkt\""
  1)
 ("rackmac/ext/spelling/spell-mac.rkt"
  "warning: require \"ffi/unsafe/atomic\" should come before \"ffi/unsafe/objc\""
  1)
 ("rackmac/ext/spelling/spell-marks.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac/ext/spelling/spell-marks.rkt"
  "warning: require \"../../text-engine/engine-extensions.rkt\" should come before \"../../text-lib.rkt\""
  1)
 ("rackmac/ext/spelling/spell-worker.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac/ext/spelling/spell.rkt"
  "error: identifier '_' is already defined"
  1)
 ("rackmac/ext/spelling/spell.rkt" "warning: identifier '_' is never used" 4)
 ("rackmac/ext/spelling/spell.rkt"
  "warning: identifier '_' provided but not defined"
  4)
 ("rackmac/ext/spelling/spell.rkt"
  "warning: require \"../../context-menu.rkt\" should come before \"../../platform.rkt\""
  1)
 ("rackmac/ext/spelling/spell.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"../../frame.rkt\""
  1)
 ("rackmac/ext/spelling/spell.rkt"
  "warning: require \"../../platform.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/spelling/spell.rkt"
  "warning: require \"racket/lazy-require\" should come before \"racket/list\""
  1)
 ("rackmac/ext/tables/csv-structure.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/tables/csv-structure.rkt"
  "warning: identifier '_' shadows an earlier binding"
  2)
 ("rackmac/ext/tables/csv-structure.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/tables/csv-structure.rkt"
  "warning: require \"../../text-engine/structure.rkt\" should come before \"../../text-lib.rkt\""
  1)
 ("rackmac/ext/tables/csv-structure.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  3)
 ("rackmac/ext/tables/delimited-formats.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/tables/delimited-formats.rkt"
  "warning: require \"../../table/formats.rkt\" should come before \"delimited.rkt\""
  1)
 ("rackmac/ext/tables/delimited.rkt"
  "warning: flatten this if expression into a cond expression"
  1)
 ("rackmac/ext/tables/delimited.rkt" "warning: identifier '_' is never used" 6)
 ("rackmac/ext/tables/delimited.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac/ext/tables/lang-table.rkt"
  "warning: identifier '_' is never used"
  17)
 ("rackmac/ext/tables/lang-table.rkt"
  "warning: identifier '_' shadows an earlier binding"
  4)
 ("rackmac/ext/tables/lang-table.rkt"
  "warning: potentially unused require at phase 0"
  5)
 ("rackmac/ext/tables/lang-table.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../hook.rkt\""
  1)
 ("rackmac/ext/tables/lang-table.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"csv-structure.rkt\""
  1)
 ("rackmac/ext/tables/lang-table.rkt"
  "warning: require \"../../document-view.rkt\" should come before \"../../mode.rkt\""
  1)
 ("rackmac/ext/tables/lang-table.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../keymap.rkt\""
  1)
 ("rackmac/ext/tables/lang-table.rkt"
  "warning: require \"../../fileio.rkt\" should come before \"../../frame.rkt\""
  1)
 ("rackmac/ext/tables/lang-table.rkt"
  "warning: require \"../../frame.rkt\" should come before \"../../status.rkt\""
  1)
 ("rackmac/ext/tables/lang-table.rkt"
  "warning: require \"../../hook.rkt\" should come before \"table-codec.rkt\""
  1)
 ("rackmac/ext/tables/lang-table.rkt"
  "warning: require \"table-codec.rkt\" should come before \"table-view.rkt\""
  1)
 ("rackmac/ext/tables/main.rkt"
  "warning: potentially unused require at phase 0"
  7)
 ("rackmac/ext/tables/main.rkt"
  "warning: require \"csv-structure.rkt\" should come before \"table-view.rkt\""
  1)
 ("rackmac/ext/tables/paste-table.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/tables/paste-table.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/tables/paste-table.rkt"
  "warning: require \"../../buffer-api.rkt\" should come after \"racket/gui/base\""
  1)
 ("rackmac/ext/tables/paste-table.rkt"
  "warning: require \"../../hook.rkt\" should come before \"../../pasteboard.rkt\""
  1)
 ("rackmac/ext/tables/paste-table.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/tables/table-codec.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/ext/tables/table-codec.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac/ext/tables/table-codec.rkt"
  "warning: require \"../../table/ops.rkt\" should come before \"delimited.rkt\""
  1)
 ("rackmac/ext/tables/table-codec.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ext/tables/table-document.rkt"
  "warning: identifier '_' is never used"
  28)
 ("rackmac/ext/tables/table-document.rkt"
  "warning: identifier '_' shadows an earlier binding"
  6)
 ("rackmac/ext/tables/table-document.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/tables/table-document.rkt"
  "warning: require \"../../document-view.rkt\" should come before \"../../document.rkt\""
  1)
 ("rackmac/ext/tables/table-document.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../hook.rkt\""
  1)
 ("rackmac/ext/tables/table-document.rkt"
  "warning: require \"../../table/model.rkt\" should come before \"delimited.rkt\""
  1)
 ("rackmac/ext/tables/table-document.rkt"
  "warning: require \"../../text-engine/structure.rkt\" should come before \"../../text-engine/view.rkt\""
  1)
 ("rackmac/ext/tables/table-document.rkt"
  "warning: require \"../../text-engine/view.rkt\" should come before \"../../text-lib.rkt\""
  1)
 ("rackmac/ext/tables/table-document.rkt"
  "warning: require \"delimited.rkt\" should come before \"table-codec.rkt\""
  1)
 ("rackmac/ext/tables/table-document.rkt"
  "warning: require \"racket/gui/base\" should come before \"racket/string\""
  1)
 ("rackmac/ext/tables/table-view.rkt"
  "error: identifier '_' is already defined"
  9)
 ("rackmac/ext/tables/table-view.rkt"
  "warning: identifier '_' is never used"
  2)
 ("rackmac/ext/tables/table-view.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac/ext/tables/table-view.rkt"
  "warning: potentially unused require at phase 0"
  4)
 ("rackmac/ext/tables/table-view.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../hook.rkt\""
  1)
 ("rackmac/ext/tables/table-view.rkt"
  "warning: require \"../../hook.rkt\" should come before \"../../platform.rkt\""
  1)
 ("rackmac/ext/tables/table-view.rkt"
  "warning: require \"../../input.rkt\" should come before \"../../keymap.rkt\""
  1)
 ("rackmac/ext/tables/table-view.rkt"
  "warning: require \"../../platform.rkt\" should come before \"table-document.rkt\""
  1)
 ("rackmac/ext/tables/table-view.rkt"
  "warning: require \"ffi/unsafe\" should come before \"racket/string\""
  1)
 ("rackmac/ext/tags.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac/ext/tags.rkt" "warning: potentially unused require at phase 0" 2)
 ("rackmac/ext/templates/insert-date.rkt"
  "warning: identifier '_' is never used"
  2)
 ("rackmac/ext/templates/insert-date.rkt"
  "warning: identifier '_' provided but not defined"
  3)
 ("rackmac/ext/templates/insert-date.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/templates/insert-date.rkt"
  "warning: require \"../../date-text.rkt\" should come before \"../../document-kind.rkt\""
  1)
 ("rackmac/ext/templates/insert-date.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"../../editor.rkt\""
  1)
 ("rackmac/ext/templates/main.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/templates/main.rkt"
  "warning: require \"insert-date.rkt\" should come before \"templates.rkt\""
  1)
 ("rackmac/ext/templates/templates.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/templates/templates.rkt"
  "warning: require \"../../buffer-api.rkt\" should come before \"../library/api.rkt\""
  1)
 ("rackmac/ext/templates/templates.rkt"
  "warning: require \"../../frame.rkt\" should come before \"../../hook.rkt\""
  1)
 ("rackmac/ext/templates/templates.rkt"
  "warning: require \"../../hook.rkt\" should come before \"../../picker.rkt\""
  1)
 ("rackmac/ext/templates/templates.rkt"
  "warning: require \"../../picker.rkt\" should come before \"../../text-engine/note-view.rkt\""
  1)
 ("rackmac/ext/templates/templates.rkt"
  "warning: require \"../../platform.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/templates/templates.rkt"
  "warning: require \"../../text-engine/note-view.rkt\" should come before \"insert-date.rkt\""
  1)
 ("rackmac/ext/templates/templates.rkt"
  "warning: require \"racket/file\" should come before \"racket/path\""
  1)
 ("rackmac/ext/templates/templates.rkt"
  "warning: require \"racket/path\" should come before \"racket/string\""
  1)
 ("rackmac/ext/templates/templates.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac/ext/text-tools/main.rkt"
  "warning: potentially unused require at phase 0"
  3)
 ("rackmac/ext/text-tools/main.rkt"
  "warning: require \"record-actions.rkt\" should come before \"selection-tools.rkt\""
  1)
 ("rackmac/ext/text-tools/record-actions.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/ext/text-tools/record-actions.rkt"
  "warning: require \"../../buffer.rkt\" should come before \"../../keymap.rkt\""
  1)
 ("rackmac/ext/text-tools/record-actions.rkt"
  "warning: require \"../../document-view.rkt\" should come before \"../../editor.rkt\""
  1)
 ("rackmac/ext/text-tools/record-actions.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../owner.rkt\""
  1)
 ("rackmac/ext/text-tools/selection-tools.rkt"
  "warning: identifier '_' is never used"
  7)
 ("rackmac/ext/text-tools/selection-tools.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/text-tools/selection-tools.rkt"
  "warning: require \"../../../rackmac-markdown/main.rkt\" should come before \"../../mode.rkt\""
  1)
 ("rackmac/ext/text-tools/selection-tools.rkt"
  "warning: require \"../../buffer-api.rkt\" should come after \"racket/gui/base\""
  1)
 ("rackmac/ext/text-tools/selection-tools.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"../../frame.rkt\""
  1)
 ("rackmac/ext/text-tools/selection-tools.rkt"
  "warning: require \"../../mode.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/text-tools/selection-tools.rkt"
  "warning: require \"../../smoke-registry.rkt\" should come after \"racket/file\""
  1)
 ("rackmac/ext/text-tools/tools-menu.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/ext/word/docx-banner.rkt" "warning: identifier '_' is never used" 4)
 ("rackmac/ext/word/docx-banner.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/word/docx-banner.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../picker.rkt\""
  1)
 ("rackmac/ext/word/docx-banner.rkt"
  "warning: require \"../../ui/controls/main.rkt\" should come before \"../../ui/layout.rkt\""
  1)
 ("rackmac/ext/word/docx-comments.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/ext/word/docx-comments.rkt"
  "warning: require \"../../settings.rkt\" should come before \"docx-lib.rkt\""
  1)
 ("rackmac/ext/word/docx-comments.rkt"
  "warning: require \"docx-lib.rkt\" should come before \"docx-render.rkt\""
  1)
 ("rackmac/ext/word/docx-comments.rkt"
  "warning: require \"racket/date\" should come before \"racket/string\""
  1)
 ("rackmac/ext/word/docx-document.rkt"
  "warning: flatten this if expression into a cond expression"
  1)
 ("rackmac/ext/word/docx-document.rkt"
  "warning: identifier '_' is never used"
  12)
 ("rackmac/ext/word/docx-document.rkt"
  "warning: identifier '_' shadows an earlier binding"
  4)
 ("rackmac/ext/word/docx-document.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/word/docx-document.rkt"
  "warning: require \"../../document-view.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/word/docx-document.rkt"
  "warning: require \"../../editor.rkt\" should come before \"../../hook.rkt\""
  1)
 ("rackmac/ext/word/docx-document.rkt"
  "warning: require \"../../text-engine/structure.rkt\" should come before \"docx-lib.rkt\""
  1)
 ("rackmac/ext/word/docx-document.rkt"
  "warning: require \"racket/gui/base\" should come before \"racket/string\""
  1)
 ("rackmac/ext/word/docx-document.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/ext/word/docx-document.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac/ext/word/docx-format.rkt" "warning: identifier '_' is never used" 7)
 ("rackmac/ext/word/docx-format.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ext/word/docx-format.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"../../keymap.rkt\""
  1)
 ("rackmac/ext/word/docx-format.rkt"
  "warning: require \"../../keymap.rkt\" should come before \"../../menu-registry.rkt\""
  1)
 ("rackmac/ext/word/docx-format.rkt"
  "warning: require \"../../menu-registry.rkt\" should come before \"../../toolbar.rkt\""
  1)
 ("rackmac/ext/word/docx-format.rkt"
  "warning: require \"racket/gui/base\" should come before \"racket/string\""
  1)
 ("rackmac/ext/word/docx-render.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/word/docx-review.rkt" "warning: identifier '_' is never used" 4)
 ("rackmac/ext/word/docx-review.rkt"
  "warning: identifier '_' shadows an earlier binding"
  2)
 ("rackmac/ext/word/docx-review.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/word/docx-review.rkt"
  "warning: require \"../../document-kind.rkt\" should come before \"docx-format.rkt\""
  1)
 ("rackmac/ext/word/docx-review.rkt"
  "warning: require \"../../hook.rkt\" should come before \"../../menu-registry.rkt\""
  1)
 ("rackmac/ext/word/docx-review.rkt"
  "warning: require \"../../menu-registry.rkt\" should come before \"../../toolbar.rkt\""
  1)
 ("rackmac/ext/word/docx-review.rkt"
  "warning: require \"../../status.rkt\" should come before \"docx-document.rkt\""
  1)
 ("rackmac/ext/word/docx-theme.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/word/docx-theme.rkt"
  "warning: require \"../../doc-style.rkt\" should come before \"../../settings.rkt\""
  1)
 ("rackmac/ext/word/docx-theme.rkt"
  "warning: require \"../../settings.rkt\" should come before \"../../ui/tokens.rkt\""
  1)
 ("rackmac/ext/word/docx-view.rkt"
  "error: identifier '_' is already defined"
  7)
 ("rackmac/ext/word/docx-view.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac/ext/word/docx-view.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ext/word/docx-view.rkt"
  "warning: require \"../../command.rkt\" should come before \"../../hook.rkt\""
  1)
 ("rackmac/ext/word/docx-view.rkt"
  "warning: require \"../../doc-style.rkt\" should come before \"docx-banner.rkt\""
  1)
 ("rackmac/ext/word/docx-view.rkt"
  "warning: require \"../../hook.rkt\" should come before \"../../platform.rkt\""
  1)
 ("rackmac/ext/word/docx-view.rkt"
  "warning: require \"../../input.rkt\" should come before \"../../keymap.rkt\""
  1)
 ("rackmac/ext/word/docx-view.rkt"
  "warning: require \"../../platform.rkt\" should come before \"docx-render.rkt\""
  1)
 ("rackmac/ext/word/docx-view.rkt"
  "warning: require \"../../ui/tokens.rkt\" should come before \"docx-theme.rkt\""
  1)
 ("rackmac/ext/word/docx-view.rkt"
  "warning: require \"ffi/unsafe\" should come before \"racket/string\""
  1)
 ("rackmac/ext/word/docx-view.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac/ext/word/lang-docx.rkt" "warning: identifier '_' is never used" 5)
 ("rackmac/ext/word/lang-docx.rkt"
  "warning: identifier '_' provided but not defined"
  1)
 ("rackmac/ext/word/lang-docx.rkt"
  "warning: potentially unused require at phase 0"
  6)
 ("rackmac/ext/word/lang-docx.rkt"
  "warning: require \"../../document-view.rkt\" should come before \"../../mode.rkt\""
  1)
 ("rackmac/ext/word/lang-docx.rkt"
  "warning: require \"../../headings.rkt\" should come before \"../../hook.rkt\""
  1)
 ("rackmac/ext/word/lang-docx.rkt"
  "warning: require \"../../hook.rkt\" should come before \"../../inline-format.rkt\""
  1)
 ("rackmac/ext/word/lang-docx.rkt"
  "warning: require \"../../inline-format.rkt\" should come before \"docx-format.rkt\""
  1)
 ("rackmac/ext/word/lang-docx.rkt"
  "warning: require \"../../text-engine/structure.rkt\" should come before \"docx-lib.rkt\""
  1)
 ("rackmac/ext/word/lang-docx.rkt"
  "warning: require \"docx-comments.rkt\" should come before \"docx-view.rkt\""
  1)
 ("rackmac/ext/word/lang-docx.rkt"
  "warning: require \"docx-format.rkt\" should come before \"docx-review.rkt\""
  1)
 ("rackmac/ext/word/main.rkt"
  "warning: potentially unused require at phase 0"
  10)
 ("rackmac/ext/word/main.rkt"
  "warning: require \"docx-lib.rkt\" should come before \"lang-docx.rkt\""
  1)
 ("rackmac/extension-budget.rkt" "warning: identifier '_' is never used" 7)
 ("rackmac/fileio.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac/fileio.rkt"
  "warning: require \"racket/file\" should come before \"racket/string\""
  1)
 ("rackmac/fileio.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/frame.rkt" "warning: avoid lambda _" 4)
 ("rackmac/frame.rkt" "warning: identifier '_' is never used" 19)
 ("rackmac/frame.rkt" "warning: identifier '_' provided but not defined" 3)
 ("rackmac/frame.rkt" "warning: potentially unused require at phase 0" 3)
 ("rackmac/frame.rkt"
  "warning: require \"command.rkt\" should come before \"editor.rkt\""
  1)
 ("rackmac/frame.rkt"
  "warning: require \"document-kind.rkt\" should come before \"document-view.rkt\""
  1)
 ("rackmac/frame.rkt"
  "warning: require \"document-view.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/frame.rkt"
  "warning: require \"hook.rkt\" should come before \"keymap.rkt\""
  1)
 ("rackmac/frame.rkt"
  "warning: require \"owner.rkt\" should come before \"platform.rkt\""
  1)
 ("rackmac/frame.rkt"
  "warning: require \"platform.rkt\" should come before \"theme.rkt\""
  1)
 ("rackmac/frame.rkt"
  "warning: require \"ui/context-menu.rkt\" should come before \"ui/status-bar.rkt\""
  1)
 ("rackmac/frame.rkt"
  "warning: require \"ui/status-bar.rkt\" should come before \"ui/toolbar-panel.rkt\""
  1)
 ("rackmac/frame.rkt"
  "warning: this cond expression does not have an else clause"
  2)
 ("rackmac/headings.rkt" "warning: potentially unused require at phase 0" 2)
 ("rackmac/headings.rkt"
  "warning: require \"buffer-api.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/headings.rkt"
  "warning: require \"hook.rkt\" should come before \"mode.rkt\""
  1)
 ("rackmac/hook.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac/hook.rkt" "warning: potentially unused require at phase 0" 1)
 ("rackmac/hook.rkt"
  "warning: require \"extension-budget.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/info.rkt" "warning: identifier '_' is never used" 4)
 ("rackmac/inline-format.rkt" "warning: identifier '_' is never used" 4)
 ("rackmac/inline-format.rkt"
  "warning: require \"document-kind.rkt\" should come before \"editor.rkt\""
  1)
 ("rackmac/input.rkt" "warning: identifier '_' provided but not defined" 1)
 ("rackmac/input.rkt" "warning: potentially unused require at phase 0" 1)
 ("rackmac/input.rkt"
  "warning: require \"buffer.rkt\" should come before \"event-key.rkt\""
  1)
 ("rackmac/input.rkt"
  "warning: require \"command.rkt\" should come before \"keymap.rkt\""
  1)
 ("rackmac/input.rkt"
  "warning: require \"event-key.rkt\" should come before \"platform.rkt\""
  1)
 ("rackmac/keymap.rkt" "warning: potentially unused require at phase 0" 1)
 ("rackmac/keymap.rkt"
  "warning: require \"owner.rkt\" should come before \"platform.rkt\""
  1)
 ("rackmac/keymap.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/keymap.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac/keymap/lang/reader.rkt"
  "warning: missing module (#lang) declaration"
  1)
 ("rackmac/keymap/language.rkt"
  "warning: identifier '_' provided but not defined"
  1)
 ("rackmac/keymap/shape.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac/lang-plain-text.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac/lang-plain-text.rkt"
  "warning: require \"backup-restorers.rkt\" should come before \"buffer.rkt\""
  1)
 ("rackmac/lang-plain-text.rkt"
  "warning: require \"buffer.rkt\" should come before \"ui/layout.rkt\""
  1)
 ("rackmac/lang-plain-text.rkt"
  "warning: require \"document-view.rkt\" should come before \"editor.rkt\""
  1)
 ("rackmac/lang-plain-text.rkt"
  "warning: require \"editor.rkt\" should come before \"fileio.rkt\""
  1)
 ("rackmac/lang-plain-text.rkt"
  "warning: require \"fileio.rkt\" should come before \"hook.rkt\""
  1)
 ("rackmac/lang-plain-text.rkt"
  "warning: require \"hook.rkt\" should come before \"mode.rkt\""
  1)
 ("rackmac/lang/rackmac.rkt" "warning: prefer syntax/parse/pre if possible" 1)
 ("rackmac/lang/reader.rkt" "warning: missing module (#lang) declaration" 1)
 ("rackmac/loader-info.rkt"
  "warning: identifier '_' provided but not defined"
  1)
 ("rackmac/loader-info.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac/loader-info.rkt" "warning: potentially unused require at phase 0" 1)
 ("rackmac/loader-info.rkt"
  "warning: prefer racket/contract/base if possible"
  1)
 ("rackmac/loader-info.rkt"
  "warning: require \"extension-budget.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/mode.rkt" "warning: identifier '_' shadows an earlier binding" 1)
 ("rackmac/mode.rkt" "warning: potentially unused require at phase 0" 1)
 ("rackmac/mode.rkt"
  "warning: require \"definition-site.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/mode.rkt"
  "warning: require \"hook.rkt\" should come before \"keymap.rkt\""
  1)
 ("rackmac/mode.rkt"
  "warning: require (for-syntax ...) should come before all others, except for-label"
  1)
 ("rackmac/modes.rkt" "warning: potentially unused require at phase 0" 1)
 ("rackmac/modes.rkt"
  "warning: require \"keymap.rkt\" should come before \"mode.rkt\""
  1)
 ("rackmac/panel.rkt"
  "warning: require \"definition-site.rkt\" should come before \"hook.rkt\""
  1)
 ("rackmac/panel.rkt"
  "warning: require \"hook.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/panel.rkt"
  "warning: require \"racket/file\" should come before \"racket/string\""
  1)
 ("rackmac/panel.rkt"
  "warning: require (for-syntax ...) should come before all others, except for-label"
  1)
 ("rackmac/panels.rkt" "warning: identifier '_' is never used" 3)
 ("rackmac/panels.rkt" "warning: potentially unused require at phase 0" 1)
 ("rackmac/panels.rkt"
  "warning: require \"editor.rkt\" should come before \"frame.rkt\""
  1)
 ("rackmac/panels.rkt"
  "warning: require \"frame.rkt\" should come before \"hook.rkt\""
  1)
 ("rackmac/panels.rkt"
  "warning: require \"hook.rkt\" should come before \"panel.rkt\""
  1)
 ("rackmac/panels.rkt"
  "warning: require \"ui/controls/main.rkt\" should come before \"ui/tokens.rkt\""
  1)
 ("rackmac/panels.rkt"
  "warning: require \"ui/layout.rkt\" should come before \"ui/panel-view.rkt\""
  1)
 ("rackmac/paste-dispatch.rkt"
  "warning: require \"hook.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/pasteboard.rkt" "warning: identifier '_' is never used" 3)
 ("rackmac/pasteboard.rkt"
  "warning: require \"ffi/unsafe\" should come before \"racket/gui/base\""
  1)
 ("rackmac/patch.rkt" "warning: identifier '_' provided but not defined" 8)
 ("rackmac/picker.rkt" "warning: identifier '_' is never used" 5)
 ("rackmac/picker.rkt"
  "warning: require \"command.rkt\" should come before \"editor.rkt\""
  1)
 ("rackmac/picker.rkt"
  "warning: require \"editor.rkt\" should come before \"fuzzy.rkt\""
  1)
 ("rackmac/picker.rkt"
  "warning: require \"ui/controls/list.rkt\" should come before \"ui/projection-copy.rkt\""
  1)
 ("rackmac/picker.rkt"
  "warning: require \"ui/controls/look.rkt\" should come before \"ui/controls/simple.rkt\""
  1)
 ("rackmac/picker.rkt"
  "warning: require \"ui/controls/simple.rkt\" should come before \"ui/controls/text-field.rkt\""
  1)
 ("rackmac/picker.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/platform.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac/projection.rkt"
  "warning: identifier '_' provided but not defined"
  1)
 ("rackmac/quick-open.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac/recovery.rkt" "warning: identifier '_' is never used" 10)
 ("rackmac/recovery.rkt"
  "warning: require \"backup-restorers.rkt\" should come before \"buffer.rkt\""
  1)
 ("rackmac/recovery.rkt"
  "warning: require \"buffer-caret.rkt\" should come before \"eval.rkt\""
  1)
 ("rackmac/recovery.rkt"
  "warning: require \"buffer.rkt\" should come before \"text-engine/document.rkt\""
  1)
 ("rackmac/recovery.rkt"
  "warning: require \"editor.rkt\" should come before \"fileio.rkt\""
  1)
 ("rackmac/recovery.rkt"
  "warning: require \"fileio.rkt\" should come before \"platform.rkt\""
  1)
 ("rackmac/recovery.rkt"
  "warning: require \"platform.rkt\" should come before \"settings.rkt\""
  1)
 ("rackmac/recovery.rkt"
  "warning: require \"racket/file\" should come before \"racket/path\""
  1)
 ("rackmac/recovery.rkt"
  "warning: require \"racket/list\" should come before \"racket/os\""
  1)
 ("rackmac/recovery.rkt"
  "warning: require \"text-engine/document.rkt\" should come before \"text-lib.rkt\""
  1)
 ("rackmac/recovery.rkt"
  "warning: require \"ui/controls/main.rkt\" should come before \"ui/layout.rkt\""
  1)
 ("rackmac/saving.rkt" "warning: potentially unused require at phase 0" 1)
 ("rackmac/saving.rkt"
  "warning: require \"buffer.rkt\" should come before \"theme.rkt\""
  1)
 ("rackmac/search.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac/search.rkt" "warning: potentially unused require at phase 0" 1)
 ("rackmac/services-api.rkt"
  "warning: identifier '_' provided but not defined"
  38)
 ("rackmac/services-api.rkt"
  "warning: mandatory domain parens should be square"
  8)
 ("rackmac/services-api.rkt"
  "warning: optional domain parens should be square"
  7)
 ("rackmac/services-api.rkt"
  "warning: require \"buffer-caret.rkt\" should come before \"buffer.rkt\""
  1)
 ("rackmac/services-api.rkt"
  "warning: require \"buffer.rkt\" should come before \"editor.rkt\""
  1)
 ("rackmac/services-api.rkt"
  "warning: require \"command.rkt\" should come before \"hook.rkt\""
  1)
 ("rackmac/services-api.rkt"
  "warning: require \"editor.rkt\" should come before \"fileio.rkt\""
  1)
 ("rackmac/services-api.rkt"
  "warning: require \"fileio.rkt\" should come before \"mode.rkt\""
  1)
 ("rackmac/services-api.rkt"
  "warning: require \"hook.rkt\" should come before \"platform.rkt\""
  1)
 ("rackmac/services-api.rkt"
  "warning: require \"owner.rkt\" should come before \"store.rkt\""
  1)
 ("rackmac/services-api.rkt"
  "warning: require \"racket/class\" should come before \"racket/contract/base\""
  1)
 ("rackmac/settings.rkt" "warning: identifier '_' is never used" 5)
 ("rackmac/settings.rkt" "warning: potentially unused require at phase 0" 1)
 ("rackmac/settings.rkt"
  "warning: require \"definition-site.rkt\" should come before \"store.rkt\""
  1)
 ("rackmac/settings.rkt"
  "warning: require \"hook.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/settings.rkt"
  "warning: require \"racket/file\" should come before \"racket/list\""
  1)
 ("rackmac/settings.rkt"
  "warning: require (for-syntax ...) should come before all others, except for-label"
  1)
 ("rackmac/settings/grammar.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac/settings/grammar.rkt"
  "warning: identifier '_' provided but not defined"
  2)
 ("rackmac/settings/grammar.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  3)
 ("rackmac/settings/lang/reader.rkt"
  "warning: missing module (#lang) declaration"
  1)
 ("rackmac/settings/language.rkt"
  "warning: identifier '_' provided but not defined"
  1)
 ("rackmac/show-definition.rkt"
  "warning: require \"buffer-api.rkt\" should come before \"command.rkt\""
  1)
 ("rackmac/show-definition.rkt"
  "warning: require \"command.rkt\" should come before \"platform.rkt\""
  1)
 ("rackmac/show-definition.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/smoke.rkt"
  "warning: require \"buffer-api.rkt\" should come before \"pasteboard.rkt\""
  1)
 ("rackmac/smoke.rkt"
  "warning: require \"buffer-caret.rkt\" should come before \"hook.rkt\""
  1)
 ("rackmac/smoke.rkt"
  "warning: require \"hook.rkt\" should come before \"platform.rkt\""
  1)
 ("rackmac/smoke.rkt"
  "warning: require \"platform.rkt\" should come before \"smoke-registry.rkt\""
  1)
 ("rackmac/smoke.rkt"
  "warning: require \"racket/file\" should come before \"racket/string\""
  1)
 ("rackmac/status.rkt"
  "warning: require \"definition-site.rkt\" should come before \"hook.rkt\""
  1)
 ("rackmac/status.rkt"
  "warning: require \"hook.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/stop.rkt" "warning: identifier '_' is never used" 5)
 ("rackmac/stop.rkt"
  "warning: require \"document-view.rkt\" should come before \"platform.rkt\""
  1)
 ("rackmac/stop.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/table/formats.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac/table/formats.rkt"
  "warning: require \"../owner.rkt\" should come before \"model.rkt\""
  1)
 ("rackmac/table/model.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac/table/ops.rkt" "warning: identifier '_' is never used" 3)
 ("rackmac/table/ops.rkt"
  "warning: require \"racket/string\" should come before \"racket/vector\""
  1)
 ("rackmac/table/ops.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/text-api.rkt" "warning: identifier '_' provided but not defined" 83)
 ("rackmac/text-api.rkt"
  "warning: mandatory domain parens should be square"
  13)
 ("rackmac/text-api.rkt" "warning: optional domain parens should be square" 12)
 ("rackmac/text-api.rkt"
  "warning: require \"racket/class\" should come before \"racket/contract/base\""
  1)
 ("rackmac/text-engine/caret-stops.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac/text-engine/caret-stops.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/text-engine/document.rkt"
  "warning: flatten this if expression into a cond expression"
  1)
 ("rackmac/text-engine/document.rkt" "warning: identifier '_' is never used" 3)
 ("rackmac/text-engine/document.rkt"
  "warning: identifier '_' shadows an earlier binding"
  35)
 ("rackmac/text-engine/document.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/text-engine/document.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/text-engine/document.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/text-engine/edit-planners.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac/text-engine/engine-extensions.rkt"
  "warning: require \"../owner.rkt\" should come before \"../text-lib.rkt\""
  1)
 ("rackmac/text-engine/ext-marks.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/text-engine/ext-transactions.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac/text-engine/ext-transactions.rkt"
  "warning: identifier '_' provided but not defined"
  8)
 ("rackmac/text-engine/ext-transactions.rkt"
  "warning: require \"../extension-budget.rkt\" should come before \"engine-extensions.rkt\""
  1)
 ("rackmac/text-engine/ext-transactions.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/text-engine/layout.rkt" "warning: identifier '_' is never used" 8)
 ("rackmac/text-engine/layout.rkt"
  "warning: require \"../text-lib.rkt\" should come before \"../ui/gfx.rkt\""
  1)
 ("rackmac/text-engine/layout.rkt"
  "warning: require \"line-decorations.rkt\" should come before \"view-kinds.rkt\""
  1)
 ("rackmac/text-engine/layout.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  9)
 ("rackmac/text-engine/mark-style.rkt"
  "warning: mandatory domain parens should be square"
  1)
 ("rackmac/text-engine/mark-style.rkt"
  "warning: optional domain parens should be square"
  1)
 ("rackmac/text-engine/note-view.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/text-engine/note-view.rkt"
  "warning: require \"../owner.rkt\" should come before \"engine-extensions.rkt\""
  1)
 ("rackmac/text-engine/role-styles.rkt"
  "warning: require \"../doc-style.rkt\" should come before \"mark-style.rkt\""
  1)
 ("rackmac/text-engine/role-styles.rkt"
  "warning: require \"mark-style.rkt\" should come before \"view-kinds.rkt\""
  1)
 ("rackmac/text-engine/state-kind.rkt"
  "warning: identifier '_' is never used"
  3)
 ("rackmac/text-engine/structure-install.rkt"
  "warning: require \"../document-view.rkt\" should come before \"../hook.rkt\""
  1)
 ("rackmac/text-engine/structure-install.rkt"
  "warning: require \"../hook.rkt\" should come before \"../text-lib.rkt\""
  1)
 ("rackmac/text-engine/structure-install.rkt"
  "warning: require \"../text-lib.rkt\" should come before \"structure.rkt\""
  1)
 ("rackmac/text-engine/structure.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/text-engine/structure.rkt"
  "warning: require \"../mode.rkt\" should come before \"engine-extensions.rkt\""
  1)
 ("rackmac/text-engine/structure.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac/text-engine/view-kinds.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/text-engine/view-kinds.rkt"
  "warning: identifier '_' provided but not defined"
  4)
 ("rackmac/text-engine/view-kinds.rkt"
  "warning: require \"racket/class\" should come before \"racket/draw\""
  1)
 ("rackmac/text-engine/view.rkt" "warning: identifier '_' is never used" 13)
 ("rackmac/text-engine/view.rkt"
  "warning: identifier '_' provided but not defined"
  2)
 ("rackmac/text-engine/view.rkt"
  "warning: identifier '_' shadows an earlier binding"
  11)
 ("rackmac/text-engine/view.rkt"
  "warning: require \"../owner.rkt\" should come before \"../ui/layout.rkt\""
  1)
 ("rackmac/text-engine/view.rkt"
  "warning: require \"../ui/gfx.rkt\" should come before \"view-kinds.rkt\""
  1)
 ("rackmac/text-engine/view.rkt"
  "warning: require \"../ui/layout.rkt\" should come before \"live-docs.rkt\""
  1)
 ("rackmac/text-engine/view.rkt"
  "warning: require \"live-docs.rkt\" should come before \"state-kind.rkt\""
  1)
 ("rackmac/text-engine/view.rkt"
  "warning: require \"racket/file\" should come before \"racket/list\""
  1)
 ("rackmac/text-engine/view.rkt"
  "warning: this cond expression does not have an else clause"
  5)
 ("rackmac/text-engine/view.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  3)
 ("rackmac/text-first.rkt" "warning: identifier '_' is never used" 3)
 ("rackmac/text-first.rkt"
  "warning: require \"buffer-caret.rkt\" should come before \"patch.rkt\""
  1)
 ("rackmac/theme.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac/toolbar.rkt" "warning: potentially unused require at phase 0" 1)
 ("rackmac/toolbar.rkt"
  "warning: require \"definition-site.rkt\" should come before \"mode.rkt\""
  1)
 ("rackmac/toolbar.rkt"
  "warning: require \"hook.rkt\" should come before \"owner.rkt\""
  1)
 ("rackmac/toolbar/lang/reader.rkt"
  "warning: missing module (#lang) declaration"
  1)
 ("rackmac/toolbar/language.rkt"
  "warning: identifier '_' provided but not defined"
  1)
 ("rackmac/ui/bench-list.rkt" "warning: identifier '_' is never used" 17)
 ("rackmac/ui/bench-list.rkt"
  "warning: identifier '_' shadows an earlier binding"
  1)
 ("rackmac/ui/bench-list.rkt"
  "warning: require \"../projection.rkt\" should come before \"context-menu.rkt\""
  1)
 ("rackmac/ui/bench-list.rkt"
  "warning: require \"../theme.rkt\" should come before \"layout.rkt\""
  1)
 ("rackmac/ui/bench-list.rkt"
  "warning: require \"icons.rkt\" should come before \"tokens.rkt\""
  1)
 ("rackmac/ui/bench-list.rkt"
  "warning: this cond expression does not have an else clause"
  2)
 ("rackmac/ui/bench-list.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ui/bench-table.rkt" "warning: identifier '_' is never used" 12)
 ("rackmac/ui/bench-table.rkt"
  "warning: require \"../panel.rkt\" should come before \"bench-list.rkt\""
  1)
 ("rackmac/ui/bench-table.rkt"
  "warning: require \"bench-list.rkt\" should come before \"layout.rkt\""
  1)
 ("rackmac/ui/bench-table.rkt"
  "warning: require \"layout.rkt\" should come before \"tokens.rkt\""
  1)
 ("rackmac/ui/bench-table.rkt"
  "warning: require \"racket/math\" should come before \"racket/string\""
  1)
 ("rackmac/ui/bench-table.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/ui/bench-table.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ui/context-menu.rkt" "warning: identifier '_' is never used" 4)
 ("rackmac/ui/context-menu.rkt"
  "warning: require \"../editor.rkt\" should come before \"../hook.rkt\""
  1)
 ("rackmac/ui/context-menu.rkt"
  "warning: require \"../hook.rkt\" should come before \"../platform.rkt\""
  1)
 ("rackmac/ui/controls/bar.rkt" "warning: identifier '_' is never used" 1)
 ("rackmac/ui/controls/bar.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ui/controls/bar.rkt"
  "warning: require \"../icons.rkt\" should come before \"../layout.rkt\""
  1)
 ("rackmac/ui/controls/bar.rkt"
  "warning: require \"control.rkt\" should come before \"look.rkt\""
  1)
 ("rackmac/ui/controls/control.rkt" "warning: avoid lambda _" 1)
 ("rackmac/ui/controls/control.rkt" "warning: identifier '_' is never used" 9)
 ("rackmac/ui/controls/control.rkt"
  "warning: require \"../../hook.rkt\" should come before \"look.rkt\""
  1)
 ("rackmac/ui/controls/field-model.rkt"
  "warning: identifier '_' is never used"
  1)
 ("rackmac/ui/controls/field-model.rkt"
  "warning: potentially unused require at phase 0"
  2)
 ("rackmac/ui/controls/list.rkt" "warning: identifier '_' is never used" 8)
 ("rackmac/ui/controls/list.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ui/controls/list.rkt"
  "warning: require \"control.rkt\" should come before \"look.rkt\""
  1)
 ("rackmac/ui/controls/list.rkt"
  "warning: this cond expression does not have an else clause"
  2)
 ("rackmac/ui/controls/list.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ui/controls/look.rkt" "warning: identifier '_' is never used" 3)
 ("rackmac/ui/controls/look.rkt"
  "warning: require \"../../theme.rkt\" should come before \"../layout.rkt\""
  1)
 ("rackmac/ui/controls/look.rkt"
  "warning: require \"../layout.rkt\" should come before \"../tokens.rkt\""
  1)
 ("rackmac/ui/controls/look.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ui/controls/main.rkt"
  "warning: require \"bar.rkt\" should come before \"group.rkt\""
  1)
 ("rackmac/ui/controls/main.rkt"
  "warning: require \"field-model.rkt\" should come before \"text-field.rkt\""
  1)
 ("rackmac/ui/controls/main.rkt"
  "warning: require \"group.rkt\" should come before \"list.rkt\""
  1)
 ("rackmac/ui/controls/simple.rkt"
  "warning: flatten this if expression into a cond expression"
  1)
 ("rackmac/ui/controls/simple.rkt" "warning: identifier '_' is never used" 13)
 ("rackmac/ui/controls/simple.rkt"
  "warning: require \"control.rkt\" should come before \"look.rkt\""
  1)
 ("rackmac/ui/controls/text-block.rkt"
  "warning: identifier '_' is never used"
  2)
 ("rackmac/ui/controls/text-block.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ui/controls/text-block.rkt"
  "warning: require \"control.rkt\" should come before \"look.rkt\""
  1)
 ("rackmac/ui/controls/text-block.rkt"
  "warning: require \"racket/math\" should come before \"racket/string\""
  1)
 ("rackmac/ui/controls/text-field.rkt"
  "warning: identifier '_' is never used"
  4)
 ("rackmac/ui/controls/text-field.rkt"
  "warning: require \"control.rkt\" should come before \"look.rkt\""
  1)
 ("rackmac/ui/controls/text-field.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  1)
 ("rackmac/ui/controls/toolbar-button.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ui/controls/toolbar-button.rkt"
  "warning: require \"../icons.rkt\" should come before \"../layout.rkt\""
  1)
 ("rackmac/ui/controls/toolbar-button.rkt"
  "warning: require \"control.rkt\" should come before \"look.rkt\""
  1)
 ("rackmac/ui/controls/toolbar-button.rkt"
  "warning: this cond expression does not have an else clause"
  1)
 ("rackmac/ui/definition-menu.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac/ui/gfx.rkt" "warning: identifier '_' is never used" 3)
 ("rackmac/ui/gfx.rkt"
  "warning: use a cond expression instead of nesting begin or let inside an if"
  2)
 ("rackmac/ui/icons.rkt" "warning: identifier '_' is never used" 2)
 ("rackmac/ui/icons.rkt"
  "warning: require \"gfx.rkt\" should come before \"layout.rkt\""
  1)
 ("rackmac/ui/icons.rkt"
  "warning: require \"racket/list\" should come before \"racket/math\""
  1)
 ("rackmac/ui/palette.rkt" "warning: identifier '_' is never used" 5)
 ("rackmac/ui/palette.rkt" "warning: potentially unused require at phase 0" 2)
 ("rackmac/ui/palette.rkt"
  "warning: require \"../buffer-api.rkt\" should come before \"../cheatsheet.rkt\""
  1)
 ("rackmac/ui/palette.rkt"
  "warning: require \"../cheatsheet.rkt\" should come before \"../picker.rkt\""
  1)
 ("rackmac/ui/palette.rkt"
  "warning: require \"racket/gui/base\" should come before \"racket/path\""
  1)
 ("rackmac/ui/palette.rkt"
  "warning: require \"racket/path\" should come before \"racket/string\""
  1)
 ("rackmac/ui/panel-view.rkt" "warning: identifier '_' is never used" 10)
 ("rackmac/ui/panel-view.rkt"
  "warning: identifier '_' shadows an earlier binding"
  3)
 ("rackmac/ui/panel-view.rkt"
  "warning: require \"../editor.rkt\" should come before \"../text-first.rkt\""
  1)
 ("rackmac/ui/panel-view.rkt"
  "warning: require \"../hook.rkt\" should come before \"../panel.rkt\""
  1)
 ("rackmac/ui/panel-view.rkt"
  "warning: require \"../patch.rkt\" should come before \"../projection.rkt\""
  1)
 ("rackmac/ui/panel-view.rkt"
  "warning: require \"controls/main.rkt\" should come before \"tokens.rkt\""
  1)
 ("rackmac/ui/settings-dialog.rkt" "warning: identifier '_' is never used" 12)
 ("rackmac/ui/settings-dialog.rkt"
  "warning: potentially unused require at phase 0"
  1)
 ("rackmac/ui/settings-dialog.rkt"
  "warning: require \"../command.rkt\" should come before \"../settings.rkt\""
  1)
 ("rackmac/ui/settings-dialog.rkt"
  "warning: require \"../definition-site.rkt\" should come before \"layout.rkt\""
  1)
 ("rackmac/ui/settings-dialog.rkt"
  "warning: require \"controls/main.rkt\" should come before \"definition-menu.rkt\""
  1)
 ("rackmac/ui/status-bar.rkt" "warning: identifier '_' is never used" 5)
 ("rackmac/ui/status-bar.rkt"
  "warning: require \"../command.rkt\" should come before \"../hook.rkt\""
  1)
 ("rackmac/ui/status-bar.rkt"
  "warning: require \"../hook.rkt\" should come before \"../status.rkt\""
  1)
 ("rackmac/ui/status-bar.rkt"
  "warning: require \"definition-menu.rkt\" should come before \"layout.rkt\""
  1)
 ("rackmac/ui/status-bar.rkt"
  "warning: require \"layout.rkt\" should come before \"tokens.rkt\""
  1)
 ("rackmac/ui/tokens.rkt" "warning: potentially unused require at phase 0" 1)
 ("rackmac/ui/toolbar-panel.rkt" "warning: identifier '_' is never used" 8)
 ("rackmac/ui/toolbar-panel.rkt"
  "warning: require \"../command.rkt\" should come before \"../toolbar.rkt\""
  1)
 ("rackmac/ui/toolbar-panel.rkt"
  "warning: require \"context-menu.rkt\" should come before \"layout.rkt\""
  1)
 ("rackmac/ui/toolbar-panel.rkt"
  "warning: require \"controls/main.rkt\" should come before \"definition-menu.rkt\""
  1)
 ("rackmac/ui/toolbar-panel.rkt"
  "warning: require \"ffi/unsafe\" should come before \"racket/string\""
  1)
 ("rackmac/ui/toolbar-panel.rkt"
  "warning: require \"ffi/unsafe/atomic\" should come before \"ffi/unsafe/objc\""
  1))
