;; Inputs where rackmac-markdown and the commonmark package (commonmark-lib 1.2) disagreed on
;; generated documents (tests/oracle-test.rkt, 2026-10-18), shrunk by hand, with the HTML
;; CommonMark 0.31.2 as cmark implements it requires. Checked by oracle-test.rkt whether or not
;; the package is installed. Format: (markdown html "note").
;; The first group were our bugs, fixed when found; the second group are the package's
;; departures from cmark, pinned here so ours stays with cmark, and kept out of doc-gen.rkt's
;; grammar so the differential test compares only where the package is a fair oracle.
(
 ;; --- our bugs, fixed ----------------------------------------------------------------------
 ("- [x]: /u\n" "<ul>\n<li></li>\n</ul>\n"
  "html.rkt: an item holding only a definition rendered <li>\\n</li>; cmark deletes the paragraph")
 ("-  ~~~\n\n- b\n" "<ul>\n<li>\n<pre><code>\n</code></pre>\n</li>\n<li>b</li>\n</ul>\n"
  "blocks.rkt: a blank line inside a fenced code block made the list loose (cmark: no last_line_blank on a fence)")
 ("- a\n\n  [r]: /u\n" "<ul>\n<li>a</li>\n</ul>\n"
  "blocks.rkt: a definition after a blank line made the item loose; cmark unlinks definition-only paragraphs before judging tightness")
 (">     \tx\n" "<blockquote>\n<pre><code>\tx\n</code></pre>\n</blockquote>\n"
  "blocks.rkt: a whole tab after consumed indentation (starting off a tab stop) was taken as partially consumed")
 ("   ```\n   \tbaz\n   ```\n" "<pre><code>\tbaz\n</code></pre>\n"
  "blocks.rkt: as above, after a fence's own indentation is stripped")
 ("*    [u]: /u\n\n\n     [u]: <a b>\n" "<ul>\n<li></li>\n</ul>\n<pre><code> [u]: &lt;a b&gt;\n</code></pre>\n"
  "blocks.rkt: an item left with no children by a definition-only paragraph does not continue over a second blank line")
 ("- a\n  - ~~~\n    ~~~\n\n    [r]: /u\n- b\n"
  "<ul>\n<li>\n<p>a</p>\n<ul>\n<li>\n<pre><code></code></pre>\n</li>\n</ul>\n</li>\n<li>\n<p>b</p>\n</li>\n</ul>\n"
  "blocks.rkt: cmark's S_ends_with_blank_line recurses through a nested list's last item")
 ;; --- the package's departures, cmark's behaviour pinned --------------------------------------
 ("```\n\tx\n```\n" "<pre><code>\tx\n</code></pre>\n"
  "package expands a tab opening a fenced-code line; cmark copies it")
 ("a\t\nb\n" "<p>a\nb</p>\n"
  "package keeps a trailing tab before a line end; cmark strips trailing whitespace (cmark_chunk_rtrim)")
 ("-     code\n\n  para\n" "<ul>\n<li>\n<pre><code>code\n</code></pre>\n<p>para</p>\n</li>\n</ul>\n"
  "package: a blank line absorbed by indented code in an item leaves the list tight; cmark flags the code block (cf. spec example 273)")
 ("![a\nb](/u)\n" "<p><img src=\"/u\" alt=\"a b\" /></p>\n"
  "package writes a soft break in an image description as a newline; cmark writes a space")
 ("1. x\n   - [a]: /u\n\n   y\n" "<ol>\n<li>\n<p>x</p>\n<ul>\n<li></li>\n</ul>\n<p>y</p>\n</li>\n</ol>\n"
  "package: a blank line after an item left empty by a definition does not make the parent loose; cmark sets last_line_blank on the empty item")
 ("- <x a>\n\n  p\n" "<ul>\n<li>\n<x a>\n<p>p</p>\n</li>\n</ul>\n"
  "package: the blank line ending a type 7 HTML block leaves the list tight; cmark flags the HTML block")
 ("    a\n     \n" "<pre><code>a\n</code></pre>\n"
  "package keeps a trailing whitespace-only line of an indented code block; the spec drops it")
 ("[a]: /u\n---\n" "<hr />\n"
  "package keeps `---` after a definition-only paragraph as paragraph text (as cmark's blocks.c appears to); the spec's precedence rule and commonmark.js make it a thematic break, which we follow")
)
