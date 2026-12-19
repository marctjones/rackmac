# FIX-FM — a note starting with an unclosed `---` shows Formatted

As built: `front-matter-summary` (rackmac/text-engine/md-engine-folds.rkt) treats `#f` fields (unclosed
block, or YAML that does not parse) as none, so the fold reads "Front matter" instead of raising on `assoc`.
Test: new case in tests/text-engine-f2-folds-test.rkt (failed first). Other callers of `front-matter-fields`
need no guard (index-facts.rkt already guards; rackmac-markdown/index.rkt uses #f for "no front matter").
Not checked: the Source view's wording; the GUI.
