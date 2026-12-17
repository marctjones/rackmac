#lang racket/base
;; The text engine's Languages that take files and generated tabs from text% ones: Markdown
;; (lang-markdown-engine.rkt, and through it plain text's, lang-plain-text.rkt) and the code Languages
;; (lang-code-engine.rkt, E1). editor.rkt loads this module before it makes its first tab, so no tab is
;; made a text% because the module that would claim it was not loaded yet (a Scratch Pad, a review saved
;; as a note). A new engine Language that claims another Language's tabs is required here.
(require (only-in "lang-markdown-engine.rkt") (only-in "lang-code-engine.rkt"))
