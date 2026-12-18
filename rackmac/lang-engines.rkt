#lang racket/base
;; The text engine's Languages: plain text's (text-mode, lang-plain-text.rkt, loaded through
;; Markdown's), Markdown's (markdown-mode, lang-markdown-engine.rkt) and the code Languages' (prog-mode
;; and its children, lang-code-engine.rkt). They hold the codecs, so editor.rkt loads this module
;; before it makes its first tab (a Scratch Pad, a review saved as a note). A new engine Language
;; whose module registers the tabs of a Language is required here.
(require (only-in "lang-markdown-engine.rkt") (only-in "lang-code-engine.rkt"))
