#lang racket/base
;; The text engine's Languages that take files and generated tabs from text% ones: Markdown
;; (lang-markdown-engine.rkt, and through it plain text's, lang-plain-text.rkt) and the code Languages
;; (lang-code-engine.rkt, E1). editor.rkt loads this module before it makes its first tab, so no tab is
;; made a text% because the module that would claim it was not loaded yet (a Scratch Pad, a review saved
;; as a note). A new engine Language that claims another Language's tabs is required here.
(require (only-in "lang-markdown-engine.rkt") (only-in "lang-code-engine.rkt"))

;; A Language with no codec of its own takes the keys of the engine Language its tab opens in (mode.rkt's
;; mode-keymaps), found as a tab's engine is.
(require (only-in "mode.rkt" set-mode-engine-resolver!)
         (only-in "buffer.rkt" claimed-engine-mode)
         (only-in "editor.rkt" tab-engine-for))
(set-mode-engine-resolver! (lambda (name) (let ([te (tab-engine-for name)]) (and te (car te))))
                           (lambda (name) (claimed-engine-mode #f name)))
