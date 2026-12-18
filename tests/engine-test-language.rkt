#lang racket/base
;; A test Language whose tabs are the text engine's (the tabs the app makes are, G2): register-mode! makes
;; the Language, this makes new-buffer! give it an engine document and keeps a tab in it in the engine when
;; its Language changes between engine Languages. For tests that define a Language of their own.
(require (only-in "../rackmac/editor.rkt" register-tab-engine!)
         (only-in "../rackmac/lang-plain-text.rkt" engine-new-tab! register-engine-mode!))
(provide engine-test-language!)

(define (engine-test-language! name)
  (register-tab-engine! name name engine-new-tab!)
  (register-engine-mode! name))
