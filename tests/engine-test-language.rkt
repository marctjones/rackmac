#lang racket/base
;; Helpers for tests that need an engine tab of a Language they define, and for cases the engine cannot
;; pass yet.
;;
;; engine-test-language!  makes a test-defined Language an engine Language: new-buffer! gives it an
;;   engine document, and a tab in it stays in the engine when its Language changes between engine
;;   Languages. A Language that is only a child of text-mode or markdown-mode gets a text% tab
;;   (editor.rkt's tab-engine-for gives an engine to a registered or claimed Language only).
;; new-engine-buffer!     new-buffer! that raises when the tab is not an engine tab, so a test Language
;;   that was never made an engine Language cannot silently run on a text%.
;; gap-test-case          a case that cannot pass until the engine has the behaviour: it is compiled but
;;   not run, and says so when the file runs, naming the gap. When the gap closes, change it to test-case.
(require (only-in "../rackmac/editor.rkt" register-tab-engine! new-buffer! kill-buffer!)
         (only-in "../rackmac/lang-plain-text.rkt" engine-new-tab! register-engine-language!)
         (only-in "../rackmac/buffer-api.rkt" text-engine-buffer?)
         rackunit (for-syntax racket/base))
(provide engine-test-language! new-engine-buffer! gap-test-case)

(define (engine-test-language! name)
  (register-tab-engine! name name engine-new-tab!)
  (register-engine-language! name))

(define new-engine-buffer!
  (make-keyword-procedure
   (lambda (kws kw-args . args)
     (define b (keyword-apply new-buffer! kws kw-args args))
     (unless (text-engine-buffer? b)
       (kill-buffer! b)
       (error 'new-engine-buffer! "the tab is not an engine tab: its Language needs engine-test-language!"))
     b)))

(define-syntax-rule (gap-test-case name gap body ...)
  (begin
    (printf "SKIPPED gap case ~s: ~a\n" name gap)
    (when #f (test-case name body ...))))

;; A helper, not a test: `raco test` and tools/sweep.rkt run this empty submodule instead of the module, so
;; the helper is not instantiated on its own (without tests/isolated-home.rkt, under RACKMAC_TEST).
(module test racket/base)
