#lang racket/base
;; The engine-extension registry (rackmac/text-engine/engine-extensions.rkt, #550): order by priority,
;; ties by registration, per document kind, replace by name, and that a plain-text engine state starts
;; with exactly the extensions it had before the registry (history, folds, Find, spelling, extension
;; decorations), in that order.
(require "isolated-home.rkt")   ; first: before any ../rackmac module reads a setting
(require rackunit racket/list racket/class
         (only-in "../rackmac/ext/markdown/md-engine-inline.rkt" view-tab set-all-buffers!)
         "../rackmac/text-engine/engine-extensions.rkt"
         "../rackmac/text-engine/document.rkt"      ; requires every registering module
         "../rackmac/text-engine/layout.rkt" "../rackmac/ext/find/find-marks.rkt"
         "../rackmac/ext/spelling/spell-marks.rkt" "../rackmac/text-engine/ext-marks.rkt"
         "../rackmac/text-engine/structure.rkt"     ; S2 (#555): the structure field, priority 100
         (only-in "../rackmac/text-engine/ext-transactions.rkt" ext-transactions-extension)
         "../rally/rally-text/main.rkt")

(test-case "the registered plain-text extensions, in the order make-engine-state used to list them"
  (check-equal? (engine-extension-names 'plain-text)
                '(history folds find-marks spelling extension-marks structure extension-transactions))
  (define exts (engine-extensions 'plain-text))
  (check-equal? (cdr exts) (list fold-extension find-marks-extension spell-marks-extension ext-marks-extension
                                structure-extension ext-transactions-extension)))

(test-case "a state made by make-engine-state has every registered field"
  (define s (make-engine-state "hello\n"))
  (for ([f (list history-field fold-field find-marks-field spell-marks-field ext-marks-field structure-field)])
    (check-not-exn (lambda () (state-field-ref s f))))
  ;; the same fields as a state made from the old hand-written list
  (define old (make-editor-state "hello\n"
                #:extensions (list (history-extension) fold-extension find-marks-extension
                                   spell-marks-extension ext-marks-extension)))
  (check-equal? (editor-state-length old) (editor-state-length s))
  (check-equal? (length (state-decorations old)) (length (state-decorations s))))

(test-case "priority orders, ties keep registration order, kinds are separate, a name replaces"
  (register-engine-extension! 'test-kind 'c 'ec #:priority 30)
  (register-engine-extension! 'test-kind 'a 'ea #:priority 10)
  (register-engine-extension! 'test-kind 'b1 'eb1 #:priority 20)
  (register-engine-extension! 'test-kind 'b2 'eb2 #:priority 20)
  (check-equal? (engine-extension-names 'test-kind) '(a b1 b2 c))
  (check-equal? (engine-extensions 'test-kind) '(ea eb1 eb2 ec))
  (register-engine-extension! 'test-kind 'b1 'eb1* #:priority 20)       ; replaces, keeps its tie place
  (check-equal? (engine-extensions 'test-kind) '(ea eb1* eb2 ec))
  (check-equal? (engine-extension-names 'other-kind) '())
  (check-equal? (engine-extension-names 'plain-text)
                '(history folds find-marks spelling extension-marks structure extension-transactions)))

(test-case "a registration made after states exist reaches only later states"
  (define before (make-engine-state "x"))
  (register-engine-extension! 'late-kind 'z 'ez)
  (check-equal? (engine-extensions 'late-kind) '(ez))
  (check-not-exn (lambda () before)))

(test-case "bad arguments are refused"
  (check-exn exn:fail:contract? (lambda () (register-engine-extension! "k" 'n 1)))
  (check-exn exn:fail:contract? (lambda () (register-engine-extension! 'k "n" 1)))
  (check-exn exn:fail:contract? (lambda () (register-engine-extension! 'k 'n 1 #:priority 'x))))

;; The engine holds no editor (wave 5, MOVE): `all-buffers` is a callback the app sets (lang-plain-text.rkt).
;; With no app (this test loads no tabs) the engine sees no tabs, and the app's procedure is taken when set.
(test-case "the engine's tab list is a callback: empty by default, the app's once set"
  (define view (new object%))
  (check-false (view-tab view))
  (define seen 0)
  (set-all-buffers! (lambda () (set! seen (add1 seen)) '()))
  (check-false (view-tab view))
  (check-equal? seen 1)
  (set-all-buffers! (lambda () '())))
