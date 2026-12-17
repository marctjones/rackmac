#lang racket/base
;; Transaction filters, listeners and state fields in rackmac/api (docs/TEXT-ENGINE-DESIGN.md §4.4 and
;; §7; #547, Wave D's D1). The example extension docs/examples/protected-passages.rkt is loaded as
;; Rackmac loads any extension, and checked on tabs in the text engine (the `text-engine-plain-text`
;; setting on) and on tabs in text% (off), where none of it runs and Rackmac says so.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/runtime-path racket/string
         (except-in "../rackmac/api.rkt" setting-set!) (only-in "../rackmac/settings.rkt" setting-set!)
         (only-in "../rackmac/eval.rkt" load-extension! eval-namespace)
         (only-in "../rackmac/owner.rkt" unload-extension! make-extension current-extension)
         "../rackmac/commands.rkt"
         "../rackmac/lang-plain-text.rkt"
         (only-in "../rackmac/frame.rkt" make-main-frame)
         "../rackmac/text-engine/document.rkt"
         (prefix-in x: "../rackmac/text-engine/ext-transactions.rkt")
         (only-in "../rackmac/text-engine/engine-extensions.rkt" engine-extension-names)
         "ui-harness.rkt")

(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))
(define-runtime-path example "../docs/examples/protected-passages.rkt")

(define f (make-main-frame))                ; hidden: show is never called
(define dir (make-temporary-file "ext-tr-~a" 'directory))
(define counter 0)
(define (engine-on! on?) (setting-set! 'text-engine-plain-text on? #:save? #f))
(define (tab s engine)
  (set! counter (add1 counter))
  (define p (build-path dir (format "tr-~a.txt" counter)))
  (call-with-output-file p (lambda (o) (write-string s o)) #:exists 'truncate)
  (engine-on! (eq? engine 'engine))
  (define b (open-file! p))
  (set-current-buffer! b)
  (engine-on! #f)
  (check-equal? (text-engine-buffer? b) (eq? engine 'engine) "the tab is in the engine asked for")
  b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (doc b) (buffer-document b))
(define (undo! b) (send (doc b) undo))
(define (type! b pos str) (replace-range! pos pos str b))
(define (close! b) (send (doc b) set-modified #f) (kill-buffer! b))

;; Every report, newest first, as (list kind who item text).
(define reports '())
(define app-reporter (x:extension-reporter))
(x:set-extension-reporter! (lambda (kind who item text) (set! reports (cons (list kind who item text) reports))))
(define (reports-of kind) (filter (lambda (r) (eq? (first r) kind)) reports))
(define (fresh!) (set! reports '()) (x:reset-report-throttle!))

;; A tab opened before the extension loads: what it registers applies to it too.
(define early (tab "Early tab text." 'engine))

(define ext (load-extension! example))
(define (example-ref name) (parameterize ([current-namespace (eval-namespace)]) (dynamic-require example name)))
(define edit-log (example-ref 'edit-log))
(define clear-edit-log! (example-ref 'clear-edit-log!))
(define (example-protected-field) (example-ref 'protected))

(test-case "the example loads as extensions do, and registers a filter, a listener and a field"
  (check-not-false ext)
  (check-not-false (memq 'example-protected-passages (x:ext-filter-names)))
  (check-not-false (memq 'example-edit-log (x:ext-listener-names)))
  (check-not-false (memq 'protected (x:ext-field-names)))
  (check-not-false (memq 'extension-transactions (engine-extension-names 'plain-text))))

(define (protect! b s e)
  (set-current-buffer! b)
  (set-buffer-selection! s e b)
  (run-command 'example-protect-selection))

;; ---- on engine tabs ---------------------------------------------------------------------------

(test-case "an edit inside a protected passage is refused, with the reason; one at its edge is not"
  (fresh!)
  (define b (tab "Keep these words safe." 'engine))
  (protect! b 5 16)                                   ; "these words"
  (check-equal? (buffer-decorations 'example-protected b) '((5 . 16)) "the passage is washed")
  (check-false (send b is-modified?) "protecting is not an edit")
  (check-false (type! b 8 "X") "typing inside is refused")
  (check-false (replace-range! 0 7 "" b) "a deletion reaching into it is refused")
  (check-equal? (text b) "Keep these words safe.")
  (check-equal? (map fourth (reports-of 'refused))
                (make-list 2 "That passage is protected. Use Remove Protection to edit it.")
                "the reason goes to the status bar")
  (check-true (type! b 5 "all ") "typing at its start is outside it")
  (check-true (type! b 20 "!") "and at its end")
  (check-equal? (text b) "Keep all these words! safe.")
  (check-equal? (buffer-field-value (example-protected-field) b) '((9 . 20)) "the passage followed the text")
  (check-false (type! b 12 "Y"))
  (run-command 'example-remove-protection)
  (check-true (type! b 12 "Y") "after Remove Protection it can be edited")
  (close! b))


(test-case "the filter applies to a tab opened before the extension loaded, and to the view's own typing"
  (protect! early 0 5)
  (check-false (type! early 2 "x"))
  (send (doc early) insert "typed" 3 3)              ; as a key does: the document's own insert
  (check-equal? (text early) "Early tab text.")
  (send (doc early) insert "!" 15 15)
  (check-equal? (text early) "Early tab text.!"))

(test-case "the listener logs every committed edit, refused ones not, Undo and Redo too"
  (fresh!)
  (clear-edit-log!)
  (define b (tab "abc def" 'engine))
  (type! b 3 "X")
  (replace-range! 0 1 "" b)
  (protect! b 0 3)
  (check-false (type! b 1 "no"))
  (undo! b)                                           ; Undo is not filtered: the history stays whole
  (check-equal? (text b) "abcX def")
  (check-equal? (map (lambda (e) (list (first e) (second e))) (edit-log))
                '((input ((3 3 "X"))) (input ((0 1 ""))) (undo ((0 0 "a")))))
  (check-equal? (third (last (edit-log))) 8 "with the new length")
  (close! b))

(test-case "an edit group is filtered as one edit at its end"
  (define b (tab "one two three" 'engine))
  (protect! b 4 7)
  (call-with-edit-group (lambda () (type! b 0 ">") (type! b 6 "!")) b)
  (check-equal? (text b) "one two three" "the whole group is refused")
  (call-with-edit-group (lambda () (type! b 0 ">") (type! b 14 "<")) b)
  (check-equal? (text b) ">one two three<")
  (close! b))

(test-case "a state field reads its init on a state made before it, and set-buffer-field-value! is not an edit"
  (define b (tab "x" 'engine))
  (define st (buffer-field-value (example-protected-field) b))
  (check-equal? st '())
  (set-buffer-field-value! (example-protected-field) '((0 . 1)) b)
  (check-equal? (buffer-field-value (example-protected-field) b) '((0 . 1)))
  (check-false (send b is-modified?))
  (check-false (send (doc b) can-undo?))
  ;; inside an edit group it is set with the group (#558; tests/edit-group-refusal-test.rkt has more)
  (call-with-edit-group (lambda () (set-buffer-field-value! (example-protected-field) '() b)) b)
  (check-equal? (buffer-field-value (example-protected-field) b) '())
  (check-false (send b is-modified?))
  (check-exn exn:fail:contract? (lambda () (register-state-field! "not a symbol" #:init 0 #:update (lambda (v tr s) v))))
  (check-exn exn:fail:contract? (lambda () (add-transaction-filter! 'f (lambda (s) #t))) "a filter takes a state and a transaction")
  (close! b))

;; ---- what goes wrong is reported and skipped ---------------------------------------------------

(test-case "a filter that raises is reported and skipped: the keystroke still applies"
  (fresh!)
  (add-transaction-filter! 'test-raising (lambda (s tr) (error 'oops "the filter broke")))
  (define b (tab "abc" 'engine))
  (check-true (type! b 3 "d"))
  (send (doc b) insert "e" 4 4)
  (check-equal? (text b) "abcde" "neither keystroke is lost")
  (define errs (reports-of 'error))
  (check-equal? (length errs) 1 "reported once, not on every keystroke")
  (check-equal? (third (first errs)) 'test-raising)
  (check-true (string-contains? (fourth (first errs)) "the filter broke"))
  (remove-transaction-filter! 'test-raising)
  (close! b))

(test-case "a slow filter is measured and named by its extension"
  (fresh!)
  (define slow-ext (make-extension "Slow Filters"))
  (parameterize ([current-extension slow-ext])
    (add-transaction-filter! 'test-slow (lambda (s tr) (for/sum ([i 300000]) i) #t)))
  (define old-budget (x:transaction-budget-ms))
  (x:set-transaction-budget-ms! 0.0)                  ; any time at all is over: no sleep, no flakiness
  (define b (tab "abc" 'engine))
  (check-true (type! b 0 "z"))
  (x:set-transaction-budget-ms! old-budget)
  (define slow (reports-of 'slow))
  (check-false (null? slow) "over the budget is reported")
  (check-true (for/or ([r slow]) (and (equal? (second r) "Slow Filters") (string-contains? (fourth r) "Slow Filters")))
              "the message names the extension")
  (unload-extension! slow-ext)
  (check-false (memq 'test-slow (x:ext-filter-names)) "unloading removes it")
  (close! b))

(test-case "a listener or a field update that raises is reported; the commit stands and the field keeps its value"
  (fresh!)
  (define broken (make-extension "Broken"))
  (define fld
    (parameterize ([current-extension broken])
      (add-transaction-listener! 'test-raising-listener (lambda (o n tr) (error "listener broke")))
      (register-state-field! 'test-raising-field #:init 7 #:update (lambda (v tr s) (if (pair? (transaction-ranges tr)) (error "field broke") v)))))
  (define b (tab "abc" 'engine))
  (check-true (type! b 0 "1"))
  (check-equal? (text b) "1abc")
  (check-equal? (buffer-field-value fld b) 7)
  (check-equal? (sort (map third (reports-of 'error)) symbol<?) '(test-raising-field test-raising-listener))
  (unload-extension! broken)
  (check-false (memq 'test-raising-field (x:ext-field-names)))
  (close! b))

;; ---- text% tabs (the setting off) ---------------------------------------------------------------

(test-case "on a text% tab nothing runs, Rackmac says so once, and the per-tab calls raise clearly"
  (fresh!)
  (clear-edit-log!)
  (define b (tab "plain text here" 'text%))
  (set-current-buffer! b)
  (check-false (command-enabled? (find-command 'example-protect-selection)) "the example's commands are not offered")
  (check-exn #rx"text-engine-plain-text" (lambda () (buffer-field-value (example-protected-field) b)))
  (check-exn #rx"Racket's text%" (lambda () (set-buffer-field-value! (example-protected-field) '() b)))
  (check-true (type! b 0 "A"))
  (check-true (type! b 0 "B"))
  (check-equal? (text b) "BAplain text here")
  (check-equal? (edit-log) '() "no listener ran")
  (define told (reports-of 'unsupported))
  (check-equal? (length told) 1 "said once for the tab")
  (check-true (string-contains? (fourth (first told)) "example-protected-passages"))
  (close! b))

;; ---- unloading (last) ----------------------------------------------------------------------------

(test-case "unloading the extension removes its filter, listener and field from every open tab"
  (define b (tab "guarded words" 'engine))
  (protect! b 0 7)
  (check-false (type! b 2 "x"))
  (define fld (example-protected-field))
  (clear-edit-log!)
  (unload-extension! ext)
  (check-false (memq 'example-protected-passages (x:ext-filter-names)))
  (check-false (memq 'example-edit-log (x:ext-listener-names)))
  (check-false (memq 'protected (x:ext-field-names)))
  (check-true (type! b 2 "x") "the passage can be edited")
  (check-equal? (text b) "guxarded words")
  (check-equal? (edit-log) '() "the listener is gone")
  (check-exn #rx"no longer registered" (lambda () (buffer-field-value fld b)))
  (check-equal? (buffer-decorations 'example-protected b) '() "its decoration set is cleared")
  (check-true (type! early 1 "x") "and from the tab opened before it loaded")
  (close! b)
  (close! early)
  (x:set-extension-reporter! app-reporter))
