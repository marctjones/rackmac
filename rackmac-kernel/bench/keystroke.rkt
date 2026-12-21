#lang racket/base
;; The kernel's share of a keystroke (docs/KERNEL.md §10.2): from the invocation being queued to the listeners being done,
;; for one character typed in a 100 KB note, while a slow derived value is computed in the background (#886).
;;
;;   racket rackmac-kernel/bench/keystroke.rkt            prints the percentiles
;;   racket rackmac-kernel/bench/keystroke.rkt --gate     and fails when the 99th is over the budget
(require racket/cmdline racket/list "../main.rkt" (only-in "../../rally/rally-text/main.rkt" selection-cursor selection-main sel-range-head))

(define budget-ms 1.0)
(define gate? #f)
(define keys 3000)
(command-line #:once-each [("--gate") "Fail when the 99th percentile is over the budget" (set! gate? #t)]
              [("--keys") n "How many characters to type" (set! keys (string->number n))])

(define-command (type-character [character string-type])
  #:title "Type" #:help "Types a character at the caret." #:applies (lambda (ctx) (text-value? (context-value ctx)))
  (define at (sel-range-head (selection-main (view-state-selection (hash-ref (workspace-views (context-workspace ctx)) (context-view ctx))))))
  (make-transaction (context-document ctx) (text-change (list (list at at character)))
                    #:base (document-record-version (context-record ctx)) #:label "Typing"))
(define-derived word-count
  #:compute (lambda (v) (length (regexp-match* #px"\\w+" (text-value-string v)))) #:debounce 5)
(define heard (make-semaphore))
(register! 'commit-listener 'heard (lambda (c) (semaphore-post heard)) #:scope (in-kind 'text))

(define line "The quick brown fox jumps over the lazy dog, and then it types another line of the note.\n")
(define note (make-text-value (apply string-append (for/list ([_ (in-range (quotient (* 100 1024) (string-length line)))]) line))))
(define (change-workspace! c) (void (task-commit! (make-transaction 'workspace c #:base (workspace-version (current-workspace))))))
(define ref (workspace-next-docref (current-workspace)))
(change-workspace! (open-change 'text note #f))
(change-workspace! (view-change 'main (make-view-state ref #:selection (selection-cursor 50000))))
(start-kernel!)

(define (type-one c)
  (define ctx (make-context (current-workspace) #:view 'main #:source 'key))
  (define start (current-inexact-monotonic-milliseconds))
  (run-command 'type-character ctx #:arguments (list c))
  (- (current-inexact-monotonic-milliseconds) start))

(for ([_ 300]) (type-one "w"))
(define times (sort (for/list ([i (in-range keys)]) (when (zero? (modulo i 50)) (sleep 0.01)) (type-one (string (string-ref line (modulo i 80))))) <))
(define (percentile p) (list-ref times (min (sub1 keys) (inexact->exact (floor (* p keys))))))
(define (show ms) (/ (round (* ms 1000)) 1000.0))
(printf "kernel keystroke, ~a KB note, ~a keys: median ~a ms, 95th ~a ms, 99th ~a ms, worst ~a ms\n"
        (quotient (text-value-length note) 1024) keys (show (percentile 0.5)) (show (percentile 0.95)) (show (percentile 0.99)) (show (last times)))
(when (and gate? (> (percentile 0.99) budget-ms))
  (eprintf "over the budget of ~a ms at the 99th percentile\n" budget-ms)
  (exit 1))
