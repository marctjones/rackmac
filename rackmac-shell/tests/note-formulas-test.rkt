#lang racket/base
;; Formulas under a note's tables, kept up to date while it is edited (rackmac-parts/markdown/formulas.rkt).
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/string
         (only-in "../../rally/rally/editor.rkt" selection-cursor)
         "../../rackmac-kernel/main.rkt" (only-in "../commands.rkt" only-to-read!) "../files.rkt" "../menus.rkt" "../window.rkt" "../workspace.rkt")

(define (note a b) (string-append "| K | V | W |\n|---|---|---|\n| a | " a " | " b " |\n\n```formula\nW = V * 2\n```\n"))
(start-shell!)
(void (open-shell!))
(define (replace! view old new)
  (define at (caar (regexp-match-positions (regexp-quote old) (text-in view))))
  (check-equal? (run! view 'edit-text (list (list at (+ at (string-length old)) new))) 'done))
(define (shows view text) (until text (lambda () (turns) (equal? (text-in view) text))))

(test-case "opening changes nothing; a change is followed, and Undo takes back what the person did"
  (define file (put! "Fees.md" (note "4" "1")))
  (define view (open-file! file))
  (sleep 0.9) (turns)
  (check-equal? (text-in view) (note "4" "1"))
  (replace! view "| 4 |" "| 5 |")
  (shows view (note "5" "10"))
  (check-equal? (run! view 'undo) 'done)
  (shows view (note "4" "8"))
  (check-equal? (run! view 'redo) 'done)
  (shows view (note "5" "10"))
  (check-equal? (file->string file) (note "4" "1"))
  (close-all!))

(test-case "Work Out Formulas is a step of its own"
  (define view (open-file! (put! "Now.md" (note "4" "1"))))
  (turns)
  (check-equal? (run! view 'work-out-formulas) 'done)
  (check-equal? (text-in view) (note "4" "8"))
  (close-all!))

(test-case "Insert Formula and Add Total Row"
  (define view (open-file! (put! "New.md" "| K | V |\n|---|---|\n| a | 4 |\n| b | 5 |\n")))
  (turns)
  (update-view! view #:selection (selection-cursor 3)) (turns)
  (check-equal? (run! view 'table-total) 'done)
  (shows view "| K | V |\n|---|---|\n| a | 4 |\n| b | 5 |\n| Total | 9 |\n\n```formula\nTotal row = sum\n```\n\n")
  (check-equal? (run! view 'insert-formula "V[a] = V[b] + 1") 'done)
  (shows view "| K | V |\n|---|---|\n| a | 6 |\n| b | 5 |\n| Total | 11 |\n\n```formula\nTotal row = sum\nV[a] = V[b] + 1\n```\n\n")
  (close-all!))

(test-case "a function that is registered by name"
  (define e (register! 'formula-function 'thrice (lambda (x) (* 3 x))))
  (define view (open-file! (put! "Own.md" (string-replace (note "4" "1") "V * 2" "thrice(V)"))))
  (turns)
  (replace! view "| 4 |" "| 5 |")
  (shows view (string-replace (note "5" "15") "V * 2" "thrice(V)"))
  (unregister! e)
  (close-all!))

(test-case "a formula that cannot be worked out is said, and a note that is only to be read has no such command"
  (define view (open-file! (put! "Wrong.md" (string-replace (note "4" "1") "V * 2" "Z * 2"))))
  (turns)
  (define before (text-in view))
  (check-exn #rx"Z \\* 2" (lambda () (run! view 'work-out-formulas)))
  (check-equal? (text-in view) before)
  (define (applies? name)
    (define ctx (make-context (current-workspace) #:view view))
    ((commands-apply ctx) (entry-value (resolve 'command name (context-scope ctx)))))
  (check-true (applies? 'insert-formula))
  (only-to-read! (document-record-ref (view-record (current-workspace) view)) '("A test says so." #t))
  (check-false (applies? 'insert-formula))
  (close-all!))

(test-case "more notes than a part has threads, changed at once, are all followed"
  (define views (for/list ([i 6]) (open-file! (put! (format "Many ~a.md" i) (note "4" "1")))))
  (turns)
  (for ([v (in-list views)]) (replace! v "| 4 |" "| 5 |"))
  (for ([v (in-list views)]) (shows v (note "5" "10")))
  (close-all!))
