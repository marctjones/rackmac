#lang racket/base
;; What is computed from a document in the background (derived.rkt, rackmac #941), and what Stop leaves of a document in the window.
(require "isolated.rkt" "support.rkt" rackunit
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-text rope-length)
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-set decoration-set->list decoration-to hide-range sel-range-from sel-range-to selection-cursor selection-main selection-single)
         "../commands.rkt" "../derived.rkt" (only-in "../entries.rkt" derive-again!) "../files.rkt" "../workspace.rkt")

(start-shell!)
(define (computed-of view name) (hash-ref (document-record-derived (view-record (current-workspace) view)) name #f))

(test-case "what a part computes from a document follows the text, and goes with the part"
  (define p
    (load-approved!
     (part-folder 'measures '((needs (documents read))) '(require rackmac/shell rackmac/text) '(provide start)
                  '(define (start grants) (register! 'derived 'length (derived (lambda (v) (rope-length (document-text v))) 0))))))
  (define view (open-file! (put! "measured.txt" "abc")))
  (until "the first length" (lambda () (eqv? (computed-of view 'length) 3)))
  (type! view "de")
  (until "the next length" (lambda () (eqv? (computed-of view 'length) 5)))
  (end-part! p)
  (until "the length to go" (lambda () (not (computed-of view 'length))))
  (close-all!))

(test-case "what takes long waits until the person has stopped typing, but no more than half a second longer than it has to"
  (check-equal? (map pause-after '(0 10 100 200 900)) '(0 40 400 500 900)))

(test-case "a result that comes late is shown where its text is now, until the next one comes"
  (define-values (started go) (values (make-semaphore) (make-semaphore)))
  ;; hides the last three characters
  (define (last-three v)
    (semaphore-post started)
    (semaphore-wait go)
    (define end (rope-length (document-text v)))
    (decoration-set (list (hide-range (- end 3) end))))
  (define entry (register! 'derived 'last-three (derived last-three 0)))
  (define view (open-file! (put! "slow.txt" "abc")))
  (define (hidden)
    (define d (computed-of view 'last-three))
    (and d (for/list ([h (in-list (decoration-set->list d))]) (cons (decoration-from h) (decoration-to h)))))
  (until "the first to start" (lambda () (semaphore-try-wait? started)))
  (type! view "de")
  (semaphore-post go)
  (until "the first result" hidden)
  (check-equal? (hidden) '((2 . 5)) "past what was typed meanwhile")
  (type! view "f")
  (check-equal? (hidden) '((3 . 6)) "and it moves with what is typed after")
  (for ([_ 3]) (semaphore-post go))
  (unregister! entry)
  (close-all!))

;; Print would wait for it, and in a long text that was most of the wait (#1061).
(test-case "what only marks the screen is not worked out for paper"
  (define view (open-file! (put! "paper.txt" "abc")))
  (define asked '())
  (define ((noted name) _v) (set! asked (cons name asked)) name)
  (define entries (list (register! 'derived 'on-paper (derived (noted 'on-paper) 600000))
                        (register! 'derived 'on-screen (derived (noted 'on-screen) 600000 #:paper? #f))))
  (define record #f)
  (with-derived-for-paper! (view-record (current-workspace) view) (current-workspace) (lambda (its) (set! record its)))
  (until "the record" (lambda () record))
  (check-equal? asked '(on-paper))
  (check-equal? (hash-ref (document-record-derived record) 'on-paper) 'on-paper)
  (for-each unregister! entries)
  (close-all!))

(define-command (type-and-hang) #:title "Hang" #:help "Types, then never ends."
  (edit-document! ctx '((0 0 "half ")) #:label "Half")
  (let loop () (sleep 0.01) (loop)))
(test-case "after Stop the document is as it was, with nothing to save"
  (define view (open-file! (put! "stopped.txt" "whole")))
  (define running (run-command-evt 'type-and-hang (make-context (current-workspace) #:view view)))
  (until "it to type" (lambda () (equal? (text-in view) "half whole")))
  (until "it to count as a change" (lambda () (unsaved? view)))
  (stop!)
  (until "it to end" (lambda () (sync/timeout 0 running)))
  (turns)
  (check-equal? (text-in view) "whole")
  (check-false (unsaved? view))
  (close-all!))

(define (chosen view) (let ([r (selection-main (view-state-selection (view-of (current-workspace) view)))]) (list (sel-range-from r) (sel-range-to r))))
(define-command (replace-and-fail) #:title "Fail" #:help "Writes over what is chosen, moves the caret and fails."
  (edit-document! ctx '((0 5 "x")) #:label "Over")
  (edit-document! ctx '((0 0 "y")) #:label "Before")
  (arrange! (view-change (context-view ctx) (with-view (view-of (current-workspace) (context-view ctx)) #:selection (selection-cursor 1))))
  (error "on purpose"))
(test-case "after a command that fails, or is stopped, what was chosen is chosen again and what could be redone can be"
  (define view (open-file! (put! "failed.txt" "whole text")))
  (type! view "!" 10)
  (check-equal? (run! view 'undo) 'done)
  (update-view! view #:selection (selection-single 0 5))
  (check-exn #rx"on purpose" (lambda () (run! view 'replace-and-fail)))
  (check-equal? (list (text-in view) (chosen view)) '("whole text" (0 5)))
  (define running (run-command-evt 'type-and-hang (make-context (current-workspace) #:view view)))
  (until "it to type" (lambda () (equal? (text-in view) "half whole text")))
  (stop!)
  (until "it to end" (lambda () (sync/timeout 0 running)))
  (turns)
  (check-equal? (list (text-in view) (chosen view)) '("whole text" (0 5)))
  (check-equal? (run! view 'redo) 'done)
  (check-equal? (text-in view) "whole text!")
  (close-all!))
(test-case "a caret that the person moved while the command ran stays where they put it"
  (define view (open-file! (put! "moved.txt" "whole text")))
  (update-view! view #:selection (selection-single 0 5))
  (define running (run-command-evt 'type-and-hang (make-context (current-workspace) #:view view)))
  (until "it to type" (lambda () (equal? (text-in view) "half whole text")))
  (update-view! view #:selection (selection-cursor 15))
  (stop!)
  (until "it to end" (lambda () (sync/timeout 0 running)))
  (turns)
  (check-equal? (list (text-in view) (chosen view)) '("whole text" (10 10)))
  (close-all!))

(test-case "what is asked for again while it is being computed is computed again"
  (define-values (started go) (values (make-semaphore) (make-semaphore)))
  (define words 'old)
  (define entry (register! 'derived 'by-words (derived (lambda (_v) (define now words) (semaphore-post started) (semaphore-wait go) now) 0)))
  (define view (open-file! (put! "words.txt" "abc")))
  (until "the first to start" (lambda () (semaphore-try-wait? started)))
  (set! words 'new)
  (derive-again! 'by-words)
  (turns)
  (semaphore-post go)
  (until "the second to start" (lambda () (semaphore-try-wait? started)))
  (semaphore-post go)
  (until "the new one" (lambda () (eq? (computed-of view 'by-words) 'new)))
  (unregister! entry))
