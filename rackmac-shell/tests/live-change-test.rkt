#lang racket/base
;; Changing a part of one's own while it goes on, going round a function of one of Rackmac's own parts, and writing a part in a few lines.
(require "isolated.rkt" "support.rkt" rackunit net/base64 racket/file racket/list racket/string
         (only-in "../../rally/rally/editor.rkt" selection-cursor selection-single)
         (only-in "../../rally/rally/test.rkt" click! find find-all)
         "../../rackmac-kernel/main.rkt" "../approvals.rkt" "../commands.rkt" "../files.rkt" "../live-change.rkt" "../own-command.rkt" "../parts.rkt" "../parts-window.rkt" "../shown-source.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(turns)
(define (press-button window name) (click! (find window #:role 'button #:name name)) (turns))
(define (says? window words) (pair? (find-all window #:name words)))
(define (used id) (sort (for/list ([o (in-list (loaded-owners))] #:when (eq? (owner-id o) id)) (owner-from o)) symbol<?))
(define (own-folder id) (build-path (parts-folder) (symbol->string id)))
(define (part! id manifest . lines)
  (make-directory* (own-folder id))
  (display-lines-to-file (list manifest) (build-path (own-folder id) "part.rktd") #:exists 'truncate)
  (display-lines-to-file (cons "#lang rackmac/part" lines) (build-path (own-folder id) "main.rkt") #:exists 'truncate)
  (open-file! (build-path (own-folder id) "main.rkt")))
(define (load-it! view id #:asks? [asks? #t])
  (define (on-again?) (let ([o (findf (lambda (o) (eq? (owner-id o) id)) (loaded-owners))]) (and o (not (eq? o before)))))
  (define before (findf (lambda (o) (eq? (owner-id o) id)) (loaded-owners)))
  (check-equal? (run! view 'load-this-part) 'done)
  (until "it to be on, or a question" (lambda () (or (asking-window) (on-again?))))
  (check-equal? (and (asking-window) #t) asks? "only what was not made here is asked about")
  (when asks? (press-button (asking-window) "Allow and Turn On"))
  (until "it to be on" on-again?))
(define (edit! view old new)
  (define at (caar (regexp-match-positions (regexp-quote old) (text-in view))))
  (check-equal? (run! view 'edit-text (list (list at (+ at (string-length old)) new))) 'done)
  (update-view! view #:selection (selection-cursor (add1 at))))
(define note (open-file! (put! "letter.txt" "dear jo")))
(define (after command) (update-view! note #:selection (selection-single 5 7)) (check-equal? (run! note command) 'done) (begin0 (text-in note) (run! note 'undo)))
(define (run-definition! view)
  (define before (length (messages)))
  (check-equal? (run! view 'run-this-definition) 'done)
  (until "it to be used" (lambda () (or (pair? asked) (regexp-match? #rx"is used as it is now|Done[.]" (string-join (messages)))))))

(test-case "a command of six lines is made, loaded, changed while it goes on, and taken back"
  (check-equal? (run! #f 'new-command "Shout") 'done)
  (until "its program" (lambda () (= 2 (length (open-views)))))
  (define program (last (open-views)))
  (check-exn #rx"not on" (lambda () (update-view! program #:selection (selection-cursor (string-length (text-in program)))) (update-view! program #:selection (selection-cursor (- (string-length (text-in program)) 3))) (run! program 'run-this-definition)))
  (load-it! program 'shout #:asks? #f)
  (check-equal? (after 'shout) "dear JO")
  (edit! program "(string-upcase (selected-text ctx))" "(string-append (selected-text ctx) \"!\")")
  (run-definition! program)
  (until "the new one" (lambda () (pair? (changes-in-place 'shout))))
  (check-equal? (after 'shout) "dear jo!")
  (check-equal? (map live-change-name (changes-in-place 'shout)) '(shout))
  (define window (open-parts-window!))
  (turns)
  (check-true (says? window #rx"^shout, in main.rkt"))
  (press-button window "Take Back: shout")
  (check-equal? (after 'shout) "dear JO")
  (check-equal? (changes-in-place 'shout) '())
  (check-false (says? window #rx"^shout, in main.rkt")))

(test-case "a mistake is told with its line, and the part goes on as it was"
  (define program (findf (lambda (v) (equal? (path-shown v) (build-path (own-folder 'shout) "main.rkt"))) (open-views)))
  (edit! program "(string-append" "(string-appendd")
  (answering "OK"
    (check-equal? (run! program 'run-this-definition) 'done)
    (until "the question" (lambda () (pair? asked))))
  (check-regexp-match #rx"did not work" (first asked))
  (check-equal? (after 'shout) "dear JO"))

(test-case "a part goes round a function of one of Rackmac's own, asks for that by itself, and all is as before once it is off"
  (define program
    (part! 'loud "(part 1 ; mine\n (id loud))"
           "(wrap-function! 'text \"main.rkt\" 'replace"
           "  (lambda (next d from to new note) (next d from to (string-upcase new) note)))"
           "(wrap-command! 'paste-text (lambda (next ctx d from to new) (next ctx d from to (string-append new \"?\"))))"))
  (define (pasted)
    (define d (call-service 'documents 'hand (document-record-ref (view-record (current-workspace) note)) '(read commit-one)))
    (check-equal? (run! note 'paste-text d 0 0 "x") 'done)
    (begin0 (text-in note) (run! note 'undo)))
  (check-equal? (pasted) "xdear jo")
  (load-it! program 'loud)
  (check-equal? (file->string (build-path (own-folder 'loud) "part.rktd"))
                "(part 1 ; mine\n (id loud)\n (needs (wrap (command paste-text))\n        (wrap (function \"text/main.rkt/replace\"))))\n")
  (check-equal? (used 'text) '(shipped))
  (check-equal? (pasted) "X?dear jo")
  (withdraw! 'loud)
  (check-equal? (pasted) "xdear jo"))

(test-case "a part goes round a function that makes elements, and each one's procedures run as that part"
  (define program
    (part! 'above "(part 1 (id above))"
           "(require rackmac/elements)"
           "(define pressed (signal 0))"
           "(wrap-function! 'panels \"main.rkt\" 'rows-of"
           "  (lambda (next request)"
           "    (column (button \"Above\" #:action (lambda () (signal-update! pressed add1)))"
           "            (text (signal-map (lambda (n) (format \"pressed ~a\" n)) pressed))"
           "            (next request))))"))
  (load-it! program 'above)
  (check-equal? (run! #f 'show-panel 'outline) 'done)
  (turns)
  (check-true (says? shell "pressed 0"))
  (press-button shell "Above")
  (check-true (says? shell "pressed 1"))
  (check-equal? (for/list ([r (in-list (recent-reports 50))] #:when (and (memq (report-level r) '(error slow)) (memq (owner-id (report-owner r)) '(above panels)))) (report-message r)) '())
  (withdraw! 'above)
  (turns)
  (check-false (says? shell "pressed 1")))

(test-case "only the person has a definition run"
  (define program (first (filter (lambda (v) (equal? (path-shown v) (build-path (own-folder 'shout) "main.rkt"))) (open-views))))
  (check-exn #rx"Only you" (lambda () (run! program 'run-this-definition #:source 'script))))

(test-case "the words for a text follow what the command did before, and a wrong place in a program says what is expected"
  (define program
    (part! 'words "(part 1 (id words))"
           "(define-command (framed ctx)"
           "  (insert-text! ctx \"]\") (insert-text! ctx \".\") (replace-text! ctx 0 0 \"[\")"
           "  (replace-selection! ctx (string-append \"<\" (selected-text ctx) \">\")))"
           "(define-command (many-times ctx [n number-type #:prompt \"How often\"]) #:key \"Mod+Alt+Shift+9\" #:applies in-text?"
           "  (for ([_ (in-range n)]) (insert-text! ctx \"-\")))"
           "(define-command (twice ctx) (run-named-command 'many-times ctx 1) (insert-text! ctx \"|\") (run-named-command 'many-times ctx 1))"))
  (load-it! program 'words)
  (check-equal? (after 'framed) "[dear <jo].>")
  (update-view! note #:selection (selection-single 4 4))
  (check-equal? (run! note 'many-times 3) 'done)
  (check-equal? (text-in note) "dear--- jo")
  (check-equal? (run! note 'twice) 'done)
  (check-equal? (text-in note) "dear----|- jo")
  (check-equal? (command-title (entry-value (registry-lookup 'command 'many-times))) "Many Times")
  (define dot (bytes->list (base64-decode #"iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==")))
  (define picture (open-file! (put! "dot.png" (list->bytes dot))))
  (check-exn #rx"is for text" (lambda () (run! picture 'framed))))
