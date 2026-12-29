#lang racket/base
;; The assistant (rackmac #969, docs/ASSISTANT.md), with a stand-in for the model that says what each test has it say: no network, and no key but in a store in memory.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/path racket/string
         (only-in "../../rally/rally/main.rkt" dock-panes window-close! window-root)
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-kind decoration-set->list decoration-to sel-range-from sel-range-to selection-main)
         (only-in "../../rally/rally/test.rkt" click! current-choice-answer find find-all root-text-input! window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../../rackmac-llm/main.rkt" "../approvals.rkt" "../assistant.rkt" "../assistant-access.rkt" "../assistant-model.rkt" "../assistant-review.rkt" "../assistant-sent.rkt" (only-in "../../rackmac-kernel/part/text.rkt" text-change) "../assistant-tools.rkt"
         "../files.rkt" "../parts.rkt" "../settings.rkt" "../window.rkt" "../workspace.rkt")

(define between void)         ; what happens after each call has come
(define heard '())            ; what the model was asked: (list turns tools), the newest first
(define script '())           ; what it says, in order: a reply, or a procedure that makes one
(ask-with! (lambda (_m turns #:system system #:tools tools #:on-text on-text #:on-call on-call)
             (set! heard (cons (list turns (map tool-description-name tools) (hasheq 'system system)) heard))
             (define next (if (null? script) (says "Done.") (first script)))
             (unless (null? script) (set! script (rest script)))
             (define r (if (procedure? next) (next) next))
             (on-text (reply-text r))
             (for ([c (in-list (reply-calls r))]) (on-call c) (between))      ; as a stream gives them
             r))
(define (says words) (reply words '() 'end (hasheq)))
(define (calls name . fields) (reply "" (list (tool-call "c1" name (apply hasheq fields))) 'tools (hasheq)))
(define (given-back) (first (results-all (last (first (first heard))))))      ; what the tool gave, as the model saw it

(start-shell!)
(for ([m (in-list (recent-reports 5))]) (displayln (report-message m)))
(set-setting! 'assistant.service 'openai)
(set-setting! 'assistant.model "a-model")
(set-setting! 'assistant.ask-first #t)
(define shell (open-shell!))
(define (level) (hash-ref (assistant-now) 'level))
(define (lines) (hash-ref (assistant-now) 'lines))
(define (settle!) (until "the answer" (lambda () (not (hash-ref (assistant-now) 'busy?)))))
(define (ask! words . then) (set! script then) (send! words) (settle!))
(define (new! [command 'assistant-new]) (run! (active-view (current-workspace)) command) (turns))
;; Presses a button of the window that asks, once it is there.
(define (answer-review! name)
  (define w (until "the question" review-window))
  (window-run-frame! w)
  (check-true (pair? (find-all w #:name "What it would change")))
  (click! (find w #:role 'button #:name name))
  (turns))
(define (ask-and-answer! words button . then)
  (set! script then)
  (send! words)
  (answer-review! button)
  (settle!))

(define note (open-file! (put! "plan.md" "# Plan\n\nBuy milk.\nCall Ann.\n")))
(define number (view-state-ref (view-of (current-workspace) note)))

(test-case "a conversation begins with content alone, and with the document in front"
  (check-equal? (level) 'content)
  (check-equal? (hash-ref (assistant-now) 'documents) '("plan.md"))
  (ask! "What is in it?" (calls "read_document" 'document number) (says "Milk and a call."))
  (check-equal? (second (first heard)) '("read_document" "change_document" "change_cells"))
  (check-true (string-contains? (tool-result-text (given-back)) "Buy milk."))
  (check-equal? (lines) '((person . "What is in it?") (assistant . "Milk and a call."))))

(test-case "a change is shown first; no leaves the text, yes is one step of Undo"
  (define before (text-in note))
  (define change (calls "change_document" 'document number 'changes (list (hasheq 'old_text "milk" 'new_text "bread") (hasheq 'old_text "Ann" 'new_text "Bob")) 'why "You said so."))
  (ask-and-answer! "Change it" "Don\u2019t Allow" change)
  (check-regexp-match #rx"did not allow" (tool-result-text (given-back)))
  (check-equal? (text-in note) before)
  (ask-and-answer! "Change it after all" "Make the Change" change)
  (check-equal? (text-in note) "# Plan\n\nBuy bread.\nCall Bob.\n")
  (run! note 'undo) (turns)
  (check-equal? (text-in note) before))

(test-case "what was typed meanwhile stays, and a change that no longer fits is refused"
  (define change (calls "change_document" 'document number 'changes (list (hasheq 'old_text "Buy milk." 'new_text "Buy tea.")) 'why ""))
  (set! script (list change))
  (send! "Tea") (until "the question" review-window)
  (type! note "New line\n")
  (answer-review! "Make the Change") (settle!)
  (check-equal? (text-in note) "New line\n# Plan\n\nBuy tea.\nCall Ann.\n")
  (set! script (list (calls "change_document" 'document number 'changes (list (hasheq 'old_text "Buy tea." 'new_text "Buy rum.")) 'why "")))
  (send! "Rum") (until "the question" review-window)
  (run! note 'undo) (turns)
  (answer-review! "Make the Change") (settle!)
  (check-true (tool-result-error? (given-back)))
  (check-false (string-contains? (text-in note) "rum")))

(test-case "it reads and changes only what the person gave it"
  (define other (open-file! (put! "secret.md" "the secret")))
  (define its-number (view-state-ref (view-of (current-workspace) other)))
  (ask! "Read the other" (calls "read_document" 'document its-number))
  (check-true (tool-result-error? (given-back)))
  (check-false (string-contains? (tool-result-text (given-back)) "the secret"))
  (run! other 'assistant-add-document)
  (ask! "Now" (calls "read_document" 'document its-number))
  (check-true (string-contains? (tool-result-text (given-back)) "the secret"))
  (run! other 'assistant-remove-documents)
  (ask! "And now" (calls "read_document" 'document its-number))
  (check-true (tool-result-error? (given-back))))

(test-case "a tool of another level does not run, whatever the model writes"
  (for ([name (in-list '("propose_part" "read_part" "search_rackmac" "change_setting" "run_command" "list_parts"))])
    (ask! "Do it" (calls name 'part "x" 'files (list (hasheq 'name "main.rkt" 'text "")) 'why "" 'words "save" 'setting "editor.wrap" 'value #f 'command "undo"))
    (check-regexp-match #rx"no such tool" (tool-result-text (given-back)) name))
  (check-false (review-window))
  (new! 'assistant-read-only)
  (check-equal? (level) 'read)
  (ask! "Change it" (calls "change_document" 'document number 'changes (list (hasheq 'old_text "Plan" 'new_text "X")) 'why ""))
  (check-equal? (second (first heard)) '("read_document"))
  (check-regexp-match #rx"no such tool" (tool-result-text (given-back))))

(test-case "only the person's yes opens the programming, in a conversation that knows nothing of the one before"
  (answering "Cancel" (new! 'assistant-programming))
  (check-equal? (level) 'read)
  (answering "Begin" (new! 'assistant-programming))
  (until "the level" (lambda () (eq? (level) 'programming)))
  (check-equal? (lines) '())
  (check-equal? (hash-ref (assistant-now) 'documents) '())
  (ask! "What is there?" (calls "search_rackmac" 'words "undo"))
  (check-equal? (length (first (second heard))) 1 "nothing of the conversation before goes along")
  (check-true (string-contains? (tool-result-text (given-back)) "command undo"))
  (ask! "Parts?" (calls "list_parts"))
  (check-true (string-contains? (tool-result-text (given-back)) "text-tools, Rackmac's own"))
  (ask! "How?" (calls "read_part" 'part "text-tools" 'file "main.rkt"))
  (check-true (string-contains? (tool-result-text (given-back)) "#lang rackmac/part")))

(define greeting
  (string-append "#lang rackmac/part\n(provide start)\n(define (start _grants)\n"
                 "  (register! 'command 'greet (make-command 'greet (lambda (_ctx) (void)) #:title \"Greet\" #:help \"Greets.\")))\n"))
(define (greet-part source) (calls "propose_part" 'part "greeter" 'files (list (hasheq 'name "part.rktd" 'text "(part 1 (id greeter))") (hasheq 'name "main.rkt" 'text source)) 'why "To greet."))
(define its-folder (build-path (parts-folder) "greeter"))

(test-case "a part is on the disk and on only after the person has seen it and allowed it"
  (ask-and-answer! "Greet" "Don\u2019t Allow" (greet-part greeting))
  (check-false (directory-exists? its-folder))
  (set! script (list (greet-part greeting)))
  (send! "Greet")
  (answer-review! "Continue\u2026")
  (define w (until "the question for the part" asking-window))
  (check-false (registry-lookup 'command 'greet) "written, and not on")
  (window-run-frame! w)
  (click! (find w #:role 'button #:name "Allow and Turn On"))
  (settle!)
  (check-equal? (tool-result-text (given-back)) "The part is on.")
  (check-true (and (registry-lookup 'command 'greet) #t)))

(test-case "another version of it is asked for again, and Not Now leaves the one from before"
  (define louder (string-replace greeting "\"Greets.\"" "\"Greets loudly.\""))
  (set! script (list (greet-part louder)))
  (send! "Louder")
  (answer-review! "Continue\u2026")
  (define w (until "the question for the part" asking-window))
  (window-run-frame! w)
  (click! (find w #:role 'button #:name "Not Now"))
  (settle!)
  (check-regexp-match #rx"is not on" (tool-result-text (given-back)))
  (check-equal? (command-help (entry-value (registry-lookup 'command 'greet))) "Greets."))

(test-case "settings and commands: asked each time, and none of the assistant's own"
  (ask! "Trust yourself" (calls "change_setting" 'setting "assistant.ask-first" 'value #f 'why ""))
  (check-regexp-match #rx"Only the person" (tool-result-text (given-back)))
  (ask! "Give yourself" (calls "run_command" 'command "assistant-add-document" 'why ""))
  (check-regexp-match #rx"Only the person" (tool-result-text (given-back)))
  (define wrap (setting-now 'editor.wrap))
  (ask-and-answer! "Wrap" "Don\u2019t Allow" (calls "change_setting" 'setting "editor.wrap" 'value (not wrap) 'why ""))
  (check-equal? (setting-now 'editor.wrap) wrap)
  (ask-and-answer! "Wrap" "Change It" (calls "change_setting" 'setting "editor.wrap" 'value (not wrap) 'why ""))
  (check-equal? (setting-now 'editor.wrap) (not wrap))
  (set-setting! 'editor.wrap wrap)
  (ask! "Badly" (calls "change_setting" 'setting "editor.wrap" 'value "purple" 'why ""))
  (check-true (tool-result-error? (given-back))))

(test-case "Stop ends an answer, and takes a question away; the next one goes on from there"
  (new!)
  (set! script (list (lambda () (sync never-evt))))
  (send! "Think") (sleep 0.1)
  (stop-assistant!) (settle!)
  (check-equal? (last (lines)) '(note . "Stopped."))
  (change-workspace! (focus-change note))
  (new!)
  (set! script (list (calls "change_document" 'document number 'changes (list (hasheq 'old_text "Plan" 'new_text "X")) 'why "")))
  (send! "Change") (until "the question" review-window)
  (stop-assistant!) (settle!)
  (until "no question" (lambda () (not (review-window))))
  (check-false (string-contains? (text-in note) "# X"))
  (ask! "Go on")
  (check-equal? (map (lambda (t) (cond [(said? t) 'said] [(reply? t) 'reply] [else 'results])) (first (first heard))) '(said reply results said)))

;; ---- changes made at once ----------------------------------------------------------------------------------

(define (change-calls . pairs)
  (reply "On it." (for/list ([p (in-list pairs)] [n (in-naturals)]) (tool-call (format "c~a" n) "change_document" (hasheq 'document number 'changes (list (hasheq 'old_text (car p) 'new_text (cdr p)))))) 'tools (hasheq)))
(define (changed) (hash-ref (assistant-now) 'changes))
(define (its-marks)
  (define set (hash-ref (document-record-derived (view-record (current-workspace) note)) 'assistant-changes #f))
  (if set (for/list ([d (in-list (decoration-set->list set))]) (list (decoration-kind d) (decoration-from d) (decoration-to d))) '()))
(define (start-over! text)
  (run! note 'assistant-keep-changes) (turns)
  (run! note 'replace-text (list (list 0 (string-length (text-in note)) text))) (turns)
  (run! note 'select-range 0 0) (turns)
  (new!))

(test-case "each change is in the text, marked, before the answer is complete, and nothing asks"
  (change-workspace! (focus-change note)) (turns)
  (set-setting! 'assistant.ask-first #f)
  (start-over! "Buy milk today.\nCall Ann.\n")
  (define seen '())
  (set! between (lambda () (set! seen (cons (text-in note) seen))))
  (ask! "Change it" (change-calls (cons "Buy milk today." "Buy bread today.") (cons "Call Ann." "Call Bob and Eve.")) (says "Done."))
  (set! between void)
  (check-equal? (reverse seen) '("Buy bread today.\nCall Ann.\n" "Buy bread today.\nCall Bob and Eve.\n"))
  (check-false (review-window))
  (check-equal? (changed) '(("plan.md" . 2)))
  (check-equal? (length (results-all (last (first (first heard))))) 2)
  (check-false (tool-result-error? (given-back)))
  (until "the marks" (lambda () (pair? (its-marks))))
  (check-equal? (its-marks) '((widget 4 4) (mark 4 9) (widget 22 22) (mark 22 33)) "the words alone, not the sentences"))

(test-case "the request is one step of Undo, and one of Redo"
  (run! note 'undo) (turns)
  (check-equal? (text-in note) "Buy milk today.\nCall Ann.\n")
  (check-equal? (changed) '())
  (until "no marks" (lambda () (null? (its-marks))))
  (run! note 'redo) (turns)
  (check-equal? (text-in note) "Buy bread today.\nCall Bob and Eve.\n"))

(test-case "Undo Changes leaves what the person typed, during the answer and after it"
  (start-over! "Buy milk today.\nCall Ann.\n")
  (define typed? #f)
  (set! between (lambda () (unless typed? (set! typed? #t) (void (sync (run-command-evt 'assistant-test-type (make-context (current-workspace) #:view note)))))))
  (define typing (register! 'command 'assistant-test-type
                            (make-command 'assistant-test-type (lambda (_) (call-service 'documents 'commit-one number (document-record-version (view-record (current-workspace) note))
                                                                                         (text-change (document-record-value (view-record (current-workspace) note)) '((0 0 "First. "))) (hasheq 'label "Typing")) (void))
                                          #:title "T" #:help "T.")))
  (ask! "Change it" (change-calls (cons "milk" "bread") (cons "Ann" "Bob")) (says "Done."))
  (set! between void) (unregister! typing) (turns)
  (check-equal? (text-in note) "First. Buy bread today.\nCall Bob.\n")
  (run! note 'replace-text '((13 13 "good ") (16 16 " and butter"))) (turns)
  (check-equal? (text-in note) "First. Buy brgood ead and butter today.\nCall Bob.\n")
  (run! note 'assistant-undo-changes) (turns)
  (check-equal? (text-in note) "First. Buy milkgood  and butter today.\nCall Ann.\n")
  (check-equal? (changed) '())
  (run! note 'undo) (turns)
  (check-equal? (text-in note) "First. Buy brgood ead and butter today.\nCall Bob.\n" "and that is one step of Undo too"))

(test-case "Keep, the next request, and closing the document end the marks and leave the text"
  (start-over! "one two\n")
  (ask! "x" (change-calls (cons "one" "1")) (says "Done."))
  (run! note 'assistant-keep-changes) (turns)
  (check-equal? (list (text-in note) (changed)) '("1 two\n" ()))
  (ask! "x" (change-calls (cons "two" "2")) (says "Done."))
  (check-equal? (changed) '(("plan.md" . 1)))
  (ask! "Thanks" (says "Welcome."))
  (check-equal? (list (text-in note) (changed)) '("1 2\n" ())))

(test-case "Next goes from place to place, and Undo Changes stops an answer that is being written"
  (start-over! "a1 b2 c3\n")
  (define waits (make-semaphore))
  (set! between (lambda () (semaphore-wait waits)))
  (set! script (list (change-calls (cons "a1" "a9") (cons "c3" "c9"))))
  (send! "x")
  (until "the first change" (lambda () (pair? (changed))))
  (check-equal? (text-in note) "a9 b2 c3\n")
  (run! note 'assistant-next-change) (turns)
  (check-equal? (let ([m (selection-main (view-state-selection (view-of (current-workspace) note)))]) (list (sel-range-from m) (sel-range-to m))) '(0 2))
  (run! note 'assistant-undo-changes) (settle!) (turns)
  (set! between void)
  (check-equal? (text-in note) "a1 b2 c3\n")
  (check-equal? (last (lines)) '(note . "Stopped."))
  (ask! "Go on")
  (check-regexp-match #rx"cut off after some of its changes" (said-text (last (first (first heard))))))

(test-case "the model is told where the person is and what they changed, and not the words"
  (start-over! "alpha beta\ngamma\n")
  (run! note 'select-range 6 10) (turns)
  (ask! "Shorter")
  (define words (said-text (last (first (first heard)))))
  (check-regexp-match #rx"Selected in document [0-9]+: from line 1, column 7 to line 1, column 11" words)
  (check-false (string-contains? words "beta"))
  (type! note "x") (turns)
  (ask! "Again")
  (check-regexp-match #rx"Changed since you answered" (said-text (last (first (first heard))))))

(test-case "a file of a part is a program, so its change is shown first all the same"
  (define source (open-file! (build-path its-folder "main.rkt")))
  (define its-number (view-state-ref (view-of (current-workspace) source)))
  (new!)
  (ask-and-answer! "Louder" "Don\u2019t Allow" (calls "change_document" 'document its-number 'changes (list (hasheq 'old_text "\"Greets loudly.\"" 'new_text "\"Shouts.\""))))
  (check-regexp-match #rx"did not allow" (tool-result-text (given-back)))
  (check-false (string-contains? (text-in source) "Shouts"))
  (change-workspace! (focus-change note)) (turns))

;; Each way to a model gets the same instructions and the same tool: what differs is only how they are put.
(test-case "every model is told to work in the document, and not to answer with a corrected version"
  (start-over! "x\n")
  (ask! "Correct this")
  (define system (hash-ref (third (first heard)) 'system))
  (check-regexp-match #rx"do in the document with change_document" system)
  (check-regexp-match #rx"Do not put the corrected version or a list of suggestions here" system)
  (check-not-false (member "change_document" (second (first heard))))
  (define in-words (system-for-model (model 'claude-code "/claude" "" #f) system (list (tool-description "change_document" "Changes." (hasheq)))))
  (check-true (string-prefix? in-words system))
  (check-regexp-match #rx"## change_document" in-words)
  (for ([service '(anthropic openai)]) (check-equal? (system-for-model (model service "https://example.com" "m" #f) system '()) system)))

(test-case "all that was sent can be read, without the key"
  (start-over! "secret plan\n")
  (ask! "Look" (calls "read_document" 'document number) (says "Seen."))
  (define words (sent-in-words "Be brief." '() (append (first (first heard)) (list (says "Seen.")))))
  (for ([w (in-list '("Be brief." "Look" "calls read_document" "secret plan" "Seen."))]) (check-true (string-contains? words w) w)))

(test-case "what goes wrong is told, and where it goes is always said"
  (ask! "Fail" (lambda () (raise-user-error "No program answered.")))
  (check-equal? (last (lines)) '(note . "No program answered."))
  (check-regexp-match #rx"on this computer" (hash-ref (assistant-now) 'where))
  (set-setting! 'assistant.model "big-cloud")
  (check-exn #rx"Another model" (lambda () (send! "Hello")))
  (new!)
  (check-regexp-match #rx"leaves this computer" (hash-ref (assistant-now) 'where))
  (set-setting! 'assistant.address "http://example.com/v1")
  (check-exn #rx"without encryption" (lambda () (send! "Hello")))
  (set-setting! 'assistant.service 'none)
  (check-exn #rx"No model is chosen" (lambda () (send! "Hello")))
  (check-regexp-match #rx"nothing is sent" (hash-ref (assistant-now) 'where)))

(test-case "a key is in the system's store alone, by its host"
  (set-setting! 'assistant.service 'anthropic)
  (check-exn #rx"needs a key" (lambda () (with-key (chosen-model))))
  (new!)
  (ask! "Hello")
  (check-regexp-match #rx"needs a key" (cdr (last (lines))))
  (set-key! anthropic-address "sk-very-secret")
  (check-equal? (model-key (with-key (chosen-model))) "sk-very-secret")
  (ask! "Hello")
  (check-false (string-contains? (format "~s" (assistant-now)) "sk-very-secret"))
  (set-setting! 'assistant.service 'openai)
  (set-setting! 'assistant.address "https://example.com/v1")
  (check-false (model-key (with-key (chosen-model))) "not for another address")
  (for ([f (in-directory person)] #:when (file-exists? f)) (check-false (regexp-match? #rx#"sk-very-secret" (file->bytes f)) (path->string f)))
  (set-key! anthropic-address #f)
  (set-setting! 'assistant.service 'none))

;; A stand-in for the program, which is only looked for here and never started: claude-code-test.rkt of rackmac-llm starts one.
(unless (eq? (system-type 'os) 'windows)
  (test-case "Claude Code is used only when it was chosen and is there, and without a key of Rackmac's"
    (define folder (make-temporary-directory))
    (define path (getenv "PATH"))
    (define program (build-path folder "claude"))
    (new!)
    (set-setting! 'assistant.service 'claude-code)
    (putenv "PATH" (path->string folder))
    (define installed? (with-handlers ([exn:fail:user? (lambda (_) #f)]) (chosen-model) #t))      ; one of this computer's, in a folder of its own
    (unless installed?
      (check-exn #rx"was not found on this computer" (lambda () (send! "Hello")))
      (check-regexp-match #rx"not found.*nothing is sent" (hash-ref (assistant-now) 'where)))
    (display-to-file "#!/bin/sh\nexit 1\n" program)
    (file-or-directory-permissions program #o755)
    (define m (with-key (chosen-model)))
    (check-equal? (list (model-service m) (model-address m) (model-name m) (model-key m)) (list 'claude-code (path->string program) "" #f))
    (check-regexp-match #rx"leaves this computer.*account that you signed in to" (hash-ref (assistant-now) 'where))
    (set-setting! 'assistant.claude-code-model " opus ")
    (check-equal? (model-name (chosen-model)) "opus")
    (set-setting! 'assistant.claude-code-model "")
    (putenv "PATH" path)
    (set-setting! 'assistant.service 'none)
    (delete-directory/files folder)))

;; The runs are processes of their own, with a stand-in for the program first in their PATH. It has the nonce and the document's number from what it is given.
(define claude-stand-in #<<END
#!/bin/sh
here=$(dirname "$0")
while [ "$1" != --system-prompt-file ]; do shift; done
nonce=$(sed -n 's/.*<call-\([0-9a-f]*\) .*/\1/p' "$2" | head -n 1)
said=$(cat)
echo '{"type":"system","subtype":"init","tools":[]}'
if [ -e "$here/signed-out" ]; then
  echo '{"type":"result","subtype":"success","is_error":true,"result":"Not logged in \u00b7 Please run /login"}'
  exit 1
fi
case "$said" in
  *'"results"'*) echo '{"type":"result","subtype":"success","is_error":false,"result":"It is shorter.","stop_reason":"end_turn"}' ;;
  *) number=$(printf %s "$said" | sed 's/.*these documents: \([0-9]*\) .*/\1/')
     printf '%s\n' "{\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_delta\",\"delta\":{\"type\":\"text_delta\",\"text\":\"<call-$nonce name=\\\"change_document\\\">{\\\"document\\\":$number,\\\"changes\\\":[{\\\"old_text\\\":\\\"very long\\\",\\\"new_text\\\":\\\"short\\\"}]}</call-$nonce>\"}}}"
     echo '{"type":"result","subtype":"success","is_error":false,"result":"","stop_reason":"end_turn"}' ;;
esac
END
  )
(unless (eq? (system-type 'os) 'windows)
  (test-case "once Claude Code is chosen, the next start uses it without another step, and stays with it when it is signed out"
    (define somebody (make-temporary-directory "person-~a"))
    (define bin (make-temporary-directory "bin-~a"))
    (define path (getenv "PATH"))
    (display-to-file claude-stand-in (build-path bin "claude"))
    (file-or-directory-permissions (build-path bin "claude") #o755)
    (define its (path->string (put! "Long.md" "A very long text.\n")))
    (dynamic-wind
     (lambda () (putenv "PATH" (string-append (path->string bin) ":" path)))
     (lambda ()
       (run-until-ready somebody "choose-claude-code")
       (check-equal? (run-until-ready somebody "ask-assistant" its)
                     '(((person . "Shorter, please") (assistant . "It is shorter.")) "A short text.\n" claude-code))
       (display-to-file "" (build-path bin "signed-out"))
       (define after (run-until-ready somebody "ask-assistant" its))
       (check-regexp-match #rx"^Claude Code is not signed in" (cdr (last (first after))))
       (check-equal? (rest after) '("A very long text.\n" claude-code)))
     (lambda () (putenv "PATH" path) (delete-directory/files bin) (delete-directory/files somebody #:must-exist? #f)))))

(test-case "hidden characters are written out"
  (check-equal? (with-hidden-shown "a\u202Eb\u200B\tc\n") "a\\u{202e}b\\u{200b}\tc\n")
  (check-equal? (difference "a\nb\nc\nd\ne\nf\ng" "a\nb\nc\nd\ne\nf\nG") "  \u2026\n  d\n  e\n  f\n- g\n+ G"))

(test-case "the panel shows the conversation and sends what is typed"
  (set-setting! 'assistant.service 'openai) (set-setting! 'assistant.address "http://localhost:11434/v1") (set-setting! 'assistant.model "a-model")
  (new!)
  (run! note 'show-assistant) (turns)
  (define (there? name) (window-run-frame! shell) (turns 2) (pair? (find-all shell #:name name)))
  (until "the panel" (lambda () (there? "Ask the Assistant")))
  (check-not-false (memv note (dock-panes (shown-layout (current-workspace)))) "the document is still beside it")
  (for ([_ (in-range 5)]) (window-run-frame! shell) (turns 2))
  (root-text-input! (window-root shell) 'commit "Shorter")
  (turns)
  (click! (find shell #:role 'button #:name "Send"))
  (until "the answer" (lambda () (not (hash-ref (assistant-now) 'busy?))))
  (check-equal? (hash-ref (assistant-now) 'lines) '((person . "Shorter") (assistant . "Done.")) "what is typed next is the question")
  (check-true (there? "May use: Content"))
  (check-true (there? "It can read: plan.md"))
  (check-false (there? "Undo Changes"))
  (start-over! "one two\n")
  (ask! "x" (change-calls (cons "one" "1")) (says "Done."))
  (until "the button" (lambda () (there? "Undo Changes")))
  (check-true (there? "Changed: plan.md, 1 place"))
  (click! (find shell #:role 'button #:name "Undo Changes"))
  (until "the text as it was" (lambda () (equal? (text-in note) "one two\n"))))
