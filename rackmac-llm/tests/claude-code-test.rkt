#lang racket/base
;; Asking through Claude Code, against a stand-in for the program that says what each test has it say and writes down how it was called: no network, no sign-in.
(require rackunit json racket/file racket/list racket/port racket/string compiler/find-exe (only-in "../private/claude-code.rkt" call-reader) "../main.rkt")

(define look (tool-description "look" "Looks." (hasheq 'type "object" 'properties (hasheq))))

(define (read-in pieces)
  (define-values (words calls) (values '() '()))
  (define-values (take! end!) (call-reader "ab" (lambda (s) (set! words (cons s words))) (lambda (c) (set! calls (cons (tool-call-input c) calls)))))
  (for-each take! pieces)
  (define all (end!))
  (list (string-append* (reverse words)) (reverse calls) (map (lambda (c) (list (tool-call-name c) (tool-call-input c))) all)))
(test-case "calls are found wherever the pieces are cut, and are not among the words"
  (define s "I look. <call-ab name=\"look\">{\"at\": \"<b>\"}</call-ab>\n<call-ab name=\"look\">```json\n{}\n```</call-ab> <call-xy name=\"look\">{}</call-xy> 1 < 2")
  (define expected (list "I look. \n <call-xy name=\"look\">{}</call-xy> 1 < 2" (list (hasheq 'at "<b>") (hasheq)) (list (list "look" (hasheq 'at "<b>")) (list "look" (hasheq)))))
  (check-equal? (read-in (list s)) expected)
  (for ([n (in-range 1 9)])
    (check-equal? (read-in (let cut ([s s]) (if (<= (string-length s) n) (list s) (cons (substring s 0 n) (cut (substring s n)))))) expected)))
(test-case "a call that cannot be read, or was not ended, has no input"
  (check-equal? (read-in '("<call-ab name=\"look\">{\"at\":</call-ab>")) '("" () (("look" #f))))
  (check-equal? (read-in '("x<call-ab name=\"look\">{\"at\":3}")) '("x" () (("look" #f)))))

(define (delta text) (hasheq 'type "stream_event" 'event (hasheq 'type "content_block_delta" 'index 0 'delta (hasheq 'type "text_delta" 'text text))))
(define start (hasheq 'type "system" 'subtype "init" 'tools '() 'mcp_servers '()))
(define (result text #:error? [error? #f] #:stop [stop "end_turn"]) (hasheq 'type "result" 'subtype "success" 'is_error error? 'result text 'stop_reason stop))

;; The program is a script for Racket. NONCE in what it says becomes the one that it was told.
(define program-text #<<END
(module stand-in racket/base
  (require racket/file racket/port racket/string)
  (define here (getenv "STAND_IN"))
  (define arguments (vector->list (current-command-line-arguments)))
  (define system (file->string (cadr (member "--system-prompt-file" arguments))))
  (write-to-file (list arguments (port->string (current-input-port)) system (path->string (current-directory)) (map path->string (directory-list)) (getenv "CLAUDECODE")) (build-path here "called") #:exists 'truncate)
  (define nonce (cond [(regexp-match #rx"<call-([0-9a-f]+) " system) => cadr] [else ""]))
  (for ([line (file->lines (build-path here "says"))])
    (cond [(string=? line "WAIT") (flush-output) (sleep 60)]
          [(string-prefix? line "ERROR ") (eprintf "~a\n" (substring line 6)) (exit 1)]
          [else (write-string (string-replace line "NONCE" nonce)) (newline) (flush-output)])))
END
  )
(define (with-claude lines proc)
  (define here (make-temporary-directory "stand-in-~a"))
  (define exe (build-path here "claude"))
  (display-to-file program-text (build-path here "stand-in.rkt"))
  (display-to-file (format "#!/bin/sh\nexec '~a' '~a' \"$@\"\n" (find-exe) (build-path here "stand-in.rkt")) exe)
  (file-or-directory-permissions exe #o755)
  (display-lines-to-file (for/list ([l (in-list lines)]) (if (string? l) l (jsexpr->string l))) (build-path here "says"))
  (define variables (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! variables #"STAND_IN" (path->bytes here))
  (environment-variables-set! variables #"CLAUDECODE" #"1")
  (dynamic-wind void
                (lambda () (parameterize ([current-environment-variables variables]) (proc (model 'claude-code (path->string exe) "" #f) (lambda () (file->value (build-path here "called"))))))
                (lambda () (delete-directory/files here #:must-exist? #f))))

(unless (eq? (system-type 'os) 'windows)      ; which starts no script as a program
  (test-case "words as they come, a call while the answer goes on, and the results that go back"
    (with-claude (list start (delta "I lo") (delta "ok.<ca") (delta "ll-NONCE name=\"look\">{\"at\":3}</call-NONCE>") (result "all of it"))
      (lambda (m called)
        (define-values (heard calls) (values '() '()))
        (define a (ask m (list (said "Hello, \"you\"")) #:system "Be brief." #:tools (list look) #:on-text (lambda (t) (set! heard (cons t heard))) #:on-call (lambda (c) (set! calls (cons c calls)))))
        (check-equal? (list (reply-text a) (reply-stop a) (map tool-call-input (reply-calls a))) (list "I look." 'tools (list (hasheq 'at 3))))
        (check-equal? (string-append* (reverse heard)) "I look.")
        (check-equal? calls (reply-calls a))
        (define its (called))
        (define arguments (first its))
        (check-equal? (second (member "--tools" arguments)) "" "no tools")
        (for ([needed (in-list '("-p" "--safe-mode" "--strict-mcp-config" "--no-session-persistence" "--disallowedTools=mcp__*"))]) (check-not-false (member needed arguments) needed))
        (check-false (member "--model" arguments))
        (check-false (ormap (lambda (s) (regexp-match? #rx"Hello|brief" s)) arguments) "what is said is in no argument, which other programs can see")
        (check-equal? (string->jsexpr (second its)) (list (hasheq 'person "Hello, \"you\"")))
        (check-regexp-match #rx"^Be brief[.].*## look\nLooks[.]" (third its))
        (check-equal? (fifth its) '() "it stands in an empty folder")
        (check-false (sixth its))
        (check-not-exn (lambda () (let wait ([n 100]) (when (directory-exists? (fourth its)) (if (zero? n) (error "the folder is still there") (begin (sleep 0.05) (wait (sub1 n))))))))
        (void (ask (struct-copy model m [name "opus"]) (list (said "Hello") a (results (list (tool-result (tool-call-id (first (reply-calls a))) "a tree" #f)))) #:system "" #:tools (list look)))
        (check-equal? (second (member "--model" (first (called)))) "opus")
        (define sent (string->jsexpr (second (called))))
        (check-equal? (hash-ref (first (hash-ref (second sent) 'calls)) 'input) (hasheq 'at 3))
        (check-equal? (hash-ref (first (hash-ref (third sent) 'results)) 'gave) "a tree"))))

  (test-case "an answer in one piece, one that was cut off, and one that was declined"
    (define (asked . lines) (with-claude (cons start lines) (lambda (m _called) (let ([r (ask m (list (said "x")) #:system "" #:tools (list look))]) (list (reply-text r) (reply-stop r) (reply-calls r))))))
    (check-equal? (asked (result "Yes.")) '("Yes." end ()))
    (check-equal? (asked (delta "Ye<call-NONCE name=\"look\">{}") (result "" #:stop "max_tokens")) '("Ye" length ()))
    (check-equal? (asked (result "" #:stop "refusal")) '("" refused ())))

  (test-case "what goes wrong is said in words for the person"
    (define (problem . lines) (with-claude lines (lambda (m _called) (with-handlers ([exn:fail:user? exn-message]) (ask m (list (said "x")) #:system "") "none"))))
    (check-regexp-match #rx"not signed in" (problem start (result "Not logged in \u00B7 Please run /login" #:error? #t)))
    (check-regexp-match #rx"could not answer[.] It said: The limit is reached" (problem start (result "The limit is reached" #:error? #t)))
    (check-regexp-match #rx"without an answer[.] It said: error: unknown option '--safe-mode'" (problem "ERROR error: unknown option '--safe-mode'"))
    (check-regexp-match #rx"tools of its own here, such as Bash" (problem (hash-set start 'tools '("Bash")) (delta "Hi") (result "Hi")))
    (check-regexp-match #rx"could not be started" (with-handlers ([exn:fail:user? exn-message]) (ask (model 'claude-code "/nowhere/claude" "" #f) (list (said "x")) #:system ""))))

  (test-case "ending the custodian ends the program and takes its folder away"
    (with-claude (list start (delta "Hm") "WAIT")
      (lambda (m called)
        (define mine (make-custodian))
        (define heard (make-semaphore))
        (parameterize ([current-custodian mine]) (thread (lambda () (ask m (list (said "x")) #:system "" #:on-text (lambda (_) (semaphore-post heard))))))
        (check-not-false (sync/timeout 30 heard))
        (define folder (fourth (called)))
        (check-true (directory-exists? folder))
        (custodian-shutdown-all mine)
        (let wait ([n 100]) (when (and (directory-exists? folder) (positive? n)) (sleep 0.05) (wait (sub1 n))))
        (check-false (directory-exists? folder))))))
