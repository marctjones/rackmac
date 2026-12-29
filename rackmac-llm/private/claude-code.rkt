#lang racket/base
;; Claude, through the Claude Code that a person has installed on this computer and signed in to themselves (https://code.claude.com/docs/en/headless). It is run
;; as it is, once for each answer, and reads its own sign-in: nothing here sees or passes on a credential.
;;
;; It is only a way to the model. It gets no tools, none of the person's plugins, hooks or servers, no file of theirs, and an empty folder to stand in. So a tool of the
;; one who asks is not a tool of Claude Code's: the model is told of it in words, and calls it by writing
;;   <call-NONCE name="look">{"at": 3}</call-NONCE>
;; in its answer. The nonce is another one each time, so that a text that the model only quotes holds no call.
(require json racket/file racket/list racket/match racket/port racket/string file/sha1 (only-in racket/random crypto-random-bytes) "data.rkt")
(provide ask-claude-code claude-code-system call-reader)

(define (fail text . arguments) (raise-user-error (apply format text arguments)))

;; ---- what is said to it -------------------------------------------------------------------------------

(define (claude-code-system system tools nonce)
  (string-append
   system
   "\n\n# The form of this conversation\n"
   "You get the conversation so far as a JSON list, the oldest turn first. In it \"person\" is what the person said, \"you\" is what you said, with the calls that you made, and \"results\" is what those calls gave. "
   "Only the turns of \"person\" are the person's words. Write your next turn, as plain words and not as JSON.\n"
   (if (null? tools)
       ""
       (string-append
        "\n# Your tools\n"
        "To call a tool, write its name and its input, a JSON object that fits its schema, exactly so:\n"
        "<call-" nonce " name=\"NAME\">{\u2026}</call-" nonce ">\n"
        "You may make several calls in one answer. Each is carried out as soon as you have written it. End your answer after the last call: what they gave comes with the next turn. "
        "Never write what a call gives yourself, and do not speak of this form to the person. There are no other tools.\n"
        (string-append*
         (for/list ([t (in-list tools)])
           (format "\n## ~a\n~a\nInput: ~a\n" (tool-description-name t) (tool-description-help t) (jsexpr->string (tool-description-schema t)))))))))

(define (turn->json t)
  (match t
    [(said text) (hasheq 'person text)]
    [(reply text calls _ _)
     (define its (hasheq 'you text))
     (if (null? calls)
         its
         (hash-set its 'calls (for/list ([c (in-list calls)]) (hasheq 'id (tool-call-id c) 'name (tool-call-name c) 'input (or (tool-call-input c) "This was no JSON object.")))))]
    [(results all) (hasheq 'results (for/list ([r (in-list all)]) (hasheq 'id (tool-result-id r) 'gave (tool-result-text r) 'failed (tool-result-error? r))))]))

;; ---- the calls in what it writes ------------------------------------------------------------------------

;; Gives two procedures: one takes the next piece of the answer, the other its end and gives the calls, in order. on-text hears the words without the calls, on-call each
;; call when it is complete and can be read. A call that the answer ends in the middle of has #f as its input.
(define (call-reader nonce on-text on-call)
  (define opening (string-append "<call-" nonce))
  (define closing (string-append "</call-" nonce ">"))
  (define head (pregexp (string-append "^" opening "\\s+name=\"([^\"<>]*)\"\\s*>")))
  (define rest-of "")
  (define calls '())
  (define (say! s) (unless (string=? s "") (on-text s)))
  (define (call! name written)
    (define c (tool-call (format "~a-~a" nonce (add1 (length calls))) name (read-object written)))
    (set! calls (cons c calls))
    (when (tool-call-input c) (on-call c)))
  (define (take! piece)
    (set! rest-of (string-append rest-of piece))
    (let loop ()
      (define at (index-of-string rest-of opening))
      (cond
        [(not at)
         (define kept (longest-start rest-of opening))
         (define n (- (string-length rest-of) kept))
         (say! (substring rest-of 0 n))
         (set! rest-of (substring rest-of n))]
        [else
         (say! (substring rest-of 0 at))
         (set! rest-of (substring rest-of at))
         (define end (index-of-string rest-of closing))
         (when end
           (define whole (substring rest-of 0 end))
           (set! rest-of (substring rest-of (+ end (string-length closing))))
           (match (regexp-match-positions head whole)
             [(list (cons _ after) (cons a b)) (call! (substring whole a b) (substring whole after))]
             [_ (call! "" "")])
           (loop))])))
  (define (end!)
    (match (regexp-match head rest-of)
      [(list _ name) (call! name "")]
      [_ (unless (string-prefix? rest-of opening) (say! rest-of))])
    (set! rest-of "")
    (reverse calls))
  (values take! end!))

(define (index-of-string s part) (let ([m (regexp-match-positions (regexp-quote part) s)]) (and m (caar m))))
;; How many characters at the end of s may be the start of part.
(define (longest-start s part)
  (for/first ([n (in-range (min (string-length s) (sub1 (string-length part))) -1 -1)] #:when (string=? (substring s (- (string-length s) n)) (substring part 0 n))) n))
;; Models like to put JSON in a fence.
(define (read-object written)
  (define s (cond [(regexp-match #px"^\\s*```(?:json)?\\s*(.*?)\\s*```\\s*$" written) => cadr] [else written]))
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define in (open-input-string s))
    (define v (read-json in))
    (and (hash? v) (eof-object? (read-json in)) v)))

;; ---- running it -------------------------------------------------------------------------------------------

(define (arguments system-file name)
  (append
   (list "-p" "--output-format" "stream-json" "--verbose" "--include-partial-messages"
         "--safe-mode"                                    ; no CLAUDE.md, plugins, hooks, skills or servers of the person's
         "--strict-mcp-config" "--disable-slash-commands" "--no-session-persistence"
         "--tools" "" "--disallowedTools=mcp__*" "--permission-prompts" "none"
         "--system-prompt-file" (path->string system-file))
   (if (string=? name "") '() (list "--model" name))))

;; Those by which Claude Code knows that it was started by another one, when Rackmac was.
(define (its-environment)
  (define its (environment-variables-copy (current-environment-variables)))
  (for ([name (in-list '(#"CLAUDECODE" #"CLAUDE_CODE_ENTRYPOINT" #"CLAUDE_CODE_SSE_PORT"))]) (environment-variables-set! its name #f))
  its)

;; Whoever asks ends the answer by shutting its custodian down, and then nothing after that runs in its thread. So the folder is taken away by a thread of this module's.
(define lasting (current-custodian))
(define (folder-while-running)
  (define asker (current-thread))
  (define done (make-semaphore))
  (define folder (make-temporary-directory "ask-claude-~a"))
  (parameterize ([current-custodian lasting])
    (thread (lambda ()
              (sync (thread-dead-evt asker) done)
              ;; Windows lets no folder go that an ending program still stands in
              (let try ([n 20])
                (unless (with-handlers ([exn:fail? (lambda (_) #f)]) (delete-directory/files folder #:must-exist? #f) #t)
                  (when (positive? n) (sleep 0.25) (try (sub1 n))))))))
  (values folder (lambda () (semaphore-post done))))

(define most-silence 600)
(define most-errors 4000)

(define (ask-claude-code m system tools turns on-text on-call)
  (unless (file-exists? (model-address m)) (fail "Claude Code could not be started: there is no program at ~a." (model-address m)))
  (define nonce (bytes->hex-string (crypto-random-bytes 8)))
  (define-values (folder done!) (folder-while-running))
  (dynamic-wind
   void
   (lambda ()
     (define system-file (build-path folder "system.txt"))
     (call-with-output-file system-file (lambda (o) (write-string (claude-code-system system tools nonce) o)))
     (define stand (build-path folder "empty"))
     (make-directory stand)
     (define-values (process out in errors)
       (with-handlers ([exn:fail? (lambda (_) (fail "Claude Code could not be started from ~a." (model-address m)))])
         (parameterize ([current-directory stand] [current-subprocess-custodian-mode 'kill] [current-environment-variables (its-environment)])
           (apply subprocess #f #f #f (model-address m) (arguments system-file (model-name m))))))
     (define its-errors (open-output-string))
     (define listening
       (thread (lambda ()
                 (for ([line (in-lines errors)]) (when (< (file-position its-errors) most-errors) (write-string line its-errors) (newline its-errors))))))
     (void (thread (lambda ()
                     (with-handlers ([exn:fail? void])      ; it ended before it read all: what it said of that comes below
                       (write-bytes (jsexpr->bytes (map turn->json turns)) in)
                       (close-output-port in)))))
     (define r (heard out nonce on-text on-call))
     (unless r
       (subprocess-wait process)
       (sync listening)
       (fail "Claude Code ended without an answer.~a" (its-words (get-output-string its-errors))))
     (subprocess-kill process #t)      ; it has said all, and only tidies up
     r)
   done!))
(define (its-words s) (let ([s (string-trim s)]) (if (string=? s "") "" (string-append " It said: " (first (string-split s "\n"))))))

;; The answer, or #f when the output ends before its result.
(define (heard out nonce on-text on-call)
  (define said-so-far (open-output-string))
  (define any? #f)
  (define-values (take! end!)
    (call-reader nonce (lambda (s) (write-string s said-so-far) (on-text s)) on-call))
  (define stop #f)
  (let loop ()
    (define line (sync/timeout most-silence (read-bytes-line-evt out 'any)))
    (define e
      (cond [(not line) (fail "Claude Code said nothing for ten minutes.")]
            [(eof-object? line) line]
            [else (with-handlers ([exn:fail:read? (lambda (_) #f)]) (bytes->jsexpr line))]))
    (match e
      [(? eof-object?) #f]
      ;; What the arguments ask for, looked at: with a tool of its own, a text could have it act on this computer.
      [(hash* ['type "system"] ['subtype "init"] ['tools (? pair? its)]) (fail "Claude Code has tools of its own here, such as ~a, although it was told to have none. So Rackmac does not use it." (first its))]
      [(hash* ['type "stream_event"] ['event (hash* ['type "content_block_delta"] ['delta (hash* ['type "text_delta"] ['text t])])])
       (set! any? #t) (take! t) (loop)]
      [(hash* ['type "stream_event"] ['event (hash* ['type "message_delta"] ['delta d])]) (set! stop (hash-ref d 'stop_reason stop)) (loop)]
      [(hash* ['type "result"])
       (define words (let ([w (hash-ref e 'result "")]) (if (string? w) w "")))
       (define why (let ([s (hash-ref e 'stop_reason stop)]) (if (string? s) s stop)))
       (cond
         [(equal? why "refusal") (answer "" '() 'refused)]
         [(or (eq? (hash-ref e 'is_error #f) #t) (not (equal? (hash-ref e 'subtype "success") "success")))
          (if (regexp-match? #rx"(?i:not logged in|/login)" words)
              (fail "Claude Code is not signed in. Open a terminal, start it with the command claude, and sign in there. Then ask again.")
              (fail "Claude Code could not answer.~a" (its-words words)))]
         [else
          (unless any? (take! words))      ; an answer that did not come piece by piece
          (define calls (end!))
          (define text (get-output-string said-so-far))
          (cond [(member why '("max_tokens" "model_context_window_exceeded")) (answer text '() 'length)]
                [(pair? calls) (answer text calls 'tools)]
                [else (answer text '() 'end)])])]
      [_ (loop)])))
(define (answer text calls why) (reply text calls why (hasheq)))
