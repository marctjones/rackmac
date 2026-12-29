#lang racket/base
;; Claude, by Anthropic's Messages API (https://platform.claude.com/docs/en/api/messages).
(require json racket/list racket/match racket/string "data.rkt" "http.rkt")
(provide ask-anthropic)

(define most-tokens 64000)
;; When a safeguard of the model's declines, Anthropic has another of its models answer.
(define with-fallback '("claude-fable-5-2" "claude-fable-5-1" "claude-opus-5-6" "claude-opus-5-5" "claude-opus-5" "claude-sonnet-5-6" "claude-sonnet-5-5"))

(define (ask-anthropic m system tools turns on-text on-call)
  (define fallback? (and (member (model-name m) with-fallback) #t))
  (define body
    (let* ([b (hasheq 'model (model-name m) 'max_tokens most-tokens 'stream #t 'cache_control (hasheq 'type "ephemeral")
                      'system system 'messages (map turn->json turns))]
           [b (if (null? tools) b (hash-set b 'tools (map tool->json tools)))])
      (if fallback? (hash-set b 'fallbacks "default") b)))
  (define headers
    (append (list "anthropic-version: 2026-10-21")
            (if (model-key m) (list (string-append "x-api-key: " (model-key m))) '())
            (if fallback? '("anthropic-beta: server-side-fallback-2026-07-01") '())))
  (define blocks (make-hasheqv))      ; index -> the block so far
  (define pieces (make-hasheqv))      ; index -> the JSON of a call's input, in pieces, the newest first
  (define stop #f)
  (define ended? #f)
  (define (add! i key text) (hash-update! blocks i (lambda (b) (hash-update b key (lambda (s) (string-append s text)) ""))))
  (define (call-of b i)
    (define written (string-append* (reverse (hash-ref pieces i '()))))
    (tool-call (hash-ref b 'id) (hash-ref b 'name) (if (string=? written "") (hash-ref b 'input (hasheq)) (read-object written))))
  (define (heard e)
    (match e
      [(hash* ['type "content_block_start"] ['index i] ['content_block b])
       (hash-set! blocks i b)
       (when (and (equal? (hash-ref b 'type #f) "text") (non-empty-string? (hash-ref b 'text ""))) (on-text (hash-ref b 'text)))]
      [(hash* ['type "content_block_delta"] ['index i] ['delta d])
       (match d
         [(hash* ['type "text_delta"] ['text t]) (add! i 'text t) (on-text t)]
         [(hash* ['type "input_json_delta"] ['partial_json t]) (hash-update! pieces i (lambda (l) (cons t l)) '())]
         [(hash* ['type "thinking_delta"] ['thinking t]) (add! i 'thinking t)]
         [(hash* ['type "signature_delta"] ['signature t]) (add! i 'signature t)]
         [_ (void)])]
      [(hash* ['type "content_block_stop"] ['index i])
       (define b (hash-ref blocks i (hasheq)))
       (when (tool-use? b) (let ([c (call-of b i)]) (when (tool-call-input c) (on-call c))))]
      [(hash* ['type "message_delta"] ['delta d]) (set! stop (hash-ref d 'stop_reason stop))]
      [(hash* ['type "message_stop"]) (set! ended? #t)]
      [(hash* ['type "error"] ['error x]) (raise-user-error (format "Claude stopped with an error: ~a" (hash-ref x 'message "")))]
      [_ (void)]))
  (post-for-events (model-address m) "/messages" headers body heard)
  (unless ended? (raise-user-error "The connection to Claude was cut off before the answer was complete."))
  (define why (match stop ["tool_use" 'tools] ["max_tokens" 'length] ["model_context_window_exceeded" 'length] ["refusal" 'refused] ["schema_enforcement_failed" 'refused] [_ 'end]))
  ;; Calls count only when it stopped for them: those of an answer that was cut off may be half written. When another model took over in the middle, the calls and
  ;; the thinking before that are not its own, and the service wants them left out of the turn (refusals-and-fallback, "Sending the turn back").
  (define indexes (sort (hash-keys blocks) <))
  (define taken-over (for/last ([i (in-list indexes)] #:when (equal? (hash-ref (hash-ref blocks i) 'type #f) "fallback")) i))
  (define-values (content calls)
    (for/fold ([content '()] [calls '()] #:result (values (reverse content) (reverse calls))) ([i (in-list indexes)])
      (define b (hash-ref blocks i))
      (define others? (and taken-over (< i taken-over)))
      (cond [(tool-use? b)
             (define c (call-of b i))
             (if (and (eq? why 'tools) (not others?)) (values (cons (hash-set b 'input (or (tool-call-input c) (hasheq))) content) (cons c calls)) (values content calls))]
            [(and others? (member (hash-ref b 'type #f) '("thinking" "redacted_thinking"))) (values content calls)]
            [else (values (cons b content) calls)])))
  (define text (string-append* (for/list ([b (in-list content)] #:when (equal? (hash-ref b 'type #f) "text")) (hash-ref b 'text ""))))
  ;; a turn without anything in it is refused
  (reply text calls why (if (null? content) (list (hasheq 'type "text" 'text "(This answer was cut off.)")) content)))

(define (tool-use? b) (equal? (hash-ref b 'type #f) "tool_use"))
(define (tool->json t) (hasheq 'name (tool-description-name t) 'description (tool-description-help t) 'input_schema (tool-description-schema t)))
(define (turn->json t)
  (match t
    [(said text) (hasheq 'role "user" 'content text)]
    [(reply _ _ _ raw) (hasheq 'role "assistant" 'content raw)]
    [(results all)
     (hasheq 'role "user"
             'content (for/list ([r (in-list all)])
                        (hasheq 'type "tool_result" 'tool_use_id (tool-result-id r) 'content (tool-result-text r) 'is_error (tool-result-error? r))))]))
(define (read-object s) (with-handlers ([exn:fail? (lambda (_) #f)]) (let ([v (string->jsexpr s)]) (and (hash? v) v))))
