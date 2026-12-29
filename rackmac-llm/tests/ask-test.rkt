#lang racket/base
;; Asking a model, against a server on this computer that stands in for it: no network and no key.
(require rackunit json racket/list racket/port racket/string "../main.rkt" "server.rkt")

(define look (tool-description "look" "Looks." (hasheq 'type "object" 'properties (hasheq))))
(define (claude-block i start . deltas)
  (append (list (hasheq 'type "content_block_start" 'index i 'content_block start))
          (for/list ([d (in-list deltas)]) (hasheq 'type "content_block_delta" 'index i 'delta d))
          (list (hasheq 'type "content_block_stop" 'index i))))
(define (claude-end why) (list (hasheq 'type "message_delta" 'delta (hasheq 'stop_reason why)) (hasheq 'type "message_stop")))
(define (claude address) (model 'anthropic address "claude-opus-5-6" "sk-secret-1"))
(define (open-model address) (model 'openai address "some-model" #f))

(test-case "Claude: text as it comes, a call, and the turn that goes back as it was"
  (define first-answer
    (apply events (append (list (hasheq 'type "message_start" 'message (hasheq)) (hasheq 'type "ping"))
                          (claude-block 0 (hasheq 'type "thinking" 'thinking "" 'signature "") (hasheq 'type "signature_delta" 'signature "abc"))
                          (claude-block 1 (hasheq 'type "text" 'text "") (hasheq 'type "text_delta" 'text "I ") (hasheq 'type "text_delta" 'text "look."))
                          (claude-block 2 (hasheq 'type "tool_use" 'id "t1" 'name "look" 'input (hasheq))
                                        (hasheq 'type "input_json_delta" 'partial_json "{\"at\":") (hasheq 'type "input_json_delta" 'partial_json "3}"))
                          (claude-end "tool_use"))))
  (define second-answer (apply events (append (claude-block 0 (hasheq 'type "text" 'text "") (hasheq 'type "text_delta" 'text "Done.")) (claude-end "end_turn"))))
  (with-server (list first-answer second-answer)
    (lambda (address requests)
      (define heard '())
      (define a (ask (claude address) (list (said "Hello")) #:system "Be brief." #:tools (list look) #:on-text (lambda (t) (set! heard (cons t heard)))))
      (check-equal? (reverse heard) '("I " "look."))
      (check-equal? (reply-text a) "I look.")
      (check-equal? (reply-stop a) 'tools)
      (check-equal? (reply-calls a) (list (tool-call "t1" "look" (hasheq 'at 3))))
      (define b (ask (claude address) (list (said "Hello") a (results (list (tool-result "t1" "a tree" #f)))) #:system "Be brief." #:tools (list look)))
      (check-equal? (list (reply-text b) (reply-stop b) (reply-calls b)) '("Done." end ()))
      (define sent (map third (requests)))
      (check-equal? (first (first (requests))) "/v1/messages")
      (check-regexp-match #rx"(?i:x-api-key: sk-secret-1)" (second (first (requests))))
      (define messages (hash-ref (second sent) 'messages))
      (check-equal? (first (hash-ref (second messages) 'content)) (hasheq 'type "thinking" 'thinking "" 'signature "abc"))
      (check-equal? (hash-ref (third (hash-ref (second messages) 'content)) 'input) (hasheq 'at 3))
      (check-equal? (hash-ref (first (hash-ref (third messages) 'content)) 'tool_use_id) "t1")
      ;; nothing before the new turns may differ, or Claude refuses its own thinking
      (check-equal? (take messages 1) (hash-ref (first sent) 'messages)))))

(test-case "Claude: an answer that was cut off runs no call, and a broken input is said to be one"
  (define (call-with why json)
    (apply events (append (claude-block 0 (hasheq 'type "tool_use" 'id "t1" 'name "look" 'input (hasheq)) (hasheq 'type "input_json_delta" 'partial_json json)) (claude-end why))))
  (with-server (list (call-with "max_tokens" "{\"a\":1}") (call-with "tool_use" "{\"a\":"))
    (lambda (address _requests)
      (define cut (ask (claude address) (list (said "x")) #:system "" #:tools (list look)))
      (check-equal? (list (reply-stop cut) (reply-calls cut)) '(length ()))
      (check-equal? (reply-calls (ask (claude address) (list (said "x")) #:system "" #:tools (list look))) (list (tool-call "t1" "look" #f))))))

(test-case "a model behind chat completions: calls in pieces, and their results"
  (define (chunk delta [why (json-null)]) (hasheq 'choices (list (hasheq 'index 0 'delta delta 'finish_reason why))))
  (define calls
    (events (chunk (hasheq 'role "assistant" 'content (json-null)))
            (chunk (hasheq 'tool_calls (list (hasheq 'index 0 'id "c1" 'function (hasheq 'name "look" 'arguments "{\"at\"")))))
            (chunk (hasheq 'tool_calls (list (hasheq 'index 0 'function (hasheq 'arguments ":3}")))))
            (chunk (hasheq) "tool_calls") #"[DONE]"))
  (with-server (list calls (events (chunk (hasheq 'content "Yes.")) (chunk (hasheq) "stop") #"[DONE]"))
    (lambda (address requests)
      (define a (ask (open-model address) (list (said "Hello")) #:system "S" #:tools (list look)))
      (check-equal? (reply-calls a) (list (tool-call "c1" "look" (hasheq 'at 3))))
      (define b (ask (open-model address) (list (said "Hello") a (results (list (tool-result "c1" "no" #t)))) #:system "S" #:tools (list look)))
      (check-equal? (reply-text b) "Yes.")
      (check-false (regexp-match? #rx"(?i:authorization)" (second (first (requests)))))
      (check-equal? (for/list ([m (in-list (hash-ref (third (second (requests))) 'messages))]) (hash-ref m 'role)) '("system" "user" "assistant" "tool"))
      (check-equal? (hash-ref (last (hash-ref (third (second (requests))) 'messages)) 'content) "Error: no"))))

(test-case "what goes wrong is told in words, without the key"
  (define (message-of answers make)
    (with-server answers
      (lambda (address _requests)
        (with-handlers ([exn:fail:user? exn-message]) (ask (make address) (list (said "x")) #:system "") "no failure"))))
  (define refused (message-of (list (list 401 '() #"{\"error\":{\"message\":\"invalid x-api-key\"}}")) claude))
  (check-regexp-match #rx"did not accept the key.*invalid x-api-key" refused)
  (check-false (string-contains? refused "sk-secret-1"))
  (check-regexp-match #rx"cut off" (message-of (list (events (hasheq 'type "message_start" 'message (hasheq)))) claude))
  (check-regexp-match #rx"cannot be read" (message-of (list (events #"{oops")) claude))
  (check-false (string-contains? (format "~a ~s" (claude "https://x.org") (claude "https://x.org")) "sk-secret-1"))
  ;; nothing listens there
  (check-regexp-match #rx"Is it running" (with-handlers ([exn:fail:user? exn-message]) (ask (open-model "http://127.0.0.1:1/v1") (list (said "x")) #:system ""))))

(test-case "it tries again when the service is busy, and follows no redirect"
  (define fine (apply events (append (claude-block 0 (hasheq 'type "text" 'text "Hi")) (claude-end "end_turn"))))
  (with-server (list (list 529 '("Retry-After: 0") #"") fine)
    (lambda (address requests)
      (check-equal? (reply-text (ask (claude address) (list (said "x")) #:system "")) "Hi")
      (check-equal? (length (requests)) 2)))
  (with-server (list (list 302 '("Location: http://127.0.0.1:1/") #"") fine)
    (lambda (address requests)
      (check-exn exn:fail:user? (lambda () (ask (claude address) (list (said "x")) #:system "")))
      (check-equal? (length (requests)) 1))))

(test-case "where it may send, and what stays on this computer"
  (for ([a (in-list '("https://api.anthropic.com/v1" "http://localhost:11434/v1" "http://127.0.0.1:8080/v1" "http://[::1]:1234/v1"))]) (check-false (address-problem a) a))
  (for ([a (in-list '("http://example.com/v1" "ftp://example.com" "" "example.com" "https://me:pw@example.com" "http://localhost.example.com/v1" "https://example.com/v1?x=1"))])
    (check-pred string? (address-problem a) a))
  (check-exn exn:fail:user? (lambda () (ask (model 'openai "http://example.com/v1" "m" #f) (list (said "x")) #:system "")))
  (check-true (stays-here? (model 'openai "http://localhost:11434/v1" "qwen3" #f)))
  (check-false (stays-here? (model 'openai "http://localhost:11434/v1" "gpt-oss:120b-cloud" #f)))
  (check-false (stays-here? (model 'openai "https://openrouter.ai/api/v1" "qwen3" #f))))

(test-case "the models that are there"
  (with-server (list (list 200 '() (jsexpr->bytes (hasheq 'data (list (hasheq 'id "a") (hasheq 'id "b"))))))
    (lambda (address requests)
      (check-equal? (models-at (open-model address)) '("a" "b"))
      (check-equal? (first (first (requests))) "/v1/models"))))

(test-case "a call is given as soon as it is written, and one before another model took over is not in the turn"
  (define (use i id) (claude-block i (hasheq 'type "tool_use" 'id id 'name "look" 'input (hasheq)) (hasheq 'type "input_json_delta" 'partial_json (format "{\"at\":~a}" i))))
  (define answer
    (apply events (append (claude-block 0 (hasheq 'type "thinking" 'thinking "a" 'signature "b")) (use 1 "t1")
                          (claude-block 2 (hasheq 'type "fallback" 'from (hasheq 'model "a") 'to (hasheq 'model "b")))
                          (claude-block 3 (hasheq 'type "text" 'text "Now")) (use 4 "t2") (claude-end "tool_use"))))
  (define cut (apply events (append (use 0 "t3") (claude-end "max_tokens"))))
  (with-server (list answer cut)
    (lambda (address _requests)
      (define heard '())
      (define (go) (ask (claude address) (list (said "x")) #:system "" #:tools (list look)
                        #:on-text (lambda (t) (set! heard (cons t heard))) #:on-call (lambda (c) (set! heard (cons (tool-call-id c) heard)))))
      (define a (go))
      (check-equal? (reverse heard) '("t1" "Now" "t2"))
      (check-equal? (map tool-call-id (reply-calls a)) '("t2"))
      (check-equal? (for/list ([b (in-list (reply-raw a))]) (hash-ref b 'type)) '("fallback" "text" "tool_use"))
      (define b (go))
      (check-equal? (first heard) "t3")
      (check-equal? (list (reply-calls b) (reply-stop b) (map (lambda (b) (hash-ref b 'type)) (reply-raw b))) '(() length ("text"))))))

(test-case "chat completions: a call is given when the next one begins"
  (define (chunk delta [why (json-null)]) (hasheq 'choices (list (hasheq 'index 0 'delta delta 'finish_reason why))))
  (define (part i . fields) (chunk (hasheq 'tool_calls (list (hash-set (apply hasheq fields) 'index i)))))
  (with-server (list (events (part 0 'function (hasheq 'name "look" 'arguments "{\"at\":")) (part 0 'function (hasheq 'arguments "1}"))
                             (part 1 'id "c2" 'function (hasheq 'name "look" 'arguments "{}")) (chunk (hasheq) "tool_calls") #"[DONE]"))
    (lambda (address _requests)
      (define heard '())
      (define a (ask (open-model address) (list (said "x")) #:system "" #:tools (list look) #:on-call (lambda (c) (set! heard (cons c heard)))))
      (check-equal? heard (list (first (reply-calls a))) "the same call, with the same id")
      (check-equal? (length (reply-calls a)) 2))))
