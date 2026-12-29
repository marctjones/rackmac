#lang racket/base
;; OpenAI's chat completions, which Ollama, llama.cpp, LM Studio, vLLM and most services with open-weight models speak too.
(require json racket/list racket/match racket/string "data.rkt" "http.rkt")
(provide ask-openai openai-models)

(define (key-header m) (if (model-key m) (list (string-append "Authorization: Bearer " (model-key m))) '()))

(define (ask-openai m system tools turns on-text on-call)
  (define body
    (let ([b (hasheq 'model (model-name m) 'stream #t 'messages (cons (hasheq 'role "system" 'content system) (append-map turn->json turns)))])
      (if (null? tools) b (hash-set b 'tools (map tool->json tools)))))
  (define text '())                 ; the newest first
  (define calls (make-hasheqv))     ; index -> (list id name pieces of its arguments), the newest first
  (define finish #f)
  (define (id-of id index) (or id (format "call-~a-~a" (length turns) index)))
  (define (call-of its index)
    (match-define (list id name pieces) its)
    (define written (string-append* (reverse pieces)))
    (tool-call (id-of id index) (or name "") (if (string=? written "") (hasheq) (read-object written))))
  (define (heard e)
    (when (hash-has-key? e 'error)
      (define x (hash-ref e 'error))
      (raise-user-error (format "The model stopped with an error: ~a" (if (hash? x) (hash-ref x 'message "") x))))
    (match (hash-ref e 'choices '())
      [(cons c _)
       (define d (or-empty (hash-ref c 'delta (hasheq))))
       (define t (hash-ref d 'content #f))
       (when (and (string? t) (non-empty-string? t)) (set! text (cons t text)) (on-text t))
       (for ([call (in-list (let ([l (hash-ref d 'tool_calls '())]) (if (list? l) l '())))] [n (in-naturals)])
         (define f (or-empty (hash-ref call 'function (hasheq))))
         (define (or-before v before) (if (and (string? v) (non-empty-string? v)) v before))
         (define index (hash-ref call 'index n))
         ;; one is written whole when the next begins
         (unless (hash-has-key? calls index)
           (define before (for/fold ([before #f]) ([i (in-hash-keys calls)]) (if before (max before i) i)))
           (define c (and before (call-of (hash-ref calls before) before)))
           (when (and c (tool-call-input c)) (on-call c)))
         (hash-update! calls index
                       (match-lambda [(list id name pieces) (list (or-before (hash-ref call 'id #f) id) (or-before (hash-ref f 'name #f) name) (cons (or-before (hash-ref f 'arguments #f) "") pieces))])
                       (list #f #f '())))
       (define why (hash-ref c 'finish_reason #f))
       (when (string? why) (set! finish why))]
      [_ (void)]))
  (post-for-events (model-address m) "/chat/completions" (key-header m) body heard)
  (unless finish (raise-user-error "The connection to the model was cut off before the answer was complete."))
  (define whole (string-append* (reverse text)))
  (define made
    (for/list ([i (in-list (sort (hash-keys calls) <))])
      (match-define (list id name pieces) (hash-ref calls i))
      (list (id-of id i) (or name "") (string-append* (reverse pieces)))))
  (define cut? (equal? finish "length"))
  (define raw
    (let ([r (hasheq 'role "assistant" 'content whole)])
      (if (or cut? (null? made)) r
          (hash-set r 'tool_calls (for/list ([c (in-list made)])
                                    (hasheq 'id (first c) 'type "function"
                                            'function (hasheq 'name (second c) 'arguments (if (read-object (third c)) (third c) "{}"))))))))
  (reply whole
         (if cut? '() (for/list ([c (in-list made)]) (tool-call (first c) (second c) (if (string=? (third c) "") (hasheq) (read-object (third c))))))
         (cond [cut? 'length] [(equal? finish "content_filter") 'refused] [(pair? made) 'tools] [else 'end])
         raw))

;; The names of the models that are there.
(define (openai-models m)
  (define answer (get-json (model-address m) "/models" (key-header m)))
  (for*/list ([d (in-list (if (hash? answer) (hash-ref answer 'data '()) '()))] [id (in-value (hash-ref d 'id #f))] #:when (string? id)) id))

(define (or-empty v) (if (hash? v) v (hasheq)))
(define (tool->json t)
  (hasheq 'type "function" 'function (hasheq 'name (tool-description-name t) 'description (tool-description-help t) 'parameters (tool-description-schema t))))
(define (turn->json t)
  (match t
    [(said text) (list (hasheq 'role "user" 'content text))]
    [(reply _ _ _ raw) (list raw)]
    [(results all)
     (for/list ([r (in-list all)])
       (hasheq 'role "tool" 'tool_call_id (tool-result-id r) 'content (if (tool-result-error? r) (string-append "Error: " (tool-result-text r)) (tool-result-text r))))]))
(define (read-object s) (with-handlers ([exn:fail? (lambda (_) #f)]) (let ([v (string->jsexpr s)]) (and (hash? v) v))))
