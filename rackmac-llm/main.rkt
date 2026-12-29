#lang racket/base
;; Asking a language model: Claude, by Anthropic's service or through a Claude Code on this computer, or any model behind OpenAI's chat completions, such as an open-weight one on this computer. It knows nothing of an
;; editor: whoever asks says which tools there are, runs them, and asks again with what they gave.
;;
;;   (ask (model 'openai "http://localhost:11434/v1" "qwen3" #f) #:system "Answer briefly." (list (said "What is a rope?")) #:on-text display)
;;
;; It waits for the answer, on the thread that asks. To stop, end the custodian that the thread runs in. A failure is an exn:fail:user whose message is for the
;; person, and never has the key in it.
(require json racket/contract/base "private/anthropic.rkt" "private/claude-code.rkt" "private/data.rkt" "private/http.rkt" "private/openai.rkt")
(define key/c (and/c string? #px"^[!-~]+$"))     ; so that it cannot add a line to the request
(define name/c (and/c string? #px"^[a-zA-Z0-9_-]{1,64}$"))
(provide
 (contract-out
  [struct tool-description ([name name/c] [help string?] [schema hash?])]
  [struct tool-call ([id string?] [name string?] [input (or/c #f hash?)])]
  [struct tool-result ([id string?] [text string?] [error? boolean?])]
  [struct said ([text string?])]
  [struct reply ([text string?] [calls (listof tool-call?)] [stop (or/c 'end 'tools 'length 'refused)] [raw jsexpr?])]
  [struct results ([all (non-empty-listof tool-result?)])]
  [struct model ([service (or/c 'anthropic 'openai 'claude-code)] [address string?] [name string?] [key (or/c #f key/c)])]
  [anthropic-address string?]
  ;; on-text: is given each piece of the answer's text as it comes. on-call: is given a call as soon as it is written, on the same thread, while the rest of the
  ;; answer is still being written; not each of them, and one that it was given is not among the reply's calls when the answer was cut off after it or another model took over.
  [ask (->* (model? (non-empty-listof (or/c said? reply? results?)) #:system string?) (#:tools (listof tool-description?) #:on-text (-> string? any) #:on-call (-> tool-call? any)) reply?)]
  ;; The instructions as they go to that model: Claude Code is told of the tools and of their form in words, so they are in it.
  [system-for-model (-> model? string? (listof tool-description?) string?)]
  [models-at (-> model? (listof string?))]                 ; the names of those that an 'openai one's address has
  [address-problem (-> string? (or/c #f string?))]         ; why nothing can be sent there, or #f
  ;; Whether what is said to the model stays on this computer. The program there may still send it on: Ollama does for a model whose name ends in cloud, which
  ;; is seen here; another program's doing so is not.
  [stays-here? (-> model? boolean?)]))

(define anthropic-address "https://api.anthropic.com/v1")
(define (ask m turns #:system system #:tools [tools '()] #:on-text [on-text void] #:on-call [on-call void])
  ((case (model-service m) [(anthropic) ask-anthropic] [(claude-code) ask-claude-code] [else ask-openai]) m system tools turns on-text on-call))
(define (system-for-model m system tools)
  (if (eq? (model-service m) 'claude-code) (claude-code-system system tools "(another code each time)") system))
(define (models-at m) (openai-models m))
(define (stays-here? m) (and (not (eq? (model-service m) 'claude-code)) (on-this-computer? (model-address m)) (not (regexp-match? #rx"(?i:cloud)$" (model-name m)))))
