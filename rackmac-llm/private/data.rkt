#lang racket/base
;; What is said to a language model and what comes back, as data that no service's own form shows in (main.rkt).
(provide (all-defined-out))

;; name: letters, digits, _ and -. help: when to use it, for the model. schema: the JSON Schema of its input, as json.rkt writes it.
(struct tool-description (name help schema) #:transparent)
;; input: a hash, or #f when the model wrote what is no JSON object.
(struct tool-call (id name input) #:transparent)
(struct tool-result (id text error?) #:transparent)

;; A conversation is a list of these three, oldest first: what the person said, what the model said, and what the tools gave that it called.
(struct said (text) #:transparent)
;; stop: 'end, 'tools when it waits for the results of its calls, 'length when it was cut off, or 'refused. raw: the turn as the service sent it, which goes
;; back to the service as it is: some of it, such as Claude's thinking, is refused when a byte of it differs.
(struct reply (text calls stop raw) #:transparent)
(struct results (all) #:transparent)

;; service: 'anthropic, or 'openai for any program or service that speaks OpenAI's chat completions, as those that run open-weight models do.
;; Or 'claude-code, the program of that name on this computer: then address is the path to it, and an empty name is for the model that it uses by itself.
;; address: up to before /messages or /chat/completions. key: a string or #f. It is never in a message of this library's, nor in how a model prints.
(struct model (service address name key)
  #:property prop:custom-write (lambda (m port _mode) (fprintf port "#<model:~a at ~a>" (model-name m) (model-address m))))
