#lang racket/base
;; Which model the assistant asks, as the person chose it in Settings, and the key for it, which is in the system's own store of secrets and nowhere else: not in
;; the settings, not in a file, not in the log, and no part is given it (docs/ASSISTANT.md).
(require racket/contract/base racket/string net/url-string net/url-structs
         (only-in "../rally/rally/main.rkt" button column open-window row text text-field signal signal-peek signal-set! signal-view window-close!)
         (only-in "../rally/rally/platform/credentials.rkt" credential-ref credential-remove! credential-set!)
         "../rackmac-kernel/main.rkt" "../rackmac-llm/turns.rkt" "application.rkt" "entries.rkt" "late.rkt" "look.rkt" "menus.rkt" "settings.rkt")
(require-late "../rackmac-llm/main.rkt" address-problem stays-here?)
(provide
 (contract-out
  [chosen-model (-> model?)]                      ; without its key; raises, in words for the person, when there is none that can be asked
  [with-key (-> model? model?)]                   ; to ask it with
  [where-it-goes (-> (or/c #f model?) string?)]   ; what is said to it goes there: said before the first question, and with What Was Sent
  [where-in-short (-> (or/c #f model?) string?)]  ; the same in a few words, which always show
  [same-model? (-> model? model? boolean?)]
  [set-key! (-> string? (or/c #f string?) void?)]))  ; for an address; #f takes it away

(define (declare! name contract default doc) (void (register! 'setting name (make-setting-spec name contract default #:doc doc #:scopes '(everywhere)))))
(declare! 'assistant.service (or/c 'none 'anthropic 'claude-code 'openai) 'none "Which model the assistant asks: none, Claude with a key, Claude through the Claude Code on this computer, or one behind an address of yours.")
(declare! 'assistant.claude-model string? "claude-opus-5-6" "Which Claude model the assistant asks.")
(declare! 'assistant.claude-code-model string? "" "Which model Claude Code is asked for. Empty: the one that it uses by itself.")
(declare! 'assistant.address string? "http://localhost:11434/v1" "Where the assistant's other model is: the address of a program or a service that speaks OpenAI's chat completions.")
(declare! 'assistant.model string? "" "The name of the assistant's other model, as the program or the service at the address calls it.")

(define (address-now) (if (eq? (setting-now 'assistant.service) 'anthropic) anthropic-address (string-trim (setting-now 'assistant.address))))
(define (chosen-model)
  (define service (setting-now 'assistant.service))
  (case service
    [(none) (raise-user-error "No model is chosen yet. Choose one in Settings, under Assistant.")]
    [(claude-code) (model 'claude-code (path->string (claude-code)) (string-trim (setting-now 'assistant.claude-code-model)) #f)]
    [else (model-at-address service)]))
;; The program that the person installed, where its installers put it: an application that was not started from a terminal has a short PATH on macOS. There is no
;; setting for the place, since whatever changed that would choose a program that Rackmac runs.
(define (claude-code)
  (define home (find-system-path 'home-dir))
  (define windows? (eq? (system-type 'os) 'windows))
  (or (find-executable-path (if windows? "claude.exe" "claude"))
      (for/first ([p (in-list (if windows?
                                  (list (build-path home ".local" "bin" "claude.exe"))
                                  (list (build-path home ".local" "bin" "claude") (build-path home ".claude" "local" "claude") "/opt/homebrew/bin/claude" "/usr/local/bin/claude")))]
                  #:when (file-exists? p))
        (if (path? p) p (string->path p)))
      (raise-user-error "Claude Code was not found on this computer. Install it and sign in to it first, or choose another model in Settings, under Assistant.")))
(define (model-at-address service)
  (define address (address-now))
  (define problem (address-problem address))
  (when problem (raise-user-error problem))
  (define name (string-trim (setting-now (if (eq? service 'anthropic) 'assistant.claude-model 'assistant.model))))
  (when (string=? name "") (raise-user-error "Give the name of the model in Settings, under Assistant."))
  (model service address name #f))
;; The store may ask the person or take a moment, so it is asked only when something is sent. A model on this computer goes on without a store.
(define (with-key m) (if (eq? (model-service m) 'claude-code) m (with-its-key m)))      ; which signs in by itself
(define (with-its-key m)
  (define key (if (address-on-this-computer? m) (with-handlers ([exn:fail:user? (lambda (_) #f)]) (key-of (model-address m))) (key-of (model-address m))))
  (when (and (eq? (model-service m) 'anthropic) (not key)) (raise-user-error "Claude needs a key of yours. Put it in with Settings, Assistant, Key."))
  (struct-copy model m [key key]))
(define (same-model? a b)
  (and (eq? (model-service a) (model-service b)) (equal? (model-address a) (model-address b)) (equal? (model-name a) (model-name b))))

(define (host-of address) (url-host (string->url address)))
(define (where-it-goes m)
  (cond [(not m)
         (define why (with-handlers ([exn:fail:user? exn-message]) (chosen-model) "No model is chosen."))
         (string-append why " Until then nothing is sent anywhere.")]
        [(eq? (model-service m) 'claude-code)
         "What you ask and what it reads leaves this computer: Claude Code sends it to Anthropic, or wherever you set it up to, as the account that you signed in to there."]
        [(stays-here? m) (format "What you ask and what it reads goes to ~a, by the program at ~a on this computer." (model-name m) (model-address m))]
        [(address-on-this-computer? m) (format "~a is a cloud model: what you ask and what it reads leaves this computer, through the program at ~a." (model-name m) (model-address m))]
        [else (format "What you ask and what it reads leaves this computer and goes to ~a, for ~a." (host-of (model-address m)) (model-name m))]))
(define (where-in-short m)
  (cond [(not m) (where-it-goes m)]
        [(eq? (model-service m) 'claude-code) "Leaves this computer, through Claude Code."]
        [(stays-here? m) (format "Stays on this computer: ~a." (model-name m))]
        [(address-on-this-computer? m) (format "Leaves this computer: ~a is a cloud model." (model-name m))]
        [else (format "Leaves this computer, to ~a." (host-of (model-address m)))]))
(define (address-on-this-computer? m) (stays-here? (struct-copy model m [name "x"])))

;; ---- the key --------------------------------------------------------------------------------------------

;; One for each host, so that a key never goes to an address it was not given for.
(define (account address) (string-append "assistant key for " (host-of address)))
(define (store-problem e) (raise-user-error (format "The system's store of secrets could not be used: ~a" (exn-message e))))
(define (key-of address) (with-handlers ([exn:fail? store-problem]) (credential-ref application-name (account address))))
(define (set-key! address key)
  (with-handlers ([exn:fail? store-problem])
    (if key (credential-set! application-name (account address) key) (void (credential-remove! application-name (account address))))))

;; What is typed is neither shown nor kept in a setting. A key is one word: anything else is a slip of the hand, and is not repeated in what is said of it.
(define (ask-for-key! owner)
  (define typed (signal ""))
  (define problem (signal #f))
  (define address (address-now))
  (define own-sign-in? (eq? (setting-now 'assistant.service) 'claude-code))
  (define (try! thunk) (with-handlers ([exn:fail:user? (lambda (e) (signal-set! problem (exn-message e)))]) (thunk) (window-close! window)))
  (define (keep!)
    (define key (string-trim (signal-peek typed)))
    (if (regexp-match? #px"^[!-~]+$" key) (try! (lambda () (set-key! address key))) (signal-set! problem "That is no key. It is one word, without spaces.")))
  (define its-problem
    (if own-sign-in? "Claude Code takes no key here: you sign in to it yourself, in a terminal. Rackmac does not see that sign-in." (address-problem address)))
  (define window
    (open-window
     (if its-problem
         (column #:padding 20 #:gap 12 (text its-problem #:wrap? #t) (button "Close" #:action (lambda () (window-close! window))))
         (column #:padding 20 #:gap 12 #:align 'stretch
                 (text (format "The key for ~a" (host-of address)) #:style-class 'heading)
                 (text "It is kept in this system\u2019s own store of secrets, and is sent to that address only." #:wrap? #t)
                 (text-field typed #:name "Key" #:obscured? #t #:on-change (lambda (s) (signal-set! typed s)))
                 (signal-view problem (lambda (p) (text (or p "") #:wrap? #t)))
                 (row #:gap 8 (button "Remove the Key" #:action (lambda () (try! (lambda () (set-key! address #f))))) (column #:grow 1)
                      (button "Cancel" #:action (lambda () (window-close! window))) (button "Keep" #:action keep!))))
     #:title "Key" #:width 460 #:height 260 #:menu-bar? #f #:follow-appearance window-theme #:owner owner))
  (void))

;; ---- in Settings -----------------------------------------------------------------------------------------

(define (line! name label help order control) (void (register! 'settings-item name (settings-item label help "Assistant" order control))))
(line! 'assistant.service "Model" "Nothing is sent anywhere before you choose one and press Send. Claude runs on Anthropic\u2019s computers: with a key of yours, or through a Claude Code that you installed and signed in to yourself. For a model on this computer, choose the address." 80
       '(choice (none . "None") (anthropic . "Claude, with an API key") (claude-code . "Claude, through Claude Code on this computer") (openai . "At the address below")))
(line! 'assistant.claude-model "Claude model" "Such as claude-opus-5-6. Anthropic keeps what is sent to that one for 30 days." 81 'text)
(line! 'assistant.claude-code-model "Model in Claude Code" "Such as opus or sonnet. Empty: the one that Claude Code uses by itself." 82 'text)
(line! 'assistant.address "Address" "Of a program or a service that speaks OpenAI\u2019s chat completions. Ollama on this computer is at http://localhost:11434/v1." 83 'text)
(line! 'assistant.model "Model at the address" "Its name, as that program or service calls it." 84 'text)
(line! 'assistant.key "Key" "For the model chosen above. A model on this computer mostly needs none." 85 (list 'button "Key\u2026" ask-for-key!))
