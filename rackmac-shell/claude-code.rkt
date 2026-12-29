#lang racket/base
;; The connection for Claude Code, or another program with a model (rackmac #969, docs/CLAUDE-CODE.md). It is closed until the person opens it, and closed again
;; when Rackmac ends. A program that comes is asked about by the name that it gives. It can read, and when the person lets it, offer parts; each of these the
;; person sees and allows in Rackmac's own windows, as those of the assistant (assistant-tools.rkt).
;;
;; What comes in can use no window and change no setting: there is no request for that (rally-door.rkt), so it cannot answer what the person is asked. The
;; other end is mcp.rkt, which Claude Code starts.
(require racket/contract/base racket/string
         (only-in "../rally/rally/main.rkt" ask-choice call-soon set-clipboard-text!)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-llm/main.rkt" tool-call tool-result-error? tool-result-text)
         "application.rkt" "assistant-review.rkt" "assistant-tool-list.rkt" "assistant-tools.rkt" "claude-code-bar.rkt" "claude-code-name.rkt" "menus.rkt" "program.rkt" (submod "rally-door.rkt" application)
         "stop.rkt" "workspace.rkt")
(provide claude-code-connection (contract-out [connect-command (-> string?)]))      ; what the person enters once in a terminal

(define home (current-custodian))      ; the program's own: what a command opens would end with the command

;; ---- what a program can ask for ------------------------------------------------------------------------

(define most-refusals 3)
;; free: whether no offer is with the person now. refused: how many they did not allow, one after another. New each time the connection is opened.
(struct offers (free [refused #:mutable]))
(define now (offers (make-semaphore 1) 0))

;; Who asks, for the person to read.
(define (who-asks request)
  (define name (hash-ref request 'client #f))
  (if (member name (clients-now)) (name-shown name) "A program that you let in"))

(define (answer-of t request)
  ;; all that is open may be read: the person was told so when they opened the connection
  (define documents (sort (hash-keys (workspace-documents (current-workspace))) <))
  (define input (let ([v (hash-ref request 'input (hasheq))]) (and (hash? v) v)))
  (parameterize ([asked-by (who-asks request)])
    (run-tool (tool-call "outside" (listed-name t) input) 'programming documents #:from claude-code-list)))

;; One offer at a time, and none after several that were not allowed, so that nobody is asked until they give in.
(define (answer-to-offer t request)
  (define its now)
  (unless (semaphore-try-wait? (offers-free its)) (raise-user-error "The person is still being asked about another offer. Wait for their answer."))
  (dynamic-wind
   void
   (lambda ()
     (when (>= (offers-refused its) most-refusals)
       (raise-user-error "The person did not allow the last offers, so Rackmac shows them no more until they turn the connection off and on again. Ask them what they want."))
     (define answer (answer-of t request))
     (set-offers-refused! its (if (equal? (tool-result-text answer) not-allowed) (add1 (offers-refused its)) 0))
     answer)
   (lambda () (semaphore-post (offers-free its)))))

(define (run t request)
  (define its ((if (listed-asks? t) answer-to-offer answer-of) t request))
  (log-info "rackmac: a program from outside used ~a~a" (listed-name t) (if (tool-result-error? its) ", which did not work" ""))
  (hasheq 'text (tool-result-text its) 'error (tool-result-error? its)))

;; Only a client that was let in to offer parts may ask for more than to read.
(define requests
  (for/hash ([t (in-list claude-code-list)])
    (values (listed-name t) (cons (if (eq? (listed-needs t) 'read) 'read 'act) (lambda (request) (run t request))))))

;; ---- opening and closing it ------------------------------------------------------------------------------

(define what-is-read
  (string-append "It can read all that Rackmac\u2019s window shows and the whole text of every open document, saved or not. What it reads goes to the model that it uses, "
                 "which for Claude Code is at Anthropic or wherever you set it up to be."))

(define (ask-about-client name answer)
  (cond [(keyed-name? name) (ask-person (name-shown name) answer)]
        [else (log-info "rackmac: a program without a key was not let in") (answer 'refuse)]))
(define (ask-person who answer)
  (ask-choice (its-window) (format "Let \u201c~a\u201d into Rackmac?" who) '("Read Only" "Read and Offer Parts" "Refuse")
              (lambda (n) (answer (case n [(0) 'read] [(1) 'act] [else 'refuse]))) #:default 2
              #:detail (string-append what-is-read "\n\nIf it may offer parts, it can also read the code of parts, your own included, and what went wrong in them. You are shown each part that it offers, "
                                      "and nothing of it is put in unless you allow it.\n\nThe name is what the program calls itself. Refuse if you did not just start it.")))

(define (open!)
  (unless (open-connection)
    (set! now (offers (make-semaphore 1) 0))
    (connection-opened!
     (parameterize ([current-custodian home])
       (open-reading-door (lambda () (filter values (list (its-window)))) #:name application-name #:directory (doors-folder) #:ask ask-about-client #:requests requests)))))
;; When it closes, a question about an offer goes with the thread that asks it (in-turn).

;; Stop, and Escape, take back what an offer asks.
(also-stops! (lambda () (unless (sync/timeout 0 (semaphore-peek-evt (offers-free now))) (close-review!))))

(define (quoted s)
  (cond [(regexp-match? #px"^[A-Za-z0-9_./:\\\\=-]+$" s) s]
        [(eq? (system-type 'os) 'windows) (string-append "\"" s "\"")]
        [else (string-append "'" (string-replace s "'" "'\\''") "'")]))
(define (connect-command)
  (string-join (append '("claude" "mcp" "add" "--scope" "user" "rackmac" "--") (map quoted (mcp-program-and-arguments)))))

(define (tell-how!)
  (ask-choice (its-window) "Claude Code can connect to Rackmac now." '("Copy Command" "Done")
              (lambda (n) (when (eqv? n 0) (set-clipboard-text! (connect-command)))) #:default 1
              #:detail (string-append "Once on this computer, Claude Code has to be told of Rackmac. Enter this in a terminal, and then start Claude Code anew:\n\n" (connect-command)
                                      "\n\nWhen it first uses Rackmac, you are asked whether to let it in.")))

(define-command (claude-code-connection)
  #:title "Claude Code Co&nnection\u2026" #:repeatable? #f
  #:help "Lets Claude Code, or another program with a model, read what is open in Rackmac and offer you parts, or ends that."
  ;; only the person's own answer opens it, whoever ran the command
  (call-soon
   (lambda ()
     (cond
       [(getenv "FLATPAK_ID")
        (ask-choice (its-window) "Claude Code cannot reach this Rackmac." '("OK") void #:default 0
                    #:detail "It was installed as a Flatpak, which keeps its files and its network apart from other programs. Install the .deb package to use Claude Code with Rackmac.")]
       [(open-connection)
        (ask-choice (its-window) "Claude Code can connect to Rackmac." '("Turn Off" "Copy Command" "Leave It On")
                    (lambda (n) (case n [(0) (close-connection!)] [(1) (set-clipboard-text! (connect-command))] [else (void)])) #:default 2
                    #:detail what-is-read)]
       [else
        (ask-choice (its-window) "Let Claude Code connect to Rackmac?" '("Turn On" "Cancel")
                    (lambda (n) (when (eqv? n 0) (open!) (tell-how!))) #:default 1
                    #:detail (string-append what-is-read "\n\nIt can change nothing and press nothing. You are asked about each program that comes, and then also whether it may offer you parts. "
                                            "The connection is for programs on this computer only, and ends when you turn it off or quit Rackmac."))]))))
(void (register! 'menu-item 'claude-code-connection (menu-item 'claude-code-connection 'tools 20 40)))
