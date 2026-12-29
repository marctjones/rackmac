#lang racket/base
;; What went to the model in a conversation, word for word, for the person to read (docs/ASSISTANT.md).
(require racket/contract/base racket/string json
         (only-in "../rally/rally/main.rkt" call-soon column open-window text window-close! window-closed?)
         (only-in "../rally/rally/editor.rkt" text-document text-view)
         "../rackmac-llm/turns.rkt" "assistant-review.rkt" "look.rkt" "stop.rkt" "window.rkt")
(provide
 (contract-out
  ;; turns: oldest first.
  [sent-in-words (-> string? (listof tool-description?) list? string?)]
  [show-sent! (-> string? string? void?)]))        ; where it went, and what

(define (sent-in-words system tools turns)
  (string-join
   (append
    (list (part "Rackmac, with every question" system))
    (if (null? tools) '()
        (list (part "Tools that it may call" (string-join (for/list ([t (in-list tools)]) (format "~a: ~a" (tool-description-name t) (tool-description-help t))) "\n"))))
    (for/list ([t (in-list turns)])
      (cond [(said? t) (part "You" (said-text t))]
            [(reply? t)
             (part "The model" (string-join (filter non-empty-string?
                                                    (cons (reply-text t) (for/list ([c (in-list (reply-calls t))]) (format "calls ~a with ~a" (tool-call-name c) (jsexpr->string (or (tool-call-input c) (hasheq)))))))
                                            "\n"))]
            [else (string-join (for/list ([r (in-list (results-all t))]) (part (if (tool-result-error? r) "Rackmac, what the call could not do" "Rackmac, what the call gave") (tool-result-text r))) "\n\n")])))
   "\n\n"))
(define (part who words) (string-append "==== " who " ====\n" words))

(define shown #f)
(define (show-sent! where words)
  (call-soon
   (lambda ()
     (when (and shown (not (window-closed? shown))) (window-close! shown))
     (set! shown
           (open-window
            (hear-stop!
             (column #:grow 1 #:padding 20 #:gap 12 #:align 'stretch
                     (text where #:wrap? #t)
                     (text-view (text-document (with-hidden-shown words)) #:grow 1 #:name "What was sent" #:read-only? #t)))
            #:title "What Was Sent to the Model" #:width 640 #:height 560 #:min-width 420 #:min-height 300 #:menu-bar? #f
            #:follow-appearance window-theme #:owner (open-shell!)))))
  (void))
