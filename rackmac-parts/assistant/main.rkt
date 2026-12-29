#lang rackmac/part
;; The Assistant's panel and menu (rackmac #969, docs/ASSISTANT.md). It shows the conversation, where it goes and what the assistant may do, and passes on what is
;; asked. The service `assistant` has the conversation. What the assistant may do is decided there and in windows of Rackmac's own, so a copy of this part can
;; look and work differently and can allow nothing.
(require rackmac/editor rackmac/elements rackmac/shell racket/list racket/string)
(provide start)

(define (start _grants)
  (define (now) (call-service 'assistant 'now))
  (define shown (signal (now)))
  (define asked-for? (box #f))      ; whether the person has just asked for the panel, which then has the keyboard where one types
  (register! 'assistant-listener 'assistant (lambda () (signal-post! shown (now))))
  (register! 'panel 'assistant (panel "Assistant" 'right (element-view "Assistant" (lambda () (signal-set! shown (now)) (assistant-panel shown asked-for?)))))
  (register! 'command 'show-assistant
             (make-command 'show-assistant (lambda (ctx) (set-box! asked-for? #t) (run-named-command 'show-panel ctx 'assistant) (void))
                           #:title "&Show the Assistant" #:help "Opens the panel in which you ask the assistant." #:repeatable? #f))
  (register! 'menu 'assistant (menu-title "&Assistant" 65))
  (for ([name (in-list '(show-assistant assistant-undo-changes assistant-redo-changes assistant-keep-changes assistant-next-change assistant-show-sent assistant-add-document assistant-remove-documents assistant-new assistant-read-only assistant-programming))]
        [group (in-list '(10 15 15 15 15 18 20 20 30 30 30))] [order (in-naturals)])
    (register! 'menu-item name (menu-item name 'assistant group order))))

(define (part-of key) (lambda (now) (hash-ref now key)))
(define (who->words who) (case who [(person) "You"] [(assistant) "Assistant"] [else "Rackmac"]))
(define (as-text now)
  (define lines (hash-ref now 'lines))
  (if (null? lines)
      (string-append (hash-ref now 'level-words) "\n\n" (hash-ref now 'where) "\n\nAsk something below.")
      (string-join (for/list ([l (in-list lines)]) (string-append (who->words (car l)) "\n" (cdr l))) "\n\n")))
(define (documents-in-words now)
  (define names (hash-ref now 'documents))
  (if (null? names) "It can read no document." (string-append "It can read: " (string-join names ", "))))
(define (state-in-words now)
  (define doing (hash-ref now 'doing))
  (cond [(not (hash-ref now 'busy?)) ""] [(not doing) "Answering\u2026"]
        [(and (member doing '("change_document" "change_cells")) (not (hash-ref now 'asks-first?))) "Changing the document\u2026"]
        [(member doing '("change_document" "change_cells" "propose_part" "change_setting" "run_command")) "Waiting for you: a window asks whether to allow a change."]
        [else "Looking something up\u2026"]))

(define (changes-in-words now)
  (string-append "Changed: "
                 (string-join (for/list ([c (in-list (hash-ref now 'changes))]) (format "~a, ~a" (car c) (if (= (cdr c) 1) "1 place" (format "~a places" (cdr c))))) "; ")))

(define (requests-in now state) (filter (lambda (r) (eq? (hash-ref r 'state) state)) (hash-ref now 'requests)))
(define (any-in? state) (lambda (now) (pair? (requests-in now state))))

;; The requests of this conversation that changed something, newest first, each with a button that goes back to before it or on to after it. It takes the
;; place of the conversation, since a panel has no room for both. One alone needs no list: Undo Changes and Redo do the same.
(define (several-requests? now) (let ([all (hash-ref now 'requests)]) (and (pair? all) (pair? (rest all)))))
(define (requests-list shown listing? go!)
  (define listed (signal-map (lambda (now) (hash-ref now 'requests)) shown))
  (define (row-of r newest)
    (define n (hash-ref r 'number))
    (define words (shortened (hash-ref r 'words)))
    (define state (hash-ref r 'state))
    (define where (string-join (hash-ref r 'documents) ", "))
    (column #:gap 2 #:align 'stretch
            (text (if (eq? state 'done) (format "\u201c~a\u201d in ~a" words where) (format "Undone: \u201c~a\u201d in ~a" words where))
                  #:font 'caption #:foreground (if (eq? state 'done) 'text 'text-2) #:wrap? #t)
            (case state
              [(done) (wrap-row (button (if (eqv? n newest) "Undo This" "Undo Back to Here") #:action (go! 'undo-from n)))]
              [(undone) (wrap-row (button "Redo to Here" #:action (go! 'redo-to n)))]
              [else (row)])))
  (scroll-area #:grow 1 #:visible? listing?
    (signal-view listed
                 (lambda (all)
                   (define newest (for/first ([r (in-list all)] #:when (eq? (hash-ref r 'state) 'done)) (hash-ref r 'number)))
                   (apply column #:role 'group #:name "What You Asked the Assistant to Change" #:gap 8 #:align 'stretch
                          (for/list ([r (in-list all)]) (row-of r newest)))))))
(define most-letters 60)
(define (shortened words)
  (define line (string-normalize-spaces words))
  (if (> (string-length line) most-letters) (string-append (substring line 0 most-letters) "\u2026") line))

(define (assistant-panel shown asked-for?)
  (define typed (signal ""))
  (define problem (signal ""))
  (define (try thunk) (signal-set! problem (with-handlers ([exn:fail? exn-message]) (thunk) "")))
  (define (send!) (try (lambda () (call-service 'assistant 'send (string->immutable-string (signal-peek typed))) (signal-set! typed ""))))
  (define (run name) (lambda () (try (lambda () (call-service 'assistant 'do name)))))
  (define busy (signal-map (part-of 'busy?) shown))
  ;; The end stays in view as the answer comes, until the person scrolls away from it.
  (define said "")
  (define conversation (signal (text-document said)))
  (define asked-to-list? (signal #f))
  (define listing? (signal-map (lambda (asked? now) (and asked? (several-requests? now))) asked-to-list? shown))
  (define conversation-view (text-view conversation #:grow 1 #:visible? (signal-map not listing?) #:name "Conversation" #:read-only? #t))
  (define (to-the-end!) (text-view-scroll-to! conversation-view (string-length said)))
  (define (show-words! now)
    (define words (as-text now))
    (define at-end? (text-view-position-rect conversation-view (string-length said)))
    (unless (equal? words said)
      (set! said words)
      (signal-set! conversation (text-document words)))
    ;; Again after the layout: the buttons that come with a change take some of its height.
    (when at-end? (to-the-end!) (element-after-layout! conversation-view to-the-end!)))
  (while-attached! conversation-view (lambda () (show-words! (signal-peek shown)) (signal-observe! shown show-words!)))
  (define question (text-area typed #:name "Ask the Assistant" #:lines 2 #:on-change (lambda (s) (signal-set! typed s))))
  ;; After the window has put the keyboard in the panel, which is on the first button.
  (while-attached! question (lambda ()
                              (when (unbox asked-for?) (set-box! asked-for? #f) (call-soon (lambda () (focus! question))))
                              void))
  (define marked? (signal-map (lambda (now) (pair? (hash-ref now 'changes))) shown))
  (define state (signal-map (lambda (wrong now) (if (string=? wrong "") (state-in-words now) wrong)) problem shown))
  (define (line of) (text (signal-map of shown) #:font 'caption #:foreground 'text-2 #:wrap? #t))
  (column #:grow 1 #:padding 10 #:gap 8 #:align 'stretch
          (row #:gap 2 #:align 'center
               (text (signal-map (lambda (now) (string-append "May use: " (hash-ref now 'level-title))) shown) #:grow 1 #:wrap? #t)
               (icon-button 'document-add #:name "Give This Document" #:action (run 'assistant-add-document))
               (icon-button 'eye #:name "What Was Sent" #:action (run 'assistant-show-sent))
               (icon-button 'add #:name "New Conversation" #:action (run 'assistant-new)))
          (line (part-of 'where-in-short))
          (line documents-in-words)
          conversation-view
          (requests-list shown listing? (lambda (operation n) (lambda () (try (lambda () (call-service 'assistant operation n))))))
          (text (signal-map changes-in-words shown) #:visible? marked? #:live 'polite #:font 'caption #:wrap? #t)
          (wrap-row #:gap 2 #:line-gap 2 #:visible? (signal-map (lambda (now) (or (pair? (hash-ref now 'changes)) ((any-in? 'done) now) ((any-in? 'undone) now))) shown)
                    (button "Undo" #:name "Undo Changes" #:enabled? (signal-map (any-in? 'done) shown) #:action (run 'assistant-undo-changes))
                    (icon-button 'arrow-redo #:name "Redo Changes" #:enabled? (signal-map (any-in? 'undone) shown) #:action (run 'assistant-redo-changes))
                    (icon-button 'arrow-down #:name "Next Change" #:visible? marked? #:action (run 'assistant-next-change))
                    (icon-button 'checkmark #:name "Keep" #:visible? marked? #:action (run 'assistant-keep-changes))
                    (icon-button 'text-bullet-list #:name "Requests" #:visible? (signal-map (lambda (now on?) (and (several-requests? now) (not on?))) shown listing?)
                                 #:action (lambda () (signal-set! asked-to-list? #t)))
                    (icon-button 'chat #:name "Conversation Again" #:visible? listing? #:action (lambda () (signal-set! asked-to-list? #f))))
          (text state #:visible? (signal-map (lambda (words) (not (string=? words ""))) state) #:live 'polite #:font 'caption #:wrap? #t)
          question
          (row #:gap 8
               (column #:grow 1)
               (button "Stop" #:enabled? busy #:action (lambda () (try (lambda () (call-service 'assistant 'stop)))))
               (button "Send" #:enabled? (signal-map not busy) #:action send!))))
