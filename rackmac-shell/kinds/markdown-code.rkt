#lang racket/base
;; Runs the block of code at the caret and puts what it prints below it (rackmac #770). A note may come from anybody, so nothing here happens by itself: only the command run-code-block
;; runs anything, and it asks before it runs a text that the person has not allowed yet. Opening, showing, changing or saving a note never gets here.
(require racket/list racket/string
         (only-in "../../rally/rally/main.rkt" ask-choice call-soon signal signal-peek signal-ref signal-set!) (only-in "../../rally/rally/editor.rkt" rope->string sel-range-from selection-cursor selection-main)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-text)
         (prefix-in md: "../../rackmac-markdown/main.rkt")
         "../code-approvals.rkt" "../code-runner.rkt" (only-in "../commands.rkt" read-only-document?) "../files.rkt" (only-in "../folders.rkt" all-notes-folders) "../menus.rkt" "../workspace.rkt"
         (only-in "markdown-chart.rkt" closed-block-of?) "markdown-parse.rkt")
(provide run-code-block stop-code-block forget-allowed-code)

(define here (in-kind 'markdown))
(define (in-note? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (eq? (document-record-kind record) 'markdown) (not (read-only-document? record))))
(define (caret ctx) (sel-range-from (selection-main (or (view-state-selection (view-of (context-workspace ctx) (context-view ctx))) (selection-cursor 0)))))
(define (tell! words) (change-workspace! (message-change (make-message words #:level 'warning))))

(define (language-of b) (and (md:block? b) (findf (lambda (l) (closed-block-of? b l)) code-languages)))
(define (code-of text b) (string-join (for/list ([l (in-list (md:code-block-lines b))]) (string-append (make-string (third l) #\space) (string-trim (substring text (first l) (second l)) #px"[\r\n]+" #:left? #f))) "\n"))
(define (blocks-of value) (md:document-children (parsed value)))
(define (block-here ctx)
  (define at (caret ctx))
  (findf (lambda (b) (and (language-of b) (<= (md:block-start b) at (md:block-end b)))) (blocks-of (context-value ctx))))

(define running (signal #f))      ; what stops the code that runs, or #f. One at a time

;; ---- the commands -----------------------------------------------------------------------------------

(define-command (run-code-block)
  #:title "&Run Code Block" #:repeatable? #f #:applies in-note? #:scope here
  #:help "Runs the block of Racket or Python at the caret and puts what it prints below it. Rackmac asks before it runs a code for the first time. The code cannot reach your files or the network."
  (let ([b (block-here ctx)] [view (context-view ctx)])
    (unless b (raise-user-error "There is no code to run at the caret. Click in a block that starts with ```racket or ```python."))
    (when (signal-peek running) (raise-user-error "Other code is still running. Choose Stop Code first."))
    (define language (language-of b))
    ;; what is shown, what is allowed and what runs is this one string
    (define code (string->immutable-string (code-of (rope->string (document-text (context-value ctx))) b)))
    (when (string=? "" (string-trim code)) (raise-user-error "The block is empty."))
    (define its-place (place-of (context-value ctx) language code b))
    (call-soon
     (lambda ()
       (define (go!) (start! view language code its-place))
       (if (code-allowed? language code)
           (go!)
           (ask-choice #f (format "Run this ~a code?" (language-name language)) '("Run" "Don\u2019t Run")
                       (lambda (answer) (when (eqv? answer 0) (allow-code! language code) (go!)))
                       #:default 1
                       #:detail (string-append (shown code) "\n\nIt runs apart from Rackmac. It cannot read or change your files, use the network or start other programs. "
                                               "What it prints goes into the note.\n\nRackmac will not ask again for this same code.")))))))

;; For the question: every character that could hide something is written out, and of a long one it is said how much is left out.
(define (shown code)
  (define lines (string-split code "\n" #:trim? #f))
  (define visible (map (lambda (l) (regexp-replace* #px"(?!\t)(?:\\p{Cc}|\\p{Cf}|[\u2028\u2029])" (if (> (string-length l) 300) (string-append (substring l 0 300) (format " \u2026 (~a more characters)" (- (string-length l) 300))) l)
                                                    (lambda (c) (format "\\u{~a}" (number->string (char->integer (string-ref c 0)) 16))))) lines))
  (define most 24)
  (if (> (length lines) most)
      (string-append (string-join (take visible most) "\n") (format "\n\u2026 and ~a more lines, which you can read in the note." (- (length lines) most)))
      (string-join visible "\n")))

(define (start! view language code its-place)
  (cond
    [(signal-peek running) (tell! "Other code is still running.")]
    [else
     (signal-set! running void)
     (define stop ((code-runner) language code #:private (all-notes-folders)
                   #:on-end (lambda (printed why)
                              (call-soon (lambda ()
                                           (signal-set! running #f)
                                           (put-result! view language code its-place printed why))))))
     (when (signal-peek running) (signal-set! running stop))
     (change-workspace! (message-change (make-message (format "The ~a code is running." (language-name language)))))]))

(define-command (stop-code-block)
  #:title "Stop C&ode" #:help "Ends the code from a note that is running." #:repeatable? #f #:applies (lambda (_ctx) (and (signal-ref running) #t))
  (call-soon (lambda () (let ([stop (signal-peek running)]) (when stop (stop))))))
(define-command (forget-allowed-code)
  #:title "Ask Again Before Running Code" #:help "Forgets which code in your notes you allowed to run, so that Rackmac asks for each again." #:repeatable? #f
  (call-soon (lambda () (forget-allowed-code!) (change-workspace! (message-change (make-message "Rackmac asks again before it runs code from a note."))))))

;; ---- the result -------------------------------------------------------------------------------------

;; Which one of the blocks with this same code it is.
(define (same-ones value language code)
  (define text (rope->string (document-text value)))
  (filter (lambda (b) (and (equal? language (language-of b)) (string=? code (code-of text b)))) (blocks-of value)))
(define (place-of value language code b) (or (index-of (map md:block-start (same-ones value language code)) (md:block-start b)) 0))

;; As a block that is called `result`, in a fence that nothing in it can end: whatever was printed is only text there, never a task, a view or a heading.
(define (result-block printed why break)
  (define words (let ([p (clean-output printed)]) (string-join (filter (lambda (s) (not (string=? s ""))) (list p (or why (if (string=? p "") "(nothing was printed)" "")))) "\n")))
  (define fence (make-string (add1 (apply max 2 (map string-length (regexp-match* #rx"`+" words)))) #\`))
  (string-append fence "result" break (string-replace words "\n" break) break fence))

(define (put-result! view language code its-place printed why)
  (define record (view-record (signal-peek workspace-signal) view))
  (define value (and record (eq? (document-record-kind record) 'markdown) (not (read-only-document? record)) (document-record-value record)))
  (define same (if value (same-ones value language code) '()))
  (cond
    [(>= its-place (length same)) (tell! "The code ended, but its block was changed or closed, so the result was not put into the note.")]
    [else
     (define b (list-ref same its-place))
     (define text (rope->string (document-text value)))
     (define break (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
     (define new (result-block printed why break))
     (define next (cond [(memf (lambda (o) (= (md:block-start o) (md:block-start b))) (blocks-of value)) => (lambda (l) (and (pair? (rest l)) (second l)))] [else #f]))
     (define-values (from to put)
       (cond [(and next (md:code-block? next) (closed-block-of? next "result"))
              (define end (md:block-end next))
              (values (md:block-start next) end (if (regexp-match? #rx"\n$" (substring text (md:block-start next) end)) (string-append new break) new))]
             [else
              (define end (md:block-end b))
              (define ended? (regexp-match? #rx"\n$" (substring text (md:block-start b) end)))
              (define after (substring text end (min (string-length text) (+ end 4))))
              (values end end (string-append (if ended? break (string-append break break)) new
                                             (cond [(string=? after "") break] [ended? (string-append break (if (regexp-match? #px"^[ \t]*\r?\n" after) "" break))] [else ""])))]))
     (unless (memq (run-from-window! view 'replace-text (list (list from to put)) (document-record-version record)) '(done running))
       (tell! "The code ended, but the result could not be put into the note."))
     (when why (tell! why))]))

(for ([item (in-list '((run-code-block 55 10) (stop-code-block 55 20) (forget-allowed-code 55 30)))])
  (void (register! 'menu-item (first item) (menu-item (first item) 'format (second item) (third item)) #:scope here)))
