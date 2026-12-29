#lang racket/base
;; Changing a part of the person's while it goes on (docs/REDESIGN.md §3.10): the definition at the caret, or what is selected, is run inside the part that the file belongs
;; to, and is used from then on by all that uses the one before. As in the console, choosing it is the approval (docs/TRUST.md §8), so only the person can: a command
;; that another part or the assistant runs is refused. It runs with what the part was given, and no more.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" ask-choice call-soon)
         (only-in "../rally/rally/editor.rkt" rope->string sel-range-from sel-range-head sel-range-to selection-main)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text)
         "compare-window.rkt" "error-place.rkt" "menus.rkt" (only-in "own-command.rkt" its-part) "parts.rkt" "start.rkt" "stop.rkt" "window.rkt" "workspace.rkt")
(provide run-this-definition
         (contract-out
          [changes-in-place (-> symbol? (listof live-change?))]              ; those of the person's part with this id, the newest first
          [compare-change! (-> live-change? void?)]                          ; with what it was when the part was loaded
          [put-back! (-> symbol? live-change? void?)]))                      ; raises what went wrong

(define (loaded id) (findf (lambda (o) (and (eq? (owner-id o) id) (memq (owner-from o) '(person installed)))) (loaded-owners)))
(define (changes-in-place id) (let ([o (loaded id)]) (if o (live-changes o) '())))
(define (compare-change! c)
  (compare-texts! "Now" (live-change-text c) "When it was loaded" (or (live-change-before c) "") #:language 'racket))
(define (put-back! id c)
  (define o (loaded id))
  (define wrong (and o (take-back-change! o c)))
  (when wrong (raise-user-error (car wrong))))

;; ---- running it -------------------------------------------------------------------------------------

(define running #f)       ; the thread of the last one
(also-stops! (lambda () (when running (kill-thread running))) #:by-escape? #f)

(define (tell! words #:level [level 'info]) (change-workspace! (message-change (make-message words #:level level))))

;; What to run: (list name from to), of the selection when there is one.
(define (chosen-in ctx text)
  (define its (view-of (context-workspace ctx) (context-view ctx)))
  (define range (selection-main (view-state-selection its)))
  (define-values (from to) (values (sel-range-from range) (sel-range-to range)))
  (cond [(< from to) (list #f from to)]
        [(form-around text (sel-range-head range))]
        [else (raise-user-error "The caret is in no definition. Put it in one, or select what to run.")]))

(define-command (run-this-definition)
  #:title "Run This &Definition" #:repeatable? #f #:scope (in-kind 'code)
  #:help "Puts the definition at the caret, or what is selected, to use in your part while the part goes on. What it was before can be had back in Tools > Parts."
  #:applies (lambda (ctx) (and (not (safe-mode?)) (its-part ctx) #t))
  (let ([folder (its-part ctx)] [file (document-record-source (context-record ctx))] [text (rope->string (document-text (context-value ctx)))])
    (unless (eq? (context-caller ctx) 'person) (raise-user-error "Only you can have a definition run in a part, by choosing it yourself."))
    (define its (findf (lambda (p) (equal? (own-part-path p) folder)) (own-parts)))
    (define o (and its (loaded (own-part-id its))))
    (unless (and o (equal? (owner-source o) folder)) (raise-user-error "This part is not on. Choose Tools > Load This Part first."))
    (define name (path->string (file-name-from-path file)))
    ;; the person's version of one definition stands in a file of its own, and is run where Rackmac's own is
    (define changed (findf (lambda (p) (string=? (patch-file p) name)) (map car (own-part-patches its))))
    (define-values (what from to) (apply values (chosen-in ctx text)))
    (when (eq? what 'start) (raise-user-error "What start does is done when the part is loaded. Choose Tools > Load This Part."))
    (define words (substring text from to))
    (define line (add1 (for/sum ([c (in-string text 0 from)]) (if (char=? c #\newline) 1 0))))
    (when running (kill-thread running))
    (set! running
          (thread
           (lambda ()
             (define out (open-output-string))
             (define wrong
               (with-handlers ([exn:fail? (lambda (e) (cons (exn-message e) #f))])
                 (try-in-part o words out #:module (if changed (patch-module changed) name) #:source name #:line line)))
             (define said (string-trim (get-output-string out)))
             (call-soon (lambda () (if wrong (told-wrong! folder wrong) (told-done! what said)))))))
    (void)))
(define (told-done! what said)
  (define shown (if (> (string-length said) 500) (string-append (substring said 0 500) "\u2026") said))
  (tell! (cond [what (string-append (format "\u201C~a\u201D is used as it is now." what) (if (string=? shown "") "" (string-append " " shown)))]
               [(string=? shown "") "Done."]
               [else shown])))
(define (told-wrong! folder wrong)
  (define place (and (cdr wrong) (error-place folder (cdr wrong))))
  (ask-choice (open-shell!) "That did not work. The part goes on as it was." (if place (list "OK" (place-button place)) '("OK"))
              (lambda (answer) (when (eqv? answer 1) (show-error-place! place)))
              #:detail (car wrong) #:default 0))

(void (register! 'menu-item 'run-this-definition (menu-item (list 'when-it-applies 'run-this-definition) 'tools 20 19) #:scope (in-kind 'code))
      (register! 'menu-item 'context-run-this-definition (menu-item (list 'when-it-applies 'run-this-definition) 'context 6 20) #:scope (in-kind 'code))
      (register! 'key-binding (key-chord "Mod+Alt+Enter") (invocation-template 'run-this-definition '()) #:scope (in-kind 'code)))
