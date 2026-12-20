#lang racket/base
;; Commands that ask for what they need (ARGS, docs/COMMAND-ARGS-DESIGN.md): argument specs, filling
;; them from values, answers or the palette's own field, cancel, recording and replay. The dialog
;; cases drive the real palette with palette-test.rkt's polling timer: no fixed sleeps, and a watchdog
;; closes the dialog so a regression fails instead of hanging.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/gui/base racket/list racket/port syntax/macro-testing
         "../rackmac/ui/controls/main.rkt"
         "../rackmac/command.rkt" "../rackmac/hook.rkt" "../rackmac/picker.rkt"
         "../rackmac/ext/text-tools/record-actions.rkt" "../rackmac/ext/base/commands.rkt" "../rackmac/ui/palette.rkt"
         "../rackmac/note-source.rkt" "../rackmac/owner.rkt"
         (prefix-in api: (only-in "../rackmac/api.rkt" ask-choice)))

;; ---- the commands under test -------------------------------------------------------------------

(define ran '())                       ; what the commands under test were run with, newest first
(define (ran!) (begin0 (reverse ran) (set! ran '())))

(define-command (args-file-matter [name (ask-choice "Matter" (lambda () '("Acme" "Roe v. Doe"))
                                                    #:allow-new? #t #:describe "a matter")]
                                  [copies (ask-number "Copies" #:min 1 #:max (lambda () 9))])
  #:title "Zebra Quokka File Matter"
  #:help "A test command with two arguments."
  (set! ran (cons (list name copies) ran)))

(define-command (args-nullary)
  #:title "Zebra Quokka Nullary"
  (set! ran (cons 'nullary ran)))

;; The selection is read, never asked: only the number is an answer.
(define current-selection "first")
(define-command (args-with-selection [sel (the-selection)] [n (ask-number "Times")])
  #:title "Zebra Quokka With Selection"
  (set! ran (cons (list sel n) ran)))

(define-command (args-text [words (ask-text "Words")]) #:title "Zebra Quokka Text"
  (set! ran (cons words ran)))
(define-command (args-note [note (ask-note "Note")]) #:title "Zebra Quokka Note"
  (set! ran (cons note ran)))

;; A command whose body runs one that asks, which is cancelled.
(define-command (args-outer)
  #:title "Zebra Quokka Outer"
  (set! ran (cons 'outer-started ran))
  (run-command 'args-file-matter)
  (set! ran (cons 'outer-finished ran)))

(define (with-selection-reader thunk)
  (set-selection-reader! (lambda () current-selection))
  (thunk))

;; Every hook call of before-command / after-command, while thunk runs.
(define (hooks-during thunk)
  (define seen '())
  (define (b n) (set! seen (cons (list 'before n) seen)))
  (define (a n) (set! seen (cons (list 'after n) seen)))
  (add-hook! 'before-command b)
  (add-hook! 'after-command a)
  (dynamic-wind void thunk (lambda () (remove-hook! 'before-command b) (remove-hook! 'after-command a)))
  (reverse seen))

;; ---- the palette's field takes a new label for each argument (§5) ----------------------------------

(test-case "a text field's label can change: the text stays and typing goes on"
  (define f (new frame% [label "args"] [width 400] [height 100]))
  (define t (new text-field-control% [parent f] [label "Command"] [init-value "go"]))
  (send f reflow-container)
  (send t set-label "Line:")
  (check-equal? (send t get-label) "Line:")
  (check-equal? (send t get-value) "go" "the text is kept")
  (send t set-value "")
  (send t on-char (new key-event% [key-code #\1]))
  (check-equal? (send t get-value) "1"))

;; ---- specs are data (§2) -----------------------------------------------------------------------

(test-case "a spec is data: help and the palette say what a command asks for"
  (define c (find-command 'args-file-matter))
  (check-equal? (map arg-spec-kind (command-arguments c)) '(choice number))
  (check-equal? (command-asks-for c) "a matter, a whole number")
  (check-equal? (command-asks-for (find-command 'args-with-selection)) "a whole number"
                "the selection is not asked for, so it is not listed")
  (check-equal? (command-asks-for (find-command 'args-nullary)) "")
  (check-regexp-match #rx"Asks for: a matter, a whole number" (command-description 'args-file-matter))
  (check-false (regexp-match? #rx"Asks for" (command-description 'args-nullary))))

(test-case "a bound given as a thunk is read each time the spec checks"
  (define lines (box 5))
  (define s (ask-number "Line" #:min 1 #:max (lambda () (unbox lines))))
  (check-equal? (arg-check s 5) #t)
  (check-equal? (arg-check s 6) "Type a whole number from 1 to 5")
  (set-box! lines 9)
  (check-equal? (arg-parse-typed s " 6 ") '(ok 6))
  (check-equal? (arg-parse-typed s "six") '(bad "Type a whole number from 1 to 9"))
  (check-equal? (arg-check s 2.5) "Type a whole number from 1 to 9"))

(test-case "a choice's values must read back, and #f is refused (it means cancel): at the API and in core"
  (check-exn exn:fail:contract? (lambda () (api:ask-choice "Which" '(("No" #f)))))
  (check-exn exn:fail:contract? (lambda () (api:ask-choice "Which" (list (list "Path" (string->path "/a"))))))
  (check-exn #rx"must be a string, symbol, number or #t"
             (lambda () (arg-spec-items (ask-choice "Which" (lambda () '(("No" #f))))))))

(test-case "an argument without a spec is a syntax error that says what to write"
  (check-exn #rx"each argument needs a spec"
             (lambda () (convert-syntax-error (let () (define-command (args-bad x) 1) (void))))))

;; ---- three ways, none with a dialog (Done when) ---------------------------------------------------

(test-case "run-command with values asks for nothing"
  (run-command 'args-file-matter "Acme" 2)
  (check-equal? (ran!) '(("Acme" 2)))
  (args-file-matter "Roe v. Doe" 1)                        ; a direct call, as a function
  (check-equal? (ran!) '(("Roe v. Doe" 1))))

(test-case "the palette with answers: the command, then its two arguments"
  (call-with-answers '(args-file-matter "Smith v. Jones" 3)
                     (lambda () (run-command 'command-palette)))
  (check-equal? (ran!) '(("Smith v. Jones" 3)) "a new matter, then a number"))

(test-case "a recording stores the values; replaying it asks nothing"
  (run-command 'start-recording)
  (call-with-answers '("Acme" 4) (lambda () (run-command 'args-file-matter)))
  (run-command 'args-nullary)
  (run-command 'stop-recording)
  (define steps (last-recording))
  (check-equal? steps '((run args-file-matter "Acme" 4) args-nullary))
  (check-equal? (with-input-from-string (with-output-to-string (lambda () (write steps))) read) steps
                "a recording reads back as it was written")
  (ran!)
  (call-with-answers '() (lambda () (for-each replay-step! steps)))   ; no answer is asked for
  (check-equal? (ran!) '(("Acme" 4) nullary)))

;; ---- filling and checking (§4, §7) --------------------------------------------------------------

(test-case "values given fill the first arguments; the rest are asked"
  (call-with-answers '(5) (lambda () (run-command 'args-file-matter "Acme")))
  (check-equal? (ran!) '(("Acme" 5))))

(test-case "a wrong value, a wrong answer, too many values, or no answer left: each raises"
  (check-exn #rx"Copies" (lambda () (run-command 'args-file-matter "Acme" 0)))
  (check-exn #rx"Copies" (lambda () (call-with-answers '("Acme" "3") (lambda () (run-command 'args-file-matter)))))
  (check-exn #rx"takes 2 values, given 3" (lambda () (run-command 'args-file-matter "Acme" 1 2)))
  (check-exn #rx"no answer left for Copies" (lambda () (call-with-answers '("Acme") (lambda () (run-command 'args-file-matter)))))
  (check-exn #rx"left over" (lambda () (call-with-answers '("Acme" 1 2) (lambda () (run-command 'args-file-matter)))))
  (check-equal? (ran!) '(("Acme" 1)) "only the run whose answers were right ran (then failed the left-over check)"))

(test-case "pick answers from current-answers too, and refuses an answer that is not a choice"
  (define items '(("One" "" one) ("Two" "" two)))
  (check-equal? (call-with-answers '(two) (lambda () (pick "Which" items))) 'two)
  (check-false (call-with-answers '(#f) (lambda () (pick "Which" items))) "#f is Escape")
  (check-exn #rx"not one of the choices" (lambda () (call-with-answers '(three) (lambda () (pick "Which" items))))))

(test-case "with no asker and no answers, asking raises and opens nothing"
  (set-argument-asker! #f)
  (check-exn #rx"nothing here can ask" (lambda () (run-command 'args-file-matter)))
  (set-argument-asker! ask-in-palette))

;; ---- cancel (§4.3) -------------------------------------------------------------------------------

(test-case "Escape while asked for: nothing runs, no hook, no step, not recent"
  (run-command 'start-recording)
  (define hooks (hooks-during (lambda () (call-with-answers '("Acme" #f) (lambda () (run-command 'args-file-matter))))))
  (run-command 'stop-recording)
  (check-equal? (ran!) '())
  (check-equal? hooks '() "no before-command, no after-command")
  (check-equal? (take (recent-commands) 2) '(stop-recording start-recording) "the cancelled command is not recent")
  (check-equal? (recording-steps) '()))

(test-case "a cancel inside a body stops the whole command; its after-command still runs"
  (define hooks (hooks-during (lambda () (call-with-answers '(#f) (lambda () (run-command 'args-outer))))))
  (check-equal? (ran!) '(outer-started) "the outer body stopped at the cancel")
  (check-equal? hooks '((before args-outer) (after args-outer))
                "the inner command ran no hook; the outer's after-command ran, since its body had started"))

(test-case "a cancel is not an error: run-command/safe logs nothing"
  (define reported '())
  (parameterize ([error-reporter (lambda (who e) (set! reported (cons who reported)))])
    (call-with-answers '(#f) (lambda () (run-command/safe 'args-file-matter)))
    (run-command/safe 'args-file-matter "Acme" 0))            ; a real error, for contrast
  (check-equal? reported '(args-file-matter) "only the wrong value was reported"))

;; ---- the selection, the last command, Shift (§6) ---------------------------------------------------

(test-case "the selection is read when the command runs, never stored, re-read on replay"
  (with-selection-reader
   (lambda ()
     (run-command 'start-recording)
     (call-with-answers '(2) (lambda () (run-command 'args-with-selection)))
     (run-command 'stop-recording)
     (check-equal? (last-recording) '((run args-with-selection 2)))
     (check-equal? (last-command-run) 'stop-recording)
     (set! current-selection "second")
     (replay-step! (car (last-recording)))
     (check-equal? (ran!) '(("first" 2) ("second" 2)))
     (check-equal? (last-command-run) '(run args-with-selection 2) "the last command, in a step's shape"))))

(test-case "steps: the old forms still read; Shift wraps a step with values"
  (check-equal? (map step-command '(save (extend-selection move-right) (run go 3) (extend-selection (run go 3))))
                '(save move-right go go))
  (check-equal? (map step-values '(save (extend-selection move-right) (run go 3) (extend-selection (run go 3))))
                '(() () (3) (3)))
  (check-equal? (map step-extends-selection? '(save (extend-selection move-right) (run go 3) (extend-selection (run go 3))))
                '(#f #t #f #t))
  (run-command 'start-recording)
  (parameterize ([extending-selection? #t]) (run-command 'args-file-matter "Acme" 1))
  (run-command 'stop-recording)
  (ran!)
  (check-equal? (last-recording) '((extend-selection (run args-file-matter "Acme" 1)))))

(test-case "a nullary command behaves as before"
  (check-equal? (procedure-arity args-nullary) 0)
  (run-command 'start-recording)
  (run-command 'args-nullary)
  (run-command 'stop-recording)
  (check-equal? (last-recording) '(args-nullary))
  (check-equal? (ran!) '(nullary)))

;; ---- the real dialog: one dialog, one argument after another (§1, §5) --------------------------------

(define (dialog) (for/first ([w (get-top-level-windows)] #:when (is-a? w dialog%)) w))
(define (key code) (new key-event% [key-code code]))
(define (run-dialog thunk script)
  (define done? #f)
  (define step
    (new timer% [interval 30]
         [notify-callback (lambda ()
                            (define d (dialog))
                            (when (and d (not done?) (send d is-shown?))
                              (set! done? #t)
                              (send step stop)
                              (script d)))]))
  (define watchdog (new timer% [notify-callback (lambda () (define d (dialog)) (when d (send d show #f)))]))
  (send watchdog start 8000 #t)
  (dynamic-wind void thunk (lambda () (send step stop) (send watchdog stop))))
;; Runs one script each time a dialog comes up showing a new field label: a stage outside the dialog
;; hides it in between, too briefly for a timer to see, so the label is what tells the stages apart.
(define (run-dialogs thunk scripts)
  (define left scripts)
  (define last-label (gensym))
  (define step
    (new timer% [interval 30]
         [notify-callback (lambda ()
                            (define d (dialog))
                            (when (and d (send d is-shown?) (pair? left))
                              (define label (send (car (send d get-children)) get-label))
                              (unless (equal? label last-label)
                                (set! last-label label)
                                (define script (car left))
                                (set! left (cdr left))
                                (script d))))]))
  ;; repeats, so a dialog that comes back is closed too if a regression stops the scripts
  (define watchdog (new timer% [notify-callback (lambda () (define d (dialog)) (when d (send d show #f)))]))
  (send watchdog start 8000)
  (dynamic-wind void thunk (lambda () (send step stop) (send watchdog stop))))
(define (tf-of d) (car (send d get-children)))
(define (lb-of d) (cadr (send d get-children)))
(define (footer-of d) (caddr (send d get-children)))
(define (type! d q)
  (send (tf-of d) set-value q)
  (send (tf-of d) command (new control-event% [event-type 'text-field])))
(define (return! d) (send d on-subwindow-char (tf-of d) (key #\return)))

(test-case "the palette asks both arguments in its own field, in one dialog"
  (define seen '())
  (define (note! d) (set! seen (cons (list (send (tf-of d) get-label) (send (footer-of d) get-label)) seen)))
  (run-dialog
   (lambda () (run-command 'command-palette))
   (lambda (d)
     (type! d "Zebra Quokka File")
     (return! d)
     (note! d)                                         ; the matter
     (type! d "New Client")
     (check-equal? (send (lb-of d) get-string (sub1 (send (lb-of d) get-number))) "New: “New Client”")
     (return! d)
     (note! d)                                         ; the number
     (type! d "12")
     (return! d)                                       ; out of range: stays, says why
     (note! d)
     (check-eq? (dialog) d "the same dialog")
     (type! d "3")
     (return! d)))
  (check-equal? (ran!) '(("New Client" 3)))
  (check-equal? (map car (reverse seen)) '("Matter:" "Copies:" "Copies:"))
  (check-regexp-match #rx"asks for a matter" (cadr (car (reverse seen))))
  (check-equal? (cadr (car seen)) "Type a whole number from 1 to 9"))

(test-case "from a key or a menu, the palette opens already asking; Escape at the second cancels it all"
  (define hooks
    (hooks-during
     (lambda ()
       (run-dialog
        (lambda () (run-command 'args-file-matter))
        (lambda (d)
          (check-equal? (send (tf-of d) get-label) "Matter:")
          (type! d "Acme")
          (return! d)
          (check-equal? (send (tf-of d) get-label) "Copies:")
          (send d on-subwindow-char (tf-of d) (key 'escape)))))))
  (check-equal? (ran!) '())
  (check-equal? hooks '()))

(test-case "the palette's footer says what the highlighted command asks for"
  (define footer #f)
  (run-dialog
   (lambda () (run-command 'command-palette))
   (lambda (d)
     (type! d "Zebra Quokka File")
     (set! footer (send (footer-of d) get-label))
     (send d on-subwindow-char (tf-of d) (key 'escape))))
  (check-regexp-match #rx"Asks for: a matter, a whole number[.]" footer)
  (check-equal? (ran!) '()))

(test-case "a text stage: an empty Return says what is wanted; typed text answers"
  (define problem #f)
  (run-dialog
   (lambda () (run-command 'args-text))
   (lambda (d)
     (check-equal? (send (tf-of d) get-label) "Words:")
     (return! d)
     (set! problem (send (footer-of d) get-label))
     (type! d "hello there")
     (return! d)))
  (check-equal? problem "Type some text")
  (check-equal? (ran!) '("hello there")))

(test-case "a note stage lists the Library's notes in the field"
  (define label #f)
  (run-dialog
   (lambda () (run-command 'args-note))
   (lambda (d)
     (set! label (send (tf-of d) get-label))
     (send d on-subwindow-char (tf-of d) (key 'escape))))
  (check-equal? label "Note:")
  (check-equal? (ran!) '()))

(test-case "a note stage lists the registered note sources' notes, and a source goes when its extension unloads"
  (define ext (make-extension "notes"))
  (parameterize ([current-extension ext])
    (register-note-source! (lambda () (list (cons "/tmp/zq/Quokka Brief.md" "Quokka Brief")))))
  (define (listed)
    (define text #f)
    (run-dialog
     (lambda () (run-command 'args-note))
     (lambda (d)
       (set! text (send (lb-of d) projection-text))
       (send d on-subwindow-char (tf-of d) (key 'escape))))
    text)
  (check-regexp-match #rx"Quokka Brief" (listed))
  (unload-extension! ext)
  (check-false (regexp-match? #rx"Quokka Brief" (listed)))
  (check-equal? (ran!) '()))

(test-case "a stage outside the dialog (the Open panel): the dialog hides, then comes back for the next"
  (define outside-ran? #f)
  (define (text-stage label) (make-stage #:label label #:columns #f #:typed (lambda (s) (list 'ok s))))
  (define (stages first-answer)
    (define n 0)
    (lambda (v)
      (set! n (add1 n))
      (case n
        [(1) (make-stage #:external (lambda ()
                                      (set! outside-ran? (not (dialog)))   ; hidden while it runs
                                      first-answer))]
        [(2) (text-stage "Last:")]
        [else #f])))
  (define r
    (run-dialogs (lambda () (pick-stages "Stages" (text-stage "First:") (stages "/tmp/a.txt")))
                 (list (lambda (d) (type! d "one") (return! d))
                       (lambda (d) (check-equal? (send (tf-of d) get-label) "Last:") (type! d "three") (return! d)))))
  (check-equal? r '("one" "/tmp/a.txt" "three"))
  (check-true outside-ran? "the dialog was hidden while the outside stage ran")
  (define cancelled
    (run-dialogs (lambda () (pick-stages "Stages" (text-stage "First:") (stages #f)))
                 (list (lambda (d) (type! d "one") (return! d)))))
  (check-false cancelled "a cancel outside the dialog cancels them all"))
