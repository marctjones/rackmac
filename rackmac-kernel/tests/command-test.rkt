#lang racket/base
;; Commands run from a script, asked for their arguments, described, recorded and called by each other (#883).
(require rackunit racket/list "../main.rkt" (only-in "../part/text.rkt" document? document-text rope->string rope-length) "support.rkt")

(define-command (append-text [what string-type #:prompt "Text"] [times number-type #:optional])
  #:title "Append Text" #:help "Adds text at the end."
  #:applies (lambda (ctx) (document? (context-value ctx)))
  (define end (rope-length (document-text (context-value ctx))))
  (void (insert! (context-document ctx) end (apply string-append (for/list ([_ (in-range (or times 1))]) what)) #:note (hasheq 'label "Append Text"))))

(define-command (append-twice)
  #:title "Append Twice" #:help "Appends, looks, and appends what it saw."
  (append-text ctx "a")
  (define now (context-refresh ctx))
  (append-text now (rope->string (document-text (context-value now)))))

(define-command (rename [doc document-type #:from-subject] [name string-type])
  #:title "Rename" #:help "Renames a document."
  (know! (document-record-ref doc) (lambda (r) (struct-copy document-record r [source (build-path "/tmp" name)]))))

(test-case "a command runs from a script, and its change is one step of undo"
  (define ref (open! "x"))
  (check-equal? (run-command 'append-text (context-on ref) #:arguments '("yz")) 'done)
  (check-equal? (text-now ref) "xyz")
  (check-equal? (undo-steps ref) '("Append Text")))

(test-case "missing arguments are asked for, and left-over or missing answers fail"
  (define ref (open! ""))
  (define ctx (context-on ref))
  (check-equal? (call-with-answers '("q") (lambda () (run-command 'append-text ctx))) 'done)
  (check-equal? (text-now ref) "q")
  (check-exn #rx"not asked for" (lambda () (call-with-answers '("q" 2) (lambda () (run-command 'append-text ctx)))))
  (check-exn #rx"no answer is left" (lambda () (call-with-answers '() (lambda () (run-command 'append-text ctx)))))
  (check-exn #rx"use call-with-answers" (lambda () (run-command 'append-text ctx)))
  (check-exn #rx"expected a text" (lambda () (run-command 'append-text ctx #:arguments '(12)))))

(test-case "a cancelled run changes nothing and records nothing"
  (define ref (open! "x"))
  (define ctx (context-on ref))
  (define-values (runs version) (values (recent-runs 5) (workspace-version (current-workspace))))
  (check-true (cancelled? (call-with-answers '(#f) (lambda () (run-command 'append-text ctx)))))
  (check-equal? (map run-id (recent-runs 5)) (map run-id runs))
  (check-equal? (workspace-version (current-workspace)) version))

(test-case "it is described from its declaration"
  (define c (entry-value (registry-lookup 'command 'append-text)))
  (check-equal? (command-title c) "Append Text")
  (check-equal? (command-asks-for c) "a text, a number (optional)")
  (check-equal? (command-asks-for (entry-value (registry-lookup 'command 'rename))) "a text")
  (check-pred srcloc? (entry-site (registry-lookup 'command 'append-text))))

(test-case "a run that changes the document twice is one step of undo"
  (define ref (open! "x"))
  (check-equal? (run-command 'append-twice (context-on ref)) 'done)
  (check-equal? (text-now ref) "xaxa")
  (undo! ref)
  (check-equal? (text-now ref) "x")
  (redo! ref)
  (check-equal? (text-now ref) "xaxa"))

(test-case "a command that does not apply is not run"
  (check-equal? (run-command 'append-text (make-context (current-workspace) #:view #f) #:arguments '("a")) 'not-applicable))

(test-case "an argument is taken from the subject, and a recording reads it there again"
  (define ref (open! "x"))
  (define shown (present-root (current-workspace) ref))
  (define ctx (context-on ref #:subject (subject shown '() #f)))
  (check-equal? (call-with-answers '("new.txt") (lambda () (run-command 'rename ctx))) 'done)
  (check-equal? (document-record-source (workspace-document (current-workspace) ref)) (string->path "/tmp/new.txt"))
  (define step (invocation->step (run-invocation (last-run))))
  (check-equal? step '(run rename #:subject "new.txt"))
  (define again (step->invocation '(run rename #:subject "newer.txt") (context-on ref #:subject (subject (present-root (current-workspace) ref) '() #f))))
  (check-equal? (run-command (invocation-command again) (invocation-context again) #:arguments (invocation-arguments again)) 'done)
  (check-equal? (document-record-source (workspace-document (current-workspace) ref)) (string->path "/tmp/newer.txt"))
  ;; Given from the screen instead, it is recorded by where it was.
  (run-command 'rename (context-on ref) #:arguments (list (present-root (current-workspace) ref) "z.txt"))
  (check-equal? (invocation->step (run-invocation (last-run))) '(run rename (#:at document workspace (#:document (file "/tmp/newer.txt"))) "z.txt"))
  (check-exn #rx"expected a document here" (lambda () (step->invocation '(run rename (#:ref document (file "/no")) "a") ctx))))

;; Else each version of each document stays in memory until a thousand commands more were run (#1027).
(test-case "the log of runs does not hold what was in the documents, and a run in it can still be written down"
  (define ref (open! "x"))
  (define shown (present-root (current-workspace) ref))
  (run-command 'rename (context-on ref) #:arguments (list shown "kept.txt"))
  (define step (invocation->step (run-invocation (last-run))))
  (run-command 'append-text (context-on ref) #:arguments '("a"))
  (define older (second (recent-runs 2)))
  (check-equal? (invocation->step (run-invocation older)) step)
  (define ctx (invocation-context (run-invocation older)))
  (define kept (workspace-document (context-workspace ctx) ref))
  (check-equal? (list (document-record-value kept) (document-record-origin kept)) '(#f #f))
  (check-equal? (run-id (last-run)) (run-id (first (recent-runs 2)))))

(test-case "something on screen that is gone stops the command"
  (define ref (open! "x"))
  (define other (open! "y"))
  (define shown (present-root (current-workspace) ref))
  (close! ref)
  (check-true (cancelled? (run-command 'rename (context-on other) #:arguments (list shown "a")))))

(test-case "a wrap goes round the command, and is taken away again"
  (define ref (open! ""))
  (define-values (o status)
    (with-owner 'shouter
      (lambda () (register! 'wrap (cons 'command 'append-text) (lambda (next) (lambda (ctx what times) (next ctx (string-upcase what) times)))))))
  (check-equal? status 'loaded)
  (check-equal? (map (lambda (e) (owner-id (entry-owner e))) (entry-wraps (registry-lookup 'command 'append-text))) '(shouter))
  (run-command 'append-text (context-on ref) #:arguments '("a"))
  (unload o)
  (run-command 'append-text (context-on ref) #:arguments '("a"))
  (check-equal? (text-now ref) "Aa"))

(define-command (first-half) #:title "First" #:help "Asks to go on."
  (make-invocation 'append-text ctx))
(test-case "a follow-up runs after, with its own arguments, before anything else"
  (define ref (open! ""))
  (check-equal? (call-with-answers '("later") (lambda () (run-command 'first-half (context-on ref)))) 'done)
  (check-equal? (text-now ref) "later")
  (check-equal? (map (lambda (r) (invocation-command (run-invocation r))) (recent-runs 2)) '(append-text first-half)))

(define-command (fails) #:title "Fails" #:help "Changes something, then fails."
  (append-text ctx "half")
  (error "no"))
(test-case "a command that fails leaves nothing half-done"
  (define ref (open! "whole"))
  (check-exn #rx"no" (lambda () (run-command 'fails (context-on ref))))
  (check-equal? (text-now ref) "whole")
  (check-equal? (undo-steps ref) '()))

(test-case "commands for a value: those that take it, the type's own first"
  (define ref (open! "x"))
  (define found (map command-name (commands-for (context-on ref) (list (present-root (current-workspace) ref)))))
  (check-equal? found '(rename)))

(test-case "commands with the same procedure have the same condition"
  (define (one applies) (make-command 'one void #:title "One" #:help "One." #:applies applies))
  (define shared (lambda (_ctx) #t))
  (check-equal? (command-condition (one shared)) (command-condition (one shared)))
  (check-not-equal? (command-condition (one shared)) (command-condition (one (lambda (_ctx) #f)))))

(test-case "a command may be another in another scope, and applies where its condition holds"
  (define ref (open! ""))
  (define (hello scope word)
    (register! 'command 'hello #:scope scope
               (make-command 'hello #:title word #:help "Says it." #:applies (lambda (ctx) (equal? (context-setting ctx 'hello.on) #t))
                             (lambda (ctx) (void (insert! (context-document ctx) 0 word))))))
  (define-values (o _)
    (with-owner 'greeter
      (lambda ()
        (register! 'setting 'hello.on (make-setting-spec 'hello.on boolean? #f #:doc "On."))
        (hello everywhere "wide")
        (hello (in-kind 'text) "narrow"))))
  (check-equal? (run-command 'hello (context-on ref)) 'not-applicable)
  (define-values (p _2) (with-owner 'switch (lambda () (register! 'setting-value 'hello.on #t #:scope (in-document ref)))))
  (check-equal? (run-command 'hello (context-on ref)) 'done)
  (check-equal? (text-now ref) "narrow")
  (unload p)
  (unload o))

(test-case "a limit keeps a command from running where it holds, and says why"
  (define ref (open! "x"))
  (define asked (box 0))
  (define full? (lambda (ctx) (set-box! asked (add1 (unbox asked))) (> (rope-length (document-text (context-value ctx))) 3)))
  (define-values (o _s)
    (with-owner 'limits
      (lambda ()
        (for ([name '(append-text append-twice)])
          (register! 'command-limit name #:scope (in-kind 'text) (make-command-limit "The text is full." #:when full?))))))
  (check-equal? (run-command 'append-text (context-on ref) #:arguments '("yz!")) 'done)
  (define ctx (context-on ref))
  (check-exn #rx"Append Text: The text is full\\." (lambda () (run-command 'append-text ctx #:arguments '("a"))))
  (check-equal? (text-now ref) "xyz!")
  (set-box! asked 0)
  (define limit (limits-at ctx))
  (check-equal? (map (lambda (name) (and (limit name) #t)) '(append-text append-twice rename)) '(#t #t #f))
  (check-equal? (unbox asked) 1)
  (unload o)
  (check-false ((limits-at (context-on ref)) 'append-text)))

(test-case "a menu for a value has all that take it, among 500 commands"
  (define ref (open! ""))
  (define-values (o _)
    (with-owner 'many
      (lambda ()
        (for ([i 500])
          (define name (string->symbol (format "many-~a" i)))
          (register! 'command name
                     (make-command name void #:title (format "Many ~a" i) #:help "One of many."
                                   #:arguments (list (make-argument 'd (if (even? i) document-type number-type) #:from-subject? #t))))))))
  (define ctx (context-on ref))
  (define shown (list (present-root (current-workspace) ref)))
  (check-true (>= (length (commands-for ctx shown)) 250))
  (unload o))

(test-case "typing joins into one step, and a command that changes a document is handed the one it is run on"
  (define ref (open! ""))
  (define ctx (lambda () (context-on ref #:source 'key)))
  (for ([c (in-string "abc")] [i (in-naturals)]) (run-command 'type-text (ctx) #:arguments (list '#:document i i (string c))))
  (check-equal? (text-now ref) "abc")
  (check-equal? (length (undo-steps ref)) 1)
  (undo! ref)
  (check-equal? (text-now ref) ""))

(test-case "keys and steps"
  (define ref (open! ""))
  (define-values (o _s) (with-owner 'keys (lambda () (register! 'key-binding (key-chord "Mod+Shift+A") (invocation-template 'append-text '("k"))))))
  (define inv (step->invocation '(key "mod+shift+a") (context-on ref)))
  (run-command (invocation-command inv) (invocation-context inv) #:arguments (invocation-arguments inv) #:key (invocation-key inv))
  (check-equal? (text-now ref) "k")
  (check-equal? (invocation->step (run-invocation (last-run))) '(key "Mod+Shift+A"))
  (check-equal? (invocation->step (step->invocation '(extend-selection first-half) (context-on ref))) '(extend-selection first-half))
  (check-true (step-datum? '(run a 1 (#:ref file "b"))))
  (check-false (step-datum? '(run "a")))
  (unload o))
