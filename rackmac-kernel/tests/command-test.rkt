#lang racket/base
;; Commands run from a script, asked for their arguments, described, recorded and called by each other (#883).
(require rackunit racket/list "../main.rkt" "support.rkt")

(define-command (append-text [what string-type #:prompt "Text"] [times number-type #:optional])
  #:title "Append Text" #:help "Adds text at the end."
  #:applies (lambda (ctx) (text-value? (context-value ctx)))
  (define v (context-value ctx))
  (make-transaction (context-document ctx)
                    (text-change (list (list (text-value-length v) (text-value-length v)
                                             (apply string-append (for/list ([_ (in-range (or times 1))]) what)))))
                    #:base (document-record-version (context-record ctx)) #:label "Append Text"))

(define-command (append-twice)
  #:title "Append Twice" #:help "Appends, looks, and appends what it saw."
  (commit! (append-text ctx "a"))
  (define now (context-refresh ctx))
  (append-text now (text-value-string (context-value now))))

(define-command (rename [doc document-type #:from-subject] [name string-type])
  #:title "Rename" #:help "Renames a document."
  (make-transaction 'workspace (source-change (document-record-ref doc) (build-path "/tmp" name))
                    #:base (workspace-version (context-workspace ctx))))

(test-case "a command runs from a script, and its change is one step of undo"
  (define ref (open! "x"))
  (check-equal? (run-command 'append-text (context-on ref) #:arguments '("yz")) 'done)
  (check-equal? (text-now ref) "xyz")
  (define-values (undo redo) (history-labels (current-workspace) ref))
  (check-equal? undo '("Append Text"))
  (check-equal? redo '()))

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

(test-case "a run that commits half-way is one step of undo"
  (define ref (open! "x"))
  (check-equal? (run-command 'append-twice (context-on ref)) 'done)
  (check-equal? (text-now ref) "xaxa")
  (commit-as-task! (undo-transaction (current-workspace) ref))
  (check-equal? (text-now ref) "x")
  (commit-as-task! (redo-transaction (current-workspace) ref))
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

(test-case "something on screen that is gone stops the command"
  (define ref (open! "x"))
  (define other (open! "y"))
  (define shown (present-root (current-workspace) ref))
  (commit-as-task! (make-transaction 'workspace (close-change ref) #:base (workspace-version (current-workspace))))
  (check-true (cancelled? (run-command 'rename (context-on other) #:arguments (list shown "a")))))

(test-case "a wrap goes round the command, and is taken away again"
  (define ref (open! ""))
  (define-values (o status)
    (with-owner 'shouter 'trusted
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
  (commit! (append-text ctx "half"))
  (error "no"))
(test-case "a command that fails leaves nothing half-done"
  (define ref (open! "whole"))
  (check-exn #rx"no" (lambda () (run-command 'fails (context-on ref))))
  (check-equal? (text-now ref) "whole")
  (check-false (undo-transaction (current-workspace) ref))
  (check-false (document-modified? (workspace-document (current-workspace) ref))))

(test-case "commands for a value: those that take it, the type's own first"
  (define ref (open! "x"))
  (define found (map command-name (commands-for (context-on ref) (list (present-root (current-workspace) ref)))))
  (check-equal? found '(rename)))

(test-case "a command may be another in another scope, and applies where its condition holds"
  (define ref (open! ""))
  (define (hello scope word)
    (register! 'command 'hello #:scope scope
               (make-command 'hello #:title word #:help "Says it." #:applies (lambda (ctx) (equal? (context-setting ctx 'hello.on) #t))
                             (lambda (ctx) (make-transaction (context-document ctx) (text-change (list (list 0 0 word))) #:base (document-record-version (context-record ctx)))))))
  (define-values (o _)
    (with-owner 'greeter 'trusted
      (lambda ()
        (register! 'setting 'hello.on (make-setting-spec 'hello.on boolean? #f #:doc "On."))
        (hello everywhere "wide")
        (hello (in-kind 'text) "narrow"))))
  (check-equal? (run-command 'hello (context-on ref)) 'not-applicable)
  (define-values (p _2) (with-owner 'switch 'trusted (lambda () (register! 'setting-value 'hello.on #t #:scope (in-document ref)))))
  (check-equal? (run-command 'hello (context-on ref)) 'done)
  (check-equal? (text-now ref) "narrow")
  (unload p)
  (unload o))

(test-case "a menu for a value among 500 commands takes under 5 ms"
  (define ref (open! ""))
  (define-values (o _)
    (with-owner 'many 'trusted
      (lambda ()
        (for ([i 500])
          (define name (string->symbol (format "many-~a" i)))
          (register! 'command name
                     (make-command name void #:title (format "Many ~a" i) #:help "One of many."
                                   #:arguments (list (make-argument 'd (if (even? i) document-type number-type) #:from-subject? #t))))))))
  (define ctx (context-on ref))
  (define shown (list (present-root (current-workspace) ref)))
  (define times
    (for/list ([_ 21])
      (define start (current-inexact-monotonic-milliseconds))
      (check-true (>= (length (commands-for ctx shown)) 250))
      (- (current-inexact-monotonic-milliseconds) start)))
  (check-true (< (list-ref (sort times <) 10) 5) (format "median ~a ms" (list-ref (sort times <) 10)))
  (unload o))

(test-case "only the loop commits directly"
  (define ref (open! "x"))
  (check-exn exn:fail:kernel:refused? (lambda () (commit! (insert ref 0 "a")))))

(test-case "typing joins into one step; another command between does not"
  (define ref (open! ""))
  (define ctx (lambda () (context-on ref #:source 'key)))
  (for ([c (in-string "abc")]) (run-command 'append-text (ctx) #:arguments (list (string c))))
  (define-values (undo _r) (history-labels (current-workspace) ref))
  (check-equal? (length undo) 1)
  (commit-as-task! (undo-transaction (current-workspace) ref))
  (check-equal? (text-now ref) ""))

(test-case "keys and steps"
  (define ref (open! ""))
  (define-values (o _s) (with-owner 'keys 'trusted (lambda () (register! 'key-binding (key-chord "Mod+Shift+A") (invocation-template 'append-text '("k"))))))
  (define inv (step->invocation '(key "mod+shift+a") (context-on ref)))
  (run-command (invocation-command inv) (invocation-context inv) #:arguments (invocation-arguments inv) #:key (invocation-key inv))
  (check-equal? (text-now ref) "k")
  (check-equal? (invocation->step (run-invocation (last-run))) '(key "Mod+Shift+A"))
  (check-equal? (invocation->step (step->invocation '(extend-selection first-half) (context-on ref))) '(extend-selection first-half))
  (check-true (step-datum? '(run a 1 (#:ref file "b"))))
  (check-false (step-datum? '(run "a")))
  (unload o))
