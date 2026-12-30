#lang racket/base
;; The registry, owners, scopes, settings, keys, regions, hooks and the invoker (#881, #882, #884).
(require rackunit racket/contract/base racket/list rackcheck "../main.rkt" "../part/documents.rkt" (only-in "../part/text.rkt" document-change-edits text-change) "support.rkt"
         (only-in "../../rally/rally/text.rkt" selection-cursor decoration-set decoration-mark))

(define (chain-on ref) (root-scope-chain (current-workspace) (current-registry) ref))
(define-syntax-rule (as id body ...) (with-owner id (lambda () body ... (void)))) (define-syntax-rule (as-part id requests body ...) (with-part id (lambda () body ... (void)) #:given requests))

;; ---- the registry ---------------------------------------------------------------------------------

(test-case "load, then unload, and the registry is what it was"
  (define before (current-registry))
  (define-values (o status)
    (as 'full
        (define-registry-kind snack #:key symbol? #:value string? #:doc "Something to eat.")
        (register! 'snack 'plum "a plum" #:doc "Purple.")
        (register! 'command 'eat (make-command 'eat void #:title "Eat" #:help "Eats."))
        (register! 'setting 'full.size (make-setting-spec 'full.size number? 1 #:doc "Size."))
        (register! 'setting-value 'full.size 3 #:scope (in-kind 'text))
        (register! 'mode 'greedy (mode-spec 'greedy "Greedy" "Eats all." '()))))
  (check-equal? status 'loaded)
  (check-not-equal? (current-registry) before)
  (check-equal? (length (owner-entries o)) 7)
  (check-not-false (memq o (loaded-owners)))
  (define e (registry-lookup 'snack 'plum))
  (check-equal? (list (entry-value e) (entry-doc e) (owner-id (entry-owner e))) '("a plum" "Purple." full))
  (check-equal? (srcloc-line (entry-site e)) 16)
  (unload o)
  (check-equal? (current-registry) before)
  (unload o)
  (check-equal? (current-registry) before))

(test-case "random registrations by random owners go exactly"
  (define gen:entries (gen:list (gen:tuple (gen:one-of '(a b c)) (gen:one-of (list everywhere (in-kind 'text) (in-mode 'm))) gen:natural) #:max-length 12))
  (check-property
   (make-config #:tests 60)
   (property ([mine gen:entries] [theirs gen:entries])
     (define before (current-registry))
     (define (all es) (for ([e (in-list es)]) (register! 'undo-action (first e) (lambda () (third e)) #:scope (second e))))
     (define-values (a _a) (as 'left (all mine)))
     (define-values (b _b) (as-part 'right '() (all theirs)))
     (unload a)
     (check-equal? (length (owner-entries b)) (add1 (length theirs)))
     (unload b)
     (check-equal? (current-registry) before))))

(test-case "a kind goes with its owner, and so do others' entries of it, who are told"
  (define-values (definer _1) (as 'definer (define-registry-kind sticker #:key symbol? #:value string? #:doc "A sticker.")))
  (define-values (user _2) (as 'user (register! 'sticker 'star "*")))
  (unload definer)
  (check-equal? (registry-entries 'sticker) '())
  (check-regexp-match #rx"sticker star was removed" (report-message (first (reports-about 'user))))
  (unload user))

(test-case "a registration is checked, and a failed load leaves nothing"
  (define before (current-registry))
  (check-exn #rx"no kind of entry named nothing" (lambda () (register! 'nothing 'a 1)))
  (check-exn #rx"does not satisfy" (lambda () (register! 'command "a" 1)))
  (check-exn #rx"scope[?]" (lambda () (register! 'undo-action 'a void #:scope 'here)))
  (define-values (o status) (as 'broken (register! 'undo-action 'x void) (error "oh no")))
  (check-equal? (first status) 'failed)
  (check-regexp-match #rx"oh no" (second status))
  (check-equal? (current-registry) before))

(test-case "what a part registers is checked by the kind's owner, the key first, whether that is the kernel or another part"
  (define seen (box '()))
  (define ((asking what ok?) v) (set-box! seen (cons (list what (owner-id (current-owner))) (unbox seen))) (ok? v))
  (define-values (definer _1)
    (as-part 'definer '() (define-registry-kind snack #:key (asking 'key symbol?) #:value (asking 'value string?) #:doc "Something to eat.")))
  (define (said kind key value)
    (define-values (o status) (as-part 'eater '() (register! kind key value)))
    (unload o)
    (if (eq? status 'loaded) status (second status)))
  (check-equal? (said 'snack 'plum "a plum") 'loaded)
  (check-equal? (reverse (unbox seen)) '((key definer) (value definer)))
  (check-regexp-match #rx"the key does not satisfy" (said 'snack "plum" 1))
  (check-regexp-match #rx"the value does not satisfy" (said 'snack 'plum 1))
  (check-regexp-match #rx"the key does not satisfy.*symbol[?]" (said 'command "a" 1))
  (check-regexp-match #rx"the value does not satisfy.*command[?]" (said 'command 'a 1))
  (unload definer))

(test-case "undo actions run newest first, and one that fails stops nothing"
  (define said (box '()))
  (define ((say x)) (set-box! said (cons x (unbox said))))
  (define-values (o _) (as 'tidy (register! 'undo-action 'one (say 1)) (register! 'undo-action 'two (lambda () (error "stuck"))) (register! 'undo-action 'three (say 3))))
  (unload o)
  (check-equal? (unbox said) '(1 3))
  (check-true (pair? (reports-about 'tidy))))

(test-case "an entry is removed by its owner and by no other part"
  (define id (box #f))
  (define-values (a _1) (as 'keeper (set-box! id (register! 'undo-action 'k void))))
  (define-values (b status) (as-part 'thief '() (unregister! (unbox id))))
  (check-regexp-match #rx"thief may not remove" (second status))
  (define-values (c status2) (as-part 'bully '() (unload-owner! a)))
  (check-regexp-match #rx"bully may not unload" (second status2))
  (unregister! (unbox id))
  (check-equal? (length (owner-entries a)) 1)
  (unload a))

;; ---- whose code runs ------------------------------------------------------------------------------

(test-case "a procedure runs as who registered it, whoever calls it, and so does a thread it starts"
  (define seen (box '()))
  (define-values (o _)
    (as 'mine
        (register! 'undo-action 'look (lambda ()
                                        (set-box! seen (list (owner-id (current-owner))))
                                        (thread-wait (thread (lambda () (set-box! seen (cons (owner-id (current-owner)) (unbox seen))))))))))
  ((entry-value (registry-lookup 'undo-action 'look)))
  (check-equal? (unbox seen) '(mine mine))
  (check-equal? (owner-id (current-owner)) 'kernel)
  (check-true (owned? (entry-value (registry-lookup 'undo-action 'look))))
  (unload o)
  (check-exn exn:fail? (lambda () (register! 'command 'x 1))))

(test-case "a part: no files, no more memory than its limit, no service that it was not given"
  (define-values (o _)
    (as-part 'jailed '()
        (register! 'undo-action 'read (lambda () (call-with-input-file "/etc/hosts" read-line)))
        (register! 'undo-action 'eat (lambda () (let loop ([l '()]) (loop (cons (make-bytes 1000000) l)))))))
  (check-exn #rx"was not given access" (lambda () ((entry-value (registry-lookup 'undo-action 'read)))))
  (define-values (p status) (as-part 'usurper '() (register! 'service 'clock (make-provider 'mine (lambda () 0) "Mine"))))
  (check-regexp-match #rx"was not given .provide clock." (second status))
  (check-exn #rx"memory limit|not loaded|stopped" (lambda () ((entry-value (registry-lookup 'undo-action 'eat)))))
  (when (registry-lookup 'undo-action 'eat) (unload o)))

(test-case "code that is held to nothing, called from a part, runs under its own authority"
  (define-values (t _1) (as 'helper (register! 'undo-action 'help (lambda () (file-exists? "/etc/hosts")))))
  (define-values (c _2) (as-part 'asks '() (register! 'undo-action 'ask (lambda () ((entry-value (registry-lookup 'undo-action 'help)))))))
  (check-true ((entry-value (registry-lookup 'undo-action 'ask))))
  (unload c)
  (unload t))

;; ---- the stream -----------------------------------------------------------------------------------

(test-case "filters: rewrite, and refuse"
  (define ref (open! "x"))
  (define-values (up _1)
    (as 'upper
        (register! 'change-filter 'upper #:scope (in-document ref)
                   (lambda (e value)
                     (text-change value (for/list ([r (in-list (document-change-edits (edit-change e)))]) (list (first r) (second r) (string-upcase (third r)))))))))
  (insert! ref 0 "ab")
  (check-equal? (text-now ref) "ABx")
  ;; The origin is the committer's still.
  (check-equal? (commit-by (first (call-service 'documents 'since ref 0))) 'kernel)
  (unload up)
  (define-values (lock _2) (as-part 'lock '((documents change)) (register! 'change-filter 'lock (lambda (_e _value) #f) #:scope (in-document ref))))
  (check-false (insert! ref 0 "no"))
  (check-equal? (text-now ref) "ABx")
  (unload lock))

(test-case "listeners hear every commit in order; one that fails stops nothing; one that commits is one stream"
  (define ref (open! ""))
  (define heard (box '()))
  (define-values (o _)
    (as 'ear
        (register! 'change-listener 'bad (lambda (c) (error "deaf")))
        (register! 'change-listener 'good #:scope (in-document ref)
                   (lambda (c)
                     (set-box! heard (cons (commit-version c) (unbox heard)))
                     (when (equal? (text-now ref) "a") (insert! ref 1 "b"))))))
  (insert! ref 0 "a")
  (check-equal? (text-now ref) "ab")
  (check-equal? (length (unbox heard)) 2)
  (check-equal? (unbox heard) '(2 1))
  ;; It is no part, so the report is the provider's, about the listener.
  (check-true (for/or ([r (in-list (recent-reports 20))]) (eq? (report-subject r) 'ear)))
  (unload o))

(test-case "listeners that answer each other for ever are ended"
  (define ref (open! ""))
  (define-values (o _) (as 'echo (register! 'change-listener 'echo (lambda (_) (insert! ref 0 "x")) #:scope (in-document ref))))
  (insert! ref 0 "x")
  (check-true (< (string-length (text-now ref)) 40))
  (unload o))

;; ---- scope ----------------------------------------------------------------------------------------

(test-case "narrower scope first, then who, then newest"
  (define ref (open! "x" #:source (string->path "/tmp/notes/work/a.txt")))
  (know! ref (lambda (r) (struct-copy document-record r [modes '(focus)])))
  (define-values (o _)
    (as 'sizes
        (register! 'setting 'size (make-setting-spec 'size number? 0 #:doc "Size."))
        (define-syntax-rule (value n scope) (register! 'setting-value 'size n #:scope scope))
        (value 1 everywhere)
        (value 2 (in-folder "/tmp/notes"))
        (value 3 (in-folder "/tmp/notes/work"))
        (value 4 (in-kind 'text))
        (value 5 (in-mode 'focus))
        (value 6 (in-document ref))
        (value 7 (in-kind 'markdown))
        (value 8 (in-mode 'other))))
  (define (values-here) (map entry-value (resolve-all 'setting-value 'size (chain-on ref))))
  (check-equal? (values-here) '(6 5 4 3 2 1))
  (check-equal? (setting-ref 'size (chain-on ref)) 6)
  (check-equal? (setting-ref 'size (chain-on 'workspace)) 1)
  ;; The person's line at the same level wins; a wider one of theirs does not.
  (set-setting! 'size 40 '(kind text))
  (set-setting! 'size 10)
  (check-equal? (values-here) '(6 5 40 4 3 2 10 1))
  (set-setting! 'size "big" '(mode focus))
  (check-equal? (setting-ref 'size (chain-on ref)) 6)
  (check-regexp-match #rx"size.*not a value it accepts" (report-message (first (reports-about 'person))))
  (set-setting! 'nonsense 1)
  (check-regexp-match #rx"no such setting" (report-message (first (reports-about 'person))))
  (for ([_ 4]) (undo! (call-service 'settings 'hand '(read commit-one))))
  (check-equal? (values-here) '(6 5 4 3 2 1))
  (unload o))

(test-case "a tie: the person's own part, an installed one, then a shipped one"
  (define-values (home _h) (as 'home (register! 'setting 'tie (make-setting-spec 'tie symbol? 'none #:doc "Tie."))))
  (define owners
    (for/list ([from '(person installed shipped)])
      (define-values (o _) (with-owner from #:from from (lambda () (register! 'setting-value 'tie from) (void))))
      o))
  (check-equal? (map entry-value (resolve-all 'setting-value 'tie (chain-on 'workspace))) '(person installed shipped))
  (for-each unload (cons home owners)))

(test-case "resolution does not depend on the order of loading"
  (define scopes (list everywhere (in-kind 'text) (in-mode 'focus) (in-folder "/tmp/notes")))
  (define ref (open! "x" #:source (string->path "/tmp/notes/b.txt")))
  (define (answer order)
    (define owners (for/list ([i (in-list order)]) (define-values (o _) (as (string->symbol (format "o~a" i)) (register! 'undo-action 'k void #:scope (list-ref scopes i)))) o))
    (begin0 (map (lambda (e) (owner-id (entry-owner e))) (resolve-all 'undo-action 'k (chain-on ref))) (for-each unload owners)))
  (check-property (make-config #:tests 20)
                  (property ([order (gen:map (gen:list gen:natural #:max-length 4) (lambda (_) (shuffle '(0 1 2 3))))])
                    (check-equal? (answer order) '(o1 o3 o0)))))

(test-case "regions: innermost first, a decoration's before a provider's; keys in them; a kind-limited one first"
  (define ref (open! "- one\ntwo"))
  (define-values (o _)
    (as 'regions
        (register! 'region-provider 'line (lambda (v p) (cons 0 5)))
        (register! 'region-provider 'word (lambda (v p) (cons 2 5)))
        (register! 'region-provider 'nowhere (lambda (v p) #f))
        (register! 'region-provider 'broken (lambda (v p) (error "no")))
        (register! 'key-binding (key-chord "Enter") (invocation-template 'anywhere '()))
        (register! 'key-binding (key-chord "Enter") (invocation-template 'in-line '()) #:scope (in-region 'line))
        (register! 'key-binding (key-chord "Enter") (invocation-template 'in-text-line '()) #:scope (in-region 'line #:kind 'text))))
  (define (chain-at position)
    (open-view! ref 'v #:selection (selection-cursor position))
    (scope-chain (current-workspace) (current-registry) 'v))
  (define (levels chain) (for/list ([l (scope-chain-levels chain)]) (if (eq? (scope-level l) 'region) (scope-value l) (scope-level l))))
  (check-equal? (levels (chain-at 3)) '(word line document kind everywhere))
  (check-equal? (levels (chain-at 0)) '(line document kind everywhere))
  (check-equal? (levels (chain-at 7)) '(document kind everywhere))
  (define (enter-at position) (invocation-template-command (entry-value (resolve 'key-binding (key-chord "enter") (chain-at position)))))
  (check-equal? (enter-at 3) 'in-text-line)
  (check-equal? (enter-at 7) 'anywhere)
  (know! ref (lambda (r) (struct-copy document-record r [derived (hasheq 'marks (decoration-set (list (decoration-mark 2 5 (hasheq 'region 'cited)))))])))
  (check-equal? (levels (chain-at 3)) '(cited word line document kind everywhere))
  (unload o))

(test-case "key chords"
  (check-equal? (key-chord->string (key-chord "shift+mod+s")) "Mod+Shift+S")
  (check-equal? (key-chord "MOD+S") (key-chord "Mod+s"))
  (check-equal? (key-chord-key (key-chord "Mod+Plus")) "Plus")
  (for ([bad '("" "Mod+" "Hyper+S" "Mod+Mod+S" "Mod+Nothing")]) (check-exn exn:fail:contract? (lambda () (key-chord bad)))))

(test-case "the kernel's limits and the services are the person's to set"
  (define-values (o status) (as 'greedy (register! 'setting-value 'kernel.budget.command-ms 1000)))
  (check-regexp-match #rx"only the person can" (second status))
  (define-values (p status2) (as 'pushy (register! 'setting-value 'services.clock 'mine)))
  (check-regexp-match #rx"only the person can" (second status2)))

(test-case "a provider is late by its own time and by long waiting, not by what others did meanwhile"
  (define chain (lambda () (chain-on 'workspace)))
  (define do (box void))
  (define-values (maker _1)
    (as 'maker
        (register! 'service-slot 'quick (make-service-slot 'quick (-> any/c) (lambda () 'default) #:deadline 40 #:doc "Is quick."))
        (register! 'setting 'services.quick (make-setting-spec 'services.quick symbol? 'default #:doc "Which."))))
  (define-values (o _2) (as 'worker (register! 'service 'quick (make-provider 'mine (lambda () ((unbox do)) 'mine) "Mine"))))
  (define (work ms) (define end (+ (current-process-milliseconds (current-thread)) ms)) (let loop () (when (< (current-process-milliseconds (current-thread)) end) (loop))))
  (define (late? proc)
    (define before (length (reports-about 'worker)))
    (set-box! do proc)
    ((service-ref 'quick (chain)))
    (> (length (reports-about 'worker)) before))
  (set-setting! 'services.quick 'mine)
  (define others (for/list ([_ 4]) (thread (lambda () (let loop () (loop))))))
  (check-false (late? (lambda () (work 25))) "beside four busy threads")
  (for-each kill-thread others)
  (check-true (late? (lambda () (work 80))))
  (check-true (late? (lambda () (sleep 0.5))))
  (set-setting! 'services.quick 'default)
  (unload o)
  (unload maker))

(test-case "a service: chosen by the person's setting, guarded, set aside after three failures"
  (define chain (lambda () (chain-on 'workspace)))
  (define-values (o _)
    (as 'greeter
        (register! 'service-slot 'greeting (make-service-slot 'greeting (-> string? string?) (lambda (n) (string-append "Hello " n)) #:deadline 200 #:doc "Greets."))
        (register! 'setting 'services.greeting (make-setting-spec 'services.greeting symbol? 'default #:doc "Which."))))
  (define-values (p _2)
    (as 'loud
        (register! 'service 'greeting (make-provider 'loud (lambda (n) (if (string=? n "x") 5 (string-append "HEY " n))) "Loud"))))
  (check-equal? ((service-ref 'greeting (chain)) "Al") "Hello Al")
  (define (choose! v) (set-setting! 'services.greeting v))
  (choose! 'loud)
  (check-equal? ((service-ref 'greeting (chain)) "Al") "HEY Al")
  (check-equal? ((service-ref 'greeting (chain)) "x") "Hello x")
  (check-equal? ((service-ref 'greeting (chain)) "Al") "HEY Al")
  (for ([_ 2]) ((service-ref 'greeting (chain)) "x"))
  (check-equal? ((service-ref 'greeting (chain)) "Al") "Hello Al")
  (choose! 'nobody)
  (check-equal? ((service-ref 'greeting (chain)) "Al") "Hello Al")
  (unload p)
  (unload o))

;; ---- hooks ----------------------------------------------------------------------------------------

(define-hook file-changed [path string?] [by symbol?] #:doc "A file changed on disk.")
(test-case "a hook's procedures are checked when added, in any order of loading, and run as their owner"
  (define seen (box '()))
  (define-values (o status) (as-part 'hooked '((wrap (hook file-changed))) (add-hook! 'file-changed (lambda (path by) (set-box! seen (list path by (owner-id (current-owner))))))))
  (check-equal? status 'loaded)
  (check-exn #rx"does not take the context" (lambda () (register! 'command 'odd (make-command 'odd (lambda (ctx x y) x) #:title "Odd" #:help "Odd."))))
  (run-hook 'file-changed "/a" 'me)
  (check-equal? (unbox seen) '("/a" me hooked))
  (check-exn exn:fail:contract? (lambda () (run-hook 'file-changed 5 'me)))
  (check-exn #rx"does not take the hook's arguments" (lambda () (add-hook! 'file-changed (lambda (path) 1))))
  (check-exn #rx"no hook named" (lambda () (add-hook! 'flie-changed void)))
  (define-values (early s2) (as 'early (add-hook! 'later-hook void #:declared-by 'later) (add-hook! 'later-hook (lambda () 1) #:declared-by 'later)))
  (check-equal? s2 'loaded)
  (define-values (later s3) (as 'later (define-hook later-hook [x any/c] #:doc "Later.") (run-hook 'later-hook 1)))
  (check-equal? s3 'loaded)
  (check-equal? (length (reports-about 'early)) 1)
  (define-values (x s4) (as-part 'intruder '() (run-hook 'file-changed "/a" 'me)))
  (check-regexp-match #rx"may not run the hook" (second s4))
  (for-each unload (list o early later)))

(test-case "a part's hook procedure has the part's limits"
  (define-values (o _) (as-part 'hog '((wrap (hook file-changed))) (add-hook! 'file-changed (lambda (path by) (let loop () (loop))))))
  (define start (current-inexact-milliseconds))
  (run-hook 'file-changed "/a" 'me)
  (check-true (< 90 (- (current-inexact-milliseconds) start) 1000))
  (check-regexp-match #rx"stopped after 100 ms" (report-message (first (reports-about 'hog))))
  (unload o))
