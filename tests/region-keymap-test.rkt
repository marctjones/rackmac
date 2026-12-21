#lang racket/base
;; Regions: behaviour on ranges of text (docs/REGION-KEYMAP-DESIGN.md; REGIONS, wave 7; #571, #435).
;; An extension binds a key on a range (a decoration set whose style names a region, or a region provider
;; asked at the caret from the tab's structure) and the key does that only there, through both key paths
;; (the engine view's route-key, and input.rkt's dispatcher); the innermost range wins; clicks,
;; Command-clicks and hovers on ranges run the extension's actions; two extensions' handlers both run;
;; unloading one takes its keys, providers and actions away and leaves the other's.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/string
         (except-in "../rackmac/api.rkt" add-view-command-click-handler! remove-view-command-click-handler! add-view-hover-handler! remove-view-hover-handler!)   ; view.rkt's forms (view pos) below
         (only-in "../rackmac/owner.rkt" unload-extension! make-extension current-extension)
         "../rackmac/ext/base/commands.rkt"
         "../rackmac/lang-plain-text.rkt"
         "../rackmac/ext/markdown/lang-markdown-engine.rkt"
         (only-in "../rackmac/input.rkt" dispatch-key-event)
         (only-in "../rackmac/keymap.rkt" lookup-key parse-key)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/text-engine/view-core.rkt" add-view-hover-handler! remove-view-hover-handler!
                  add-view-command-click-handler! remove-view-command-click-handler!)
         (only-in "../rackmac/context-menu.rkt" context-provider-groups)
         (prefix-in x: "../rackmac/text-engine/ext-transactions.rkt"))

(define f (open-test-window!))                ; hidden: show is never called
(define dir (make-temporary-file "regions-~a" 'directory))
(define (pump [n 3]) (for ([i n]) (pump-for! 0.01)))
(define counter 0)
(define (tab s #:ext [ext "txt"])
  (set! counter (add1 counter))
  (define p (build-path dir (format "r-~a.~a" counter ext)))
  (call-with-output-file p (lambda (o) (write-string s o)) #:exists 'truncate)
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  (check-true (text-engine-buffer? b) "the tab is in the engine")
  b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (sel! b s [e s]) (set-buffer-selection! s e b))
(define (view b) (send (engine-document-of b) current-view))
(define (close! b) (send (buffer-document b) set-modified #f) (kill-buffer! b))
(define (loading ext thunk) (parameterize ([current-extension ext]) (thunk)))

;; Every report, newest first, as (list kind who item text).
(define reports '())
(define app-reporter (x:extension-reporter))
(x:set-extension-reporter! (lambda (kind who item text) (set! reports (cons (list kind who item text) reports))))
(define (fresh!) (set! reports '()) (x:reset-report-throttle!))

;; The commands region keys run: each notes that it ran.
(define ran '())
(define (ran!) (begin0 (reverse ran) (set! ran '())))
(define-command (region-test-a) #:title "Region Test A" (set! ran (cons 'a ran)))
(define-command (region-test-b) #:title "Region Test B" (set! ran (cons 'b ran)))
(define-command (region-test-heading) #:title "Region Test Heading" (set! ran (cons 'heading ran)))

;; Keys: through the engine view (route-key runs the command after the key's callback returns), and
;; through input.rkt's dispatcher (the frame's path for a tab with no view of its own).
(define (kev code #:cmd [cmd #f] #:shift [shift #f])
  (new fake-key-event% [key-code code] [meta-down cmd] [shift-down shift]))
(define (view-key! b ev) (send (view b) on-char ev) (pump))
(define (input-key! b ev) (dispatch-key-event b ev) (pump))
(define (enter-binding b)
  (define-values (kind name) (lookup-key (send b get-keymaps) (list (parse-key "Enter"))))
  name)

;; ---- keys on a decoration set's ranges --------------------------------------------------------------

(define ext-a (make-extension "clauses"))
(loading ext-a
         (lambda ()
           (register-decoration-set! 'clauses #:style (decoration-style #:region 'clause))
           (bind-key! "Enter" 'region-test-a #:region 'clause)))

(test-case "a key bound on a region runs its command only with the caret in one of its ranges, by both key paths"
  (define b (tab "one two three"))
  (set-buffer-decorations! 'clauses '((4 . 7)) b)                  ; "two"
  (check-equal? (buffer-decorations 'clauses b) '((4 . 7)))
  (for ([p '(4 5 7)])                                              ; both ends count: Enter at a range's end is in it
    (sel! b p)
    (check-equal? (buffer-regions-at #f b) '(clause) (format "at ~a" p))
    (check-eq? (enter-binding b) 'region-test-a (format "at ~a" p)))
  (sel! b 5)
  (view-key! b (kev #\return))
  (check-equal? (ran!) '(a) "the engine view's path")
  (check-equal? (text b) "one two three" "the region's command ran instead of a new line")
  (input-key! b (kev #\return))
  (check-equal? (ran!) '(a) "input.rkt's path")
  ;; outside: the global Enter, a new line
  (sel! b 1)
  (check-equal? (buffer-regions-at #f b) '())
  (check-eq? (enter-binding b) 'newline-and-indent)
  (view-key! b (kev #\return))
  (check-equal? (ran!) '())
  (check-equal? (text b) "o\nne two three" "outside the range Enter is a new line")
  (close! b))

(define-command (region-test-off) #:title "Region Test Off" #:when (lambda () #f) (set! ran (cons 'off ran)))
(loading ext-a (lambda () (bind-key! "Cmd-K" 'region-test-off #:region 'clause)))

(test-case "#398 on both key paths: a region's command whose #:when says no does nothing"
  (define b (tab "one two three"))
  (set-buffer-decorations! 'clauses '((4 . 7)) b)
  (sel! b 5)
  (check-equal? (buffer-regions-at #f b) '(clause))
  (define-values (kind name) (lookup-key (send b get-keymaps) (list (parse-key "Cmd-K"))))
  (check-eq? name 'region-test-off "the region binds it")
  (view-key! b (kev #\k #:cmd #t))
  (input-key! b (kev #\k #:cmd #t))
  (check-equal? (ran!) '() "not run, by the view's path or input.rkt's")
  (check-equal? (text b) "one two three")
  (close! b))

(test-case "the region's ranges move with the text; the set's style draws nothing"
  (define b (tab "one two three"))
  (set-buffer-decorations! 'clauses '((4 . 7)) b)
  (replace-range! 0 0 ">> " b)
  (sel! b 8)
  (check-equal? (buffer-regions-at #f b) '(clause))
  (check-false (hash-ref (buffer-decoration-style 'clauses b) 'background #f) "a region alone has no wash")
  (close! b))

(test-case "a region keyed to a Language applies only in that Language's tabs"
  (define ext (make-extension "md-only"))
  (loading ext (lambda ()
                 (register-decoration-set! 'md-only #:style (decoration-style #:region 'md-thing))
                 (bind-key! "Enter" 'region-test-b #:region 'md-thing #:mode 'markdown-mode)))
  (define t (tab "plain words here"))
  (set-buffer-decorations! 'md-only '((0 . 5)) t)
  (sel! t 2)
  (check-equal? (buffer-regions-at #f t) '(md-thing) "the range is there")
  (check-eq? (enter-binding t) 'newline-and-indent "but the key is not bound outside Markdown")
  (define m (tab "plain words here" #:ext "md"))
  (set-buffer-decorations! 'md-only '((0 . 5)) m)
  (sel! m 2)
  (check-eq? (enter-binding m) 'region-test-b "in a note it is")
  (close! t) (close! m)
  (unload-extension! ext))

;; ---- keys on a provider's ranges, from the structure ------------------------------------------------

(define ext-h (make-extension "headings"))
(loading ext-h
         (lambda ()
           (register-region-provider!
            'test-heading
            (lambda (st nodes pos)
              (for/first ([n (in-list nodes)] #:when (eq? (structure-node-kind st n) 'heading))
                (structure-node-range st n)))
            #:mode 'markdown-mode)
           (bind-key! "Enter" 'region-test-heading #:region 'test-heading)))

(test-case "a provider's region, asked at the caret from the structure, comes before the Language's keys"
  (define b (tab "# Title here\n\nA paragraph.\n" #:ext "md"))
  (sel! b 4)
  (check-equal? (buffer-regions-at #f b) '(test-heading))
  (check-eq? (enter-binding b) 'region-test-heading "ahead of Markdown's own Enter")
  (view-key! b (kev #\return))
  (check-equal? (ran!) '(heading))
  (sel! b 16)                                                      ; in the paragraph
  (check-equal? (buffer-regions-at #f b) '())
  (check-not-eq? (enter-binding b) 'region-test-heading "the Language's Enter")
  ;; innermost first: a decoration region inside the heading wins there
  (set-buffer-decorations! 'clauses '((2 . 7)) b)
  (sel! b 4)
  (check-equal? (buffer-regions-at #f b) '(clause test-heading) "the shorter range first")
  (check-eq? (enter-binding b) 'region-test-a)
  (sel! b 9)
  (check-equal? (buffer-regions-at #f b) '(test-heading))
  (check-eq? (enter-binding b) 'region-test-heading)
  ;; a provider is not asked in a tab of another Language
  (define t (tab "# not a heading in plain text\n"))
  (sel! t 3)
  (check-equal? (buffer-regions-at #f t) '())
  (close! b) (close! t))

(test-case "a provider that fails is reported and skipped; the lookup goes on"
  (fresh!)
  (define ext (make-extension "broken-provider"))
  (loading ext (lambda () (register-region-provider! 'broken (lambda (st nodes pos) (error "nope")) #:mode 'markdown-mode)))
  (define b (tab "# Title\n" #:ext "md"))
  (sel! b 3)
  (check-equal? (buffer-regions-at #f b) '(test-heading))
  (check-true (for/or ([r reports]) (and (eq? (first r) 'error) (equal? (second r) "broken-provider"))) "named")
  (unload-extension! ext)
  (close! b))

;; ---- clicks, Command-clicks and hovers on ranges (#435, #571) ----------------------------------------

;; The view's position under (x, y), and a range around it.
(define (spot v) (send v position-at 60 20))

(test-case "a plain click on a range whose style takes clicks runs its action and leaves the caret (#435)"
  (define clicked '())
  (define ext (make-extension "clickable"))
  (loading ext (lambda ()
                 (register-decoration-set!
                  'clickable
                  #:style (decoration-style #:click (lambda (buf pos) (set! clicked (cons (list buf pos) clicked)) #t)))))
  (define b (tab "click somewhere in this line please"))
  (define v (view b))
  (define p (spot v))
  (set-buffer-decorations! 'clickable (list (cons (max 0 (- p 3)) (+ p 3))) b)
  (sel! b 0)
  (send v on-event (new fake-mouse-event% [event-type 'left-down] [x 60] [y 20] [left-down #t]))
  (send v on-event (new fake-mouse-event% [event-type 'left-up] [x 60] [y 20]))
  (check-equal? clicked (list (list b p)) "the action got the tab and the position")
  (check-equal? (buffer-selection-start b) 0 "the caret stays")
  (send v on-event (new fake-mouse-event% [event-type 'leave] [x -1] [y -1]))
  (unload-extension! ext)
  (check-equal? (buffer-decorations 'clickable b) '() "unloading clears the set")
  (send v on-event (new fake-mouse-event% [event-type 'left-down] [x 60] [y 20] [left-down #t]))
  (send v on-event (new fake-mouse-event% [event-type 'left-up] [x 60] [y 20]))
  (check-equal? (length clicked) 1 "and its action")
  (check-equal? (buffer-selection-start b) p "the click places the caret again")
  (send v on-event (new fake-mouse-event% [event-type 'leave] [x -1] [y -1]))
  (close! b))

(test-case "two extensions' Command-click actions both run: innermost first, until one takes it; unloading one leaves the other"
  (define log '())
  (define a-takes? #t)
  (define ext1 (make-extension "inner"))
  (define ext2 (make-extension "outer"))
  (loading ext1 (lambda ()
                  (register-decoration-set!
                   'inner #:style (decoration-style #:command-click (lambda (buf pos) (set! log (cons 'inner log)) a-takes?)))))
  (loading ext2 (lambda ()
                  (register-decoration-set!
                   'outer #:style (decoration-style #:command-click (lambda (buf pos) (set! log (cons 'outer log)) #t)))))
  (define b (tab "a Command-click on a range of words in this line"))
  (define v (view b))
  (define p (spot v))
  (set-buffer-decorations! 'inner (list (cons (max 0 (- p 2)) (+ p 2))) b)
  (set-buffer-decorations! 'outer (list (cons 0 (+ p 10))) b)
  (sel! b 0)
  (define (cmd-click!)
    (send v on-event (new fake-mouse-event% [event-type 'left-down] [x 60] [y 20] [left-down #t] [meta-down #t]))
    (send v on-event (new fake-mouse-event% [event-type 'left-up] [x 60] [y 20])))
  (cmd-click!)
  (check-equal? (reverse log) '(inner) "the innermost took it: one action per click")
  (check-equal? (buffer-selection-start b) 0 "taken: the caret stays")
  (set! log '()) (set! a-takes? #f)
  (cmd-click!)
  (check-equal? (reverse log) '(inner outer) "declined: the next range's action runs")
  (set! log '()) (set! a-takes? #t)
  (unload-extension! ext1)
  (cmd-click!)
  (check-equal? (reverse log) '(outer) "the other extension's action still runs")
  (unload-extension! ext2)
  (set! log '())
  (cmd-click!)
  (check-equal? log '())
  (check-equal? (buffer-selection-start b) p "nothing took it: the caret is placed")
  (send v on-event (new fake-mouse-event% [event-type 'leave] [x -1] [y -1]))
  (close! b))

(test-case "an action that fails is reported and skipped, and the next runs; a slow one is named"
  (fresh!)
  (define log '())
  (define ext1 (make-extension "failing"))
  (define ext2 (make-extension "sleepy"))
  (loading ext1 (lambda () (register-decoration-set! 'failing #:style (decoration-style #:command-click (lambda (buf pos) (error "boom"))))))
  (loading ext2 (lambda () (register-decoration-set! 'sleepy #:style (decoration-style #:command-click (lambda (buf pos) (sleep 0.02) (set! log '(sleepy)) #t)))))
  (define b (tab "words words words words words"))
  (define v (view b))
  (define p (spot v))
  (set-buffer-decorations! 'failing (list (cons (max 0 (- p 1)) (+ p 1))) b)
  (set-buffer-decorations! 'sleepy (list (cons 0 (+ p 5))) b)
  (define old-budget (x:transaction-budget-ms))
  (x:set-transaction-budget-ms! 5.0)
  (check-true (send v command-click! p))
  (x:set-transaction-budget-ms! old-budget)
  (check-equal? log '(sleepy) "the next action ran")
  (check-true (for/or ([r reports]) (and (eq? (first r) 'error) (equal? (second r) "failing"))) "the failure, by extension")
  (check-true (for/or ([r reports]) (and (eq? (first r) 'slow) (equal? (second r) "sleepy"))) "the slow one, by extension")
  (unload-extension! ext1) (unload-extension! ext2)
  (close! b))

(test-case "hover: every action is called, the first cursor wins, and a range left hears #f"
  (define heard '())
  (define ext (make-extension "hovering"))
  (loading ext (lambda ()
                 (register-decoration-set!
                  'hovering
                  #:style (decoration-style #:hover (lambda (buf pos mods) (set! heard (cons pos heard)) (and pos 'hand))))))
  (define b (tab "hover over these words and then leave"))
  (define v (view b))
  (define p (spot v))
  (set-buffer-decorations! 'hovering (list (cons (max 0 (- p 2)) (+ p 2))) b)
  (define view-heard '())
  (loading ext (lambda () (add-view-hover-handler! (lambda (view pos mods) (set! view-heard (cons pos view-heard)) 'arrow))))
  (send v on-event (new fake-mouse-event% [event-type 'motion] [x 60] [y 20]))
  (check-equal? heard (list p))
  (check-eq? (send v get-pointer-cursor) 'hand "the range's cursor, first, wins")
  (send v on-event (new fake-mouse-event% [event-type 'leave] [x -1] [y -1]))
  (check-equal? (car heard) #f "the range heard the pointer leave")
  (check-eq? (send v get-pointer-cursor) 'ibeam)
  (check-equal? view-heard '() "a plain view asks no view-wide handler (as before)")
  (unload-extension! ext)
  (send v on-event (new fake-mouse-event% [event-type 'motion] [x 60] [y 20]))
  (check-eq? (send v get-pointer-cursor) 'ibeam "unloaded: no hand")
  (send v on-event (new fake-mouse-event% [event-type 'leave] [x -1] [y -1]))
  (close! b))

(test-case "the view's handlers are a list: two hover handlers are both called; unload removes one (#571)"
  (define b (tab "## A heading\n\nwith [a link](x.md) in a note\n" #:ext "md"))
  (define v (view b))
  (define one '()) (define two '())
  (define ext1 (make-extension "hover-one"))
  (define ext2 (make-extension "hover-two"))
  (loading ext1 (lambda () (add-view-hover-handler! (lambda (view pos mods) (set! one (cons pos one)) #f))))
  (loading ext2 (lambda () (add-view-hover-handler! (lambda (view pos mods) (set! two (cons pos two)) 'arrow))))
  (send v on-event (new fake-mouse-event% [event-type 'motion] [x 60] [y 20]))
  (check-equal? (length one) 1)
  (check-equal? (length two) 1)
  (check-eq? (send v get-pointer-cursor) 'arrow "the first cursor that is not #f")
  (unload-extension! ext2)
  (send v on-event (new fake-mouse-event% [event-type 'motion] [x 61] [y 20]))
  (check-equal? (length one) 2 "the other is still called")
  (check-equal? (length two) 1 "the unloaded one is gone")
  (check-eq? (send v get-pointer-cursor) 'ibeam)
  (send v on-event (new fake-mouse-event% [event-type 'leave] [x -1] [y -1]))   ; before the tab goes: stops the view's poll
  (unload-extension! ext1)
  (close! b))

(test-case "a range's #:menu commands show in the context menu, innermost first, only with the selection in it"
  (define ext (make-extension "menus"))
  (loading ext (lambda ()
                 (register-decoration-set! 'menu-inner #:style (decoration-style #:menu '(region-test-a)))
                 (register-decoration-set! 'menu-outer #:style (decoration-style #:menu '(region-test-b region-test-heading)))))
  (define b (tab "one two three four"))
  (set-buffer-decorations! 'menu-inner '((4 . 7)) b)
  (set-buffer-decorations! 'menu-outer '((0 . 13)) b)
  (sel! b 5)
  (check-equal? (context-provider-groups b) '((region-test-a) (region-test-b region-test-heading)))
  (sel! b 10)
  (check-equal? (context-provider-groups b) '((region-test-b region-test-heading)))
  (sel! b 16)
  (check-equal? (context-provider-groups b) '() "outside every range: none")
  (unload-extension! ext)
  (sel! b 5)
  (check-equal? (context-provider-groups b) '() "unloaded: the sets are cleared, so the items go")
  (close! b))

;; ---- unload -----------------------------------------------------------------------------------------

(test-case "unloading takes away an extension's region keys, provider and ranges, and leaves another's"
  (define b (tab "# Title\n\nbody text\n" #:ext "md"))
  (set-buffer-decorations! 'clauses '((10 . 14)) b)
  (sel! b 3)
  (check-eq? (enter-binding b) 'region-test-heading)
  (sel! b 11)
  (check-eq? (enter-binding b) 'region-test-a)
  (unload-extension! ext-h)
  (sel! b 3)
  (check-equal? (buffer-regions-at #f b) '() "the provider is gone")
  (check-not-eq? (enter-binding b) 'region-test-heading)
  (sel! b 11)
  (check-eq? (enter-binding b) 'region-test-a "the other extension's region still has its key")
  (unload-extension! ext-a)
  (check-equal? (buffer-decorations 'clauses b) '() "its set is cleared")
  (check-not-eq? (enter-binding b) 'region-test-a "and its key is gone")
  (close! b))

(test-case "contracts: a style's actions must take the tab and the position"
  (check-exn exn:fail:contract? (lambda () (decoration-style #:click (lambda (x) #t))))
  (check-exn exn:fail:contract? (lambda () (decoration-style #:hover (lambda (b p) #t))))
  (check-exn exn:fail:contract? (lambda () (decoration-style #:region "clause")))
  (check-exn exn:fail:contract? (lambda () (register-region-provider! 'r (lambda (x) #f)))))

;; ---- cost -------------------------------------------------------------------------------------------

;; A key's lookup at the end of a 282 KB note, with a provider registered so the structure is asked: the
;; median of many rounds, the caret moving between two places each round so the cache never answers.
(test-case "a key's lookup in a large note stays small (median of many rounds)"
  (define ext (make-extension "cost"))
  (loading ext (lambda () (register-region-provider! 'cost-item (lambda (st nodes pos) #f) #:mode 'markdown-mode)))
  (define chunk (string-append "## Section\n\nSome prose that a lawyer writes about the matter at hand, with detail.\n\n"
                               "- first item of a list\n- second item\n  - nested item\n- third\n\n"
                               "Another paragraph follows the list here.\n\n"))
  (define b (tab (string-append* (for/list ([i 1500]) chunk)) #:ext "md"))
  (define end (buffer-length b))
  (define (median xs) (list-ref (sort xs <) (quotient (length xs) 2)))
  (define us
    (median (for/list ([i 300])
              (sel! b (if (even? i) end (- end 5)))
              (define t0 (current-inexact-monotonic-milliseconds))
              (lookup-key (send b get-keymaps) (list (parse-key "Enter")))
              (* 1000.0 (- (current-inexact-monotonic-milliseconds) t0)))))
  (printf "region lookup at the end of a ~a-character note: ~a us (median of 300)\n" end (real->decimal-string us 1))
  (check-true (< us 2000.0) (format "~a us" us))
  (unload-extension! ext)
  (close! b))

(x:set-extension-reporter! app-reporter)
(delete-directory/files dir)
