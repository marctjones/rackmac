#lang racket/base
;; The Parts window (docs/REDESIGN.md §3.3, §3.7): the person's own parts, each with what it may do and what can be done with it; who provides
;; what a part of theirs offers to; and Rackmac's own parts. What stands here is asked again whenever the registry changes or a button here
;; was pressed. What is done is done at once.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" ask-choice button call-soon choice column computed focus! has-the-words? list-source list-view open-window row scroll-area signal signal-peek signal-ref
                  signal-map signal-set! signal-view text text-field window-closed? window-content window-to-front! wrap-row)
         "../rackmac-kernel/main.rkt" "approvals.rkt" "error-place.rkt" "files.rkt" "live-change.rkt" "look.rkt" "menus.rkt" (only-in "own-command.rkt" customize!) "own-definitions.rkt" "part-name.rkt" "parts.rkt" "registry-changes.rkt" "shown-source.rkt" "start.rkt" "stop.rkt" "surface-text.rkt" "what-does-this.rkt" "window.rkt")
(provide show-parts (contract-out [open-parts-window! (-> any)]))

(define shown #f)
(define (open-parts-window!)
  (if (and shown (not (window-closed? shown)))
      (window-to-front! shown)
      (begin
        (set! shown (open-window (hear-stop! (page)) #:title "Parts" #:width 620 #:height 640 #:min-width 460 #:min-height 280
                                 #:menu-bar? #f #:follow-appearance window-theme #:owner (open-shell!)))
        (focus! (named-in (window-content shown) "Find a Part"))))
  shown)

(define-command (show-parts)
  #:title "&Parts\u2026" #:help "Shows your own parts and Rackmac's: turn one off, load it again, or choose which one is used." #:repeatable? #f
  (call-soon open-parts-window!))
(void (register! 'menu-item 'show-parts (menu-item 'show-parts 'tools 10 10)))

;; What is not in the registry, such as an approval or a file, changes by what is done here: then this counts up.
(define done (signal 0))
(define (done!) (void (signal-set! done (add1 (signal-peek done)))))

;; Does what a button says. When it cannot be done the person is told why.
(define ((doing thunk))
  (with-handlers ([exn:fail? (lambda (e) (ask-choice shown "That could not be done." '("OK") void #:detail (exn-message e) #:default 0))])
    (thunk))
  (done!))

;; ---- the page ---------------------------------------------------------------------------------------

(define (page)
  (define changes (registry-signal))
  ;; asked: a thunk. Shown again when what it gives has changed, or something was done.
  (define (following asked show)
    (signal-view (computed (lambda () (signal-ref changes) (cons (signal-ref done) (asked))) #:equal? equal?)
                 (lambda (now) (show (cdr now)))))
  (define words (signal ""))
  (define (find!)
    (define field (named-in (window-content shown) "Find a Part"))
    (when field (focus! field)))
  (define lines
    (computed (lambda ()
                (signal-ref changes) (signal-ref done)
                (define typed (signal-ref words))
                (filter (lambda (line) (has-the-words? typed line)) (part-lines)))
              #:equal? equal?))
  (column #:align 'stretch
          #:keys (hasheq (list (shortcut-mod) #\f) find!)
          (row #:padding 20 #:gap 8 #:align 'center
               (text-field words #:name "Find a Part" #:placeholder "Find a part" #:grow 1
                           #:on-change (lambda (typed) (signal-set! words typed))))
          (list-view #:source (signal-map (lambda (its) (list-source its #:key values #:label values)) lines)
                     #:name "Shown Parts" #:selection 'many #:height 140 #:empty "No part has these words.")
          (scroll-area #:grow 1
                       (signal-view words
                                    (lambda (typed)
                                      (column #:padding 20 #:gap 24 #:align 'stretch
                                              (following (lambda () (let ([its (filter-own typed (own-parts))]) (list* its (map (lambda (p) (permissions-of (own-part-id p))) its) (map (lambda (p) (changes-in-place (own-part-id p))) its)))) (lambda (now) (own-section (car now))))
                                              (following replaceables provider-section)
                                              (following (lambda () (map approval-part (stray-approvals))) stray-section)
                                              (following levels-as-set permissions-section)
                                              (following (lambda () (filter-shipped typed (shipped-parts))) shipped-section)))))))
;; The text of each part the window lists, one line each.
(define (part-lines)
  (append (for/list ([p (in-list (own-parts))]) (format "~a — ~a" (own-part-id p) (state-words (own-part-state p))))
          (for/list ([r (in-list (replaceables))]) (string-titlecase (symbol->string (replaceable-service r))))
          (for/list ([id (in-list (map approval-part (stray-approvals)))]) (symbol->string id))
          (map part-name (shipped-parts))))
(define (filter-own typed parts)
  (filter (lambda (p) (has-the-words? typed (format "~a — ~a" (own-part-id p) (state-words (own-part-state p))))) parts))
(define (filter-shipped typed ids)
  (filter (lambda (id) (has-the-words? typed (part-name id))) ids))

(define (section title . rows) (apply column #:gap 12 #:align 'stretch (text title #:style-class 'heading) rows))
(define (note words) (text words #:font 'caption #:foreground 'text-2 #:wrap? #t))
(define (nothing) (column))

(define (own-section parts)
  (apply section "Your Parts"
         (append (if (safe-mode?) (list (text "Rackmac is in safe mode, so your parts are off. Help > Restart Normally turns them on again." #:wrap? #t)) '())
                 (if (null? parts) (list (text "You have none yet. Tools > New Command makes one." #:wrap? #t)) (map own-line parts)))))

(define (own-line p)
  (define-values (id path state) (values (own-part-id p) (own-part-path p) (own-part-state p)))
  (define (act label thunk) (button label #:name (format "~a: ~a" label id) #:action (doing thunk)))
  (define (on!) (load-with-approval! path #:owner shown #:on-allowed (lambda (_id) (done!))))
  (column #:gap 6 #:align 'stretch
          (text (format "~a \u2014 ~a" id (state-words state)))
          (case (own-part-whose p)
            [(own) #f]
            [(changed) (note "It was your own, and another program than Rackmac has changed its files. You are asked about it when you turn it on.")]
            [else (note (string-append "It is not your own, so it is asked about more strictly."
                                       (cond [(member '(inside) (own-part-requests p)) ""]      ; which the list below says
                                             [(apart-problem) => (lambda (why) (format " It runs inside Rackmac, since this system cannot keep it in a program of its own (~a)." why))]
                                             [else " It runs in a program of its own, which the system keeps from your files, other programs and the network."])))])
          (case (if (null? (own-part-patches p)) (own-part-copy p) 'patched)
            [(patched) (note "Rackmac's own, with the definitions below as you changed them. While it is on, it is used in place of Rackmac's own.")]
            [(current) (note "Your copy of Rackmac's own. While it is on, it is used in its place. Turn it off to have Rackmac's own back.")]
            [(older) (note "Your copy of Rackmac's own, which has changed since you made it: what is new there is not in yours.")]
            [else #f])
          (note (if (null? (own-part-requests p))
                    (string-append every-part " It has access to nothing else.")
                    (string-join (map request-words (own-part-requests p)) ". " #:after-last ".")))
          (let ([allowed (permissions-of id)])
            (and (pair? allowed) (note (string-append "You allowed it to: " (string-join (map request-words allowed) ". ") "."))))
          (and (own-part-problem p) (note (string-append "Last problem: " (own-part-problem p))))
          (apply wrap-row #:gap 8 #:line-gap 8
                 (append
                  (case state
                    [(on changed) (list (act "Load Again" on!) (act "Turn Off" (lambda () (turn-off-part! id))))]
                    [(safe-mode) (if (part-off? id) '() (list (act "Turn Off" (lambda () (turn-off-part! id)))))]
                    [else (list (act (if (eq? state 'not-allowed) "Turn On\u2026" "Turn On") on!))])
                  (if (null? (own-part-patches p)) (list (act "Edit" (lambda () (edit! path)))) '())
                  (let ([place (own-part-place p)]) (if place (list (act (place-button place) (lambda () (show-error-place! place)))) '()))
                  (if (memq state '(on changed)) (list (act "What It Adds" (lambda () (explain! (thing 'part id))))) '())
                  (if (pair? (permissions-of id)) (list (act "Ask Again" (lambda () (forget-permissions! id)))) '())
                  (if (or (not (eq? 'other (own-part-whose p))) (ormap (lambda (a) (eq? (approval-part a) id)) (approvals-now)))
                      (list (act "Withdraw Approval" (lambda () (withdraw! id))))
                      '())))
          (apply column #:gap 8 #:align 'stretch (map (lambda (its) (definition-line p (car its) (cdr its))) (own-part-patches p)))
          (if (memq state '(on changed)) (in-place-lines id) #f)))
;; What the person ran inside the part since it was loaded (live-change.rkt).
(define (in-place-lines id)
  (define its (changes-in-place id))
  (and (pair? its)
       (column #:gap 8 #:align 'stretch
               (note "Changed while it runs, and used as it is now until the part is loaded again:")
               (apply column #:gap 8 #:align 'stretch
                      (for/list ([c (in-list its)])
                        (define name (or (live-change-name c) (let ([words (string-normalize-spaces (live-change-text c))]) (if (> (string-length words) 40) (string-append (substring words 0 40) "\u2026") words))))
                        (define (act label thunk) (button label #:name (format "~a: ~a" label name) #:action (doing thunk)))
                        (row #:gap 8 #:align 'center
                             (text (format "~a, in ~a" name (live-change-module c)) #:grow 1)
                             (and (live-change-name c) (live-change-before c) (act "Compare" (lambda () (compare-change! c))))
                             (act "Take Back" (lambda () (put-back! id c))))))
               (and (pair? (rest its))
                    (row (button "Take All Back" #:name (format "Take All Back: ~a" id) #:action (doing (lambda () (for ([c (in-list its)]) (put-back! id c))))))))))
;; now: the definition as Rackmac's own has it now, or #f.
(define (definition-line part p now)
  (define name (patch-name p))
  (define (act label thunk) (button label #:name (format "~a: ~a" label name) #:action (doing thunk)))
  (define same? (and now (equal? (part-definition-hash now) (patch-replaces p))))
  (column #:gap 6 #:align 'stretch
          (text (format "~a, in ~a" name (patch-module p)))
          (cond [same? #f]
                [now (note "Rackmac's own has changed since you changed it, so yours is not used. Compare the two, and then keep yours or take it back.")]
                [else (note "Rackmac's own part does not have it any more, so yours is not used.")])
          (row #:gap 8
               (act "Edit" (lambda () (edit-mine! part p)))
               (and now (act "Compare" (lambda () (compare-with-own! part p))))
               (and now (not same?) (act "Keep Mine" (lambda () (keep-mine! part p shown done!))))
               (act "Take Back" (lambda () (take-back! part p shown done!))))))
(define (state-words state)
  (case state
    [(on) "on"]
    [(changed) "on, and its files have changed since"]
    [(off) "off"]
    [(stopped) "turned off by Rackmac, because it failed too often"]
    [(not-allowed) "not allowed yet"]
    [(not-on) "not on yet"]
    [(failed) "could not be loaded"]
    [else "off in safe mode"]))

(define (edit! folder)
  (define-values (main) (with-handlers ([exn:fail? (lambda (_) "part.rktd")])
                          (define-values (manifest _hash) (read-part-manifest folder))
                          (part-manifest-main manifest)))
  (void (open-file! (build-path folder main)))
  (void (open-shell!)))

;; ---- how often to ask -------------------------------------------------------------------------------

;; What a part can do is asked about when it first does it (docs/TRUST.md §17). How often is kept by the kernel, where no part can change it.
(define level-choices '(each once tell never))
(define level-titles '("Ask each time" "Ask once for each part" "Only tell me" "Never ask"))
(define level-lines
  '((all "Everything that reaches outside Rackmac" "What your parts do with the documents you use them in is never asked.")
    (files "Files elsewhere" "Files and folders outside your notes and the documents you have open.")
    (network "The network" "Connecting to another computer, and opening links.")
    (programs "Other programs" "Starting a program, which can do all that you can.")
    (secrets "What may be secret" "What you copy in any program, and environment variables, which can have passwords and keys.")
    (full "Full access" "A part that Rackmac cannot hold to anything.")
    (others "Parts that are not your own" "From somebody else, from the assistant, or changed by another program. The stricter of this and the above holds.")))
(define (levels-as-set) (map (lambda (line) (level-now (first line))) level-lines))
(define (permissions-section levels)
  (apply section "When Parts Ask You"
         (note "This helps you to know what a part does. It is no wall against one that is written to harm you: turn on only what you trust.")
         (for/list ([line (in-list level-lines)] [level (in-list levels)])
           (define own? (not (memq (first line) '(all others))))      ; can be as the first line says
           (define titles (for/hasheq ([c (in-list level-choices)] [t (in-list level-titles)]) (values c t)))
           (row #:gap 16 #:align 'center
                (column #:grow 1 #:gap 2 #:align 'stretch (text (second line)) (note (third line)))
                (choice (if own? (cons #f level-choices) level-choices) #:label (lambda (c) (hash-ref titles c "As above"))
                        #:name (format "When to ask: ~a" (second line)) #:selected (signal level)
                        #:on-change (lambda (c) ((doing (lambda () (set-level! (first line) c))))))))))

;; ---- who provides what --------------------------------------------------------------------------------

(define (provider-section services)
  (if (null? services)
      (nothing)
      (apply section "In Place of Rackmac's Own" (map provider-line services))))
(define (provider-line r)
  (define service (replaceable-service r))
  (column #:gap 6 #:align 'stretch
          (row #:gap 16 #:align 'center
               (column #:grow 1 #:gap 2 #:align 'stretch (text (string-titlecase (symbol->string service))) (note (replaceable-doc r)))
               (choice (cons #f (replaceable-offers r)) #:label (lambda (o) (if o (symbol->string o) "Rackmac's own"))
                       #:name (format "Which part is used for: ~a" service)
                       #:selected (signal (replaceable-chosen r))
                       #:on-change (lambda (o) ((doing (lambda () (choose! service o)))))))
          (and (replaceable-trial? r)
               (column #:gap 6 #:align 'stretch
                       (note "On trial. Rackmac keeps what was there before until you keep the new one.")
                       (row #:gap 8
                            (button "Keep" #:name (format "Keep: ~a" service) #:action (doing (lambda () (keep-choice! service))))
                            (button "Go Back" #:name (format "Go back: ~a" service) #:action (doing (lambda () (go-back-and-tell! service)))))))))
(define (choose! service id)
  (if (and (not id) (for/or ([r (in-list (replaceables))]) (and (eq? (replaceable-service r) service) (replaceable-trial? r))))
      (go-back-and-tell! service)
      (choose-provider! service id)))
(define (go-back-and-tell! service)
  (define refused (go-back! service))
  (unless (null? refused)
    (ask-choice shown "Some changes could not be made again." '("OK") void #:default 0
                #:detail (format "~a of the changes made while the other part was on trial did not fit any more." (length refused)))))

;; ---- the rest -----------------------------------------------------------------------------------------

(define (stray-section ids)
  (if (null? ids)
      (nothing)
      (apply section "Approvals of Parts That Are Gone"
             (for/list ([id (in-list ids)])
               (row #:gap 16 #:align 'center
                    (text (symbol->string id) #:grow 1)
                    (button "Withdraw Approval" #:name (format "Withdraw Approval: ~a" id) #:action (doing (lambda () (withdraw! id)))))))))

(define (shipped-section ids)
  (section "Rackmac's Own Parts"
           (note "These are always there: when no part of yours does their work, or one of yours fails, they do it. To change one, open its program and choose Tools > Change This Definition, or change a copy of all of it: yours is then used in its place.")
           (apply column #:gap 4 #:align 'stretch
                  (for/list ([id (in-list ids)])
                    (row #:gap 16 #:align 'center
                         (text (part-name id) #:grow 1)
                         (button "What It Adds" #:name (format "What It Adds: ~a" (part-name id)) #:action (doing (lambda () (explain! (thing 'part id)))))
                         (button "Show Program" #:name (format "Show Program: ~a" (part-name id))
                                 #:action (doing (lambda () (show-source-at! (build-path shipped-folder (symbol->string id) "main.rkt") 0 0))))
                         (button "Customize a Copy" #:name (format "Customize a Copy: ~a" (part-name id))
                                 #:action (doing (lambda () (customize! id) (void (open-shell!))))))))))
