#lang racket/base
;; What a person does with parts of their own, from a new process and without a window on the screen: a picker of theirs is allowed and takes the
;; place of Rackmac's, a command is made, allowed, used, changed and loaded again, and a part is turned off and on and its approval withdrawn.
;;   RALLY_HOST=headless HOME=$(mktemp -d) racket rackmac-shell/bench/own-command.rkt
;; It takes some seconds. It writes below HOME, so give it one of its own. It stops with an error when something did not work.
(require racket/file racket/list racket/runtime-path racket/string
         (only-in "../../rally/rally/main.rkt" signal-peek window-root)
         (only-in "../../rally/rally/element.rkt" root-focused)
         (only-in "../../rally/rally/text.rkt" selection-single)
         (only-in "../../rally/rally/test.rkt" accessibility-node-name click! current-choice-answer current-host-loop find find-all handle-node headless-window-key! headless-window-type! run-host-step!)
         "../../rackmac-kernel/main.rkt" "../approvals.rkt" "../entries.rkt" "../files.rkt" "../launch.rkt" "../own-command.rkt" "../parts.rkt"
         "../parts-window.rkt" "../picker.rkt" "../settings.rkt" "../window.rkt" "../workspace.rkt"
         (only-in "../../rackmac-kernel/part/text.rkt" document-text rope->string)
         (only-in "../host.rkt"))
(unless (equal? (getenv "RALLY_HOST") "headless") (error 'own-command "set RALLY_HOST=headless: this opens no window on the screen"))
(when (directory-exists? (parts-folder)) (error 'own-command "HOME already has parts; give it an empty one"))
(void (current-host-loop 'stepped))
(void (current-choice-answer (lambda (message buttons) (printf "  [asked] ~a\n" message) 0)))

(define-runtime-path plain-picker "../../studies/redesign/plain-picker")
(define (now) (current-inexact-milliseconds))
(define (tidy ms) (/ (round (* 10.0 ms)) 10.0))
(define (step!) (run-host-step! #:timeout 0.01))
(define (steps! n) (for ([_ (in-range n)]) (step!)))
(define (until what ok?)
  (define deadline (+ (now) 8000))
  (let wait () (unless (or (ok?) (> (now) deadline)) (step!) (wait)))
  (unless (ok?) (error 'own-command "~a did not happen; reports: ~s" what (map report-message (recent-reports 9)))))
(define-syntax-rule (timed what done? act ...)
  (let ([start (now)])
    act ...
    (until what (lambda () done?))
    (printf "  ~a ~a ms\n" (string-append what (make-string (max 1 (- 44 (string-length what))) #\space)) (tidy (- (now) start)))))

(make-directory* (parts-folder))
(copy-directory/files plain-picker (build-path (parts-folder) "plain-picker"))
;; The copy that is loaded.
(define (current-part id) (findf (lambda (o) (eq? (owner-id o) id)) (loaded-owners)))
(define (state-of id) (for/first ([p (in-list (own-parts))] #:when (eq? (own-part-id p) id)) (own-part-state p)))

;; ---- a start with a part that is not allowed yet --------------------------------------------------------
(define began (now))
(define questions (start! #:safe? #f))
(define window (open-shell!))
(started! window)
(define view (new-file!))
(printf "  start, with one part to ask about            ~a ms\n" (tidy (- (now) began)))
(unless (= (length questions) 1) (error 'own-command "~a questions and not one" (length questions)))
(ask-about-parts! questions #:owner window)
(define parts (open-parts-window!))
(define (press! in name) (click! (find in #:role 'button #:name name)))
(define (allow!) (press! (asking-window) "Allow and Turn On"))
(steps! 5)
(timed "allow a part, until it is on" (eq? (state-of 'plain-picker) 'on) (allow!))

;; ---- another picker ---------------------------------------------------------------------------------------
(define (picker-of) (let ([r (findf (lambda (r) (eq? (replaceable-service r) 'picker)) (replaceables))]) (and r (replaceable-chosen r))))
(steps! 5)
(void (find parts #:name "Which part is used for: picker"))
(choose-provider! 'picker 'plain-picker)
(until "the choice" (lambda () (eq? (picker-of) 'plain-picker)))
(define field (root-focused (window-root window)))
(define picked 'none)
(define (focus-moved?) (not (eq? (root-focused (window-root window)) field)))
(timed "the other picker opens" (focus-moved?)
       (pick! (pick-request "Commands" "Find" #f (for/list ([i 5]) (candidate i (format "Number ~a" i) #f #f)) #f "") (lambda (a) (set! picked a))))
(headless-window-key! window 'escape)
(until "Escape" (lambda () (not picked)))

;; ---- a command of one's own -------------------------------------------------------------------------------
(define folder (make-own-command! "Shout It"))
(define main (build-path folder "main.rkt"))
(define source-view (open-file! main))
(steps! 10)
(timed "load a new command" (eq? (state-of 'shout-it) 'on) (void (run! source-view 'load-this-part)))
(define (text-of v) (rope->string (document-text (document-record-value (view-record (signal-peek workspace-signal) v)))))
(timed "run it" #t (void (run! view 'shout-it)))

;; Its text is changed in its own pane, as by typing over what is selected.
(define (retype! old new)
  (define at (caar (regexp-match-positions (regexp-quote old) (text-of source-view))))
  (change-workspace! (focus-change source-view))
  (steps! 3)
  (update-view! source-view #:selection (selection-single at (+ at (string-length old))))
  (steps! 3)
  (headless-window-type! window new)
  (until "the typing" (lambda () (string-contains? (text-of source-view) new))))
(retype! "(replace-selection! ctx (string-upcase (selected-text ctx)))" "(insert-text! ctx \"Again!\")")
(define before (current-part 'shout-it))
(timed "load it again" (let ([o (current-part 'shout-it)]) (and o (not (eq? o before)))) (void (run! source-view 'load-this-part)))
(timed "run the changed one" (string-contains? (text-of view) "Again!") (void (run! view 'shout-it)))

;; A mistake in it: the one from before goes on, and the person is told.
(retype! "(define-command (shout-it ctx)" "(define-command (shout-it ctx")
(define good (current-part 'shout-it))
(define told #f)
(parameterize ([current-choice-answer (lambda (question _buttons) (set! told question) 0)])
  (void (run! source-view 'load-this-part))
  (until "the mistake to be told" (lambda () told)))
(printf "  told of a mistake: ~s\n" told)
(unless (eq? (current-part 'shout-it) good) (error 'own-command "the version from before is gone"))

;; ---- off, on, withdrawn --------------------------------------------------------------------------------------
(void (open-parts-window!))
(steps! 5)
(timed "turn it off" (eq? (state-of 'shout-it) 'off) (press! parts "Turn Off: shout-it"))
(when (registry-lookup 'command 'shout-it) (error 'own-command "its command is still there"))
(steps! 5)
(timed "withdraw the picker's approval" (eq? (state-of 'plain-picker) 'not-allowed) (press! parts "Withdraw Approval: plain-picker"))
(steps! 5)
(void (find parts #:role 'label #:name #rx"plain-picker . not allowed yet"))
(set! picked 'none)
(change-workspace! (focus-change view))
(steps! 5)
(set! field (root-focused (window-root window)))
(timed "Rackmac's own picker opens instead" (focus-moved?)
       (pick! (pick-request "Commands" "Find" #f (list (candidate 0 "One" #f #f)) #f "") (lambda (a) (set! picked a))))
(headless-window-key! window 'escape)
(until "Escape" (lambda () (not picked)))
(printf "  problems reported so far: ~s\n" (map report-message (recent-reports 9)))
