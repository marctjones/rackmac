#lang racket/base
;; CONTEXT (docs/COMMAND-CONTEXT-DESIGN.md): a command edits the tab it started in, even when the person
;; moves focus while it waits (a dialog, a yield). The event loop steps out of any command (frame.rkt's
;; dispatcher), so a tab click, the close box or a timer then moves the focus, not the command's tab, and
;; a command such an event starts is a top-level one. A command's own switch (New Note's way, or a hook
;; it runs) carries it. Hidden windows; the one modal dialog is closed by a timer.
(require "no-front.rkt")        ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: nothing here may touch the person's settings
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require (only-in "../rackmac/mode.rkt" find-mode))
(require rackunit racket/class racket/gui/base racket/list
         "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt" "../rackmac/editor.rkt" "../rackmac/hook.rkt"
         "../rackmac/ext/text-tools/record-actions.rkt"
         ;; frame.rkt installs nothing until a window is made: the first test runs with none, as before CONTEXT
         (only-in "../rackmac/frame.rkt" make-main-frame main-tabs main-document-view main-frame close-main-frame!)
         (only-in "../rackmac/buffer-api.rkt" insert-text buffer-length buffer-substring set-buffer-selection!)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))
(define (note name text)
  (define b (new-buffer! name #:mode 'markdown-mode))
  (insert-text text b)
  (send (engine-document-of b) set-modified #f)
  b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (append! b s) (set-buffer-selection! (buffer-length b) (buffer-length b) b) (insert-text s b))
;; An event queued as the person's: drain! waits until every one has run, so no case depends on when
;; the event loop gets to a low-priority callback.
(define pending 0)
(define (queue! thunk)
  (set! pending (add1 pending))
  (queue-callback (lambda () (set! pending (sub1 pending)) (thunk)) #f))
;; Runs every event waiting, as a dialog's loop or a yield in a command does: until the queued ones
;; have run (5 s at most), then whatever else is ready.
(define (drain!)
  (define give-up (+ (current-inexact-milliseconds) 5000))
  (let loop () (when (and (> pending 0) (< (current-inexact-milliseconds) give-up)) (sleep/yield 0.002) (loop)))
  (let loop () (when (yield) (loop))))
(define (tab-index b) (index-of (visible-buffers) b))
;; The person clicks b's tab: the tab strip's own path.
(define (click-tab! b) (send (main-tabs) select-tab! (tab-index b)))
;; The person clicks b's close box.
(define (close-box! b) (send (main-tabs) on-close-request (tab-index b)))
(define (close-all!) (for ([b (in-list (visible-buffers))]) (kill-buffer! b)))

;; ---- commands under test --------------------------------------------------------------------------
;; Waits (events run), then edits the tab it acts on.
(define-command (cc-wait-edit) #:help "Test." (drain!) (append! (current-buffer) "X"))
;; Waits on a modal dialog that a timer closes, then edits.
(define dialog-timer-action #f)
(define-command (cc-dialog-edit) #:help "Test."
  (define d (new dialog% [label "CONTEXT test"] [width 10] [height 10]))
  (define tm (new timer% [notify-callback (lambda () (when dialog-timer-action (dialog-timer-action))
                                            (send d show #f))]
                  [interval 30] [just-once? #t]))
  (send d show #t)
  (append! (current-buffer) "D"))
;; Runs a hook of its own, whose handler may switch tabs (the command's own code), then edits.
(define-command (cc-hook-edit) #:help "Test." (run-hook 'cc-test-hook) (append! (current-buffer) "H"))
;; New Note's way: makes a tab, switches to it, edits it.
(define made #f)
(define-command (cc-new-edit) #:help "Test."
  (set! made (new-buffer! "cc-new.md" #:mode 'markdown-mode))
  (set-current-buffer! made)
  (append! (current-buffer) "N"))
;; The palette's way: waits, then runs another command nested.
(define-command (cc-edit) #:help "Test." (append! (current-buffer) "E"))
(define-command (cc-outer) #:help "Test." (drain!) (run-command 'cc-edit))
;; Leaves a thread and a queued callback behind, which read the tab after it returns.
(define later-sema (make-semaphore 0))
(define later-thread #f)
(define seen-by-thread #f)
(define seen-by-callback #f)
(define-command (cc-leaves-work) #:help "Test."
  (set! later-thread (thread (lambda () (semaphore-wait later-sema) (set! seen-by-thread (current-buffer)))))
  (queue-callback (lambda () (set! seen-by-callback (current-buffer))) #f))
;; Keeps its parameterization, as a thread it made would inherit it.
(define kept-pz #f)
(define-command (cc-keeps-pz) #:help "Test." (set! kept-pz (current-parameterization)))
;; Closes its own tab, then edits what it acts on.
(define-command (cc-close-then-edit) #:help "Test." (run-command 'close-tab) (append! (current-buffer) "C"))
;; Keeps its context's box, then fails.
(define kept-box #f)
(define-command (cc-fails) #:help "Test." (set! kept-box (current-command-context)) (error 'cc-fails "on purpose"))
(define-command (cc-asks [s (ask-text "Words")]) #:help "Test." (append! (current-buffer) s))
;; Changes nothing; for the cost.
(define-command (cc-cheap) #:help "Test." (void))

;; ---- before any window: no dispatcher, as before CONTEXT -------------------------------------------
(test-case "with no window made, an event during a command is still that command's, as before"
  (define dispatch-before (event-dispatch-handler))
  (define a (note "cc-nowin-a.md" "a"))
  (define b (note "cc-nowin-b.md" "b"))
  (set-current-buffer! a)
  (queue! (lambda () (set-current-buffer! b)))
  (run-command 'cc-wait-edit)
  (check-equal? (text a) "a" "with no dispatcher the queued switch is the command's own")
  (check-equal? (text b) "bX")
  (check-eq? (current-buffer) b)
  (check-eq? (event-dispatch-handler) dispatch-before "nothing is installed without a window")
  (close-all!))

;; A handler of our own, there before the first window: the dispatcher must chain to it.
(define events-seen 0)
(define prior-handler (let ([h (event-dispatch-handler)]) (lambda (es) (set! events-seen (add1 events-seen)) (h es))))
(event-dispatch-handler prior-handler)
(define f (make-main-frame))   ; hidden: show is never called
(define installed-handler (event-dispatch-handler))

(test-case "the dispatcher is installed once, with the first window, and chains to the one before"
  (check-not-eq? installed-handler prior-handler)
  (define n events-seen)
  (queue-callback void #f)
  (drain!)
  (check-true (> events-seen n) "the handler that was there before still dispatches")
  (define f2 (make-main-frame))
  (check-eq? (event-dispatch-handler) installed-handler "a second window installs nothing more")
  (close-main-frame! f2)
  (check-eq? (main-frame) f))

;; ---- the row's test: focus moves the event loop's way, the edit lands in the first tab --------------
(test-case "a tab clicked while a command waits: the edit lands in its tab; the strip and the view follow the click"
  (define a (note "cc-a.md" "a"))
  (define b (note "cc-b.md" "b"))
  (set-current-buffer! a)
  (queue! (lambda () (click-tab! b)))          ; queued before the command, run by its yield
  (run-command 'cc-wait-edit)
  (check-equal? (text a) "aX")
  (check-equal? (text b) "b")
  (check-eq? (current-buffer) b "focus is where the person put it")
  (check-equal? (send (main-tabs) get-selection) (tab-index b) "the tab strip shows the click")
  (check-not-false (memq (main-document-view) (send (engine-document-of b) get-views)) "the shown tab is b's")
  (check-regexp-match #rx"cc-b" (send f get-label))
  (close-all!))

(test-case "a timer firing in a modal dialog the command opened: the same"
  (define a (note "cc-da.md" "a"))
  (define b (note "cc-db.md" "b"))
  (set-current-buffer! a)
  (set! dialog-timer-action (lambda () (click-tab! b)))
  (run-command 'cc-dialog-edit)
  (set! dialog-timer-action #f)
  (check-equal? (text a) "aD")
  (check-equal? (text b) "b")
  (check-eq? (current-buffer) b)
  (check-equal? (send (main-tabs) get-selection) (tab-index b))
  (close-all!))

(test-case "while the command waits, the chrome already shows the focused tab"
  (define a (note "cc-ca.md" "a"))
  (define b (note "cc-cb.md" "b"))
  (set-current-buffer! a)
  (define during #f)
  (queue! (lambda () (click-tab! b)))
  (queue! (lambda () (set! during (list (send (main-tabs) get-selection) (main-document-view)
                                                 (send f get-label)))))
  (run-command 'cc-wait-edit)
  (check-equal? (car during) (tab-index b))
  (check-not-false (memq (cadr during) (send (engine-document-of b) get-views)))
  (check-regexp-match #rx"cc-cb" (caddr during))
  (check-equal? (text a) "aX")
  (close-all!))

;; ---- the command's own switches carry it -------------------------------------------------------
(test-case "a hook the command runs that switches tabs carries the command"
  (define a (note "cc-ha.md" "a"))
  (define b (note "cc-hb.md" "b"))
  (set-current-buffer! a)
  (define (h) (set-current-buffer! b))
  (add-hook! 'cc-test-hook h)
  (run-command 'cc-hook-edit)
  (remove-hook! 'cc-test-hook h)
  (check-equal? (text a) "a")
  (check-equal? (text b) "bH")
  (check-eq? (current-buffer) b)
  (close-all!))

(test-case "a command that makes a tab and switches to it (New Note's way) edits the new tab"
  (define a (note "cc-na.md" "a"))
  (set-current-buffer! a)
  (run-command 'cc-new-edit)
  (check-equal? (text made) "N")
  (check-equal? (text a) "a")
  (check-eq? (current-buffer) made)
  (close-all!))

(test-case "a nested command (the palette's pick) gets the outer command's tab, after a click too"
  (define a (note "cc-pa.md" "a"))
  (define b (note "cc-pb.md" "b"))
  (set-current-buffer! a)
  (queue! (lambda () (click-tab! b)))
  (run-command 'cc-outer)
  (check-equal? (text a) "aE")
  (check-equal? (text b) "b")
  (close-all!))

;; ---- the context dies with the command ----------------------------------------------------------
(test-case "a thread and a queued callback the command left read the focused tab once it returned"
  (define a (note "cc-la.md" "a"))
  (define b (note "cc-lb.md" "b"))
  (set-current-buffer! a)
  (run-command 'cc-leaves-work)
  (set-current-buffer! b)
  (semaphore-post later-sema)
  (thread-wait later-thread)
  (drain!)
  (check-eq? seen-by-thread b "the thread kept the box, which was emptied")
  (check-eq? seen-by-callback b)
  (check-equal? (command-contexts) '())
  (close-all!))

(test-case "a thread the command made, run after it returned, cannot refill or reuse its dead context"
  ;; call-with-parameterization runs on this thread with what a thread made in the command inherits
  (define a (note "cc-ta.md" "a"))
  (define b (note "cc-tb.md" "b"))
  (define c (note "cc-tc.md" "c"))
  (set-current-buffer! a)
  (run-command 'cc-keeps-pz)
  (define seen
    (call-with-parameterization kept-pz
      (lambda () (set-current-buffer! b) (kill-buffer! b) (current-buffer))))
  (check-not-eq? seen b "current-buffer returned a closed tab")
  (check-false (memq b (visible-buffers)))
  (set-current-buffer! c)
  (call-with-parameterization kept-pz (lambda () (run-command 'cc-edit)))
  (check-equal? (text c) "cE" "a command run there makes its own context, on the focused tab")
  (check-equal? (command-contexts) '())
  (close-all!))

(test-case "after a command fails, or is cancelled while it asks, no context is left"
  (define a (note "cc-fa.md" "a"))
  (set-current-buffer! a)
  (check-exn #rx"on purpose" (lambda () (run-command 'cc-fails)))
  (check-false (unbox kept-box) "the failed command's box is empty")
  (check-equal? (command-contexts) '())
  (call-with-answers '(#f) (lambda () (run-command 'cc-asks)))
  (check-equal? (text a) "a")
  (check-equal? (command-contexts) '())
  (close-all!))

;; ---- a tab that closes during the command (lead's e) --------------------------------------------
(test-case "a command that closes its own tab goes on in the tab focus went to"
  (define a (note "cc-ka.md" "a"))
  (define b (note "cc-kb.md" "b"))
  (set-current-buffer! a)
  (run-command 'cc-close-then-edit)
  (check-false (memq a (visible-buffers)))
  (check-equal? (text b) "bC")
  (close-all!))

(test-case "while a command closes its own tab, a current-buffer-changed handler never sees the closed tab"
  (define a (note "cc-ha2.md" "a"))
  (define b (note "cc-hb2.md" "b"))
  (set-current-buffer! a)
  (define seen '())
  (define (h tab) (set! seen (cons (current-buffer) seen)))
  (add-hook! 'current-buffer-changed h)
  (run-command 'cc-close-then-edit)
  (remove-hook! 'current-buffer-changed h)
  (check-not-false (pair? seen))
  (check-false (memq a seen) "a handler read the closed tab")
  (check-equal? (text b) "bC")
  (close-all!))

(test-case "the close box on the command's tab while it waits on a dialog: it goes on in the focused tab"
  (define a (note "cc-xa.md" "a"))
  (define b (note "cc-xb.md" "b"))
  (set-current-buffer! a)
  (set! dialog-timer-action (lambda () (close-box! a)))
  (run-command 'cc-dialog-edit)
  (set! dialog-timer-action #f)
  (check-false (memq a (visible-buffers)) "the tab closed")
  (check-equal? (text a) "a" "the closed tab was not edited")
  (check-equal? (text b) "bD" "the command's box moved to the tab focus went to")
  (check-eq? (current-buffer) b)
  (close-all!))

(test-case "the close box on another tab while a command waits closes that tab, not the command's"
  (define a (note "cc-ya.md" "a"))
  (define b (note "cc-yb.md" "b"))
  (define c (note "cc-yc.md" "c"))
  (set-current-buffer! a)
  (queue! (lambda () (close-box! b)))
  (run-command 'cc-wait-edit)
  (check-false (memq b (visible-buffers)) "the clicked tab closed")
  (check-not-false (memq a (visible-buffers)))
  (check-equal? (text a) "aX")
  (check-equal? (text c) "c")
  (close-all!))

;; ---- a command an event starts while another waits is a top-level one (lead's 2) -----------------
(test-case "a button's command during a wait: its own hooks and its own recording step"
  (define a (note "cc-ra.md" "a"))
  (define b (note "cc-rb.md" "b"))
  (set-current-buffer! a)
  (define hooks '())
  (define (before n) (when (memq n '(cc-wait-edit cc-edit)) (set! hooks (cons (list 'before n) hooks))))
  (define (after n) (when (memq n '(cc-wait-edit cc-edit)) (set! hooks (cons (list 'after n) hooks))))
  (add-hook! 'before-command before)
  (add-hook! 'after-command after)
  (run-command 'start-recording)
  ;; the button: the person clicks b's tab, then a dialog's button runs a command
  (queue! (lambda () (click-tab! b) (run-command/safe 'cc-edit)))
  (run-command 'cc-wait-edit)
  (run-command 'stop-recording)
  (remove-hook! 'before-command before)
  (remove-hook! 'after-command after)
  (check-equal? (reverse hooks) '((before cc-wait-edit) (before cc-edit) (after cc-edit) (after cc-wait-edit)))
  (check-equal? (map step-command (last-recording)) '(cc-edit cc-wait-edit)
                "the button's command is recorded on its own, not hidden inside the waiting one")
  (check-equal? (text b) "bE" "it acted on the tab the person chose")
  (check-equal? (text a) "aX")
  (close-all!))

;; ---- the wrapper ---------------------------------------------------------------------------------
(test-case "call-with-current-buffer runs a command against a tab that is not focused"
  (define a (note "cc-wa.md" "a"))
  (define b (note "cc-wb.md" "b"))
  (set-current-buffer! a)
  (call-with-current-buffer b (lambda () (run-command 'cc-edit)))
  (check-equal? (text b) "bE")
  (check-equal? (text a) "a")
  (check-eq? (current-buffer) a "focus did not move")
  (check-equal? (send (main-tabs) get-selection) (tab-index a))
  (check-equal? (command-contexts) '())
  (close-all!))

;; ---- cost, BUDGET's way: the median of many rounds -------------------------------------------------
(define (median l) (list-ref (sort l <) (quotient (length l) 2)))
(define (µs-each n thunk)
  (collect-garbage 'minor)
  (define t0 (current-inexact-monotonic-milliseconds))
  (for ([_ (in-range n)]) (thunk))
  (/ (* 1000.0 (- (current-inexact-monotonic-milliseconds) t0)) n))

(test-case "current-buffer costs under 1 µs, outside a command and inside one"
  (define a (note "cc-cost.md" "a"))
  (set-current-buffer! a)
  (for ([_ 3]) (µs-each 20000 current-buffer))
  (define outside (median (for/list ([_ 31]) (µs-each 100000 current-buffer))))
  (define inside (median (for/list ([_ 31]) (call-with-current-buffer a (lambda () (µs-each 100000 current-buffer))))))
  (printf "command-context-test: current-buffer takes ~a µs outside a command, ~a µs inside one (median of 31)\n"
          outside inside)
  (check-true (< outside 1.0) (format "outside: ~a µs" outside))
  (check-true (< inside 1.0) (format "inside: ~a µs" inside))
  (close-all!))

(test-case "a top-level command's context costs under 1 µs"
  (define a (note "cc-cost2.md" "a"))
  (set-current-buffer! a)
  (define (own) (run-command 'cc-cheap))                                  ; makes its context
  (define (shared) (run-command 'cc-cheap))                               ; finds one bound
  (for ([_ 3]) (µs-each 2000 own))
  (define diffs
    (for/list ([_ 31])
      (define with (µs-each 5000 own))
      (define without (call-with-current-buffer a (lambda () (µs-each 5000 shared))))
      (- with without)))
  (printf "command-context-test: a top-level command's context adds ~a µs (median of 31 paired rounds)\n"
          (median diffs))
  (check-true (< (median diffs) 1.0) (format "~a µs" (median diffs)))
  (close-all!))

(test-case "one event through the new dispatcher costs under 1 µs more than through the one before (lead's a)"
  (define n 2000)
  (define (µs-per-event handler)
    (event-dispatch-handler handler)
    (collect-garbage 'minor)
    (for ([_ (in-range n)]) (queue-callback void #f))
    (define t0 (current-inexact-monotonic-milliseconds))
    (drain!)
    (begin0 (/ (* 1000.0 (- (current-inexact-monotonic-milliseconds) t0)) n)
            (event-dispatch-handler installed-handler)))
  (for ([_ 3]) (µs-per-event prior-handler) (µs-per-event installed-handler))
  (define diffs (for/list ([_ 31]) (- (µs-per-event installed-handler) (µs-per-event prior-handler))))
  (printf "command-context-test: the dispatcher adds ~a µs an event (median of 31 paired rounds of ~a)\n"
          (median diffs) n)
  (check-true (< (median diffs) 1.0) (format "~a µs an event" (median diffs)))
  ;; the rarer path: an event while a command waits, which steps out (a parameterize); reported, not held
  (define a (note "cc-cost3.md" "a"))
  (define busy
    (call-with-current-buffer a
      (lambda () (for/list ([_ 31]) (- (µs-per-event installed-handler) (µs-per-event prior-handler))))))
  (printf "command-context-test: while a command waits, the dispatcher adds ~a µs an event (median of 31)\n"
          (median busy))
  (close-all!))
