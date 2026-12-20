#lang racket/base
;; Spell check in the new text engine (docs/TEXT-ENGINE-DESIGN.md §8, Phase 3, step 4, #545): a
;; worker thread checks an immutable snapshot of the text; a state field (text-engine/spell-marks.rkt)
;; maps what it finds through the edits made meanwhile and drops what an edit touched; the view draws
;; the misspellings as `mark` decorations with a wavy underline (text-engine/mark-style.rkt, which
;; also gives Find's 'match and an extension's own style); the right-click suggestions replace
;; through one transaction. The test that matters most: typing never waits on the checker (a checker
;; that blocks, or spins, while the GUI thread types). Every test runs a fake checker (what is never
;; checked, and the setting and menu: tests/spell-test.rkt). In the real, hidden main window; no keystroke
;; is sent to it, and the context menu is built, never popped up.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require (only-in "timing.rkt" budget))   ; CI runners are slower: a budget stretches there
(require rackunit racket/class racket/file racket/gui/base racket/list racket/string racket/lazy-require
         (only-in "../rackmac/platform.rkt" mac?)
         (only-in "../rackmac/hook.rkt" add-hook! remove-hook!)
         "../rackmac-markdown/tests/notes-gen.rkt"
         (only-in "../rackmac/editor.rkt" current-document set-current-buffer! kill-buffer! open-file!)
         (only-in "../rackmac/ext/base/commands.rkt")
         (only-in "../rackmac/command.rkt" find-command command-enabled? run-command)
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/settings.rkt" setting-set! setting-ref)
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")
         (only-in "../rackmac/document-view.rkt" buffer-document)
         (only-in "../rackmac/ui/tokens.rkt" set-appearance! current-appearance token-hex roles)
         (only-in "../rackmac/ui/context-menu.rkt" engine-view-menu-groups)
         (only-in "../rackmac/ext/base/context-defaults.rkt")
         "../rackmac/ext/spelling/spell.rkt" "../rackmac/ext/spelling/spell-engine.rkt"
         "../rackmac/lang-plain-text.rkt"
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view.rkt"
         "../rackmac/ext/find/find-marks.rkt" "../rackmac/text-engine/mark-style.rkt"
         (only-in "../rackmac/owner.rkt" make-extension unload-extension! current-extension)
         (only-in "../rackmac/text-engine/layout.rkt" fold-extension)
         "../rackmac/ext/spelling/spell-marks.rkt" "../rackmac/ext/spelling/spell-worker.rkt" "../rackmac/text-engine/dirty-regions.rkt"
         "../rackmac-text/main.rkt")

;; Loaded only when the macOS test runs: spell-mac.rkt cannot be instantiated elsewhere.
(lazy-require ["../rackmac/ext/spelling/spell-mac.rkt" (mac-spell-available? mac-misspellings)])

;; ---- a fake checker: flags the words in `bad`; can block or spin; records its threads ----------

(define bad (make-hash '(("wrng" . #t) ("speling" . #t) ("lyne" . #t) ("teh" . #t))))
(define guesses (hash "wrng" '("wrong" "wing") "speling" '("spelling") "lyne" '("line")))
(define learned '())
(define checker-threads '())
(define gate #f)          ; a semaphore the checker waits on, or #f
(define entered (make-semaphore 0))
(define spin-ms #f)       ; the checker spins (no yield) this long, or #f
(define (find-bad s)
  (for/list ([m (in-list (regexp-match-positions* #px"[[:alpha:]']+" s))]
             #:when (hash-ref bad (substring s (car m) (cdr m)) #f))
    m))
(define fake
  (spell-checker
   (lambda (s)
     (set! checker-threads (cons (current-thread) checker-threads))
     (semaphore-post entered)
     (when gate (semaphore-wait gate))
     (define ms spin-ms)
     (when ms
       (define t0 (current-inexact-milliseconds))
       (let loop () (when (< (- (current-inexact-milliseconds) t0) ms) (loop))))
     (find-bad s))
   (lambda (w) (hash-ref guesses w '()))
   (lambda (w) (set! learned (cons w learned)) (hash-remove! bad w))))
(current-spell-checker fake)

;; ---- the field, pure ------------------------------------------------------------------------------

(define (st s) (make-editor-state s #:extensions (list (history-extension) spell-marks-extension)))
(define (edit s from to str) (apply-transaction s (make-transaction s #:changes (list (list from to str)))))
(define (caret s pos) (apply-transaction s (make-transaction s #:selection (selection-cursor pos))))
;; A whole check of s, done at once: the request, then the result (found by the fake checker).
(define (check s #:token [token 'k] #:hold? [hold? #t])
  (define regions (dirty->regions (editor-state-text s) (state-spell-dirty s)))
  (define s1 (apply-transaction s (spell-request-transaction s token regions)))
  (define found (append* (for/list ([r regions])
                           (for/list ([m (find-bad (text-ref-string (editor-state-text s1) (car r) (cdr r)))])
                             (cons (+ (car r) (car m)) (+ (car r) (cdr m)))))))
  (apply-transaction s1 (spell-result-transaction s1 token regions found #:hold? hold?)))

(test-case "the field: the whole text dirty at first; a check's result drawn as 'spelling marks"
  (define s0 (st "The wrng word and a lyne.\n"))
  (check-equal? (state-spell-dirty s0) '((0 . 26)))
  (check-equal? (state-spell-ranges s0) '())
  (define s1 (check (caret s0 26)))
  (check-equal? (state-spell-ranges s1) '((4 . 8) (20 . 24)))
  (check-equal? (state-spell-dirty s1) '() "nothing left to check")
  (check-false (state-spell-in-flight s1))
  (check-equal? (for/list ([d (state-decorations-in s1 0 26)]) (list (decoration-kind d) (decoration-spec d)))
                '((mark spelling) (mark spelling)) "a provider gives them")
  (check-false (history-can-undo? (state-history s1)) "no undo step"))

(test-case "the field: an edit moves the marks, drops those it touched (at an edge too), marks its text dirty"
  (define s1 (check (caret (st "The wrng word and a lyne.\n") 26)))
  (check-equal? (state-spell-ranges (edit s1 0 0 "Oh ")) '((7 . 11) (23 . 27)) "typing before them moves them")
  (check-equal? (state-spell-dirty (edit s1 0 0 "Oh ")) '((0 . 3)) "the typed text is to check")
  (check-equal? (state-spell-ranges (edit s1 5 5 "o")) '((21 . 25)) "typing inside drops it")
  (check-equal? (state-spell-ranges (edit s1 8 8 "s")) '((21 . 25)) "a letter at its end drops it")
  (check-equal? (state-spell-ranges (edit s1 4 4 "x")) '((21 . 25)) "a letter at its start drops it")
  (check-equal? (state-spell-ranges (edit s1 8 8 ",")) '((4 . 8) (21 . 25)) "a comma at its end does not (#397)")
  (check-equal? (state-spell-ranges (edit s1 8 9 "")) '((19 . 23)) "deleting the space after joins it to the next word: dropped")
  (check-equal? (state-spell-dirty (edit s1 8 9 "")) '((8 . 8)) "the deletion's place is to check"))

(test-case "the field: a result for an older state is mapped forward, not drawn as it is"
  (define s0 (caret (st "The wrng word and a lyne.\nA speling here.\n") 42))
  (define regions (dirty->regions (editor-state-text s0) (state-spell-dirty s0)))
  (define snap (apply-transaction s0 (spell-request-transaction s0 't1 regions)))
  (check-equal? (state-spell-in-flight snap) 't1)
  (check-equal? (state-spell-dirty snap) '() "the request took the lines out of dirty")
  ;; edits while the worker reads the snapshot
  (define s2 (edit (edit snap 0 0 "So ") 24 25 "i"))       ; "lyne" -> "line"
  (check-equal? (editor-state-string s2) "So The wrng word and a line.\nA speling here.\n")
  (check-equal? (state-spell-dirty s2) '((0 . 3) (24 . 25)) "the edits are dirty again")
  ;; the result, in the snapshot's coordinates
  (define s3 (apply-transaction s2 (spell-result-transaction s2 't1 regions '((4 . 8) (20 . 24) (28 . 35)))))
  (check-equal? (state-spell-ranges s3) '((7 . 11) (31 . 38)) "moved through the typing; the edited word dropped")
  (check-false (state-spell-in-flight s3) "the final batch ends the check")
  (check-equal? (state-spell-dirty s3) '((0 . 3) (24 . 25)) "what was edited meanwhile is still to check")
  (define s4 (apply-transaction s3 (spell-result-transaction s3 't1 regions '((0 . 3)))))
  (check-equal? (state-spell-ranges s4) (state-spell-ranges s3) "a result for a check no longer in flight is ignored"))

(test-case "the field: batches replace the marks in the lines they checked; a check's batches map forward"
  (define s0 (check (caret (st "teh one\nteh two\n") 16)))
  (check-equal? (state-spell-ranges s0) '((0 . 3) (8 . 11)))
  (define s1 (apply-transaction s0 (spell-request-transaction s0 'b '((0 . 7) (8 . 15)))))
  (define s2 (apply-transaction s1 (spell-result-transaction s1 'b '((0 . 7)) '() #:final? #f)))
  (check-equal? (state-spell-ranges s2) '((8 . 11)) "the first line rechecked: clean now")
  (check-equal? (state-spell-in-flight s2) 'b "more batches to come")
  (define s3 (edit s2 0 0 "X"))
  (define s4 (apply-transaction s3 (spell-result-transaction s3 'b '((8 . 15)) '((12 . 15)))))
  (check-equal? (state-spell-ranges s4) '((13 . 16)) "the second batch replaces the second line's, mapped through the edit"))

(test-case "the field: the word the caret is in is held, and drawn once the caret leaves it (#397)"
  (define s0 (caret (st "a wrng\n") 6))
  (define s1 (check s0))
  (check-equal? (state-spell-ranges s1) '() "not drawn while the caret is at its end")
  (check-equal? (state-spell-held s1) '((2 . 6)))
  (check-equal? (state-spell-ranges (caret s1 0)) '((2 . 6)) "drawn when the caret moves away")
  (check-equal? (state-spell-ranges (edit s1 6 6 "s")) '() "typing on: the word changed, so it is dropped, not drawn")
  (check-equal? (state-spell-ranges (check s0 #:hold? #f)) '((2 . 6)) "Check Document Now flags it anyway"))

(test-case "the field: Learn and Ignore drop a word everywhere in the text; reset forgets everything"
  (define s1 (check (caret (st "teh wrng teh\n") 13)))
  (check-equal? (state-spell-ranges s1) '((0 . 3) (4 . 8) (9 . 12)))
  (check-equal? (state-spell-ranges (apply-transaction s1 (spell-drop-word-transaction s1 "teh"))) '((4 . 8)))
  (define s2 (apply-transaction s1 (spell-reset-transaction s1)))
  (check-equal? (state-spell-ranges s2) '())
  (check-equal? (state-spell-dirty s2) '((0 . 13)) "checked again from the start")
  (check-equal? (state-spell-dirty (apply-transaction s1 (spell-reset-transaction s1 #:check-all? #f))) '()))

(test-case "the field: a check's effects between keystrokes leave typing one undo step"
  (define (type s pos str ms)
    (apply-transaction s (make-transaction s #:changes (list (list pos pos str)) #:selection (selection-cursor (+ pos (string-length str)))
                                           #:annotations (list (cons user-event-annotation 'typing) (cons time-annotation ms)))))
  (define s0 (st ""))
  (define s1 (type s0 0 "a" 1000.0))
  (define s2 (apply-transaction s1 (spell-request-transaction s1 'u (dirty->regions (editor-state-text s1) (state-spell-dirty s1)))))
  (define s3 (apply-transaction s2 (spell-result-transaction s2 'u '((0 . 1)) '())))
  (define s4 (type s3 1 "b" 1100.0))
  (check-equal? (editor-state-string s4) "ab")
  (define s5 (apply-transaction s4 (undo-transaction s4)))
  (check-equal? (editor-state-string s5) "" "one step: the request and the result between the keystrokes split nothing")
  (check-false (history-can-undo? (state-history s5))))

(test-case "dirty->regions: whole lines, merged"
  (define t (string->text "one two\nthree\n\nfour five\n"))
  (check-equal? (dirty->regions t '((1 . 2))) '((0 . 7)))
  (check-equal? (dirty->regions t '((1 . 2) (3 . 5))) '((0 . 7)) "two ranges on one line: the line once")
  (check-equal? (dirty->regions t '((5 . 9))) '((0 . 13)) "a range across a line break: both lines")
  (check-equal? (dirty->regions t '((14 . 14))) '((14 . 14)) "an empty line")
  (check-equal? (dirty->regions t '((20 . 30))) '((15 . 25)) "clamped to the text (its empty last line too)"))

;; ---- mark styles -----------------------------------------------------------------------------------

(test-case "mark styles: Find's, spelling's, and a plain style an extension makes, by token role"
  (check-equal? (spec->mark-style 'match) (mark-style 'match #f 'accent) "Find's kind: a match wash")
  (check-equal? (spec->mark-style 'spelling) (mark-style #f 'wavy 'error))
  (check-true (current-mark-spec? 'match) "Find's current match is drawn as current")
  (check-false (current-mark-spec? 'spelling))
  (check-false (printed-mark-spec? 'match) "the screen's, not the page's")
  (check-false (printed-mark-spec? 'spelling))
  (check-true (printed-mark-spec? (make-mark-style #:underline 'strike)) "a style prints")
  (define ext (make-mark-style #:background 'line-highlight #:underline 'straight #:underline-color 'accent))
  (check-equal? (spec->mark-style ext) ext)
  (check-equal? (make-mark-style #:underline 'wavy) (make-mark-style #:underline 'wavy) "equal?: rows compare their specs")
  (check-exn exn:fail? (lambda () (make-mark-style #:background 'no-such-role)))
  (check-exn exn:fail? (lambda () (make-mark-style #:underline 'dotted)))
  (check-equal? (spec->mark-style 'something-else) (spec->mark-style (mark-style 'nope #f 'accent))
                "an unknown spec, or a style with unknown roles, is drawn as a match wash, never an error")
  (check-equal? (spec->mark-style (hasheq 'kind 'extension 'background 'line-highlight)) (mark-style 'line-highlight #f 'accent)
                "rackmac/api's extension spec (#544): a hasheq")
  (check-equal? (spec->mark-style (hasheq 'kind 'extension 'underline 'wavy 'color 'error)) (mark-style #f 'wavy 'error))
  (check-equal? (spec->mark-style (hasheq 'kind 'extension 'underline 'line)) (mark-style #f 'straight 'accent))
  (check-equal? (spec->mark-style (hasheq 'kind 'extension 'background 'nope)) (spec->mark-style 'other)
                "one with an unknown role is a match wash")
  (check-equal? (sort style-roles symbol<?) (roles) "mark-style.rkt's roles are exactly ui/tokens.rkt's")
  (check-false (known-style-role? 'bogus)))

(test-case "a mark kind is an ordinary registration: an extension's draws in its style and goes when it unloads"
  (define e (make-extension 'mark-kind-probe))
  (define style (make-mark-style #:background 'warning))
  (parameterize ([current-extension e])
    (register-mark-kind! 'probe-mark #:style style #:current? #t #:print? #f))
  (check-equal? (spec->mark-style 'probe-mark) style)
  (check-true (current-mark-spec? 'probe-mark))
  (check-false (printed-mark-spec? 'probe-mark))
  (unload-extension! e)
  (check-false (mark-kind-of 'probe-mark))
  (check-equal? (spec->mark-style 'probe-mark) (mark-style 'match #f 'accent) "unregistered: a plain wash")
  (check-true (printed-mark-spec? 'probe-mark))
  (check-exn exn:fail? (lambda () (register-mark-kind! 'probe-bad #:style 'match)) "a kind's style is a mark-style")
  (check-exn exn:fail? (lambda () (register-mark-kind! 'probe-bad #:style style #:set-effect values))
             "a kind that sets its marks reads them too"))

;; ---- the worker -------------------------------------------------------------------------------------

(test-case "the worker checks in chunks of whole lines (a long line at a space), offsets into the text"
  (define line (apply string-append (for/list ([i 400]) "ok teh ")))   ; 2,800 characters, one line
  (define t (string->text (string-append "wrng\n" line "\nlast speling")))
  (define calls '())
  (define batches '())
  (define job (make-spell-job t (list (cons 0 (text-length t)))
                              #:misspellings (lambda (s) (set! calls (cons s calls)) (find-bad s))
                              #:mask (lambda (s) (check-text-mask s 0 #f))
                              #:ignored? (lambda (w) (equal? w "teh"))
                              #:post! (lambda (rs found final?) (set! batches (cons (list rs found final?) batches)))))
  (run-spell-check job #:yield? #f)
  (check-true (> (length calls) 2) "more than one chunk")
  (check-true (for/and ([s calls]) (<= (string-length s) chunk-size)))
  (check-true (for/and ([s (cdr calls)]) (char-whitespace? (string-ref s (sub1 (string-length s)))))
              "no chunk but the last ends inside a word")
  (define found (append* (map cadr batches)))
  (check-equal? (for/list ([r found]) (text-ref-string t (car r) (cdr r))) '("wrng" "speling") "an ignored word is not reported")
  (check-true (caddr (car batches)) "the last batch says so")
  (check-equal? (append* (reverse (map car batches))) (list (cons 0 (text-length t))) "every region checked"))

(test-case "the worker thread: it runs the checker, never the caller; cancelling stops it"
  (set! checker-threads '())
  (define t (string->text "wrng\n"))
  (define done (make-semaphore 0))
  (define got #f)
  (submit-spell-job! (make-spell-job t '((0 . 4)) #:misspellings (spell-checker-misspellings fake)
                                     #:post! (lambda (rs found final?) (set! got found) (semaphore-post done))))
  (check-not-false (sync/timeout 5 done))
  (check-equal? got '((0 . 4)))
  (check-equal? checker-threads (list (spell-worker-thread)) "on the worker's thread")
  (define long (string->text (apply string-append (for/list ([i 2000]) "word wrng\n"))))
  (define job (make-spell-job long (list (cons 0 (text-length long))) #:misspellings (lambda (s) (sleep 0.01) '())
                              #:post! void))
  (cancel-spell-job! job)
  (run-spell-check job)
  (check-true (spell-job-done? job) "a cancelled job ends at once"))

;; ---- engine tabs ------------------------------------------------------------------------------------

(define f (make-main-frame))                ; hidden: show is never called
(define dir (make-temporary-file "te-spell-~a" 'directory))
(define counter 0)
(define (tab s)
  (set! counter (add1 counter))
  (define p (build-path dir (format "spell-~a.txt" counter)))
  (call-with-output-file p (lambda (o) (write-string s o)) #:exists 'truncate)
  (define b (open-file! p))
  (set-current-buffer! b)
  (check-true (and (engine-document-of b) #t) "the tab is in the engine")
  ;; the caret at the end, so no word is held for it (#397) unless a test puts it there
  (send (engine-document-of b) set-position (string-length s))
  b)
(define (close! b) (send (buffer-document b) set-modified #f) (kill-buffer! b))
(define (text-of b) (send (engine-document-of b) document-text))
;; Until nothing is in flight or left to check (the worker's batches arrive through the event queue).
(define (settle! b [timeout 5])
  (define t0 (current-inexact-milliseconds))
  (let loop ()
    (engine-spell-request! b)
    (sleep/yield 0.01)
    (unless (or (engine-spell-idle? b) (> (- (current-inexact-milliseconds) t0) (* 1000 timeout)))
      (loop)))
  (check-true (engine-spell-idle? b) "the check settled"))
(define (flagged b) (for/list ([r (spell-misspellings b)]) (send (engine-document-of b) document-text (car r) (cdr r))))

(test-case "an engine tab: misspellings show after the check, as 'spelling marks in the state the view draws"
  (define b (tab "The wrng word and a lyne.\n"))
  (define d (engine-document-of b))
  (check-true (engine-spell-checkable? b))
  (settle! b)
  (check-equal? (flagged b) '("wrng" "lyne"))
  (check-equal? (send (send d current-view) get-doc) (send d get-shared-doc))
  (check-equal? (for/list ([x (state-decorations-in (send d get-state) 0 26)] #:when (eq? (decoration-spec x) 'spelling))
                  (cons (decoration-from x) (decoration-to x)))
                '((4 . 8) (20 . 24)))
  (check-false (send d is-modified?) "checking is no edit")
  (check-false (send d can-undo?))
  (close! b))

(test-case "typing never waits on the checker: the GUI thread types while the checker is blocked"
  (define b (tab "The wrng word and a lyne here.\n"))
  (define d (engine-document-of b))
  (define v (send d current-view))
  (settle! b)
  (check-equal? (flagged b) '("wrng" "lyne"))
  ;; an edit, then a check that blocks inside the checker
  (send v set-caret! 0)
  (set! gate (make-semaphore 0))
  (set! checker-threads '())
  (let drain () (when (semaphore-try-wait? entered) (drain)))
  (send v insert-string! "teh ")
  (send v set-caret! 0)
  (define job (engine-spell-request! b))
  (check-not-false job "a check started")
  (check-not-false (sync/timeout 5 entered) "the checker was entered, and is blocked")
  ;; the GUI thread types on: each keystroke returns while the checker still waits
  (define t0 (current-inexact-milliseconds))
  (for ([c (in-string "Oh, ")]) (send v insert-string! (string c)))
  (send v set-caret! 14)                               ; inside "wrng" (now at 12..16)
  (send v insert-string! "o")                          ; "wrong": the edit touches it
  (define typing-ms (- (current-inexact-milliseconds) t0))
  (check-equal? (text-of b) "Oh, teh The wrong word and a lyne here.\n" "the typing applied")
  (check-false (spell-job-done? job) "while the check is still in flight")
  (check-true (< typing-ms 1000) (format "and took ~a ms, not the checker's time" typing-ms))
  (check-false (memq (current-thread) checker-threads) "the checker never ran on the GUI thread")
  (check-equal? (remove-duplicates checker-threads) (list (spell-worker-thread)))
  ;; let the checker go: its result was for the snapshot, and is mapped through the typing
  (define g gate)
  (set! gate #f)
  (for ([i 100]) (semaphore-post g))
  (settle! b)
  (check-equal? (flagged b) '("teh" "lyne") "teh found (mapped through the typing); wrng edited away, so dropped; lyne moved")
  (check-equal? (spell-misspellings b) '((4 . 7) (29 . 33)))
  (close! b))

(define-syntax-rule (with-gate-released body ...)
  (dynamic-wind void (lambda () body ...) (lambda () (set! gate #f) (set! spin-ms #f))))

(test-case "typing never waits on the checker: a checker that spins (no yield) is preempted"
  (with-gate-released
   (define b (tab "Some wrng text.\n"))
   (define d (engine-document-of b))
   (define v (send d current-view))
   (settle! b)
   (send v set-caret! 0)
   (send v insert-string! "A ")
   (set! spin-ms 1500)
   (let drain () (when (semaphore-try-wait? entered) (drain)))
   (define job (engine-spell-request! b))
   (check-not-false (sync/timeout 5 entered) "the checker is spinning")
   (define t0 (current-inexact-milliseconds))
   (for ([c (in-string "quick typing ")]) (send v insert-string! (string c)))
   (define typing-ms (- (current-inexact-milliseconds) t0))
   (check-false (spell-job-done? job) (format "13 keystrokes (~a ms) ended before the 1.5 s check" typing-ms))
   (set! spin-ms #f)
   (settle! b)
   (check-equal? (flagged b) '("wrng"))
   (close! b)))

(test-case "misspellings follow edits: moved, dropped when touched, found again after the pause"
  (define b (tab "A speling and a wrng.\n"))
  (define d (engine-document-of b))
  (settle! b)
  (check-equal? (spell-misspellings b) '((2 . 9) (16 . 20)))
  (send d insert "Big " 0 0)
  (check-equal? (spell-misspellings b) '((6 . 13) (20 . 24)) "moved at once, before any check")
  (send d insert "x" 21 21)                            ; "wxrng"
  (check-equal? (flagged b) '("speling") "the touched one dropped at once")
  (settle! b)
  (check-equal? (flagged b) '("speling") "rechecked: wxrng is not one of the fake's words")
  (send d insert "teh " 0 0)
  (settle! b)
  (check-equal? (flagged b) '("teh" "speling") "a misspelling typed is found after the pause")
  (send d undo)
  (settle! b)
  (check-equal? (flagged b) '("speling") "undo is an edit like any other")
  (close! b))

(test-case "the right-click menu on an engine tab: suggestions replace in one undo step"
  (define b (tab "Fix the wrng word.\n"))
  (define d (engine-document-of b))
  (define v (send d current-view))
  (settle! b)
  (send v set-caret! 0)
  (send v context-click-at! 10)                        ; inside "wrng"
  (check-equal? (call-with-values (lambda () (send v get-selection)) cons) '(8 . 12) "the word under the pointer selected")
  (define groups (engine-view-menu-groups v))
  (check-equal? (map car (first groups)) '("wrong" "wing") "the guesses first")
  (check-equal? (second groups) '(learn-spelling ignore-spelling))
  (check-not-false (memq 'copy (append* (cddr groups))) "then the editor's own items")
  ((cdr (first (first groups))))
  (check-equal? (text-of b) "Fix the wrong word.\n")
  (check-equal? (call-with-values (lambda () (send v get-selection)) cons) '(13 . 13) "the caret after the word")
  (check-equal? (flagged b) '() "the replaced word's mark went with it")
  (send d undo)
  (check-equal? (text-of b) "Fix the wrng word.\n" "one undo step")
  (check-false (send d can-undo?))
  ;; a right-click inside a selection keeps it
  (send v set-selection! 0 12)
  (send v context-click-at! 5)
  (check-equal? (call-with-values (lambda () (send v get-selection)) cons) '(0 . 12))
  (close! b))

(test-case "a right-click pops the menu up after its event is handled, never inside it"
  ;; Popped up from inside the right-click's own on-event, macOS tracked the menu but never showed
  ;; it (found live 2026-12-13); queued, it showed. The handler is replaced, so nothing pops up here.
  (define b (tab "Fix the wrng word.\n"))
  (define v (send (engine-document-of b) current-view))
  (define calls '())
  (define was (view-context-handler))
  (set-view-context-handler! (lambda (view x y) (set! calls (cons (list view x y) calls))))
  (for ([e (list (new mouse-event% [event-type 'right-down] [right-down #t] [x 3] [y 4])
                 (new mouse-event% [event-type 'right-down] [right-down #t] [control-down #t] [x 3] [y 4]))])
    (set! calls '())
    (send v on-event e)
    (check-equal? calls '() "not called while the click is being handled")
    ;; Pump events until the queued call runs: up to 2 s, since a loaded machine can be slow.
    (for ([i 200] #:break (pair? calls)) (sleep/yield 0.01))
    (check-equal? calls (list (list v 3 4)) "called once the event has been handled"))
  (set-view-context-handler! was)
  (close! b))

(test-case "Learn and Ignore on an engine tab; Check Document Now"
  (define b (tab "teh lyne and teh wrng.\n"))
  (define d (engine-document-of b))
  (settle! b)
  (check-equal? (flagged b) '("teh" "lyne" "teh" "wrng"))
  (send d set-position 1)
  (check-equal? (misspelling-at-selection b) '(0 . 3))
  (run-command 'ignore-spelling)
  (check-equal? (flagged b) '("lyne" "wrng") "Ignore: every teh in this document")
  (send d insert " teh" 22 22)
  (settle! b)
  (check-equal? (flagged b) '("lyne" "wrng") "and stays ignored when checked again")
  (send d set-position 6)
  (run-command 'learn-spelling)
  (check-equal? learned '("lyne"))
  (check-equal? (flagged b) '("wrng"))
  (hash-set! bad "lyne" #t)
  (set! learned '())
  ;; Check Document Now: everything, now, the caret's word too, then the next one selected
  (send d set-position 0)
  (check-true (command-enabled? (find-command 'check-document-now)))
  (run-command 'check-document-now)
  (check-equal? (flagged b) '("lyne" "wrng") "lyne is the fake's again; teh still ignored here")
  (check-equal? (send d text-selection) '(4 . 8) "the next misspelling selected")
  (close! b))

(test-case "Ignore while a check is in flight: its batch does not flag the word again"
  (define b (tab "One wrng here.\n"))
  (define d (engine-document-of b))
  (settle! b)
  (check-equal? (flagged b) '("wrng"))
  (send d insert "Two " 0 0)
  (set! gate (make-semaphore 0))
  (let drain () (when (semaphore-try-wait? entered) (drain)))
  (check-not-false (engine-spell-request! b))
  (check-not-false (sync/timeout 5 entered) "the check is blocked, with the words ignored as they were")
  (engine-ignore-word! b "wrng")
  (check-equal? (flagged b) '())
  (define g gate)
  (set! gate #f)
  (for ([i 100]) (semaphore-post g))
  (settle! b)
  (check-equal? (flagged b) '() "the batch's wrng was set aside when it arrived")
  (close! b))

(test-case "Check Document Now with Check Spelling While Typing off: it counts and selects, and draws nothing"
  (define b (tab "A wrng and a lyne.\n"))
  (define d (engine-document-of b))
  (setting-set! 'check-spelling-while-typing #f #:save? #f)
  (send d set-position 0)
  (define said #f)
  (define (echo . args) (set! said (apply format args)))
  (add-hook! 'echo echo)
  (run-command 'check-document-now)
  (remove-hook! 'echo echo)
  (check-equal? (send d text-selection) '(2 . 6) "the first one selected")
  (check-equal? said "2 possible spelling mistakes.")
  (check-equal? (flagged b) '() "none drawn while the setting is off")
  (setting-set! 'check-spelling-while-typing #t #:save? #f)
  (close! b))

(test-case "the setting off clears an engine tab's marks; on again, it is checked again"
  (define b (tab "A wrng one.\n"))
  (settle! b)
  (check-equal? (flagged b) '("wrng"))
  (setting-set! 'check-spelling-while-typing #f #:save? #f)
  (check-equal? (flagged b) '())
  (check-false (engine-spell-request! b) "nothing is checked while it is off")
  (sleep/yield 0.05)
  (check-equal? (flagged b) '())
  (setting-set! 'check-spelling-while-typing #t #:save? #f)
  (settle! b)
  (check-equal? (flagged b) '("wrng"))
  (close! b))

(for ([w (in-list '("zqxva" "zqxvb" "zqxvc" "zqxvd" "zqxve"))]) (hash-set! bad w #t))   ; own words: earlier Learn tests remove some of the others
(test-case "a Markdown note in the engine: code spans, code blocks and link targets are not checked, prose is (F4)"
  (set! counter (add1 counter))
  (define p (build-path dir (format "note-~a.md" counter)))
  (define src
    (string-append "A zqxva sentence with `zqxvb` code.\n\n"
                   "```\nzqxvc block\n```\n\n"
                   "See [the zqxvd](zqxvc-file.md) and http://zqxve.example.\n"))
  (call-with-output-file p (lambda (o) (write-string src o)) #:exists 'truncate)
  (define b (open-file! p))
  (set-current-buffer! b)
  (cond
    [else
     (send (engine-document-of b) set-position (string-length src))
     (settle! b)
     (check-equal? (flagged b) '("zqxva" "zqxvd") "prose is flagged; code, a code block, a link target, a URL are not")
     (check-equal? (map (lambda (r) (send (engine-document-of b) document-text (car r) (cdr r)))
                        (engine-check-document! b))
                   '("zqxva" "zqxvd") "Check Document Now masks them too")])
  (close! b))

(test-case "a Markdown note in Formatted: words in hidden markup (a wiki link's target, a comment) are not flagged"
  (set! counter (add1 counter))
  (define p (build-path dir (format "note-~a.md" counter)))
  (define src "A zqxva line with [[zqxvf|an alias]] and <!-- zqxvg --> done.\n")
  (call-with-output-file p (lambda (o) (write-string src o)) #:exists 'truncate)
  (define b (open-file! p))
  (set-current-buffer! b)
  (send (engine-document-of b) set-position (string-length src))
  (settle! b)
  (check-equal? (flagged b) '("zqxva") "only the prose that shows")
  (check-equal? (map (lambda (r) (send (engine-document-of b) document-text (car r) (cdr r)))
                     (engine-check-document! b))
                '("zqxva") "Check Document Now sets them aside too")
  (close! b))

;; ---- the real checker, on the worker -----------------------------------------------------------------

(test-case "macOS's NSSpellChecker on the worker: a 280 KB note checked while the GUI thread keeps running (skipped elsewhere)"
  (cond
    [(not (and (mac?) (mac-spell-available?))) (printf "spell: NSSpellChecker worker test skipped (not macOS)\n")]
    [else
     (define text (string-replace (generate-notes 5000 1) "meeting" "meetting"))
     (define t (string->text text))
     (define found '())
     (define job (submit-spell-job!
                  (make-spell-job t (list (cons 0 (text-length t)))
                                  #:misspellings mac-misspellings
                                  #:mask (lambda (s) (check-text-mask s 0 #f))
                                  #:post! (lambda (rs fs final?) (set! found (append found fs))))))
     ;; the GUI thread, meanwhile: how long it ever waits between two turns of its loop
     (define t0 (current-inexact-milliseconds))
     (define-values (max-gap turns)
       (let loop ([last t0] [gap 0.0] [n 0])
         (cond
           [(or (spell-job-done? job) (> (- last t0) 120000)) (values gap n)]
           [else (sleep/yield 0.002)
                 (define now (current-inexact-milliseconds))
                 (loop now (max gap (- now last 2.0)) (add1 n))])))
     (define total (- (current-inexact-milliseconds) t0))
     (printf "spell: NSSpellChecker on the worker: ~a chars in ~a ms; the GUI thread's longest wait ~a ms over ~a turns\n"
             (string-length text) (round total) (round max-gap) turns)
     (check-true (spell-job-done? job) "the check finished")
     ;; the same answer as one call over the whole (masked) text: chunking loses nothing (the
     ;; `meetting`s it misses are in URLs, which are masked, or in `_meetting_`, one word to the checker)
     (check-equal? (sort found < #:key car) (mac-misspellings (check-text-mask text 0 #f))
                   "the chunks find what one call over the whole text finds")
     (check-true (> (length found) 400))
     (check-true (< max-gap (budget 100)) (format "the GUI thread never waited ~a ms" (round max-gap)))]))

;; ---- the view's pixels ------------------------------------------------------------------------------

(define (pixels img)
  (define s (send img get-backing-scale))
  (define pw (inexact->exact (ceiling (* s (send img get-width)))))
  (define ph (inexact->exact (ceiling (* s (send img get-height)))))
  (define buf (make-bytes (* 4 pw ph)))
  (send img get-argb-pixels 0 0 pw ph buf #f #f #:unscaled? #t)
  buf)
(define (count-color buf role)
  (define n (string->number (substring (token-hex role) 1) 16))
  (define r (quotient n 65536)) (define g (modulo (quotient n 256) 256)) (define bl (modulo n 256))
  (for/sum ([i (in-range 0 (bytes-length buf) 4)])
    (if (and (= (bytes-ref buf (+ i 1)) r) (= (bytes-ref buf (+ i 2)) g) (= (bytes-ref buf (+ i 3)) bl)) 1 0)))
;; The rows (y, in device pixels) holding the role's color.
(define (color-rows buf role w)
  (define n (string->number (substring (token-hex role) 1) 16))
  (define r (quotient n 65536)) (define g (modulo (quotient n 256) 256)) (define bl (modulo n 256))
  (remove-duplicates
   (for/list ([i (in-range 0 (bytes-length buf) 4)]
              #:when (and (= (bytes-ref buf (+ i 1)) r) (= (bytes-ref buf (+ i 2)) g) (= (bytes-ref buf (+ i 3)) bl)))
     (quotient (quotient i 4) w))))

(define frame (new frame% [label "spelling"]))
(define (marks-view text #:blit? [blit? #t])
  (define d (make-shared-doc (make-engine-state text)))
  (values d (new text-view% [parent frame] [doc d] [prose? #t] [fixed-size (cons 500 200)] [blit? blit?])))
(define (check-view! d)
  (define s (shared-doc-state d))
  (define regions (dirty->regions (editor-state-text s) (state-spell-dirty s)))
  (doc-dispatch! d (spell-request-transaction s 'v regions))
  (define s1 (shared-doc-state d))
  (define found (for/list ([m (find-bad (editor-state-string s1))]) m))
  (doc-dispatch! d (spell-result-transaction s1 'v regions found #:hold? #f)))
(define (select! d from to) (doc-dispatch! d (make-transaction (shared-doc-state d) #:selection (selection-single from to))))

(test-case "the view draws a misspelling as a wavy underline in `error`, over the text, in light and dark"
  (define was current-appearance)
  (for ([appearance '(light dark)])
    (set-appearance! appearance)
    (define-values (d v) (marks-view "The wrng word sits on this line.\n"))
    (send v appearance-changed!)
    (define plain (pixels (send v render-frame 500 200 1.0)))
    (check-equal? (count-color plain 'error) 0 (format "~a: nothing flagged, no underline" appearance))
    (check-view! d)
    (define flagged (pixels (send v render-frame 500 200 1.0)))
    (check-true (> (count-color flagged 'error) 20) (format "~a: the underline is drawn" appearance))
    (check-equal? (count-color flagged 'match) 0 (format "~a: no wash" appearance))
    (define ys (sort (color-rows flagged 'error 500) <))
    (check-equal? (length ys) 3 (format "~a: a wave, 2 px from crest to trough" appearance))
    (select! d 4 8)
    (define sel (pixels (send v render-frame 500 200 1.0)))
    (check-true (> (count-color sel 'selection) 0) (format "~a: the misspelled word selected is drawn selected (not as Find's current match)" appearance))
    (check-true (> (count-color sel 'error) 20) (format "~a: and still underlined" appearance)))
  (set-appearance! was))

(test-case "the view draws an extension's style: a background and a straight underline, by token"
  (define-values (d v) (marks-view "Some words to mark here.\n"))
  (define style (make-mark-style #:background 'line-highlight #:underline 'straight #:underline-color 'accent))
  (define ext (list (state-field 'ext #:init (decoration-set (list (decoration-mark 5 10 style))) #:update (lambda (v tr s) (decoration-set-map v (transaction-changes tr))))))
  ;; a state with one more provider: the extension's marks
  (define field (car ext))
  (define s (state-reconfigure (shared-doc-state d)
                               (list (history-extension) fold-extension find-marks-extension spell-marks-extension
                                     field (decoration-provider 'ext (lambda (s) (state-field-ref s field))))))
  (set-shared-doc-state! d s)
  (send v invalidate!)
  (define buf (pixels (send v render-frame 500 200 1.0)))
  (check-true (> (count-color buf 'line-highlight) 100) "the background wash")
  (check-equal? (length (color-rows buf 'accent 500)) 1 "a straight underline: one row of pixels")
  (check-true (> (count-color buf 'accent) 20)))

(test-case "a frame drawn in rows is the frame drawn whole, through misspellings found, typed and cleared"
  (define text (apply string-append (for/list ([i 12]) (format "Clause ~a: the wrng fees.\n" i))))
  (for ([scale '(1.0 2.0)])
    (define-values (d a) (marks-view text))
    (define b (new text-view% [parent frame] [doc d] [prose? #t] [fixed-size (cons 500 200)] [blit? #f]))
    (send a render-frame 500 200 scale)
    (define (same! why)
      (define pa (pixels (send a render-frame 500 200 scale)))
      (define pb (pixels (send b render-frame 500 200 scale)))
      (check-equal? pa pb (format "~a at ~ax" why scale)))
    (check-view! d)
    (same! "misspellings found")
    (send a set-caret! 15)                              ; inside the first wrng
    (send a insert-string! "o")
    (same! "one touched by typing")
    (check-true (number? (send a last-frame-kind)) "drawn as the rows that changed")
    (doc-dispatch! d (spell-reset-transaction (shared-doc-state d) #:check-all? #f))
    (same! "cleared")
    (check-equal? (count-color (pixels (send a render-frame 500 200 scale)) 'error) 0)))
