#lang racket/base
;; The annotation model (rackmac/annotations.rkt; DESIGN.md §1, Shared foundations item 6):
;; comments and suggestions on Track 0's anchors, the session store that carries them across
;; edits (a seeded property test: comments stay on their words, no anchor is ever stale after an
;; edit), the two outdated rules, accept as one undo step, providers found through the Language's
;; chain and unloaded with their extension, read-only reasons, and Save Review as Note's text.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/list racket/string
         "../rackmac/annotations.rkt" "../rackmac/document.rkt" "../rackmac/editor.rkt"
         "../rackmac/settings.rkt" "../rackmac/hook.rkt" "../rackmac/owner.rkt" "../rackmac/mode.rkt"
         "../rackmac/ext/templates/insert-date.rkt"
         (only-in "../rackmac/buffer-api.rkt" text-engine-buffer? buffer-length)
         (only-in "../rackmac/buffer-caret.rkt" text-model-document)
         "engine-test-language.rkt")

;; The text a test edits: a tab's engine document (the tabs the app makes are engine tabs, G2).
(define (ed b) (text-model-document b))

(setting-set! 'author-name "Pat Lee")
(define clock 1790000000)               ; a fixed moment, so times are known
(current-clock (lambda () clock))

(define (doc-with text)
  (define b (new-buffer! "Memo" #:mode 'text-mode #:shown? #f))
  (unless (text-engine-buffer? b) (error 'doc-with "expected an engine tab (G2)"))
  (send (ed b) insert text 0)
  b)

;; The range of a's stored version, and its text.
(define (range-of b a)
  (define-values (s e) (annotation-range (find-annotation b (annotation-id a))))
  (cons s e))
(define (quote-of b a) (annotation-quote b (find-annotation b (annotation-id a))))
(define (state-of b a) (annotation-state (find-annotation b (annotation-id a))))
(define (stale? b a) (anchor-stale? (annotation-anchor (find-annotation b (annotation-id a)))))

(test-case "a new comment: the author, the time, a current anchor, open, in the store"
  (define b (doc-with "The quick brown fox."))
  (define seen '())
  (define (note! d) (set! seen (cons d seen)))
  (add-hook! 'annotations-changed note!)
  (define a (new-comment! b 4 9 "Is it quick?"))
  (remove-hook! 'annotations-changed note!)
  (check-equal? (annotation-author a) "Pat Lee")
  (check-equal? (annotation-time a) clock)
  (check-equal? (annotation-kind a) 'comment)
  (check-equal? (annotation-state a) 'open)
  (check-false (anchor-stale? (annotation-anchor a)))
  (check-equal? (annotation-quote b a) "quick")
  (check-equal? (map annotation-id (document-annotations b)) (list (annotation-id a)))
  (check-equal? seen (list b) "'annotations-changed names the document"))

(test-case "typing around a comment carries it; typing at either edge stays outside"
  (define b (doc-with "The quick brown fox."))
  (define a (new-comment! b 4 9 "c"))
  (send (ed b) insert "Oh, " 0)                       ; before
  (check-equal? (quote-of b a) "quick")
  (check-false (stale? b a))
  (send (ed b) insert "very " (car (range-of b a)))   ; at the start edge
  (check-equal? (quote-of b a) "quick")
  (send (ed b) insert "!" (cdr (range-of b a)))       ; at the end edge
  (check-equal? (quote-of b a) "quick")
  (send (ed b) insert "u" (add1 (car (range-of b a)))) ; inside
  (check-equal? (quote-of b a) "quuick")
  (check-equal? (state-of b a) 'open))

(test-case "a comment is outdated only when its whole range is deleted"
  (define b (doc-with "The quick brown fox."))
  (define a (new-comment! b 4 9 "c"))
  (send (ed b) delete 4 6)                             ; part of it
  (check-equal? (quote-of b a) "ick")
  (check-equal? (state-of b a) 'open)
  (send (ed b) delete 2 9)                             ; the rest, and more
  (check-equal? (state-of b a) 'outdated)
  (check-false (stale? b a)))

(test-case "a suggestion is outdated when any edit touches its range, not when edits are beside it"
  (define b (doc-with "The quick brown fox."))
  (define s (new-suggestion! b 10 15 "red" "a warmer color"))
  (send (ed b) insert "Oh, " 0)
  (send (ed b) insert "!" (cdr (range-of b s)))
  (check-equal? (state-of b s) 'open "edits beside it leave it open")
  (check-equal? (quote-of b s) "brown")
  (send (ed b) insert "x" (add1 (car (range-of b s))))
  (check-equal? (state-of b s) 'outdated)
  (check-false (can-accept? b s)))

(test-case "property: random edits outside a comment never move it off its words or leave it stale"
  (define rng (vector->pseudo-random-generator (vector 1 2 3 4 5 6)))   ; seed (1 2 3 4 5 6)
  (define b (doc-with "alpha beta gamma ZEBRA delta epsilon zeta eta theta"))
  (define start (car (regexp-match-positions #rx"ZEBRA" (send (ed b) document-text))))
  (define a (new-comment! b (car start) (cdr start) "the animal"))
  (for ([step (in-range 400)])
    (define-values (s e) (let ([r (range-of b a)]) (values (car r) (cdr r))))
    (define n (buffer-length b))
    (define outside   ; a position not strictly inside the comment
      (let ([p (random (add1 n) rng)]) (if (< s p e) (if (zero? (random 2 rng)) s e) p)))
    (cond
      [(or (zero? (random 3 rng)) (< n 20)) (send (ed b) insert (string (integer->char (+ 97 (random 26 rng)))) outside)]
      ;; deletions go away from the comment: backward from a position at or before it, forward
      ;; from one at or after it
      [(<= outside s) (send (ed b) delete (max 0 (- outside 1 (random 3 rng))) outside)]
      [else (send (ed b) delete outside (min n (+ outside 1 (random 3 rng))))])
    (check-equal? (quote-of b a) "ZEBRA" (format "step ~a" step))
    (check-false (stale? b a) (format "step ~a" step))
    (check-equal? (state-of b a) 'open)))

(test-case "replies, resolving and reopening"
  (define b (doc-with "Some text here."))
  (define a (new-comment! b 0 4 "Why?"))
  (reply-to! b a "Because.")
  (define r (car (annotation-replies (find-annotation b (annotation-id a)))))
  (check-equal? (reply-author r) "Pat Lee")
  (check-equal? (reply-text r) "Because.")
  (check-exn exn:fail:user? (lambda () (reopen-annotation! b a)) "only a resolved one reopens")
  (resolve-annotation! b a)
  (check-equal? (state-of b a) 'resolved)
  (reopen-annotation! b a)
  (check-equal? (state-of b a) 'open))

(test-case "accepting a suggestion replaces its text as one undo step and resolves it"
  (define b (doc-with "The quick brown fox."))
  (define s (new-suggestion! b 10 15 "red"))
  (check-true (can-accept? b s))
  (accept-suggestion! b s)
  (check-equal? (send (ed b) document-text) "The quick red fox.")
  (check-equal? (state-of b s) 'resolved)
  (check-equal? (quote-of b s) "red" "a resolved suggestion sits on the text it put in")
  (check-false (can-accept? b s))
  (check-exn exn:fail:user? (lambda () (accept-suggestion! b s)))
  (send (ed b) undo)
  (check-equal? (send (ed b) document-text) "The quick brown fox."))

(test-case "rejecting a suggestion leaves the text and resolves it"
  (define b (doc-with "The quick brown fox."))
  (define s (new-suggestion! b 10 15 "red"))
  (reject-suggestion! b s)
  (check-equal? (send (ed b) document-text) "The quick brown fox.")
  (check-equal? (state-of b s) 'resolved))

(test-case "the annotation at the caret: open ones only, the narrowest"
  (define b (doc-with "one two three four"))
  (define wide (new-comment! b 0 13 "wide"))
  (define narrow (new-comment! b 4 7 "narrow"))
  (check-equal? (annotation-id (annotation-at b 5)) (annotation-id narrow))
  (check-equal? (annotation-id (annotation-at b 1)) (annotation-id wide))
  (check-false (annotation-at b 16))
  (resolve-annotation! b narrow)
  (check-equal? (annotation-id (annotation-at b 5)) (annotation-id wide)))

(test-case "reveal selects the anchored text"
  (define b (doc-with "one two three"))
  (define a (new-comment! b 4 7 "c"))
  (send (ed b) set-position 0)
  (reveal-annotation! b a)
  (check-equal? (list (send (ed b) get-start-position) (send (ed b) get-end-position)) '(4 7)))

;; ---- providers ------------------------------------------------------------------------------

(register-mode! 'annot-parent-mode #:parent 'text-mode #:label "Annotated")
(engine-test-language! 'annot-parent-mode)
(register-mode! 'annot-child-mode #:parent 'annot-parent-mode #:label "Annotated Child")
(engine-test-language! 'annot-child-mode)

(define (read-only-provider reason)
  (define store (make-session-store))
  (make-annotation-provider #:list (annotation-provider-list store)
                            #:add! (annotation-provider-add! store)
                            #:update! (annotation-provider-update! store)
                            #:editable (lambda (doc) reason)))

(test-case "a Language's provider is found through its chain; a reason makes annotations read-only"
  (define b (new-buffer! "Docx" #:mode 'annot-child-mode #:shown? #f))
  (send (ed b) insert "Contract text." 0)
  (check-eq? (annotation-provider-for b) session-annotations "no provider yet: the session store")
  (define p (read-only-provider "Comments in this format are read-only for now."))
  (register-annotation-provider! 'annot-parent-mode p)
  (check-eq? (annotation-provider-for b) p "the parent Language's provider serves its child")
  (check-equal? (annotations-editable b) "Comments in this format are read-only for now.")
  (check-exn #rx"read-only for now" (lambda () (new-comment! b 0 8 "x"))))

(test-case "a provider registered by an extension unloads with it"
  (define b (new-buffer! "Ext" #:mode 'annot-child-mode #:shown? #f))
  (define before (annotation-provider-for b))
  (define ext (make-extension "annotations"))
  (define mine (read-only-provider "no"))
  (parameterize ([current-extension ext])
    (register-annotation-provider! 'annot-child-mode mine))
  (check-eq? (annotation-provider-for b) mine)
  (unload-extension! ext)
  (check-eq? (annotation-provider-for b) before))

(test-case "a session store can be filled at load (a Docling notes layer) and read back"
  (define store (make-session-store))
  (check-true (session-store? store))
  (check-false (session-store? (read-only-provider "x")))
  (define b (doc-with "Loaded document."))
  (define loaded (make-annotation #:id "n1" #:anchor (make-anchor b (cons 0 6)) #:author "Ann" #:time 1
                                  #:text "From the file"))
  (session-store-set! store b (list loaded))
  (check-equal? (map annotation-id ((annotation-provider-list store) b)) '("n1"))
  (send (ed b) insert "A " 0)
  (define carried (car ((annotation-provider-list store) b)))
  (check-equal? (anchor-locator (annotation-anchor carried)) '(2 . 8))
  (check-false (anchor-stale? (annotation-anchor carried))))

(test-case "a locator only its provider understands is left alone by the session store"
  (define store (make-session-store))
  (define b (doc-with "Model-owned."))
  (define loc '(("p3" . 4) . ("p4" . 0)))
  (session-store-set! store b (list (make-annotation #:id "m1" #:anchor (make-anchor b loc) #:author "Ann" #:text "x")))
  (send (ed b) insert "x" 0)
  (check-equal? (anchor-locator (annotation-anchor (car ((annotation-provider-list store) b)))) loc)
  (check-false (offset-range? loc)))

;; ---- Save Review as Note --------------------------------------------------------------------

(test-case "a review as a Markdown note"
  (define b (doc-with "The quick brown fox jumps."))
  (define c (new-comment! b 4 9 "Is it quick?\nReally?"))
  (reply-to! b c "Yes.")
  (define s (new-suggestion! b 10 15 "red" "Warmer."))
  (resolve-annotation! b s)
  (define md (review->markdown "Memo" (document-annotations b) (lambda (a) (annotation-quote b a))
                               #:date clock))
  (define when (date-time-string clock))
  (check-equal? md
                (string-append
                 "# Review of Memo\n\nFrom [[Memo]], " when ".\n\n"
                 "- **Comment** by Pat Lee, " when ", on “quick”:\n"
                 "  Is it quick?\n  Really?\n"
                 "  - Reply by Pat Lee, " when ": Yes.\n"
                 "- **Suggestion** by Pat Lee, " when " (resolved): suggested “red”.\n"
                 "  Warmer.\n"))
  (check-equal? (review->markdown "Empty" '() (lambda (a) #f) #:date clock)
                (string-append "# Review of Empty\n\nFrom [[Empty]], " when ".\n\nNo comments.\n"))
  (check-equal? (review-note-name "Memo") "Memo — Review.md"))

;; ---- what Tracks 1 and 2 asked for: optional fields, capabilities, the selection -------------

(test-case "make-annotation: defaults from the author-name setting and the clock; checked fields"
  (define b (doc-with "Text."))
  (define a (make-annotation #:id "k" #:anchor (make-anchor b (cons 0 4))))
  (check-equal? (list (annotation-author a) (annotation-time a) (annotation-kind a) (annotation-state a)
                      (annotation-replies a) (annotation-detail a) (annotation-outcome a))
                (list "Pat Lee" clock 'comment 'open '() #f #f))
  (check-exn exn:fail:contract? (lambda () (make-annotation #:id "k" #:anchor '(0 . 4))))
  (check-exn exn:fail:contract? (lambda () (make-annotation #:id "k" #:anchor (make-anchor b (cons 0 4)) #:kind 'note)))
  (check-exn exn:fail:contract? (lambda () (make-annotation #:id "k" #:anchor (make-anchor b (cons 0 4)) #:outcome 'maybe)))
  (check-not-exn (lambda () (make-annotation #:id "k" #:anchor (make-anchor b (cons 0 4)) #:time #f)))
  (check-equal? (reply-id (make-reply "r" #:id "w:7")) "w:7")
  (check-false (reply-id (make-reply "r"))))

(test-case "Accept and Reject record their outcome; Reopen clears it; the review says which"
  (define b (doc-with "The quick brown fox."))
  (define s1 (new-suggestion! b 10 15 "red"))
  (define s2 (new-suggestion! b 4 9 "slow"))
  (reject-suggestion! b s2)
  (accept-suggestion! b s1)
  (check-equal? (annotation-outcome (find-annotation b (annotation-id s1))) 'accepted)
  (check-equal? (annotation-outcome (find-annotation b (annotation-id s2))) 'rejected)
  (define md (review->markdown "Memo" (document-annotations b) (lambda (a) (annotation-quote b a)) #:date clock))
  (check-regexp-match #rx"[(]accepted[)]: suggested “red”" md)
  (check-regexp-match #rx"[(]rejected[)]: suggested “slow”" md)
  (reopen-annotation! b s2)
  (check-false (annotation-outcome (find-annotation b (annotation-id s2)))))

(test-case "no date, a detail line: the review copes with both"
  (define store (make-session-store))
  (define b (doc-with "Heading text."))
  (define fmt (make-annotation #:id "f" #:anchor (make-anchor b (cons 0 7)) #:author "A. Doe" #:time #f
                               #:kind 'suggestion #:replacement "Heading" #:detail "Bold, Heading 2"))
  (define md (review->markdown "Doc" (list fmt) (lambda (a) "Heading") #:date clock))
  (check-regexp-match #rx"- \\*\\*Suggestion\\*\\* by A[.] Doe, no date: Bold, Heading 2[.]" md))

(define (limited-provider caps #:ids [ids #f])
  (define store (make-session-store))
  (make-annotation-provider #:list (annotation-provider-list store) #:add! (annotation-provider-add! store)
                            #:update! (annotation-provider-update! store)
                            #:capabilities (lambda (d) caps)
                            #:ids-at-selection ids))

(register-mode! 'annot-caps-mode #:parent 'text-mode #:label "Comments without threads")
(engine-test-language! 'annot-caps-mode)
(test-case "capabilities: a format that stores only comments refuses replies and resolving"
  (register-annotation-provider! 'annot-caps-mode (limited-provider '(add edit delete)))
  (define b (new-buffer! "Docling" #:mode 'annot-caps-mode #:shown? #f))
  (send (ed b) insert "Item text." 0)
  (check-true (annotation-capable? b 'add))
  (check-false (annotation-capable? b 'reply))
  (define a (new-comment! b 0 4 "A note"))
  (check-exn #rx"cannot store" (lambda () (reply-to! b a "no")))
  (check-exn #rx"cannot store" (lambda () (resolve-annotation! b a)))
  (check-exn #rx"cannot store" (lambda () (new-suggestion! b 0 4 "x")))
  (check-true (annotation-capable? (doc-with "x") 'reply) "the session store can do everything"))

(test-case "the annotations under the selection: narrowest first by default, or the provider's answer"
  (define b (doc-with "one two three four"))
  (define wide (new-comment! b 0 13 "wide"))
  (define narrow (new-comment! b 4 7 "narrow"))
  (send (ed b) set-position 5)
  (check-equal? (annotation-ids-at-selection b) (list (annotation-id narrow) (annotation-id wide)))
  (send (ed b) set-position 1 9)
  (check-equal? (annotation-ids-at-selection b) (list (annotation-id wide)))
  (send (ed b) set-position 16)
  (check-equal? (annotation-ids-at-selection b) '())
  (register-mode! 'annot-ids-mode #:parent 'text-mode #:label "Own selection")
  (engine-test-language! 'annot-ids-mode)
  (register-annotation-provider! 'annot-ids-mode (limited-provider annotation-capabilities #:ids (lambda (d) '("w:3"))))
  (define m (new-buffer! "Model" #:mode 'annot-ids-mode #:shown? #f))
  (check-equal? (annotation-ids-at-selection m) '("w:3")))

(test-case "session-store-set! replaces the stored state outright (a Docling re-render)"
  (define store (make-session-store))
  (define b (doc-with "Rendered once."))
  (define (fresh) (list (make-annotation #:id "c" #:anchor (make-anchor b (cons 0 8)) #:text "x")))
  (session-store-set! store b (fresh))
  (define text (send (ed b) document-text))
  (send (ed b) delete 0 (buffer-length b))       ; the whole text replaced, as a re-render does
  (send (ed b) insert text 0)
  (check-equal? (annotation-state (car ((annotation-provider-list store) b))) 'outdated)
  (define runs 0)
  (define (count! d) (set! runs (add1 runs)))
  (add-hook! 'annotations-changed count!)
  (session-store-set! store b (fresh))
  (remove-hook! 'annotations-changed count!)
  (check-equal? (annotation-state (car ((annotation-provider-list store) b))) 'open)
  (check-false (anchor-stale? (annotation-anchor (car ((annotation-provider-list store) b)))))
  (check-equal? runs 1))
