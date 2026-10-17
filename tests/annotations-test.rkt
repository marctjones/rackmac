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
         "../rackmac/insert-date.rkt")

(setting-set! 'author-name "Pat Lee")
(define clock 1790000000)               ; a fixed moment, so times are known
(current-clock (lambda () clock))

(define (doc-with text)
  (define b (new-buffer! "Memo" #:mode 'text-mode #:shown? #f))
  (send b insert text 0)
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
  (send b insert "Oh, " 0)                       ; before
  (check-equal? (quote-of b a) "quick")
  (check-false (stale? b a))
  (send b insert "very " (car (range-of b a)))   ; at the start edge
  (check-equal? (quote-of b a) "quick")
  (send b insert "!" (cdr (range-of b a)))       ; at the end edge
  (check-equal? (quote-of b a) "quick")
  (send b insert "u" (add1 (car (range-of b a)))) ; inside
  (check-equal? (quote-of b a) "quuick")
  (check-equal? (state-of b a) 'open))

(test-case "a comment is outdated only when its whole range is deleted"
  (define b (doc-with "The quick brown fox."))
  (define a (new-comment! b 4 9 "c"))
  (send b delete 4 6)                             ; part of it
  (check-equal? (quote-of b a) "ick")
  (check-equal? (state-of b a) 'open)
  (send b delete 2 9)                             ; the rest, and more
  (check-equal? (state-of b a) 'outdated)
  (check-false (stale? b a)))

(test-case "a suggestion is outdated when any edit touches its range, not when edits are beside it"
  (define b (doc-with "The quick brown fox."))
  (define s (new-suggestion! b 10 15 "red" "a warmer color"))
  (send b insert "Oh, " 0)
  (send b insert "!" (cdr (range-of b s)))
  (check-equal? (state-of b s) 'open "edits beside it leave it open")
  (check-equal? (quote-of b s) "brown")
  (send b insert "x" (add1 (car (range-of b s))))
  (check-equal? (state-of b s) 'outdated)
  (check-false (can-accept? b s)))

(test-case "property: random edits outside a comment never move it off its words or leave it stale"
  (define rng (vector->pseudo-random-generator (vector 1 2 3 4 5 6)))   ; seed (1 2 3 4 5 6)
  (define b (doc-with "alpha beta gamma ZEBRA delta epsilon zeta eta theta"))
  (define start (car (regexp-match-positions #rx"ZEBRA" (send b document-text))))
  (define a (new-comment! b (car start) (cdr start) "the animal"))
  (for ([step (in-range 400)])
    (define-values (s e) (let ([r (range-of b a)]) (values (car r) (cdr r))))
    (define n (send b last-position))
    (define outside   ; a position not strictly inside the comment
      (let ([p (random (add1 n) rng)]) (if (< s p e) (if (zero? (random 2 rng)) s e) p)))
    (cond
      [(or (zero? (random 3 rng)) (< n 20)) (send b insert (string (integer->char (+ 97 (random 26 rng)))) outside)]
      ;; deletions go away from the comment: backward from a position at or before it, forward
      ;; from one at or after it
      [(<= outside s) (send b delete (max 0 (- outside 1 (random 3 rng))) outside)]
      [else (send b delete outside (min n (+ outside 1 (random 3 rng))))])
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
  (check-equal? (send b document-text) "The quick red fox.")
  (check-equal? (state-of b s) 'resolved)
  (check-equal? (quote-of b s) "red" "a resolved suggestion sits on the text it put in")
  (check-false (can-accept? b s))
  (check-exn exn:fail:user? (lambda () (accept-suggestion! b s)))
  (send b undo)
  (check-equal? (send b document-text) "The quick brown fox."))

(test-case "rejecting a suggestion leaves the text and resolves it"
  (define b (doc-with "The quick brown fox."))
  (define s (new-suggestion! b 10 15 "red"))
  (reject-suggestion! b s)
  (check-equal? (send b document-text) "The quick brown fox.")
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
  (send b set-position 0)
  (reveal-annotation! b a)
  (check-equal? (list (send b get-start-position) (send b get-end-position)) '(4 7)))

;; ---- providers ------------------------------------------------------------------------------

(register-mode! 'annot-parent-mode #:parent 'text-mode #:label "Annotated")
(register-mode! 'annot-child-mode #:parent 'annot-parent-mode #:label "Annotated Child")

(define (read-only-provider reason)
  (define store (make-session-store))
  (make-annotation-provider #:list (annotation-provider-list store)
                            #:add! (annotation-provider-add! store)
                            #:update! (annotation-provider-update! store)
                            #:editable (lambda (doc) reason)))

(test-case "a Language's provider is found through its chain; a reason makes annotations read-only"
  (define b (new-buffer! "Docx" #:mode 'annot-child-mode #:shown? #f))
  (send b insert "Contract text." 0)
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
  (define loaded (annotation "n1" (make-anchor b (cons 0 6)) "Ann" 1 "From the file" 'comment #f 'open '()))
  (session-store-set! store b (list loaded))
  (check-equal? (map annotation-id ((annotation-provider-list store) b)) '("n1"))
  (send b insert "A " 0)
  (define carried (car ((annotation-provider-list store) b)))
  (check-equal? (anchor-locator (annotation-anchor carried)) '(2 . 8))
  (check-false (anchor-stale? (annotation-anchor carried))))

(test-case "a locator only its provider understands is left alone by the session store"
  (define store (make-session-store))
  (define b (doc-with "Model-owned."))
  (define loc '(("p3" . 4) . ("p4" . 0)))
  (session-store-set! store b (list (annotation "m1" (make-anchor b loc) "Ann" 1 "x" 'comment #f 'open '())))
  (send b insert "x" 0)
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
