#lang racket/base
;; An edit group refused at its end (#558, item 2; text-engine/document.rkt's end-group-now!). The
;; group's edits apply to a pending state and its changes watchers (rackmac/api's markers, the comment
;; anchors) hear of each one as it is made; the group's end is one transaction, which the guard or a
;; filter may refuse whole. Then nothing changed, so the watchers are told each edit's inverse and
;; every marker and anchor is back where it was. Checked on a plain-text tab with an extension's
;; filter, on a Docling page whose guard refuses an AI patch with one hunk across a paragraph's head,
;; and on a code tab, whose colors must stay as they were.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require (only-in "../rackmac/ext/find/find-highlight.rkt"))   ; Find's matches (the 'match mark kind)
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/class racket/file racket/list racket/runtime-path (only-in racket/gui/base sleep/yield)
         "../rackmac/api.rkt"
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/editor.rkt" messages-buffer)
         (only-in "../rackmac/patch.rkt" edit apply-edits!)
         "../rackmac/annotations.rkt" "../rackmac/ext/docling/lang-docling.rkt" "docling-page-util.rkt"
         (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt" code-colors-idle? code-color-spans)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/ext/markdown/md-engine-inline.rkt" view-tab))

(define f (make-main-frame))                ; hidden: show is never called
(define dir (make-temporary-file "edit-group-refusal-~a" 'directory))
(define-runtime-path fixtures "data/docling")
(define counter 0)
(define (open-named! name s)
  (define p (build-path dir name))
  (call-with-output-file p (lambda (o) (write-string s o)) #:exists 'truncate)
  (define b (open-file! p))
  (set-current-buffer! b)
  b)
(define (tab s)
  (set! counter (add1 counter))
  (open-named! (format "g-~a.txt" counter) s))
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (close! b) (send (buffer-document b) set-modified #f) (kill-buffer! b))

;; What the echo area showed while thunk ran.
(define (echoes-of thunk)
  (define seen '())
  (define (h s) (set! seen (cons s seen)))
  (add-hook! 'echo h)
  (dynamic-wind void thunk (lambda () (remove-hook! 'echo h)))
  (reverse seen))

;; An extension's filter that refuses any edit putting in a "!".
(define (no-bangs s tr)
  (if (for/or ([r (in-list (transaction-ranges tr))]) (regexp-match? #rx"!" (caddr r))) "No exclamation marks here." #t))
(define (with-no-bangs thunk)
  (add-transaction-filter! 'test-no-bangs no-bangs)
  (dynamic-wind void thunk (lambda () (remove-transaction-filter! 'test-no-bangs))))

;; ---- plain text, an extension's filter ------------------------------------------------------------

(test-case "a refusing filter leaves a marker where it was"
  (define b (tab "one two three four"))
  (check-true (text-engine-buffer? b))
  (define before (make-marker 8 b))                    ; "three"
  (define after (make-marker 8 b #:side 'after))
  (define at-end (make-marker 18 b #:side 'after))
  (with-no-bangs
   (lambda ()
     (define said
       (echoes-of
        (lambda ()
          (call-with-edit-group
           (lambda ()
             (replace-range! 0 0 ">> " b)                  ; moves the markers right by 3, as it is made
             (check-equal? (marker-position before) 11 "inside the group the markers follow each edit")
             (replace-range! 7 10 "" b)                ; removes text before them
             (replace-range! 15 15 "!" b))             ; the filter refuses the group for this one
           b))))
     (check-equal? (text b) "one two three four" "the whole group is refused")
     (check-equal? (marker-position before) 8 "the marker is back where it was")
     (check-equal? (marker-position after) 8)
     (check-equal? (marker-position at-end) 18)
     (check-equal? said '("No exclamation marks here.") "the filter's reason, and nothing over it")
     (check-false (send b is-modified?))
     ;; a group the filter lets through moves them as before
     (call-with-edit-group (lambda () (replace-range! 0 0 ">> " b) (replace-range! 4 4 "and " b)) b)
     (check-equal? (text b) ">> oand ne two three four")
     (check-equal? (marker-position before) 15)))
  (close! b))

(test-case "a refused group of insertions and deletions in turn puts each marker back"
  (define b (tab "alpha beta gamma delta"))
  (define ms (for/list ([p (in-list '(0 3 6 10 11 16 22))]) (make-marker p b)))
  (with-no-bangs
   (lambda ()
     (call-with-edit-group
      (lambda ()
        (replace-range! 0 0 "zz" b)
        (replace-range! 12 12 "yyy" b)                ; inside "beta" as the text is now
        (replace-range! 2 4 "" b)
        (replace-range! 20 20 "!" b))
      b)))
  (check-equal? (text b) "alpha beta gamma delta")
  (check-equal? (map marker-position ms) '(0 3 6 10 11 16 22))
  (close! b))

;; ---- a Docling page: its guard refuses an AI patch whole ---------------------------------------------

(define (fixture name) (file->string (build-path fixtures name)))
(define par1 "This is the first paragraph that has a comment attached to it.")
(define par3 "This third paragraph has no comments attached to it.")
(define (pos-of b str)
  (define m (regexp-match-positions (regexp-quote str) (page-chars b)))
  (and m (caar m)))

(test-case "an AI patch with one hunk across a paragraph's head is refused whole, and says so"
  (define b (open-named! "comments.json" (fixture "docx_comments.docx.json")))
  (define d (pg b))
  (define words (page-chars b))
  (define s1 (pos-of b par1))
  (define s3 (pos-of b par3))
  (check-true (< s1 s3))
  (define a (new-comment! b (add1 s1) (+ s1 1 (string-length par1)) "Check this."))
  (define m (make-marker (+ s3 5) b))
  ;; hunks: a word typed inside paragraph 1 (allowed alone) and a deletion from the end of paragraph 1
  ;; into paragraph 3, across the heads between them (refused)
  (define said
    (echoes-of
     (lambda ()
       (check-false (apply-edits! d (list (edit (+ s1 5) (+ s1 5) "really ")
                                          (edit (+ s1 (string-length par1)) (+ s3 4) "")))
                    "patch.rkt reports the refusal at the group's end"))))
  (check-equal? (page-chars b) words "nothing changed")
  (check-equal? said '("The edit was refused, so nothing was changed."
                       "The patch was refused, so nothing was changed: the document refused one of its edits.")
                "the guard says nothing, so the group says it was refused, and the patch says so too")
  (check-equal? (marker-position m) (+ s3 5) "the marker is where it was")
  ;; the comment's anchor: carried through the change sets once an edit is counted, so type once
  (send d insert "x" (+ s3 1) (+ s3 1))
  (check-equal? (annotation-quote b (findf (lambda (x) (equal? (annotation-text x) "Check this.")) (document-annotations b)))
                par1 "the comment still quotes its paragraph")
  (check-equal? (marker-position m) (+ s3 6))
  (check-not-false a)
  (close! b))

;; Docling's guard rewrites typing over a selection it will not delete (across heads) into an insertion
;; at the selection's start (#558, item 1): what maps positions maps them through the rewrite.
(test-case "a Docling edit the guard rewrites moves markers and anchors as the rewrite does"
  (define b (open-named! "rewrite.json" (fixture "docx_comments.docx.json")))
  (define d (pg b))
  (define s1 (pos-of b par1))
  (define s3 (pos-of b par3))
  (define e1 (+ s1 (string-length par1)))
  (new-comment! b (add1 s3) (+ s3 1 (string-length par3)) "Third.")
  (define m (make-marker (+ s3 5) b))
  (send d insert "Z" e1 (+ s3 4))                     ; across the heads: the guard inserts "Z" at e1 instead
  (check-equal? (page-string b e1 (add1 e1)) "Z" "the rewrite applied")
  (check-equal? (marker-position m) (+ s3 6) "the marker moved by the one character put in, not the selection")
  (send d insert "x" (+ s3 2) (+ s3 2))               ; an edit that is counted carries the anchors
  (check-equal? (annotation-quote b (findf (lambda (x) (equal? (annotation-text x) "Third.")) (document-annotations b)))
                (string-append "T" "x" (substring par3 1)))
  (close! b))

;; ---- plain text: an extension's filter that rewrites (#558, item 1) ----------------------------------

;; Turns every "--" an edit puts in into an em dash.
(define (dashes s tr)
  (define rs (transaction-ranges tr))
  (if (for/or ([r (in-list rs)]) (regexp-match? #rx"--" (caddr r)))
      (rewrite-transaction s tr (for/list ([r (in-list rs)]) (list (car r) (cadr r) (regexp-replace* #rx"--" (caddr r) "—"))))
      #t))

(test-case "a filter rewrites an edit: the text, the caret and the markers follow the rewrite"
  (define b (tab "say it here"))
  (define m (make-marker 7 b))                        ; before "here"
  (define c (new-comment! b 7 11 "Where?"))            ; on "here"
  (define (c-range)
    (define-values (s e) (annotation-range (find-annotation b (annotation-id c))))
    (cons s e))
  (set-buffer-selection! 3 3 b)
  (add-transaction-filter! 'test-dashes dashes)
  (dynamic-wind
   void
   (lambda ()
     (check-true (replace-range! 3 3 " --" b))
     (check-equal? (text b) "say — it here" "the rewrite is what applied")
     (check-equal? (marker-position m) 9 "the marker moved by the rewrite's two characters, not the edit's three")
     (check-equal? (call-with-values (lambda () (buffer-selection b)) list) '(5 5) "the caret after the rewritten text")
     ;; the next filter sees the rewrite: no-bangs lets "—" through; a group is rewritten at its end
     (with-no-bangs
      (lambda ()
        (call-with-edit-group (lambda () (replace-range! 0 0 "--" b) (replace-range! 2 2 "a " b)) b)
        (check-equal? (text b) "—a say — it here")
        (check-equal? (marker-position m) 12 "a group's rewrite: the edits taken back, then the rewrite told")
        (check-equal? (c-range) '(12 . 16) "the comment's anchor too, at once: no edit after the group")))
     (send (buffer-document b) undo)
     (check-equal? (text b) "say — it here" "one undo step"))
   (lambda () (remove-transaction-filter! 'test-dashes)))
  (close! b))

(test-case "a filter that gives back a transaction for another state is reported by name and skipped"
  (define b (tab "abc"))
  (define other (buffer-document (tab "another tab")))
  (add-transaction-filter! 'test-wrong-state
                           (lambda (s tr) (rewrite-transaction (send other current-state) tr '((0 0 "?")))))
  (define said
    (echoes-of
     (lambda ()
       (dynamic-wind void
                     (lambda () (check-true (replace-range! 3 3 "d" b)))
                     (lambda () (remove-transaction-filter! 'test-wrong-state))))))
  (check-equal? (text b) "abcd" "the edit applied as it was")
  (check-regexp-match #rx"test-wrong-state gave back a transaction made for another state"
                      (let ([mb (messages-buffer)]) (buffer-substring 0 (buffer-length mb) mb))
                   "the Activity log names the filter")
  (check-equal? said '() "not in the status bar: the person did nothing wrong")
  (close! b))

;; ---- the engine's two callbacks (wave 5, MOVE) ---------------------------------------------------------
;; The engine holds no editor: lang-plain-text.rkt hands it editor.rkt's `message` and `all-buffers` when the
;; app's Languages load (this test has opened tabs, so they have). A refusal said by text-engine/document.rkt
;; reaches the Activity log and the echo line, not Racket's default log, and a view's tab is found among the open ones.

(test-case "document.rkt's message reaches the editor's Activity log; md-engine-inline's all-buffers sees the open tab"
  (define b (tab "abc"))
  (define before (buffer-substring 0 (buffer-length (messages-buffer)) (messages-buffer)))
  (define said
    (with-no-bangs
     (lambda ()
       (echoes-of (lambda () (call-with-edit-group (lambda () (replace-range! 3 3 "!" b)) b))))))
  (check-equal? (text b) "abc" "the refused group changed nothing")
  (define after (let ([mb (messages-buffer)]) (buffer-substring 0 (buffer-length mb) mb)))
  (check-regexp-match #rx"No exclamation marks here[.]\n$" (substring after (string-length before))
                      "the Activity log has the engine's line, added by this refusal")
  (check-equal? said '("No exclamation marks here.") "and the echo line showed it")
  (check-eq? (view-tab (send (buffer-document b) current-view)) b "all-buffers sees the open tab")
  (close! b))

;; ---- set-buffer-field-value! inside a group (#558, item 3) --------------------------------------------

(define-state-field test-count
  #:init 0
  #:update (lambda (v tr s) (if (null? (transaction-ranges tr)) v (+ v (length (transaction-ranges tr))))))

(test-case "a field set inside an edit group reads back at once and is set by the group's transaction"
  (define b (tab "x"))
  (check-equal? (buffer-field-value test-count b) 0)
  (call-with-edit-group
   (lambda ()
     (replace-range! 0 0 "a" b)
     (set-buffer-field-value! test-count 10 b)
     (check-equal? (buffer-field-value test-count b) 10 "read back inside the group")
     (replace-range! 0 0 "b" b))                       ; the update counts this edit: 11
   b)
  (check-equal? (text b) "bax")
  (check-equal? (buffer-field-value test-count b) 11
                "its value at the group's end: set to 10, then the update for the edit after it")
  (close! b))

(test-case "a field set inside a refused group is not set, and one set alone in a group is"
  (define b (tab "x"))
  (with-no-bangs
   (lambda ()
     (call-with-edit-group (lambda () (set-buffer-field-value! test-count 5 b) (replace-range! 0 0 "!" b)) b)))
  (check-equal? (text b) "x")
  (check-equal? (buffer-field-value test-count b) 0 "the refused group set nothing")
  (call-with-edit-group (lambda () (set-buffer-field-value! test-count 7 b)) b)
  (check-equal? (buffer-field-value test-count b) 7 "a group with only the set carries it")
  (check-false (send (buffer-document b) can-undo?) "no undo step")
  (close! b))

;; ---- a code tab: its colors -------------------------------------------------------------------------

(define (wait-colored! b [secs 20])
  (define deadline (+ (current-inexact-milliseconds) (* 1000 secs)))
  (let loop ()
    (unless (code-colors-idle? b)
      (when (> (current-inexact-milliseconds) deadline) (error 'wait-colored! "still coloring"))
      (sleep/yield 0.005)
      (loop))))

(test-case "a refused group on a code tab leaves its colors and markers as they were"
  (define src "#lang racket/base\n;; a comment\n(define (f x) \"a string\" #t)\n(f 1)\n")
  (define b (open-named! "refused.rkt" src))
  (check-true (text-engine-buffer? b))
  (wait-colored! b)
  (define spans (code-color-spans b))
  (define m (make-marker 40 b))
  (define changed 0)
  (define (count! t) (when (eq? t b) (set! changed (add1 changed))))   ; not the Activity log's
  (add-hook! 'text-changed count!)
  (with-no-bangs
   (lambda ()
     (call-with-edit-group
      (lambda () (replace-range! 18 18 "\"open string " b) (replace-range! 0 0 "!" b))
      b)))
  (remove-hook! 'text-changed count!)
  (check-equal? (text b) src)
  (check-equal? changed 0 "no 'text-changed, so the colorer is not asked to color")
  (wait-colored! b)
  (check-equal? (code-color-spans b) spans "the colors are as they were")
  (check-equal? (marker-position m) 40)
  (close! b))

;; ---- dispatches made while a group's end commits (#558 review) ----------------------------------------

;; What runs on 'text-changed (the find bar recomputes its matches and sets the find marks; any hook may
;; edit) dispatches to the same document while the group's transaction is being told: only the group's
;; own commit is the group's, so the markers keep the group's edits.
(define (with-text-changed-hook h thunk)
  (add-hook! 'text-changed h)
  (dynamic-wind void thunk (lambda () (remove-hook! 'text-changed h))))

(test-case "a 'text-changed hook that sets Find's marks does not take the group's edits back from the markers"
  (define b (tab "one two three four"))
  (define d (engine-document-of b))
  (define m (make-marker 8 b))
  (with-text-changed-hook
   (lambda (t) (when (eq? t b) (send d set-kind-marks! 'match '((0 . 3)))))
   (lambda () (call-with-edit-group (lambda () (replace-range! 0 0 ">> " b)) b)))
  (check-equal? (text b) ">> one two three four")
  (check-equal? (marker-position m) 11 "the marker keeps the group's edit")
  (close! b))

(test-case "a hook that makes a group of its own while a group commits: both groups' edits move the markers"
  (define b (tab "one two three four"))
  (define c (new-comment! b 8 13 "Three?"))
  (define m (make-marker 8 b))
  (define once? #t)
  (with-text-changed-hook
   (lambda (t)
     (when (and (eq? t b) once?)
       (set! once? #f)
       (call-with-edit-group (lambda () (replace-range! (buffer-length b) (buffer-length b) "." b)) b)))
   (lambda () (call-with-edit-group (lambda () (replace-range! 0 0 ">> " b) (replace-range! 3 3 "x" b)) b)))
  (check-equal? (text b) ">> xone two three four.")
  (check-equal? (marker-position m) 12)
  (replace-range! 0 0 "" b)
  (define-values (cs ce) (annotation-range (find-annotation b (annotation-id c))))
  (check-equal? (cons cs ce) '(12 . 17) "the comment's anchor too")
  (close! b))
