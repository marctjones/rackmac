#lang racket/base
;; An edit group refused at its end (#558, item 2; text-engine/document.rkt's end-group-now!). The
;; group's edits apply to a pending state and its changes watchers (rackmac/api's markers, the comment
;; anchors) hear of each one as it is made; the group's end is one transaction, which the guard or a
;; filter may refuse whole. Then nothing changed, so the watchers are told each edit's inverse and
;; every marker and anchor is back where it was. Checked on a plain-text tab with an extension's
;; filter, on a Docling page whose guard refuses an AI patch with one hunk across a paragraph's head,
;; and on a code tab, whose colors must stay as they were. On a text% tab filters do not run and a
;; group's edits are made one by one, as before.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/runtime-path (only-in racket/gui/base sleep/yield)
         (except-in "../rackmac/api.rkt" setting-set!) (only-in "../rackmac/settings.rkt" setting-set!)
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/patch.rkt" edit apply-edits!)
         "../rackmac/annotations.rkt" "../rackmac/lang-docling.rkt" "docling-page-util.rkt"
         (only-in "../rackmac/lang-code-engine.rkt" code-colors-idle? code-color-spans)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))

(define f (make-main-frame))                ; hidden: show is never called
(define dir (make-temporary-file "edit-group-refusal-~a" 'directory))
(define-runtime-path fixtures "data/docling")
(define counter 0)
(define (open-named! name s #:engine [engine? #t])
  (define p (build-path dir name))
  (call-with-output-file p (lambda (o) (write-string s o)) #:exists 'truncate)
  (setting-set! 'text-engine-plain-text engine? #:save? #f)
  (setting-set! 'text-engine-code #t #:save? #f)
  (define b (open-file! p))
  (set-current-buffer! b)
  b)
(define (tab s #:engine [engine? #t])
  (set! counter (add1 counter))
  (open-named! (format "g-~a.txt" counter) s #:engine engine?))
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
       (check-true (apply-edits! d (list (edit (+ s1 5) (+ s1 5) "really ")
                                         (edit (+ s1 (string-length par1)) (+ s3 4) "")))
                   "patch.rkt reports it applied: the refusal comes at the group's end"))))
  (check-equal? (page-chars b) words "nothing changed")
  (check-equal? said '("The edit was refused, so nothing was changed.") "the guard says nothing, so the group does")
  (check-equal? (marker-position m) (+ s3 5) "the marker is where it was")
  ;; the comment's anchor: carried through the change sets once an edit is counted, so type once
  (send d insert "x" (+ s3 1) (+ s3 1))
  (check-equal? (annotation-quote b (findf (lambda (x) (equal? (annotation-text x) "Check this.")) (document-annotations b)))
                par1 "the comment still quotes its paragraph")
  (check-equal? (marker-position m) (+ s3 6))
  (check-not-false a)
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

;; ---- text%: filters do not run, and a group's edits are made one by one ---------------------------------

(test-case "on a text% tab the group is made, and the markers move with it"
  (define b (tab "one two" #:engine #f))
  (check-false (text-engine-buffer? b))
  (define m (make-marker 4 b))
  (with-no-bangs
   (lambda () (call-with-edit-group (lambda () (replace-range! 0 0 "!" b) (replace-range! 3 3 "x" b)) b)))
  (check-equal? (text b) "!onxe two")
  (check-equal? (marker-position m) 6)
  (close! b))
