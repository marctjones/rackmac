#lang racket/base
;; Wave F, piece F1 (docs/TEXT-ENGINE-DESIGN.md §8, Phase 4, "F1 as built"): the Formatted styles of a
;; Markdown note in the engine, as marks from the structure field.
;;
;;   - a table's every stack is the code size, in the code face (the earlier editor's style sheet, the
;;     oracle for the named styles, went with it; doc-style-test holds the sheet's sizes);
;;   - the field kept incrementally equals the field built afresh, character by character, after
;;     random edits (Formatted and Source);
;;   - a table's every character is the code size, in the code face; code has the sunk paper and a
;;     link its underline, which markup in it does not get;
;;   - Formatted and Source are two sets over one text, switched by an effect that is not an edit.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "timing.rkt")
(require "isolated-home.rkt")
(require rackunit racket/class  racket/list racket/string
         "../rackmac/doc-style.rkt" "../rackmac/theme.rkt"
         (only-in "../rackmac/ui/tokens.rkt" token)
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/structure.rkt" (only-in "../rackmac/ext/markdown/md-structure.rkt" markdown-structure-provider)
         "../rackmac/text-engine/view-kinds.rkt" "../rackmac/text-engine/mark-style.rkt"
         (except-in "../rackmac/ext/markdown/md-engine-styles.rkt" stack->fx fx->text-style fx->mark-style) (only-in "../rackmac/ext/markdown/api.rkt" stack->fx fx->text-style fx->mark-style) "../rackmac/text-engine/view-core.rkt" "../rackmac/text-engine/view-rally.rkt"
         "../rackmac-markdown/tests/notes-gen.rkt" "../rackmac-markdown/tests/reparse-check.rkt"
         (prefix-in md: "../rackmac-markdown/main.rkt")
         "../rally/rally-text/main.rkt")

(define (md-state str)
  (define s (make-engine-state str #:kind 'markdown))
  (apply-transaction s (structure-provider-transaction s markdown-structure-provider)))
(define (marks-of s) (decoration-set->list (state-decoration-set s)))
(define (state-decoration-set s)
  (cdr (assq 'md-styles (state-decorations s))))
;; Per character: (cons text-style mark-style), what the layout and the painter see.
(define (per-char ds len)
  (define v (make-vector len (cons #f #f)))
  (for ([d (in-list ds)] #:when (eq? (decoration-kind d) 'mark))
    (for ([i (in-range (decoration-from d) (min len (decoration-to d)))])
      (define c (vector-ref v i))
      (vector-set! v i (if (text-style? (decoration-spec d))
                           (cons (decoration-spec d) (cdr c))
                           (cons (car c) (decoration-spec d))))))
  v)
(define (fresh-marks str)
  (markdown-style-marks (md:parse-document str #:extensions md:all-extensions) 0 (string-length str)))

;; ---- a table keeps the code size ---------------------------------------------------------------

(test-case "every character in a table is the code size, in the code face"
  (for ([roles (in-list '((table) (table markup) (table code markup) (table heading-1)))])
    (check-= (text-style-size (fx->text-style (stack->fx roles))) (document-style-size 'code) 1e-9)
    (check-eq? (text-style-face (fx->text-style (stack->fx roles))) 'mono)))

(test-case "code has the sunk paper; a link its underline in its ink, which its markup never gets"
  (check-equal? (fx->mark-style (stack->fx '(code))) (make-mark-style #:background 'line-highlight #:underline-color 'text))
  (check-equal? (fx->mark-style (stack->fx '(link))) (make-mark-style #:underline 'straight #:underline-color 'accent))
  (check-false (mark-style-underline (or (fx->mark-style (stack->fx '(link markup))) (mark-style #f #f 'text)))))

;; ---- the field ---------------------------------------------------------------------------------------

(test-case "a note's marks: headings, emphasis, code, a link, a table, all from the structure field"
  (define str "# Title\n\nSome *emphasis*, **strong**, `code` and a [link](https://x.org).\n\n| a | b |\n|---|---|\n| 1 | 2 |\n")
  (define s (md-state str))
  (define v (per-char (marks-of s) (string-length str)))
  (define (style-at i) (car (vector-ref v i)))
  (check-equal? (style-at 2) (heading-text-style 1))
  (check-true (text-style-italic? (style-at (+ 16 2))))
  (check-true (text-style-bold? (style-at 30)))
  (check-eq? (text-style-face (style-at 40)) 'mono)
  (check-equal? (cdr (vector-ref v 40)) (make-mark-style #:background 'line-highlight #:underline-color 'text))
  (define table-start (caar (regexp-match-positions #rx"\\| a" str)))
  (for ([i (in-range table-start (string-length str))] #:unless (memv (string-ref str i) '(#\newline)))
    (check-= (text-style-size (style-at i)) (document-style-size 'code) 1e-9 (format "table char ~a" i)))
  (check-equal? (per-char (marks-of s) (string-length str)) (per-char (fresh-marks str) (string-length str))))

(test-case "~~ strikes its text in the text's ink, not its tildes; a link inside keeps the strike"
  (check-equal? (fx->mark-style (stack->fx '(strike))) (make-mark-style #:underline 'strike #:underline-color 'text))
  (check-false (fx->mark-style (stack->fx '(strike markup))))
  (check-equal? (fx->mark-style (stack->fx '(strike link))) (make-mark-style #:underline 'strike #:underline-color 'accent))
  (check-equal? (fx->mark-style (stack->fx '(link strike))) (make-mark-style #:underline 'strike #:underline-color 'accent))
  (define str "Was ~~gone [here](https://x.org)~~ now.\n")
  (define v (per-char (marks-of (md-state str)) (string-length str)))
  (define (line-at i) (let ([m (cdr (vector-ref v i))]) (and m (mark-style-underline m))))
  (check-false (line-at 4))                                  ; ~
  (check-eq? (line-at 6) 'strike)                            ; g
  (check-eq? (line-at 12) 'strike)                           ; h, in the link
  (check-false (line-at 3))
  (check-false (line-at (- (string-length str) 3))))

(define (random-session! seed edits view)
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed seed))
  (define str0 (generate-notes 60 seed))
  (define s0 (let ([s (md-state str0)]) (if (eq? view 'source) (apply-transaction s (md-view-transaction s 'source)) s)))
  (for/fold ([s s0]) ([i (in-range edits)])
    (define str (text->string (editor-state-text s)))
    (define e (random-edit str rng))
    (define s2 (apply-transaction s (make-transaction s #:changes (list (list (md:edit-start e) (md:edit-end e) (md:edit-text e))))))
    (define str2 (text->string (editor-state-text s2)))
    ;; what a state built afresh holds
    (define fresh (let ([f (md-state str2)]) (if (eq? view 'source) (apply-transaction f (md-view-transaction f 'source)) f)))
    (unless (equal? (per-char (marks-of s2) (string-length str2)) (per-char (marks-of fresh) (string-length str2)))
      (fail-check (format "incremental != fresh (seed ~a, edit ~a ~s)\n~s" seed i e str)))
    s2)
  (void))

(test-case "Formatted: the field kept through 300 random edits equals the field built afresh"
  (for ([seed (in-list '(1 2 3))]) (random-session! seed 100 'formatted)))

(test-case "Source: the same, for the second set"
  (for ([seed (in-list '(4 5))]) (random-session! seed 100 'source)))

(test-case "Formatted and Source: two sets over one text, switched by an effect that is not an edit"
  (define str "# Title\n\nSome `code` here.\n")
  (define s (md-state str))
  (check-eq? (state-md-view s) 'formatted)
  (define s2 (apply-transaction s (md-view-transaction s 'source)))
  (check-eq? (state-md-view s2) 'source)
  (check-eq? (editor-state-text s2) (editor-state-text s))
  (define v (per-char (marks-of s2) (string-length str)))
  (check-equal? (car (vector-ref v 2)) (text-style 1.0 #t #f 'mono 'heading))
  (check-equal? (car (vector-ref v 10)) (text-style 1.0 #f #f 'mono #f))
  (check-equal? (car (vector-ref v 16)) (text-style 1.0 #f #f 'mono 'string))
  (define s3 (apply-transaction s2 (md-view-transaction s2 'formatted)))
  (check-equal? (per-char (marks-of s3) (string-length str)) (per-char (marks-of s) (string-length str))))

(test-case "the field reads the structure of its own transaction (the structure field updates first)"
  (define s (md-state "# a\n\nb\n"))
  (define s2 (apply-transaction s (make-transaction s #:changes (list (list 7 7 "c")))))
  (check-equal? (per-char (marks-of s2) 9) (per-char (fresh-marks "# a\n\nbc\n") 9)))

;; ---- restyle locality and speed (what the region-restyle test checked on the earlier editor) -----------

(define big (generate-notes 5000 1))
;; (from to spec) of every mark, in order
(define (mark-triples s)
  (for/list ([d (in-list (marks-of s))] #:when (eq? (decoration-kind d) 'mark))
    (list (decoration-from d) (decoration-to d) (decoration-spec d))))
;; A position a few characters into a paragraph, `percent` of the way through the note.
(define (prose-position str percent)
  (let loop ([p (quotient (* percent (string-length str)) 100)])
    (if (and (> p 2) (char=? (string-ref str (- p 1)) #\newline) (char=? (string-ref str (- p 2)) #\newline)
             (char-alphabetic? (string-ref str (+ p 3))))
        (+ p 3)
        (loop (add1 p)))))
(define (typed s pos) (apply-transaction s (make-transaction s #:changes (list (list pos pos "x")))))

(test-case "a keystroke restyles only the region around it: the marks far away are the old ones, moved by one"
  (define s (md-state big))
  (define pos (prose-position big 50))
  (define m1 (mark-triples s))
  (define m2 (mark-triples (typed s pos)))
  (define near 3000)
  (check-equal? (filter (lambda (m) (< (cadr m) (- pos near))) m2) (filter (lambda (m) (< (cadr m) (- pos near))) m1) "before")
  (define (shift m) (list (add1 (car m)) (add1 (cadr m)) (caddr m)))
  (check-equal? (filter (lambda (m) (> (car m) (+ pos near))) m2)
                (map shift (filter (lambda (m) (> (car m) (+ pos near -1))) m1)) "after, moved by the one character")
  (check-true (> (length m1) 1000) "a big note has many marks")
  ;; and the result is still what a fresh build gives
  (check-equal? (per-char (marks-of (typed s pos)) (add1 (string-length big)))
                (per-char (marks-of (md-state (string-append (substring big 0 pos) "x" (substring big pos)))) (add1 (string-length big)))))

(test-case "typing in a 5,000-line note costs under 30 ms a keystroke (a generous bound; the earlier editor's was 10 ms)"
  (define keystrokes 50)
  (for ([percent (in-list '(5 50 95))])
    (define pos (prose-position big percent))
    (define s0 (md-state big))
    (collect-garbage)
    (define t0 (current-process-milliseconds))
    (for/fold ([s s0]) ([i (in-range keystrokes)]) (typed s (+ pos i)))
    (define per (/ (- (current-process-milliseconds) t0) keystrokes 1.0))
    (printf "keystroke at ~a% of a 5,000-line note: ~a ms CPU (mean of ~a)\n" percent per keystrokes)
    (check-true (< per (budget 30)) (format "~a ms per typed character at ~a%" per percent))))

;; ---- list and quote indents (the earlier editor's "quotes and list items are indented; items hang their marker") ----

;; A case kept for an engine gap: it compiles (so a rename is caught) but does not run, and says so.
(define-syntax-rule (gap-test-case name gap body ...)
  (begin (void (lambda () body ...))
         (eprintf "SKIPPED (engine gap: ~a): ~a\n" gap name)))

;; Was an engine gap (#575): md-engine-styles.rkt's indents field gives each line inside quotes and list items a
;; line-layout/px (view-kinds.rkt). Where text starts is the view's position-x (a pointer left of a row's text
;; reads the row's start, so a scan for the first x that reads pos finds 0 on every line).
(test-case "quotes and list items are indented; items hang their marker"
  (define sample "The client agrees.\n\n> Quoted from the hearing.\n\n- first item that is long enough\n  to continue on a lazy line\n- second\n  - nested\n")
  (define hidden #f)
  (define v (new text-view-rally% [parent hidden] [doc (make-shared-doc (md-state sample))] [font (engine-view-font)]
                 [decorated? #t] [fixed-size (cons 700 500)]))
  (define (index-of sub) (caar (regexp-match-positions (regexp-quote sub) sample)))
  ;; where pos's character starts
  (define (text-x pos) (send v position-x pos))
  (define plain (text-x (index-of "The client")))
  (check-= (- (text-x (index-of "> Quoted")) plain) indent-step 0)
  (check-= (- (text-x (index-of "- first item")) plain) indent-step 0
           "the item's text starts at the indent: Formatted hides `- ` and draws the bullet in the margin")
  (check-= (- (text-x (index-of "  to continue")) plain) indent-step 0 "its lazy line aligns with the text")
  (send v detach!))

;; The indents are kept as the marks are (mapped, read again over the change report's lines): after edits that
;; make, unmake and deepen lists and quotes, and type inside them, the field holds what a fresh build gives.
(define (indents-of s)
  (sort (for/list ([d (in-list (decoration-set->list (cdr (assq 'md-indents (state-decorations s)))))])
          (list (decoration-from d) (decoration-spec d)))
        < #:key car))
(define (text-of s) (text-ref-string (editor-state-text s) 0 (editor-state-length s)))
(test-case "list and quote indents after edits are a fresh build's"
  (define start "Intro.\n\n- one\n- two\n  lazy\n\n> quote\n\n```\ncode\n```\n\nEnd.\n")
  (define edits   ; (from to insert), applied in turn
    '((8 8 "x") (0 0 "- ") (24 24 "\n  - deeper") (40 40 ">") (51 51 "- ") (64 64 "\n- three") (0 2 "") (60 61 "")))
  (for/fold ([s (md-state start)]) ([e (in-list edits)])
    (define len (editor-state-length s))
    (define from (min len (car e))) (define to (min len (cadr e)))
    (define s* (apply-transaction s (make-transaction s #:changes (list (list from to (caddr e))))))
    (check-equal? (indents-of s*) (indents-of (md-state (text-of s*))) (format "after ~s: ~s" e (text-of s*)))
    s*)
  (void))
(test-case "indents in a big note after typing: a fresh build's"
  (define s0 (md-state big))
  (define s (for/fold ([s s0]) ([p (in-list (list (prose-position big 30) (prose-position big 60)))]) (typed s p)))
  (check-true (> (length (indents-of s0)) 50) "the generated notes have lists and quotes")
  (check-equal? (indents-of s) (indents-of (md-state (text-of s)))))

;; Random edits (line breaks, list and quote markers, fences, a line's content deleted) on generated notes with a
;; fenced block in a list: after each, the indents are a fresh build's. Found two holes in the incremental update.
(test-case "indents after random edits are a fresh build's"
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed 7))
  (define (rnd n) (random n rng))
  (define pieces '("\n" "- " ">" "> " "`" "```" "  " "x" "word " "1. " "\n\n" "    " "- [ ] " "#"))
  (define start (string-append "- item\n  ```\n  code\n\n  more\n  ```\n- next\n\n> q\n> r\n\n" (generate-notes 60 1)))
  (for/fold ([s (md-state start)]) ([i (in-range 300)])
    (define t (editor-state-text s))
    (define len (editor-state-length s))
    (define-values (from to ins)
      (case (rnd 4)
        [(0 1) (let ([p (rnd (add1 len))]) (values p p (list-ref pieces (rnd (length pieces)))))]
        [(2) (let* ([p (rnd (add1 len))] [q (min len (+ p (rnd 6)))]) (values p q ""))]
        [else (let ([l (text-offset->line t (rnd (add1 len)))]) (values (text-line->offset t l) (text-line-end t l) ""))]))
    (define s* (apply-transaction s (make-transaction s #:changes (list (list from to ins)))))
    (check-equal? (indents-of s*) (indents-of (md-state (text-of s*))) (format "step ~a: ~s" i (list from to ins)))
    s*)
  (void))

;; A blank line inside an indented block (a fenced block in a list item) stands where its neighbours do: the caret,
;; a selection's band and Up/Down's goal x are read from where its (empty) row starts, its indent.
(test-case "a blank line in an indented block keeps the indent: the caret and a click stand there"
  (define sample "Para.\n\n- item\n  ```\n  code\n\n  more\n  ```\n")
  (define (index-of sub) (caar (regexp-match-positions (regexp-quote sub) sample)))
  (define v (new text-view-rally% [parent #f] [doc (make-shared-doc (md-state sample))]
                 [font (engine-view-font)] [decorated? #t] [fixed-size (cons 700 400)]))
  (define code (index-of "  code")) (define blank (+ (index-of "code\n") 5)) (define more (index-of "  more"))
  (check-equal? (substring sample blank (add1 blank)) "\n" "the blank line")
  (check-= (send v position-x blank) (send v position-x code) 0 "the blank line's caret x is its neighbours' indent")
  (check-= (send v position-x more) (send v position-x code) 0)
  ;; Down from the blank line (no goal x yet) keeps that x: it lands where "  more" starts, not left of it
  (send v set-caret! blank)
  (send v handle-key! 'down)
  (check-equal? (send v get-caret) (+ more 2) "down from the blank line: the code's text, past its hidden indent")
  (send v detach!))
