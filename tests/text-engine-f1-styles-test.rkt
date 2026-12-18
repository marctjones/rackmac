#lang racket/base
;; Wave F, piece F1 (docs/TEXT-ENGINE-DESIGN.md §8, Phase 4, "F1 as built"): the Formatted styles of a
;; Markdown note in the engine, as marks from the structure field.
;;
;;   - the oracle: every named style of a note (doc-style.rkt's note-style-names) and a table's stacks
;;     give the font the style sheet gives them (md-style.rkt's markdown-style-for over "Prose"): the same size
;;     relative to Prose, weight, slant, face and ink;
;;   - the field kept incrementally equals the field built afresh, character by character, after
;;     random edits (Formatted and Source);
;;   - a table's every character is the code size, in the code face; code has the sunk paper and a
;;     link its underline, which markup in it does not get;
;;   - Formatted and Source are two sets over one text, switched by an effect that is not an edit.
(require "no-front.rkt")
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/list racket/string
         "../rackmac/md-style.rkt" "../rackmac/doc-style.rkt" "../rackmac/theme.rkt"
         (only-in "../rackmac/ui/tokens.rkt" token)
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/structure.rkt"
         "../rackmac/text-engine/view-kinds.rkt" "../rackmac/text-engine/mark-style.rkt"
         "../rackmac/text-engine/md-engine-styles.rkt"
         "../rackmac-markdown/tests/notes-gen.rkt" "../rackmac-markdown/tests/reparse-check.rkt"
         (prefix-in md: "../rackmac/markdown-lib.rkt")
         "../rackmac-text/main.rkt")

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

;; ---- the oracle: the named styles of the style sheet ---------------------------------------------------------------

(define prose (send editor-style-list find-named-style "Prose"))
(define (font-of roles) (send (markdown-style-for "Prose" roles) get-font))
(define (check-like-sheet roles)
  (define st (markdown-style-for "Prose" roles))
  (define f (send st get-font))
  (define ts (fx->text-style (stack->fx roles)))
  (define size (if ts (text-style-size ts) 1.0))
  (with-check-info (['roles roles])
    ;; the sheet's style deltas round a size down to whole points (15 x 0.93 is drawn at 13); the engine
    ;; keeps the exact multiple, so it is never smaller and less than a point larger
    (define exact (* size (send (send prose get-font) get-size)))
    (check-true (<= (send f get-size) exact (+ (send f get-size) 0.999)) (format "size: sheet ~a, engine ~a" (send f get-size) exact))
    (check-eq? (eq? (send f get-weight) 'bold) (and ts (text-style-bold? ts) #t) "weight")
    (check-eq? (eq? (send f get-style) 'italic) (and ts (text-style-italic? ts) #t) "slant")
    (check-eq? (eq? (send f get-family) 'modern) (and ts (eq? (text-style-face ts) 'mono)) "face")
    (when (and ts (text-style-color ts))
      (define c (send st get-foreground)) (define k (token (text-style-color ts)))
      (check-equal? (list (send c red) (send c green) (send c blue)) (list (send k red) (send k green) (send k blue)) "ink"))))

(test-case "every named style of a note is drawn the size, weight, slant, face and ink the style sheet gives it"
  (for ([e (in-list note-style-names)]) (check-like-sheet (cdr e))))

(test-case "nested stacks and a table's stacks fold as in the sheet: every character in a table is the code size"
  (for ([roles (in-list '((strong emph) (link markup) (link link-dest markup) (heading-2 markup) (quote link)
                          (code markup) (table) (table markup) (table code) (table code markup) (table strong)
                          (front-matter) (task-done) (task-cancelled) (tag) (keyword-open)))])
    (check-like-sheet roles))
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
