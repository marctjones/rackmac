#lang racket/base
;; The windowed reparse (parser.rkt's `window-parse`, TEXT-ENGINE-DESIGN §8 Phase 4, F1): on the
;; 300 KB benchmark note, where every edit has blocks on both sides of it, random edits must give
;; the whole parse's document (`equal?`: positions, inline trees, the refmap, the line index) and
;; a sound change report, as incremental-test.rkt checks on small texts; and an edit in the middle
;; or at the end of the note must take the window: the blocks before it are the old objects, which
;; only the window keeps (a whole parse makes every block again).
;;
;; 100 edits by default; RACKMAC_MD_WINDOW_EDITS and RACKMAC_MD_SEED change that.
(require racket/file racket/list racket/runtime-path rackunit
         "../main.rkt" "reparse-check.rkt")

(define-runtime-path fixture "fixtures/notes-300k.md")
(define text0 (file->string fixture))
(define edit-count (or (let ([v (getenv "RACKMAC_MD_WINDOW_EDITS")]) (and v (string->number v))) 100))
(define seed (or (let ([v (getenv "RACKMAC_MD_SEED")]) (and v (string->number v))) 551))

;; random-edit only deletes in a text this long, so the edits are made here: a snippet inserted,
;; a few characters deleted, or both, near a random place (half the time near a block's edge,
;; where blocks join and split).
(define (window-edit doc text rng)
  (define len (string-length text))
  (define kids (document-children doc))
  (define pos
    (if (= 0 (random 2 rng))
        (random (add1 len) rng)
        (let ([b (list-ref kids (random (length kids) rng))])
          (min len (max 0 (+ (if (= 0 (random 2 rng)) (block-start b) (block-end b)) (- (random 5 rng) 2)))))))
  (define (snippet) (list-ref snippets (random (length snippets) rng)))
  (case (random 3 rng)
    [(0) (edit pos pos (snippet))]
    [(1) (edit pos (min len (+ pos 1 (random 6 rng))) "")]
    [else (edit pos (min len (+ pos 1 (random 4 rng))) (snippet))]))

(test-case (format "window: ~a random edits in the 300 KB note, reparse == parse (seed ~a)" edit-count seed)
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed seed))
  (define p (make-parser #:extensions all-extensions))
  (parser-parse! p text0)
  (for/fold ([text text0]) ([i (in-range edit-count)])
    (define old (parser-document p))
    (define e (window-edit old text rng))
    (define new-text (apply-edit text e))
    (define-values (doc rep) (parser-reparse! p new-text e))
    (unless (equal? doc (parse-document new-text #:extensions all-extensions))
      (fail-check (format "reparse != parse (seed ~a, edit ~a): ~s" seed i e)))
    (with-check-info (['seed seed] ['edit e])
      (check-report-sound! old doc e rep))
    new-text)
  (void))

(define (typed-at pos)
  (define p (make-parser #:extensions all-extensions))
  (define old (parser-parse! p text0))
  (define-values (doc rep) (parser-reparse! p (apply-edit text0 (edit pos pos "x")) (edit pos pos "x")))
  (values old doc rep))

(test-case "typing in the middle of the note keeps the blocks before it and shifts the ones after"
  (define pos (quotient (string-length text0) 2))
  (define-values (old doc rep) (typed-at pos))
  (define ok (document-children old)) (define nk (document-children doc))
  (check-eq? (first nk) (first ok))
  (check-eq? (list-ref nk 100) (list-ref ok 100))
  (check-equal? (block-start (last nk)) (add1 (block-start (last ok))))
  (check-equal? doc (parse-document (document-text doc) #:extensions all-extensions))
  (check-false (change-report-structure-changed? rep)))

(test-case "typing at the end of the note, after a reference definition, keeps the blocks before it"
  (define pos (sub1 (string-length text0)))
  (define-values (old doc rep) (typed-at pos))
  (check-eq? (first (document-children doc)) (first (document-children old)))
  (check-equal? doc (parse-document (document-text doc) #:extensions all-extensions)))

(test-case "a fence opened mid-note reaches the end: the window gives up, the whole parse is right"
  (define pos (block-start (list-ref (document-children (parse-document text0 #:extensions all-extensions)) 600)))
  (define p (make-parser #:extensions all-extensions))
  (parser-parse! p text0)
  (define e (edit pos pos "```\n"))
  (define-values (doc rep) (parser-reparse! p (apply-edit text0 e) e))
  (check-equal? doc (parse-document (apply-edit text0 e) #:extensions all-extensions))
  (check-true (change-report-structure-changed? rep)))
