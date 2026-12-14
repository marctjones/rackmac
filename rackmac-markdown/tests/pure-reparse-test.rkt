#lang racket/base
;; The pure reparse (TEXT-ENGINE-DESIGN §4.5 item 3 and step S1, #551): `reparse` from any old
;; document made through a shared memo must equal a fresh parse of the new text, and its change
;; report must be sound (reparse-check.rkt), in three properties:
;;
;;   - sequences: each edit applied to the document just made, as `parser-reparse!` does;
;;   - older documents: each edit applied to a random earlier state of one history (undo
;;     branches, a second view), all through one memo, with some results checked only several
;;     parses later, after other branches (and other reference definitions) used the memo, so a
;;     leaf forced late must still get the inline tree of its own refmap;
;;   - several ranges: 2 to 4 disjoint edits made at once, collapsed by `covering-edit` to one.
;;
;; Each with and without extensions. 2,000 edits per property by default, from a fixed seed:
;;   RACKMAC_MD_EDITS=50000 RACKMAC_MD_SEED=7 raco test rackmac-markdown/tests/pure-reparse-test.rkt
(require json racket/list racket/runtime-path rackunit
         "../main.rkt" (only-in "../parser.rkt" leaf-blocks) (only-in "../inlines.rkt" cell-relative-inlines)
         "notes-gen.rkt" "ext-corpus.rkt" "reparse-check.rkt")

(define-runtime-path spec-path "spec/spec-0.31.2.json")

(define edit-count (or (let ([v (getenv "RACKMAC_MD_EDITS")]) (and v (string->number v))) 2000))
(define seed (or (let ([v (getenv "RACKMAC_MD_SEED")]) (and v (string->number v))) 551))
(define edits-per-session 25)

(define spec-vector
  (for/vector ([e (in-list (call-with-input-file spec-path read-json))]) (hash-ref e 'markdown)))
(define start-texts
  (list->vector
   (append (for/list ([s (in-range 8)]) (generate-notes 40 s))
           ext-corpus
           (list "[foo] and [bar][] and [baz][foo]\n\n[foo]: /f\n\n> [bar]: /b 'title'\n"
                 "# H1\n\nplain *text* [ref]\n\n> quoted\n\n- a\n- b\n\n```\ncode\n```\n\n[ref]: /url \"t\"\n"))))
(define (random-start rng)
  (if (= 0 (random 3 rng))
      (vector-ref spec-vector (random (vector-length spec-vector) rng))
      (vector-ref start-texts (random (vector-length start-texts) rng))))

(define (make-rng s)
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed s))
  rng)

(define (initial memo text)
  (define-values (doc rep) (reparse #f "" text (edit 0 0 text) memo))
  doc)

;; One reparse and its checks. `check-now?` #f returns a thunk that checks later instead.
(define (step! exts memo old-text old-doc e label [check-now? #t])
  (define new-text (apply-edit old-text e))
  (define-values (doc rep) (reparse old-doc old-text new-text e memo))
  (define (check!)
    (define expected (parse-document new-text #:extensions exts))
    (unless (equal? doc expected)
      (fail-check (format "~a: reparse != parse (seed ~a)\ntext: ~s\nedit: ~s" label seed old-text e)))
    (with-check-info (['seed seed] ['text old-text] ['edit e])
      (check-report-sound! old-doc doc e rep)))
  (if check-now? (check!) (set! pending (cons check! pending)))
  (values new-text doc))
(define pending '())
(define (run-pending!)
  (define ps (reverse pending))
  (set! pending '())
  (for ([p (in-list ps)]) (p)))

;; --- sequences ------------------------------------------------------------------------------

(define (sequences! exts s)
  (define rng (make-rng s))
  (let session ([done 0])
    (when (< done edit-count)
      (define memo (make-parse-memo #:extensions exts))
      (define text0 (random-start rng))
      (define n (min edits-per-session (- edit-count done)))
      (for/fold ([text text0] [doc (initial memo text0)]) ([i (in-range n)])
        (step! exts memo text doc (random-edit text rng) "sequence"))
      (session (+ done n)))))

(test-case (format "pure reparse, sequences: ~a edits (seed ~a)" edit-count seed)
  (sequences! no-extensions seed))
(test-case (format "pure reparse, sequences, all extensions: ~a edits (seed ~a)" edit-count (+ seed 1))
  (sequences! all-extensions (+ seed 1)))

;; --- older documents --------------------------------------------------------------------------

;; Each session keeps every state it made; each edit picks one at random (the latest only a
;; third of the time) and its result joins the history. A third of the results are checked
;; only at the end of the session, so their leaves are forced after other branches' parses.
;; A third of the edits add or change a reference definition, so branches differ in refmap.
(define ref-snippets '("[foo]: /url\n" "[bar]: /b \"t\"\n" "\n[foo]: /other\n" "[foo]" "[bar][]"))
(define (branch-edit text rng)
  (if (= 0 (random 3 rng))
      (let ([pos (random (add1 (string-length text)) rng)])
        (edit pos pos (list-ref ref-snippets (random (length ref-snippets) rng))))
      (random-edit text rng)))

(define (branches! exts s)
  (define rng (make-rng s))
  (let session ([done 0])
    (when (< done edit-count)
      (define memo (make-parse-memo #:extensions exts))
      (define text0 (random-start rng))
      (define n (min edits-per-session (- edit-count done)))
      (for/fold ([history (list (cons text0 (initial memo text0)))]) ([i (in-range n)])
        (define from
          (if (= 0 (random 3 rng)) (car history) (list-ref history (random (length history) rng))))
        (define-values (text doc)
          (step! exts memo (car from) (cdr from) (branch-edit (car from) rng) "older document"
                 (not (= 0 (random 3 rng)))))
        (cons (cons text doc) history))
      (run-pending!)
      (session (+ done n)))))

(test-case (format "pure reparse, edits to older documents: ~a edits (seed ~a)" edit-count (+ seed 2))
  (branches! no-extensions (+ seed 2)))
(test-case (format "pure reparse, older documents, all extensions: ~a edits (seed ~a)" edit-count (+ seed 3))
  (branches! all-extensions (+ seed 3)))

;; --- several ranges collapsed to one edit -----------------------------------------------------

;; 2 to 4 disjoint edits in the old text's offsets, sorted, at least one character apart.
(define (random-changes text rng)
  (define len (string-length text))
  (define k (+ 2 (random 3 rng)))
  (define cuts (sort (for/list ([i (in-range (* 2 k))]) (random (add1 len) rng)) <))
  (let loop ([cuts cuts] [prev-end -1] [acc '()])
    (cond
      [(null? cuts) (reverse acc)]
      [else
       (define a (car cuts)) (define b (cadr cuts))
       (if (<= a prev-end)
           (loop (cddr cuts) prev-end acc)
           (let* ([b (min b (+ a (random 6 rng)))]
                  [ins (if (= 0 (random 3 rng)) "" (list-ref snippets (random (length snippets) rng)))])
             (loop (cddr cuts) b (cons (edit a b ins) acc))))])))

(define (apply-changes text changes)
  (for/fold ([t text]) ([c (in-list (reverse changes))]) (apply-edit t c)))

(define (multi! exts s)
  (define rng (make-rng s))
  (let session ([done 0])
    (when (< done edit-count)
      (define memo (make-parse-memo #:extensions exts))
      (define text0 (random-start rng))
      (define n (min edits-per-session (- edit-count done)))
      (for/fold ([text text0] [doc (initial memo text0)]) ([i (in-range n)])
        (define changes (if (> (string-length text) max-length)
                            (list (random-edit text rng))
                            (random-changes text rng)))
        (define new-text (apply-changes text changes))
        (define e (covering-edit changes new-text))
        (check-equal? (apply-edit text e) new-text "the covering edit makes the same text")
        (step! exts memo text doc e "several ranges"))
      (session (+ done n)))))

(test-case (format "pure reparse, several ranges as one edit: ~a change sets (seed ~a)" edit-count (+ seed 4))
  (multi! no-extensions (+ seed 4)))
(test-case (format "pure reparse, several ranges, all extensions: ~a change sets (seed ~a)" edit-count (+ seed 5))
  (multi! all-extensions (+ seed 5)))

;; --- targeted cases ---------------------------------------------------------------------------

(test-case "covering-edit spans the first change's start to the last change's end"
  (define text "0123456789")
  (define changes (list (edit 2 3 "ab") (edit 6 8 "")))
  (define new-text (apply-changes text changes))
  (check-equal? new-text "01ab34589")
  (check-equal? (covering-edit changes new-text) (edit 2 8 "ab345"))
  (check-equal? (covering-edit (reverse changes) new-text) (edit 2 8 "ab345"))
  ;; an insertion and a replacement at one start: the end is the furthest end
  (define cs (list (edit 2 2 "i") (edit 2 4 "r")))
  (check-equal? (covering-edit (reverse cs) (apply-changes text cs)) (edit 2 4 "ir")))

(test-case "reparse rejects an edit that does not fit the old text"
  (define memo (make-parse-memo))
  (define doc (initial memo "abc\n"))
  (check-exn exn:fail:contract? (lambda () (reparse doc "abc\n" "abcd\n" (edit 0 1 "") memo)))
  (check-exn exn:fail:contract? (lambda () (reparse doc "abcde\n" "abcdef\n" (edit 0 0 "f") memo))))

(test-case "no old document gives a full report"
  (define memo (make-parse-memo))
  (define-values (doc rep) (reparse #f "" "# a\n\nb\n" (edit 0 0 "# a\n\nb\n") memo))
  (check-equal? (change-report-ranges rep) '((0 . 7)))
  (check-true (change-report-structure-changed? rep))
  (check-true (change-report-refmap-changed? rep)))

(test-case "typing into an older document reuses the unchanged leaves' trees"
  (define text (generate-notes 300 3))
  (define memo (make-parse-memo))
  (define d0 (initial memo text))
  (for-each block-inlines (leaf-blocks d0))
  ;; a newer state the older one's edit does not descend from
  (define-values (t1 d1) (step! no-extensions memo text d0 (edit 0 0 "[foo]: /x\n\n") "newer"))
  (define target (list-ref (filter paragraph? (document-children d0)) 10))
  (define pos (sub1 (block-end target)))
  (define e (edit pos pos "x"))
  (define-values (doc rep) (reparse d0 text (apply-edit text e) e memo))
  (check-equal? (length (change-report-inline-changed rep)) 1)
  (check-false (change-report-refmap-changed? rep))
  (define (cell b) (if (heading? b) (heading-inlines b) (paragraph-inlines b)))
  (for ([o (in-list (leaf-blocks d0))] [n (in-list (leaf-blocks doc))]
        #:unless (memq n (change-report-inline-changed rep)))
    (check-eq? (cell-relative-inlines (cell o)) (cell-relative-inlines (cell n)))))

(test-case "a document from another memo (another configuration) gets a full report"
  (define text "[foo]\n\n[foo]: /a\n\nx ~~y~~\n")
  (define other (make-parse-memo #:extensions all-extensions))
  (define d0 (initial other text))
  (for-each block-inlines (leaf-blocks d0))
  (define memo (make-parse-memo))
  (define e (edit 0 0 "z "))
  (define-values (doc rep) (reparse d0 text (apply-edit text e) e memo))
  (check-equal? doc (parse-document (apply-edit text e)))
  ;; under all-extensions `~~y~~` was strikethrough; here it is not, so its leaf must be reported
  (check-true (change-report-refmap-changed? rep))
  (check-equal? (change-report-ranges rep) (list (cons 0 (string-length (apply-edit text e)))))
  (check-equal? (length (change-report-inline-changed rep)) 2))

(test-case "a leaf forced after another refmap's parse gets its own refmap's tree"
  (define memo (make-parse-memo))
  (define a "[foo]\n\n[foo]: /a\n")
  (define da (initial memo a))
  ;; a branch where [foo] has another destination, parsed and forced first
  (define e (edit 15 16 "b"))
  (define b (apply-edit a e))
  (define-values (db rep) (reparse da a b e memo))
  (for-each block-inlines (leaf-blocks db))
  ;; the first state's leaf, forced only now
  (check-equal? (link-dest (car (block-inlines (car (document-children da))))) "/a")
  (check-equal? (link-dest (car (block-inlines (car (document-children db))))) "/b"))
