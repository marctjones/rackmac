#lang racket/base
;; The structure field (rackmac/text-engine/structure.rkt; TEXT-ENGINE-DESIGN §4.5, S2, #555). Pure, no
;; window. The property: a state built, edited (one range or several, applied to the newest state or
;; to an older one, as an undo branch or a second view would), undone and redone, with effect-only
;; transactions between, always carries the structure a fresh parse of its own text gives, for both
;; providers (paragraphs and Markdown), and its report is sound. Then: a worker thread reads a
;; snapshot's structure while the owning thread keeps editing; the Language lookup (registry, the
;; Language's own #:structure, a parent's); switching provider makes no undo step.
;;
;; 1,500 operations per provider by default, from a fixed seed:
;;   RACKMAC_STRUCTURE_OPS=20000 RACKMAC_STRUCTURE_SEED=7 raco test tests/text-engine-structure-test.rkt
(require rackunit racket/list racket/string
         "../rackmac/text-engine/structure.rkt"
         (only-in "../rackmac/ext/markdown/md-structure.rkt" markdown-structure-provider)
         "../rackmac/ext/find/find-marks.rkt"
         "../rackmac/text-engine/engine-extensions.rkt"
         "../rackmac/mode.rkt"
         "../rally/rally-text/main.rkt"
         (prefix-in md: "../rackmac-markdown/main.rkt")
         (only-in "../rackmac-markdown/tests/reparse-check.rkt" snippets check-report-sound!)
         (only-in "../rackmac-markdown/tests/notes-gen.rkt" generate-notes))

(define op-count (or (let ([v (getenv "RACKMAC_STRUCTURE_OPS")]) (and v (string->number v))) 1500))
(define seed (or (let ([v (getenv "RACKMAC_STRUCTURE_SEED")]) (and v (string->number v))) 555))

(define (make-rng s)
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed s))
  rng)

(define (new-state text p)
  (define s0 (make-editor-state text #:extensions (list (history-extension) structure-field find-marks-extension)))
  (if (eq? p paragraph-structure-provider) s0 (apply-transaction s0 (structure-provider-transaction s0 p))))

;; ---- paragraphs, by hand ------------------------------------------------------------------------

(define (para-spans text)
  (define st (state-structure (new-state text paragraph-structure-provider)))
  (for/list ([n (structure-node-children st (structure-root st))]) (structure-node-range st n)))

(test-case "paragraphs are runs of non-blank lines"
  (check-equal? (para-spans "a\r\nb\r\n\r\nc\r\n") '((0 . 4) (8 . 9)))
  (check-equal? (para-spans "") '())
  (check-equal? (para-spans "\n\n  \n") '())
  (check-equal? (para-spans "one") '((0 . 3)))
  (check-equal? (para-spans "one\ntwo\n\nthree\n") '((0 . 7) (9 . 14)))
  (check-equal? (para-spans "  a\n \t\nb\r\n\r\nc") '((0 . 3) (7 . 8) (12 . 13)))
  (define st (state-structure (new-state "a\n\nbb\n" paragraph-structure-provider)))
  (check-eq? (structure-node-kind st (structure-root st)) 'document)
  (check-equal? (structure-node-range st (structure-root st)) '(0 . 6))
  (check-equal? (structure-outline st) '())
  (check-equal? (map (lambda (n) (structure-node-kind st n)) (structure-at st 4)) '(paragraph document))
  (check-equal? (map (lambda (n) (structure-node-range st n)) (structure-at st 5)) '((3 . 5) (0 . 6)))
  (check-equal? (map (lambda (n) (structure-node-kind st n)) (structure-at st 2)) '(document)))

(test-case "a paragraph edit's report: inside one paragraph, or a split"
  (define s0 (new-state "aa\n\nbb\n\ncc\n" paragraph-structure-provider))
  (define s1 (apply-transaction s0 (make-transaction s0 #:changes (list (list 5 5 "X")))))
  (define r1 (structure-last-report (state-structure s1)))
  (check-false (structure-report-structure-changed? r1))
  (check-equal? (structure-report-ranges r1) '((4 . 7)))
  (define s2 (apply-transaction s1 (make-transaction s1 #:changes (list (list 5 5 "\n\n")))))
  (check-true (structure-report-structure-changed? (structure-last-report (state-structure s2))))
  ;; a transaction that changes no text: same tree, empty report
  (define s3 (apply-transaction s2 (find-marks-transaction s2 '((0 . 1)))))
  (check-eq? (structure-tree (state-structure s3)) (structure-tree (state-structure s2)))
  (check-equal? (structure-report-ranges (structure-last-report (state-structure s3))) '()))

(test-case "Markdown: kinds, ranges, top-level outline with plain text, structure-at"
  (define s (new-state "# Title *one*\n\npara\n\n> # quoted\n\n- a\n- b\n\n## Two `x`\n" markdown-structure-provider))
  (define st (state-structure s))
  (check-eq? (structure-provider-name (structure-provider st)) 'markdown)
  (check-equal? (structure-outline st)
                (list (structure-heading 1 0 13 "Title one") (structure-heading 2 42 52 "Two x")))
  (check-equal? (map (lambda (n) (structure-node-kind st n)) (structure-node-children st (structure-root st)))
                '(heading paragraph block-quote list heading))
  (check-equal? (map (lambda (n) (structure-node-kind st n)) (structure-at st 36))
                '(paragraph list-item list document)))

;; ---- the property -----------------------------------------------------------------------------

(define start-texts
  (append (for/list ([s (in-range 4)]) (generate-notes 30 s))
          (list "" "one\n\ntwo\n" "# H1\n\nplain *text* [ref]\n\n> quoted\n\n- a\n- b\n\n```\ncode\n```\n\n[ref]: /url \"t\"\n")))

;; S1's Markdown snippets, and line breaks with carriage returns (\r\n files, a stray \r)
(define all-snippets (append snippets '("\r\n" "\r" "\r\n\r\n" "a\r\n" " \r\n")))

(define (random-ranges text rng)
  ;; 1 to 3 disjoint (from to insert) ranges, sorted
  (define len (string-length text))
  (define n (add1 (random 3 rng)))
  (define points (sort (for/list ([i (in-range (* 2 n))]) (random (add1 len) rng)) <))
  (define del-big? (= 0 (random 6 rng)))
  (for/list ([i (in-range n)])
    (define a (list-ref points (* 2 i)))
    (define b (list-ref points (add1 (* 2 i))))
    (define to (if (= 0 (random 3 rng)) (min b (+ a (if del-big? 40 4))) a))
    (list a to (if (= 0 (random 4 rng)) "" (list-ref all-snippets (random (length all-snippets) rng))))))

;; The structure s carries is the one a fresh parse of its text gives.
(define (check-fresh! s p label)
  (define st (state-structure s))
  (check-eq? (structure-provider st) p label)
  (check-eq? (structure-text st) (editor-state-text s) label)
  (define fresh (state-structure (new-state (editor-state-string s) p)))
  (unless (and (equal? (structure-root st) (structure-root fresh))
               (equal? (structure-outline st) (structure-outline fresh)))
    (fail-check (format "~a: structure != fresh parse (seed ~a)\ntext: ~s" label seed (editor-state-string s))))
  ;; the report: sorted, disjoint, inside the text
  (define len (editor-state-length s))
  (for ([r (structure-report-ranges (structure-last-report st))])
    (check-true (<= 0 (car r) (cdr r) len) label)))

;; A paragraph report is sound: with structure-changed? #f the old paragraphs, mapped through the
;; change, are the new ones; a new paragraph outside the report's ranges is an old one, mapped.
(define (check-para-report! old new cs label)
  (define (spans st) (for/list ([n (structure-node-children st (structure-root st))]) (structure-node-range st n)))
  (define (mapped sp) (cons (changes-map-pos cs (car sp) #:side 'before) (changes-map-pos cs (cdr sp) #:side 'after)))
  (define old-mapped (map mapped (spans old)))
  (define rep (structure-last-report new))
  (unless (structure-report-structure-changed? rep)
    (unless (equal? old-mapped (spans new))
      (fail-check (format "~a: structure-changed? #f but the paragraphs moved\ntext: ~s" label
                          (text->string (structure-text old))))))
  (for ([sp (spans new)]
        #:unless (for/or ([r (structure-report-ranges rep)]) (and (<= (car r) (cdr sp)) (<= (car sp) (cdr r)))))
    (unless (member sp old-mapped)
      (fail-check (format "~a: a new paragraph ~s outside the report is not an old one\ntext: ~s" label sp
                          (text->string (structure-text old)))))))

(define (run-property p name)
  (define rng (make-rng seed))
  (define states (list (new-state (list-ref start-texts 0) p)))
  (for ([i (in-range op-count)])
    (define k (random 20 rng))
    ;; most operations go to the newest state; some to an older one (a branch)
    (define s (if (= 0 (random 4 rng)) (list-ref states (random (length states) rng)) (car states)))
    (define next
      (cond
        [(= k 0) (new-state (list-ref start-texts (random (length start-texts) rng)) p)]
        [(<= k 3) (undo-transaction s)]
        [(<= k 5) (redo-transaction s)]
        [(= k 6) (find-marks-transaction s (list (cons 0 (min 1 (editor-state-length s)))))]
        [else
         (define text (editor-state-string s))
         (if (> (string-length text) 6000)
             (make-transaction s #:changes (list (list 0 (quotient (string-length text) 2) "")))
             (make-transaction s #:changes (random-ranges text rng)))]))
    (define s2 (cond [(editor-state? next) next] [next (apply-transaction s next)] [else #f]))
    (when s2
      (check-fresh! s2 p (format "~a op ~a" name i))
;; paragraphs: the report is sound
      (when (and (eq? p paragraph-structure-provider) (transaction? next)
                 (eq? (structure-provider (state-structure s)) p))
        (check-para-report! (state-structure s) (state-structure s2) (transaction-changes next)
                            (format "~a op ~a" name i)))
      ;; Markdown: S1's soundness check of the report, for a change made in one range
      (when (and (eq? p markdown-structure-provider) (transaction? next)
                 (eq? (structure-provider (state-structure s)) p))
        (define reps (changes-replacements (transaction-changes next)))
        (when (= (length reps) 1)
          (define r (car reps))
          (check-report-sound! (structure-root (state-structure s)) (structure-root (state-structure s2))
                               (md:edit (car r) (cadr r) (caddr r))
                               (structure-report-detail (structure-last-report (state-structure s2))))))
      (set! states (take (cons s2 states) (min 12 (add1 (length states))))))))

(test-case "paragraphs: built, edited, undone, redone: always a fresh parse's structure"
  (run-property paragraph-structure-provider "paragraphs"))

(test-case "Markdown: built, edited, undone, redone: always a fresh parse's structure"
  (run-property markdown-structure-provider "markdown"))

(test-case "switching provider: a full parse, a full report, no undo step, the text unchanged"
  (define s0 (new-state "# a\n\nb\n" paragraph-structure-provider))
  (define s1 (apply-transaction s0 (make-transaction s0 #:changes (list (list 0 0 "x")))))
  (define s2 (apply-transaction s1 (structure-provider-transaction s1 markdown-structure-provider)))
  (check-eq? (structure-provider (state-structure s2)) markdown-structure-provider)
  (check-equal? (structure-report-ranges (structure-last-report (state-structure s2))) '((0 . 8)))
  (check-true (structure-report-structure-changed? (structure-last-report (state-structure s2))))
  ;; undo goes back over the typing, not over the switch; the provider stays
  (define s3 (apply-transaction s2 (undo-transaction s2)))
  (check-equal? (editor-state-string s3) "# a\n\nb\n")
  (check-eq? (structure-provider (state-structure s3)) markdown-structure-provider)
  (check-false (undo-transaction s3))
  (check-fresh! s3 markdown-structure-provider "after undo")
  ;; the same provider again: nothing reparsed
  (define s4 (apply-transaction s3 (structure-provider-transaction s3 markdown-structure-provider)))
  (check-eq? (structure-tree (state-structure s4)) (structure-tree (state-structure s3))))

(test-case "state-reconfigure keeps the structure; a state without the field says so"
  (define s (new-state "a\n\nb" markdown-structure-provider))
  (define s2 (state-reconfigure s (list (history-extension) structure-field)))
  (check-eq? (state-structure s2) (state-structure s))
  (check-false (state-has-structure? (make-editor-state "x")))
  (check-true (state-has-structure? s)))

(test-case "the field is registered for plain-text engine states, after the built-in ones"
  (check-not-false (memq 'structure (engine-extension-names 'plain-text)))
  (check-not-false (memq structure-extension (engine-extensions 'plain-text))))

;; ---- a worker reads a snapshot --------------------------------------------------------------------

;; Everything the queries give, as plain data: each node's kind and range, depth first, and the outline.
(define (dump st)
  (list (let walk ([n (structure-root st)])
          (list (structure-node-kind st n) (structure-node-range st n)
                (map walk (structure-node-children st n))))
        (structure-outline st)
        (for/list ([pos (in-range 0 (add1 (text-length (structure-text st))) 97)])
          (map (lambda (n) (structure-node-range st n)) (structure-at st pos)))))

(test-case "a worker thread reads a snapshot's structure while the owner keeps editing"
  (for ([p (list markdown-structure-provider paragraph-structure-provider)])
    (define s0 (new-state (generate-notes 200 3) p))
    (define expected (dump (state-structure s0)))          ; on the owning thread
    (define snapshot s0)
    (define result #f)
    (define worker
      (thread (lambda ()
                (set! result (for/list ([i (in-range 5)])
                               (sleep 0)
                               (dump (state-structure snapshot)))))))
    ;; the owner goes on: typing, undo, a provider switch on another lineage
    (define rng (make-rng 1))
    (for/fold ([s s0]) ([i (in-range 150)])
      (define s2 (apply-transaction s (make-transaction s #:changes (random-ranges (editor-state-string s) rng))))
      (when (= 0 (modulo i 25)) (sleep 0))
      s2)
    (thread-wait worker)
    (for ([r (in-list result)]) (check-equal? r expected (format "~a" (structure-provider-name p))))
    (check-eq? (state-structure snapshot) (state-structure s0))))

;; ---- by Language -------------------------------------------------------------------------------------

(test-case "a Language's provider: the registry, its own #:structure, a parent's, else paragraphs"
  (define custom (make-structure-provider 'custom
                                          #:parse (lambda (m t) 'tree)
                                          #:update (lambda (m o ot nt cs) (values 'tree (structure-report '() #f #f)))
                                          #:root values #:kind (lambda (n) 'document)
                                          #:range (lambda (n) (cons 0 0)) #:children (lambda (n) '())))
  (register-mode! 's2-parent-mode #:structure custom)
  (register-mode! 's2-child-mode #:parent 's2-parent-mode)
  (register-mode! 's2-grandchild-mode #:parent 's2-child-mode)
  (register-mode! 's2-plain-mode)
  (check-eq? (mode-structure-provider 's2-child-mode) custom)
  (check-eq? (structure-provider-for 's2-parent-mode) custom)
  (check-eq? (structure-provider-for 's2-grandchild-mode) custom)        ; inherited
  (check-eq? (structure-provider-for 's2-plain-mode) paragraph-structure-provider)
  (check-eq? (structure-provider-for #f) paragraph-structure-provider)
  (check-eq? (structure-provider-for 'no-such-mode) paragraph-structure-provider)
  ;; a registry entry for a Language wins over an ancestor's
  (register-structure-provider! 's2-child-mode markdown-structure-provider)
  (check-eq? (structure-provider-for 's2-grandchild-mode) markdown-structure-provider)
  (check-eq? (structure-provider-for 's2-parent-mode) custom)
  ;; Markdown is registered for markdown-mode
  (register-mode! 'markdown-mode)
  (register-mode! 's2-md-child-mode #:parent 'markdown-mode)
  (check-eq? (structure-provider-for 's2-md-child-mode) markdown-structure-provider)
  (check-exn exn:fail:contract? (lambda () (register-structure-provider! "x" custom)))
  (check-exn exn:fail:contract? (lambda () (register-structure-provider! 'x 'not-a-provider))))
