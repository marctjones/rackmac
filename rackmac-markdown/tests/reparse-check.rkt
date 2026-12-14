#lang racket/base
;; The oracle the incremental tests share (incremental-test.rkt for `parser-reparse!`,
;; pure-reparse-test.rkt for `reparse`): Markdown-heavy random edits, and the soundness check
;; for a change report.
(require racket/list rackunit "../main.rkt" (only-in "../parser.rkt" leaf-blocks))
(provide snippets random-edit apply-edit check-report-sound! max-length)

(define max-length 4000)

;; Text an edit inserts: Markdown syntax more often than prose.
(define snippets
  '("\n" "\n\n" " " "  " "\t" "a" "word" "> " ">" "- " "* " "+ " "1. " "2) " "# " "## " "###"
    "```" "~~~" "```x\n" "    " "===" "---" "***" "*" "**" "_" "__" "`" "``" "[" "]" "[x]" "](" ")"
    "(" "<" ">" "<div>" "</div>" "<!--" "-->" "\\" "&amp;" "&" "!" "[foo]: /url\n" "[bar]: /b \"t\"\n"
    "[foo]" "[bar][]" "<http://a.b>" "  \n" "\n- x\n" "\n> y\n" "\n    z\n" "\n\n# h\n\n"
    ;; extension syntax (design §2.3), for the sessions with extensions on
    "|" " | " "| a | b |\n" "|---|---|\n" "\n| - |\n" ":-:" "\\|" "~" "~~" "[[" "]]" "[[a|b]]" "#" "#tag"
    "2026-09-30" "due " "[ ] " "[x] " "[-]" "- [ ] " "---\n" "...\n" "a: 1\n" "TODO " "DONE "
    "www." "www.a.b" "http://x.y/(z)" "@" "a@b.c" "."))

;; --- the soundness check for the change report ------------------------------------------------

;; An inline tree as nested lists with positions relative to `base`, so trees can be compared
;; across a shift.
(define (relative x base)
  (cond
    [(token? x) (list (token-role x) (- (token-start x) base) (- (token-end x) base))]
    [(inline? x)
     (define v (struct->vector x))
     (for/list ([f (in-vector v)] [i (in-naturals)])
       (cond [(memv i '(1 2)) (- f base)]
             [(list? f) (for/list ([y (in-list f)]) (relative y base))]
             [else f]))]
    [else x]))

(define (check-report-sound! old new e rep)
  (define es (edit-start e)) (define ee (edit-end e))
  (define delta (- (string-length (edit-text e)) (- ee es)))
  (define len (string-length (document-text new)))
  ;; ranges: sorted, disjoint, inside the document
  (for/fold ([prev -1]) ([r (in-list (change-report-ranges rep))])
    (check-true (and (< prev (car r)) (< (car r) (cdr r)) (<= (cdr r) len)) (format "bad range ~a" r))
    (cdr r))
  (define new-leaves (leaf-blocks new))
  (define reported (make-hasheq))
  (for ([b (in-list (change-report-inline-changed rep))])
    (check-not-false (memq b new-leaves) "inline-changed names a leaf of the new document")
    (hash-set! reported b #t))
  (define old-by-new-start
    (for/hash ([b (in-list (leaf-blocks old))]
               #:when (or (<= (block-end b) es) (>= (block-start b) ee)))
      (values (if (>= (block-start b) ee) (+ (block-start b) delta) (block-start b)) b)))
  (for ([b (in-list new-leaves)] #:unless (hash-ref reported b #f))
    (define o (hash-ref old-by-new-start (block-start b) #f))
    (check-not-false o (format "unreported leaf at ~a has no old counterpart" (block-start b)))
    (when o
      (check-equal? (map (lambda (x) (relative x (block-start b))) (block-inlines b))
                    (map (lambda (x) (relative x (block-start o))) (block-inlines o))
                    (format "unreported leaf at ~a changed its inlines" (block-start b)))))
  ;; role stacks, character by character
  (define (roles-vector doc)
    (define v (make-vector (string-length (document-text doc)) #f))
    (for* ([r (in-list (style-runs doc))] [i (in-range (run-start r) (run-end r))]) (vector-set! v i (run-roles r)))
    v)
  (define old-roles (roles-vector old))
  (define new-roles (roles-vector new))
  (define restyled (make-vector len #f))
  (define (mark! s e) (for ([i (in-range s (min e len))]) (vector-set! restyled i #t)))
  (for ([r (in-list (change-report-ranges rep))]) (mark! (car r) (cdr r)))
  (for ([b (in-list (change-report-inline-changed rep))]) (mark! (block-start b) (block-end b)))
  (define ins-end (+ es (string-length (edit-text e))))
  (mark! es ins-end)
  (for ([p (in-range len)] #:unless (vector-ref restyled p))
    (define q (if (< p es) p (- p delta)))
    (unless (equal? (vector-ref new-roles p) (vector-ref old-roles q))
      (fail-check (format "unreported restyle at ~a: ~a, was ~a at ~a" p (vector-ref new-roles p) (vector-ref old-roles q) q))))
  ;; layouts of leaves outside the report's blocks
  (define (inside-reported? l)
    (for/or ([b (in-list (change-report-blocks rep))]) (<= (block-start b) (layout-start l) (block-end b))))
  (define old-layouts
    (for/hash ([l (in-list (block-layouts old))]
               #:when (or (< (layout-start l) es) (>= (layout-start l) ee)))
      (values (if (>= (layout-start l) ee) (+ (layout-start l) delta) (layout-start l)) l)))
  (for ([l (in-list (block-layouts new))] #:unless (inside-reported? l))
    (define o (hash-ref old-layouts (layout-start l) #f))
    (check-not-false o (format "unreported layout at ~a has no old counterpart" (layout-start l)))
    (when o
      (check-equal? (list (layout-kind l) (layout-depth l) (layout-list-level l) (layout-ordered? l))
                    (list (layout-kind o) (layout-depth o) (layout-list-level o) (layout-ordered? o))
                    (format "unreported layout change at ~a" (layout-start l))))))

;; --- the property -------------------------------------------------------------------------------

(define (random-edit text rng)
  (define len (string-length text))
  (define (rnd n) (random n rng))
  (define pos (rnd (add1 len)))
  (define (snippet) (list-ref snippets (rnd (length snippets))))
  (define kind (if (> len max-length) 'delete (case (rnd 10) [(0 1 2) 'delete] [(3 4) 'replace] [else 'insert])))
  (case kind
    [(insert) (edit pos pos (snippet))]
    [(delete) (edit pos (min len (+ pos 1 (rnd (if (= 0 (rnd 5)) 60 6)))) "")]
    [(replace) (edit pos (min len (+ pos 1 (rnd 8))) (snippet))]))

(define (apply-edit text e)
  (string-append (substring text 0 (edit-start e)) (edit-text e) (substring text (edit-end e))))

