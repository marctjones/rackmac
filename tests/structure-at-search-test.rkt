#lang racket/base
;; structure-at searches a node with many children by bisection (REGIONS, docs/REGION-KEYMAP-DESIGN.md
;; §9 answer 2). These tests hold it to the linear walk it replaces: the same nodes, innermost first,
;; at every position of Markdown, paragraph and CSV text large enough to bisect, and of hand-made trees
;; with the cases real text rarely has (empty children, gaps, children that overlap and so fall back).
(require rackunit racket/list racket/string
         "../rackmac/text-engine/structure.rkt"
         (only-in "../rackmac/ext/markdown/md-structure.rkt" markdown-structure-provider)
         (only-in "../rackmac/ext/tables/csv-structure.rkt" csv-structure-provider)
         "../rally/rally-text/main.rkt")

;; the walk structure-at made before bisection, from the public queries
(define (linear-structure-at st pos)
  (let loop ([n (structure-root st)] [acc '()])
    (define kids (structure-node-children st n))
    (define (range k) (structure-node-range st k))
    (define next
      (or (for/first ([k (in-list kids)] #:when (let ([r (range k)]) (and (<= (car r) pos) (< pos (cdr r))))) k)
          (for/first ([k (in-list kids)] #:when (= pos (cdr (range k)))) k)))
    (if next (loop next (cons n acc)) (cons n acc))))

;; the same nodes: eq? for a provider that keeps its nodes (Markdown, paragraphs, the hand-made trees);
;; the same kind and range for one that makes them on demand (CSV)
(define (same-nodes? st a b)
  (and (= (length a) (length b))
       (for/and ([x (in-list a)] [y (in-list b)])
         (or (eq? x y)
             (and (eq? (structure-node-kind st x) (structure-node-kind st y))
                  (equal? (structure-node-range st x) (structure-node-range st y)))))))

(define (state-with src provider)
  (define s0 (make-editor-state src #:extensions (list structure-extension)))
  (apply-transaction s0 (structure-provider-transaction s0 provider)))

;; every position, or every step-th and the last few, agree; returns how many were checked
(define (check-agrees st len #:step [step 1])
  (define positions
    (remove-duplicates (append (range 0 (add1 len) step) (range (max 0 (- len 40)) (add1 len)))))
  (for ([pos (in-list positions)])
    (unless (same-nodes? st (structure-at st pos) (linear-structure-at st pos))
      (fail (format "structure-at differs from the linear walk at ~a" pos))))
  (length positions))

;; check-agrees's own calls search each node first linearly, then by its index (built on the second
;; search), so both paths are compared

(define (root-children st) (length (structure-node-children st (structure-root st))))

(test-case "Markdown: a long note's document node is bisected and agrees at every position"
  (define chunk
    (string-append
     "## Section\n\nSome prose about the matter.\n\n"
     "- one\n- two\n  - nested\n    - deeper\nplain\n\n"
     "1. one\n2. two\n\n3. three\n\n"
     "- one\n\n  more para\n- two\n\n"
     "- one\n  ```\n  code\n  ```\n- two\n\n"
     "> - quoted\n> - item\n\n"
     "- [ ] task\n- [x] done\n\n"
     "- | a | b |\n  |---|---|\n  | 1 | 2 |\n\n"
     "| h1 | h2 |\n|----|----|\n| c1 | c2 |\n\n"
     "- \n- empty above\n\n"
     "---\n\n"))
  (define src (string-append* (for/list ([i 40]) chunk)))
  (define st (state-structure (state-with src markdown-structure-provider)))
  (check-true (>= (root-children st) 32) "enough top-level blocks to bisect")
  (check-true (> (check-agrees st (string-length src)) 1000)))

(test-case "Markdown: a 280 KB note agrees at a stride of positions"
  (define chunk (string-append "## Section\n\nSome prose that a lawyer writes about the matter at hand.\n\n"
                               "- first item of a list\n- second item\n  - nested item\n- third\n\n"
                               "Another paragraph follows the list here.\n\n"))
  (define src (string-append* (for/list ([i 1500]) chunk)))
  (define st (state-structure (state-with src markdown-structure-provider)))
  (void (check-agrees st (string-length src) #:step 37)))

(test-case "Markdown: after edits, the new tree's nodes are searched, not the old tree's"
  (define src (string-append* (for/list ([i 100]) "Para ~a.\n\n- item\n\n")))
  (define s (state-with src markdown-structure-provider))
  (define st0 (state-structure s))
  (structure-at st0 (string-length src)) ; index the first tree
  (define s1 (apply-transaction s (make-transaction s #:changes (list (list 0 0 "# New heading\n\n")))))
  (define st1 (state-structure s1))
  (void (check-agrees st1 (text-length (editor-state-text s1))))
  (void (check-agrees st0 (string-length src))))

(test-case "paragraphs: many paragraphs agree at every position"
  (define src (string-append* (for/list ([i 300]) (format "Paragraph ~a has a few words.\n\n" i))))
  (define st (state-structure (state-with src paragraph-structure-provider)))
  (check-true (>= (root-children st) 32))
  (void (check-agrees st (string-length src))))

(test-case "CSV: records and fields agree at every position"
  (define src (string-append* (for/list ([i 400]) (format "~a,\"quoted, ~a\",x\n" i i))))
  (define st (state-structure (state-with src csv-structure-provider)))
  (check-true (>= (root-children st) 32))
  (void (check-agrees st (string-length src))))

;; ---- hand-made trees -------------------------------------------------------------------------------
;; a node is (vector kind from to children); the provider ignores the text and returns the tree given
(define (tree-provider root)
  (make-structure-provider 'hand-made
                           #:parse (lambda (memo text) root)
                           #:update (lambda (memo old new text changes)
                                      (values root (structure-report '() #f #f)))
                           #:root (lambda (tree) tree)
                           #:kind (lambda (n) (vector-ref n 0))
                           #:range (lambda (n) (cons (vector-ref n 1) (vector-ref n 2)))
                           #:children (lambda (n) (vector-ref n 3))))

(define (node from to [kids '()]) (vector 'node from to kids))

(define (check-tree kids len)
  (define root (node 0 len kids))
  (define st (state-structure (state-with (make-string len #\x) (tree-provider root))))
  (void (check-agrees st len)))

(test-case "hand-made: contiguous children with empty ones among them (the caret-at-the-end tie)"
  ;; [0,3) [3,3) [3,6) [6,6) [6,6) [6,9) ... : at 3 the linear walk takes [3,6) (it holds 3), at 6
  ;; likewise; an empty child is chosen only where no child holds the position
  (define kids
    (append* (for/list ([i 40])
               (define a (* i 3))
               (if (even? i) (list (node a (+ a 3)) (node (+ a 3) (+ a 3))) (list (node a (+ a 3)))))))
  (check-tree kids 120))

(test-case "hand-made: children ending where the next begins, and a trailing empty child at the end"
  (define kids (append (for/list ([i 40]) (node (* i 2) (* i 2 1/1)))
                       (list (node 80 80))))
  ;; the first forty are empty at even positions; none holds an odd position
  (check-tree kids 81))

(test-case "hand-made: gaps between children, nested children bisected too"
  (define kids
    (for/list ([i 40])
      (define a (* i 10))
      (node (+ a 2) (+ a 8)
            (for/list ([j 3]) (node (+ a 2 (* j 2)) (+ a 3 (* j 2)))))))
  (check-tree kids 400)
  ;; a node with many children of its own
  (check-tree (list (node 0 200 (for/list ([i 50]) (node (* i 4) (+ (* i 4) 3))))) 200))

(test-case "hand-made: overlapping children fall back to the linear walk and still agree"
  (define kids (for/list ([i 40]) (node i (+ i 5))))
  (check-tree kids 50)
  ;; a child whose range runs backwards
  (check-tree (append (for/list ([i 40]) (node i (add1 i))) (list (node 45 41))) 50))

(test-case "positions at and just past the boundaries"
  (define kids (for/list ([i 64]) (node (* i 5) (+ (* i 5) 5))))
  (define root (node 0 320 kids))
  (define st (state-structure (state-with (make-string 320 #\x) (tree-provider root))))
  (check-equal? (structure-node-range st (car (structure-at st 0))) '(0 . 5))
  (check-equal? (structure-node-range st (car (structure-at st 5))) '(5 . 10))
  (check-equal? (structure-node-range st (car (structure-at st 320))) '(315 . 320))
  (check-equal? (structure-node-range st (car (structure-at st 319))) '(315 . 320)))
