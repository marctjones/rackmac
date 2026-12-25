#lang racket/base
;; Simple flowcharts of Mermaid: what is read, what is not, and that a layout keeps its nodes apart and its links on their nodes.
(require racket/list rackunit "../flowchart.rkt")

(define (read . lines) (read-flowchart (apply string-append (map (lambda (l) (string-append l "\n")) lines))))
(define (links f) (map (lambda (e) (list (edge-from e) (edge-to e) (edge-words e) (edge-line e) (edge-arrow? e))) (flowchart-edges f)))

(test-case "nodes in their shapes, named anywhere, with the words they were given"
  (define f (read "%% a comment" "graph LR;" "A --> B[Next step];" "A(Start) --> C([End it])" "D((1)) --- E{Good?}" "F[\"Save (now)\"]" "G[one<br/>two]"))
  (check-equal? (flowchart-direction f) 'right)
  (check-equal? (map (lambda (n) (list (node-id n) (node-words n) (node-shape n))) (flowchart-nodes f))
                '(("A" "Start" round) ("B" "Next step" box) ("C" "End it" stadium) ("D" "1" circle) ("E" "Good?" diamond) ("F" "Save (now)" box) ("G" "one\ntwo" box))))

(test-case "links: kinds, words in both forms, chains and &"
  (check-equal? (links (read "flowchart TD" "A-->B" "A --- B" "A -.-> B" "A ==> B" "A -->|yes| B" "A -- not yet --> B" "A -. maybe .-> B" "A == sure ==> B" "A -- open --- B"))
                '(("A" "B" #f plain #t) ("A" "B" #f plain #f) ("A" "B" #f dotted #t) ("A" "B" #f thick #t) ("A" "B" "yes" plain #t) ("A" "B" "not yet" plain #t)
                  ("A" "B" "maybe" dotted #t) ("A" "B" "sure" thick #t) ("A" "B" "open" plain #f)))
  (check-equal? (map (lambda (l) (take l 2)) (links (read "flowchart TD" "A --> B --> C" "D & E --> F & G")))
                '(("A" "B") ("B" "C") ("D" "F") ("D" "G") ("E" "F") ("E" "G"))))

(test-case "what is not read gives nothing, and not half a diagram"
  (for ([line '("subgraph one" "end" "style A fill:#f9f" "A --> B[[sub]]" "A --o B" "A --> " "A B" "A[un closed" "A@{ shape: rect }" "click A callback" "A:::red --> B")])
    (check-false (read "flowchart TD" "A --> B" line) line))
  (check-false (read "sequenceDiagram" "A->>B: hi"))
  (check-false (read "flowchart" "A --> B"))
  (check-false (read "flowchart TD"))
  (check-false (read-flowchart "")))

(define (size-of s) (values (* 7 (string-length s)) 16))
(define (box p) (list (- (placed-x p) (/ (placed-w p) 2)) (- (placed-y p) (/ (placed-h p) 2)) (+ (placed-x p) (/ (placed-w p) 2)) (+ (placed-y p) (/ (placed-h p) 2))))
(define (check-drawing f)
  (define d (lay-out-flowchart f size-of))
  (define boxes (map box (drawing-nodes d)))
  (for ([b boxes]) (check-true (and (>= (first b) 0) (>= (second b) 0) (<= (third b) (drawing-w d)) (<= (fourth b) (drawing-h d))) (format "~a in ~a x ~a" b (drawing-w d) (drawing-h d))))
  (for* ([pair (in-combinations boxes 2)])
    (define-values (a b) (values (first pair) (second pair)))
    (check-true (or (<= (third a) (first b)) (<= (third b) (first a)) (<= (fourth a) (second b)) (<= (fourth b) (second a))) (format "~a over ~a" a b)))
  (for ([r (drawing-routes d)])
    (for ([end (list (first (route-points r)) (last (route-points r)))] [id (list (edge-from (route-edge r)) (edge-to (route-edge r)))])
      (define b (box (findf (lambda (p) (equal? id (node-id (placed-node p)))) (drawing-nodes d))))
      (check-true (and (<= (- (first b) 1) (car end) (+ (third b) 1)) (<= (- (second b) 1) (cdr end) (+ (fourth b) 1))) (format "~a of ~a at ~a" end id b))))
  d)

(test-case "a layout goes the way it says, with links that go back and to the node itself"
  (define (places direction) (for/hash ([p (drawing-nodes (check-drawing (read (string-append "flowchart " direction) "A[Write it] --> B{Good?}" "B -- yes --> C" "B -- no --> A" "A --> C" "C --> C")))]) (values (node-id (placed-node p)) p)))
  (define ((before? where) h) (< (where (hash-ref h "A")) (where (hash-ref h "B")) (where (hash-ref h "C"))))
  (define ((after? where) h) (> (where (hash-ref h "A")) (where (hash-ref h "B")) (where (hash-ref h "C"))))
  (check-true ((before? placed-y) (places "TD")))
  (check-true ((after? placed-y) (places "BT")))
  (check-true ((before? placed-x) (places "LR")))
  (check-true ((after? placed-x) (places "RL"))))

(test-case "diagrams made at random"
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed 7)
    (for ([_ 60])
      (define n (add1 (random 14)))
      (define ids (for/list ([i n]) (format "n~a" i)))
      (check-drawing (flowchart (list-ref '(down up left right) (random 4))
                                (for/list ([id ids]) (node id (make-string (add1 (random 20)) #\w) (list-ref '(box round stadium circle diamond) (random 5))))
                                (for/list ([_ (random 24)]) (edge (list-ref ids (random n)) (list-ref ids (random n)) (and (zero? (random 3)) "words") 'plain #t)))))))

(check-equal? (flowchart-words (read "flowchart TD" "A[Start] -- go --> B" "C")) "Diagram. Start to B (go); C.")
