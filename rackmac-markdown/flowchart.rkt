#lang racket/base
;; A simple diagram of boxes and arrows (rackmac #749): the most used part of Mermaid's flowcharts, read and laid out. Pure: who draws it says how large
;; a text is.
;;
;;   flowchart TD
;;     A[Write a draft] --> B{Good?}
;;     B -- yes --> C([Send it])
;;     B -->|no| A
;;
;; Read are: flowchart or graph with TD, TB, BT, LR or RL; the shapes [ ], ( ), ([ ]), (( )) and { }, with "quoted" words; the links -->, ---, -.->, -.-,
;; ==> and ===, with their words in either form; chains, and &; comments. Of anything else read-flowchart gives #f, and nobody draws half a diagram.
(require racket/contract/base racket/list racket/match racket/string)
(provide (contract-out
          [struct node ([id string?] [words string?] [shape (or/c 'box 'round 'stadium 'circle 'diamond)])]
          [struct edge ([from string?] [to string?] [words (or/c #f string?)] [line (or/c 'plain 'dotted 'thick)] [arrow? boolean?])]
          [struct flowchart ([direction (or/c 'down 'up 'right 'left)] [nodes (listof node?)] [edges (listof edge?)])]
          [read-flowchart (-> string? (or/c #f flowchart?))]
          [struct placed ([node node?] [x real?] [y real?] [w real?] [h real?])]                   ; its middle and its size
          [struct route ([edge edge?] [points (listof (cons/c real? real?))])]                     ; from border to border
          [struct drawing ([w real?] [h real?] [nodes (listof placed?)] [routes (listof route?)])]
          ;; size-of: the words of a node or an edge -> its width and height
          [lay-out-flowchart (-> flowchart? (-> string? (values real? real?)) drawing?)]
          [flowchart-words (-> flowchart? string?)]))      ; for who cannot see it

(struct node (id words shape) #:transparent)
(struct edge (from to words line arrow?) #:transparent)
(struct flowchart (direction nodes edges) #:transparent)
(struct placed (node x y w h) #:transparent)
(struct route (edge points) #:transparent)
(struct drawing (w h nodes routes) #:transparent)

;; ---- reading ----------------------------------------------------------------------------------------

(define-values (most-nodes most-edges) (values 100 200))
(define not-read '("end" "subgraph" "direction" "classDef" "class" "style" "linkStyle" "click"))

(define (read-flowchart text)
  (define lines
    (for*/list ([line (in-list (regexp-split #rx"\r?\n" text))]
                [its (in-value (string-trim (regexp-replace #px";\\s*$" (string-trim line) "")))]
                #:unless (or (string=? its "") (regexp-match? #rx"^%%" its)))
      its))
  (define head (and (pair? lines) (regexp-match #px"^(?:flowchart|graph)\\s+(TD|TB|BT|LR|RL)$" (first lines))))
  (define statements (and head (map read-statement (rest lines))))
  (and statements (andmap values statements)
       (let ([nodes (merged (append-map car statements))] [edges (append-map cdr statements)])
         (and (<= 1 (length nodes) most-nodes) (<= (length edges) most-edges)
              (flowchart (case (second head) [("TD" "TB") 'down] [("BT") 'up] [("LR") 'right] [else 'left]) nodes edges)))))

;; Each node once, where it was first named, as it was last described.
(define (merged found)
  (define described (for/hash ([n (in-list found)] #:when (node-words n)) (values (node-id n) n)))
  (for/list ([id (in-list (remove-duplicates (map node-id found)))]) (hash-ref described id (lambda () (node id id 'box)))))

;; A line: groups of nodes with links between -> (cons nodes edges), or #f.
(define (read-statement line)
  (let loop ([at 0] [before #f] [link #f] [nodes '()] [edges '()])
    (define-values (group end) (read-group line at))
    (cond
      [(not group) #f]
      [else
       (define all (append nodes group))
       (define more
         (if link
             (for*/list ([a (in-list before)] [b (in-list group)]) (edge (node-id a) (node-id b) (first link) (second link) (third link)))
             '()))
       (define next (past-blanks line end))
       (cond
         [(= next (string-length line)) (cons all (append edges more))]
         [else
          (define-values (its after) (read-link line next))
          (and its (loop after group its all (append edges more)))])])))
(define (past-blanks line at) (cdar (regexp-match-positions #px"^\\s*" line at)))

(define (read-group line at)
  (define-values (n end) (read-node line (past-blanks line at)))
  (cond
    [(not n) (values #f at)]
    [(regexp-match-positions #px"^\\s*&" line end)
     => (lambda (m) (define-values (others last) (read-group line (cdar m))) (values (and others (cons n others)) last))]
    [else (values (list n) end)]))

;; A node whose words are #f is only named here. A dash is in a name where a letter follows it, so that A-->B has none.
(define name-text #px"^(?:\\p{L}|\\p{N}|_)+(?:-(?:\\p{L}|\\p{N}|_)+)*")
(define shapes      ; the first that fits, so the longer ones come first
  (for/list ([s (in-list '((stadium "([" "])") (circle "((" "))") (round "(" ")") (diamond "{" "}") (box "[" "]")))])
    (match-define (list shape open close) s)
    (cons shape (pregexp (string-append "^" (regexp-quote open) "\\s*(?:\"([^\"`]*)\"|((?:<br ?/?>|[^][(){}\"<>|/\\\\`])+))\\s*" (regexp-quote close))))))
(define (read-node line at)
  (define name (regexp-match name-text line at))
  (define id (and name (first name)))
  (cond
    [(or (not id) (member id not-read)) (values #f at)]
    [else
     (define after (+ at (string-length id)))
     (define shaped (for/or ([s (in-list shapes)]) (let ([m (regexp-match (cdr s) line after)]) (and m (cons (car s) m)))))
     (match shaped
       [(list shape all quoted plain) (values (node id (plain-words (or quoted plain)) shape) (+ after (string-length all)))]
       [_ (values (node id #f 'box) after)])]))
(define (plain-words s)
  (string-trim (regexp-replace* #px"\\s*<br ?/?>\\s*" (string-replace s "#quot;" "\"") "\n")))

;; -> (list words line arrow?) and where it ends, or #f. The longer links of Mermaid ask for more room, which is not given here.
(define links
  (list (cons 'plain #px"^--+(>|-)(?:\\|([^|]*)\\|)?") (cons 'thick #px"^==+(>|=)(?:\\|([^|]*)\\|)?") (cons 'dotted #px"^-\\.+-(>?)(?:\\|([^|]*)\\|)?")))
(define worded
  (list (cons 'plain #px"^--\\s*([^-<>=|\\s](?:[^-<>=|]|-(?!-))*?)\\s*--+(>|-)") (cons 'thick #px"^==\\s*([^-<>=|\\s][^<>=|]*?)\\s*==+(>|=)")
        (cons 'dotted #px"^-\\.\\s*([^-<>=|.\\s][^<>=|]*?)\\s*\\.+-(>?)")))
(define (read-link line at)
  (define (tried kinds use) (for/or ([k (in-list kinds)]) (let ([m (regexp-match (cdr k) line at)]) (and m (use (car k) m)))))
  (define found
    (or (tried links (lambda (kind m) (list (string-length (first m)) (third m) kind (string=? (second m) ">"))))
        (tried worded (lambda (kind m) (list (string-length (first m)) (second m) kind (string=? (third m) ">"))))))
  ;; A--oB and A--xB end in a circle and a cross
  (cond [(and found (not (regexp-match? #px"^[ox](?:\\p{L}|\\p{N}|_)" line (+ at (first found)))))
         (define words (and (second found) (plain-words (string-trim (second found) "\""))))
         (values (list (and words (not (string=? words "")) words) (third found) (fourth found)) (+ at (first found)))]
        [else (values #f at)]))

;; ---- laying out -------------------------------------------------------------------------------------

;; In rows, each node below all that lead to it; a link that goes back is turned round for this. Links over more than one row bend at places that are kept
;; free in the rows between. The rows are put in an order that crosses few links, and then each node moves towards what it is linked with. All of it is done
;; as for a diagram that goes down, and turned at the end.
(struct spot (key across along) #:transparent)      ; a node, or a place where a link passes: its key, its size along the row and across the rows
(define-values (between-nodes between-rows edge-of-page) (values 28 44 12))

(define (lay-out-flowchart f size-of)
  (match-define (flowchart direction nodes edges) f)
  (define turned? (memq direction '(right left)))
  (define sizes (for/hash ([n (in-list nodes)]) (values (node-id n) (call-with-values (lambda () (size-of (node-words n))) (lambda (w h) (node-size (node-shape n) w h))))))
  (define-values (rank-of back?) (ranks (map node-id nodes) edges))
  ;; the ends of each link in the order of the rows, and the places between
  (define chains
    (for/list ([e (in-list edges)] [i (in-naturals)])
      (define-values (a b) (if (back? e) (values (edge-to e) (edge-from e)) (values (edge-from e) (edge-to e))))
      (if (equal? a b)
          #f
          (append (list a) (for/list ([r (in-range (add1 (rank-of a)) (rank-of b))]) (list i r)) (list b)))))
  (define places (append (map node-id nodes) (append-map (lambda (c) (if c (filter pair? c) '())) chains)))
  (define (rank key) (if (pair? key) (second key) (rank-of key)))
  (define (extent key) (if (pair? key) (cons 8 0) (let ([s (hash-ref sizes key)]) (if turned? (cons (cdr s) (car s)) s))))
  (define-values (above below)
    (for*/fold ([above (hash)] [below (hash)]) ([c (in-list chains)] #:when c [(a b) (in-parallel c (rest c))])
      (values (hash-update above b (lambda (l) (cons a l)) '()) (hash-update below a (lambda (l) (cons b l)) '()))))
  (define count (add1 (apply max (map rank places))))
  (define rows (for/list ([r (in-range count)]) (filter (lambda (k) (= (rank k) r)) places)))
  (define ordered (in-good-order rows above below))
  (define across (settled ordered above below (lambda (k) (car (extent k)))))

  ;; the rows, one after the other; the words of links need room between them
  (define words-room
    (for/fold ([most 0]) ([e (in-list edges)] #:when (edge-words e))
      (define-values (w h) (size-of (edge-words e)))
      (max most (+ (if turned? w h) 16))))
  (define gap (max between-rows (+ words-room 20)))
  (define thick (for/list ([row (in-list ordered)]) (apply max 0 (map (lambda (k) (cdr (extent k))) row))))
  (define middles
    (for/fold ([out '()] [at edge-of-page] #:result (list->vector (reverse out))) ([t (in-list thick)]) (values (cons (+ at (/ t 2)) out) (+ at t gap))))
  (define along-end (+ edge-of-page (apply + thick) (* gap (sub1 count)) edge-of-page))
  (define loops? (for/or ([c (in-list chains)]) (not c)))
  (define least (for/fold ([m +inf.0]) ([k (in-list places)]) (min m (- (hash-ref across k) (/ (car (extent k)) 2)))))
  (define across-end (+ edge-of-page (if loops? 30 0) (for/fold ([m 0]) ([k (in-list places)]) (max m (+ (- (hash-ref across k) least) edge-of-page (/ (car (extent k)) 2))))))
  (define (at a b)         ; across, along -> (cons x y)
    (define its (if (memq direction '(up left)) (- along-end b) b))
    (if turned? (cons its a) (cons a its)))
  (define (middle key) (at (+ (- (hash-ref across key) least) edge-of-page) (vector-ref middles (rank key))))

  (define shown (for/hash ([n (in-list nodes)]) (define m (middle (node-id n))) (define s (hash-ref sizes (node-id n))) (values (node-id n) (placed n (car m) (cdr m) (car s) (cdr s)))))
  (define routes
    (for/list ([e (in-list edges)] [c (in-list chains)])
      (cond
        [(not c) (route e (loop-round (hash-ref shown (edge-from e))))]
        [else
         (define in-order (if (back? e) (reverse c) c))
         (define inner (map middle (filter pair? in-order)))
         (define-values (a b) (values (hash-ref shown (first in-order)) (hash-ref shown (last in-order))))
         ;; two that lead to each other would lie on each other
         (define both? (and (null? inner) (for/or ([o (in-list edges)]) (and (equal? (edge-from o) (edge-to e)) (equal? (edge-to o) (edge-from e))))))
         (define aside (if both? (if (back? e) 9 -9) 0))
         (define (moved p) (if turned? (cons (car p) (+ (cdr p) aside)) (cons (+ (car p) aside) (cdr p))))
         (define (its-middle p) (moved (cons (placed-x p) (placed-y p))))
         (define-values (toward-a toward-b) (values (if (null? inner) (its-middle b) (first inner)) (if (null? inner) (its-middle a) (last inner))))
         (route e (append (list (border a (its-middle a) toward-a)) inner (list (border b (its-middle b) toward-b))))])))
  (define-values (w h) (if turned? (values along-end across-end) (values across-end along-end)))
  (drawing w h (map (lambda (n) (hash-ref shown (node-id n))) nodes) routes))

(define (node-size shape w h)
  (case shape
    [(diamond) (cons (+ (* 1.5 w) 30) (+ (* 1.5 h) 26))]
    [(circle) (let ([d (+ (sqrt (+ (* w w) (* h h))) 16)]) (cons d d))]
    [(stadium) (cons (+ w 40) (+ h 18))]
    [else (cons (max 44 (+ w 28)) (+ h 18))]))

;; -> id -> row, and whether an edge goes back. Edges that close a circle, found by walking from each node in turn, are the ones that go back.
(define (ranks ids edges)
  (define out (for/fold ([out (hash)]) ([e (in-list (reverse edges))]) (hash-update out (edge-from e) (lambda (l) (cons e l)) '())))
  (define state (make-hash))     ; id -> 'open or 'done
  (define back (make-hasheq))
  (define order '())             ; every node before those it leads to
  (define (walk! id)
    (hash-set! state id 'open)
    (for ([e (in-list (hash-ref out id '()))])
      (case (hash-ref state (edge-to e) #f)
        [(open) (hash-set! back e #t)]
        [(done) (void)]
        [else (walk! (edge-to e))]))
    (hash-set! state id 'done)
    (set! order (cons id order)))
  (for ([id (in-list ids)] #:unless (hash-ref state id #f)) (walk! id))
  (define rank (make-hash))
  (for ([id (in-list order)])
    (define its (hash-ref rank id 0))
    (hash-set! rank id its)
    (for ([e (in-list (hash-ref out id '()))] #:unless (hash-ref back e #f)) (hash-update! rank (edge-to e) (lambda (r) (max r (add1 its))) 0)))
  ;; what goes back is above in the rows, but for a node that leads to itself
  (values (lambda (id) (hash-ref rank id)) (lambda (e) (hash-ref back e #f))))

;; Each row by the middle of what its nodes are linked with in the row before, down and up again a few times; the best that was seen.
(define (in-good-order rows above below)
  (define (places row) (for/hash ([k (in-list row)] [i (in-naturals)]) (values k i)))
  (define (by-neighbours row other links)
    (define where (places other))
    (define (weight k i) (let ([its (hash-ref links k '())]) (if (null? its) i (/ (for/sum ([n (in-list its)]) (hash-ref where n 0)) (length its)))))
    (map cdr (sort (for/list ([k (in-list row)] [i (in-naturals)]) (cons (weight k i) k)) < #:key car)))
  (define (sweep rows links) (for/fold ([out (list (first rows))] #:result (reverse out)) ([row (in-list (rest rows))]) (cons (by-neighbours row (first out) links) out)))
  (define (crossings rows)
    (for/sum ([upper (in-list rows)] [lower (in-list (rest rows))])
      (define where (places lower))
      (define ends (append* (for/list ([k (in-list upper)]) (sort (map (lambda (n) (hash-ref where n)) (hash-ref below k '())) <))))
      (let count ([l ends] [n 0]) (if (null? l) n (count (rest l) (+ n (for/sum ([b (in-list (rest l))]) (if (< b (first l)) 1 0))))))))
  (for/fold ([best rows] [least (crossings rows)] [now rows] #:result best) ([_ (in-range 6)] #:break (zero? least))
    (define next (reverse (sweep (reverse (sweep now above)) below)))
    (define its (crossings next))
    (if (< its least) (values next its next) (values best least next))))

;; key -> its place along its row. Each wants to be at the middle of what it is linked with; those in a row stay in order and apart: the middle between
;; pushing them all to the right and all to the left keeps both.
(define (settled rows above below width)
  (define (apart a b) (+ (/ (+ (width a) (width b)) 2) between-nodes))
  (define (pushed row wanted)
    (define right
      (for/fold ([out '()] [last #f] #:result (reverse out)) ([k (in-list row)] [w (in-list wanted)])
        (define x (if last (max w (+ (cdr last) (apart (car last) k))) w))
        (values (cons x out) (cons k x))))
    (define left
      (for/fold ([out '()] [last #f] #:result out) ([k (in-list (reverse row))] [w (in-list (reverse wanted))])
        (define x (if last (min w (- (cdr last) (apart (car last) k))) w))
        (values (cons x out) (cons k x))))
    (map (lambda (a b) (/ (+ a b) 2)) right left))
  (define start
    (for*/fold ([at (hash)]) ([row (in-list rows)]) (for/fold ([at at]) ([k (in-list row)] [x (in-list (pushed row (map (lambda (_) 0) row)))]) (hash-set at k x))))
  (define (step at rows links)
    (for/fold ([at at]) ([row (in-list rows)])
      (define wanted (for/list ([k (in-list row)]) (let ([its (hash-ref links k '())]) (if (null? its) (hash-ref at k) (/ (for/sum ([n (in-list its)]) (hash-ref at n)) (length its))))))
      (for/fold ([at at]) ([k (in-list row)] [x (in-list (pushed row wanted))]) (hash-set at k (exact->inexact x)))))
  (for/fold ([at start]) ([_ (in-range 6)]) (step (step at rows above) (reverse rows) below)))

;; Where the line from `from`, which is in the node, to `to` leaves it.
(define (border p from to)
  (define-values (dx dy) (values (- (car to) (car from)) (- (cdr to) (cdr from))))
  (define (inside? t)
    (define-values (x y) (values (abs (- (+ (car from) (* t dx)) (placed-x p))) (abs (- (+ (cdr from) (* t dy)) (placed-y p)))))
    (define-values (rx ry) (values (/ (placed-w p) 2) (/ (placed-h p) 2)))
    (case (node-shape (placed-node p))
      [(diamond) (<= (+ (/ x rx) (/ y ry)) 1)]
      [(circle) (<= (+ (* x x) (* y y)) (* rx rx))]
      [else (and (<= x rx) (<= y ry))]))
  (define t (for/fold ([in 0.0] [out 1.0] #:result in) ([_ (in-range 20)]) (define half (/ (+ in out) 2)) (if (inside? half) (values half out) (values in half))))
  (cons (+ (car from) (* t dx)) (+ (cdr from) (* t dy))))
;; A node that leads to itself: round its right side.
(define (loop-round p)
  (define-values (right y) (values (+ (placed-x p) (/ (placed-w p) 2)) (placed-y p)))
  (define in (if (memq (node-shape (placed-node p)) '(diamond circle)) (/ (placed-w p) 12) 0))
  (define high (/ (placed-h p) 5))
  (list (cons (- right in) (- y high)) (cons (+ right 22) (- y high)) (cons (+ right 22) (+ y high)) (cons (- right in) (+ y high))))

;; ---- in words ---------------------------------------------------------------------------------------

(define (flowchart-words f)
  (define (one-line s) (string-replace s "\n" " "))
  (define words (for/hash ([n (in-list (flowchart-nodes f))]) (values (node-id n) (one-line (node-words n)))))
  (define linked (append-map (lambda (e) (list (edge-from e) (edge-to e))) (flowchart-edges f)))
  (string-append
   "Diagram. "
   (string-join
    (append (for/list ([e (in-list (flowchart-edges f))])
              (string-append (hash-ref words (edge-from e)) (if (edge-arrow? e) " to " " with ") (hash-ref words (edge-to e)) (if (edge-words e) (format " (~a)" (one-line (edge-words e))) "")))
            (for/list ([n (in-list (flowchart-nodes f))] #:unless (member (node-id n) linked)) (hash-ref words (node-id n))))
    "; ")
   "."))
