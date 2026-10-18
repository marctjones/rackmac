#lang racket/base
;; The lens laws for structural edits (rackmac/docling/structure.rkt with docling/sync.rkt): on random
;; documents (docling-gen.rkt), the view is the document as a forest, the blocks nested as the
;; tree nests them, with the lists as groups between; `get` reads a file, `put` applies one
;; structural command to the page's entries and writes the file, and `expect` does the same command
;; to the forest by its own, plainer rules.
;;
;;   put-get      reading what an edit wrote gives the forest the command was meant to make
;;   get-put      a command that changes nothing writes the file byte for byte
;;   soundness    every reference in the written file is a sound tree (tree-problems)
;;
;; The commands: Enter at a place in a paragraph (split), Backspace at the start of one (merge),
;; Move Up and Down, Paragraph Type, and typing. Each is applied to the document the previous one
;; wrote, so the shapes Enter and Backspace make (hosts, groups, taken children) are edited again.
(require rackunit racket/list racket/string
         "../rackmac-lens/main.rkt" "../rackmac/docling/json.rkt" "../rackmac/docling/model.rkt"
         "../rackmac/docling/sync.rkt" "../rackmac/docling/structure.rkt" "docling-gen.rkt")

(provide get put expect)
(define (blocks-of d) (docling-blocks d #:furniture? #t #:invisible? #t))
(define (run-view r) (list (run-text r) (run-bold r) (run-italic r) (run-underline r) (run-strike r) (run-script r) (run-link r)))

;; ---- the forest ------------------------------------------------------------------------------

;; node: (list 'block label level marker enumerated runs kids) or (list 'group label kids)
(define (blk label level marker enumerated runs kids) (list 'block label level marker enumerated runs kids))
(define (blk? n) (eq? (car n) 'block))
(define (blk-label n) (list-ref n 1)) (define (blk-level n) (list-ref n 2)) (define (blk-marker n) (list-ref n 3))
(define (blk-enum n) (list-ref n 4)) (define (blk-runs n) (list-ref n 5)) (define (blk-kids n) (list-ref n 6))
(define (grp-kids n) (list-ref n 2))
(define (with-kids n kids) (if (blk? n) (list-set n 6 kids) (list-set n 2 kids)))

(define (forest-of d)
  (define by-ref (for/hash ([b (blocks-of d)]) (values (block-ref b) b)))
  (define (ref-of x) (jref x "$ref"))
  (define (kids-of it) (map ref-of (jref it "children" '())))
  (define (node-of b kids)
    (blk (block-label b) (block-level b) (block-marker b) (block-enumerated b) (map run-view (block-runs b)) kids))
  (define (walk ref)
    (define it (docling-item d ref))
    (define b (hash-ref by-ref ref #f))
    (cond
      [(regexp-match? #rx"^#/groups/" ref)
       (cond [b (list (node-of b '()))]                                             ; an inline group that is a paragraph
             [(equal? (jref it "label" "") "inline") '()]                           ; the group of a host item
             [else (list (list 'group (jref it "label" "") (append-map walk (kids-of it))))])]
      [else
       (define kids (kids-of it))
       (define absorbed? (and (pair? kids) (regexp-match? #rx"^#/groups/" (car kids))
                              (equal? (jref (docling-item d (car kids)) "label" "") "inline")
                              (not (hash-ref by-ref (car kids) #f))))
       (list (node-of b (append-map walk (if absorbed? (cdr kids) kids))))]))
  (append-map walk (map ref-of (jref (jref (jdoc-value d) "body") "children"))))

;; the blocks in reading order with the depth the lists give them
(define (flat-of forest)
  (let loop ([ns forest] [depth 0])
    (append* (for/list ([n ns])
               (if (blk? n)
                   (cons (list (blk-label n) (blk-level n) (blk-marker n) (blk-enum n) depth (blk-runs n))
                         (loop (blk-kids n) depth))
                   (loop (grp-kids n) (if (member (cadr n) '("list" "ordered_list")) (add1 depth) depth)))))))

(define (flat-of-doc d)
  (for/list ([b (blocks-of d)])
    (list (block-label b) (block-level b) (block-marker b) (block-enumerated b) (block-depth b) (map run-view (block-runs b)))))

(define (get s)
  (define d (string->jdoc s))
  (list (forest-of d) (flat-of-doc d)))

(define (visible? n)
  (or (blk? n) (ormap visible? (grp-kids n))))

;; ---- the edits on the forest ---------------------------------------------------------------------

;; the path (indices down the forest) of the i-th block in reading order
(define (path-of forest i)
  (define count 0)
  (let/ec return
    (let walk ([ns forest] [path '()])
      (for ([n ns] [k (in-naturals)])
        (cond [(blk? n) (when (= count i) (return (reverse (cons k path))))
                        (set! count (add1 count))
                        (walk (blk-kids n) (cons k path))]
              [else (walk (grp-kids n) (cons k path))])))
    #f))

(define (node-at forest path)
  (let loop ([ns forest] [path path])
    (define n (list-ref ns (car path)))
    (if (null? (cdr path)) n (loop (if (blk? n) (blk-kids n) (grp-kids n)) (cdr path)))))

;; the forest with the node at `path` replaced by the nodes `f` returns
(define (update-at forest path f)
  (define k (car path))
  (cond
    [(null? (cdr path)) (append (take forest k) (f (list-ref forest k)) (drop forest (add1 k)))]
    [else
     (define n (list-ref forest k))
     (define kids (if (blk? n) (blk-kids n) (grp-kids n)))
     (append (take forest k) (list (with-kids n (update-at kids (cdr path) f))) (drop forest (add1 k)))]))

(define (split-runs runs k a)
  (define n (length runs))
  (cond
    [(null? runs) (values '() '())]
    [else
     (define r (list-ref runs k))
     (define len (string-length (car r)))
     (cond [(and (= a len) (< k (sub1 n))) (values (take runs (add1 k)) (drop runs (add1 k)))]
           [(and (= a 0) (> k 0)) (values (take runs k) (drop runs k))]
           [else (values (append (take runs k) (list (list-set r 0 (substring (car r) 0 a))))
                         (cons (list-set r 0 (substring (car r) a len)) (drop runs (add1 k))))])]))

(define text-labels '("text" "paragraph"))
(define (compatible? p n)
  (or (and (equal? (blk-label p) (blk-label n)) (equal? (blk-level p) (blk-level n)))
      (and (member (blk-label p) text-labels) (member (blk-label n) text-labels) #t)))

;; which interesting cases the random edits reached, so a change to the generator cannot quietly
;; leave the laws testing nothing
(define reached (make-hash))
(define (reach! what) (hash-update! reached what add1 0))

(define (expect view e)
  (define forest (car view))
  (define i (cadr e))
  (define f
    (case (car e)
      [(split)
       (define p (path-of forest i))
       (update-at forest p
                  (lambda (n)
                    (define-values (head tail) (split-runs (blk-runs n) (caddr e) (cadddr e)))
                    (reach! (if (pair? (blk-kids n)) 'split-with-children 'split))
                    (when (> (length (blk-runs n)) 1) (reach! 'split-runs))
                    (list (blk (blk-label n) (blk-level n) (blk-marker n) (blk-enum n) head '())
                          (blk (blk-label n) (blk-level n)
                               (and (blk-marker n) (suggest-marker (blk-marker n) (blk-enum n))) (blk-enum n)
                               tail (blk-kids n)))))]
      [(merge)
       (cond
         [(= i 0) forest]
         [else
          (define pp (path-of forest (sub1 i)))
          (define np (path-of forest i))
          (define P (node-at forest pp))
          (define N (node-at forest np))
          (cond
            [(not (compatible? P N)) forest]
            [else
             (reach! (if (pair? (blk-kids N)) 'merge-with-children 'merge))
             (define pr (blk-runs P))
             (define nr (blk-runs N))
             (define runs (cond [(null? pr) nr] [(null? nr) pr]
                                [else (append (drop-right pr 1)
                                              (list (list-set (last pr) 0 (string-append (car (last pr)) (car (car nr)))))
                                              (cdr nr))]))
             ;; remove N first (it comes after P, so P's path stands), then grow P
             (define without (update-at forest np (lambda (n) '())))
             (update-at without pp (lambda (p) (list (with-kids (list-set p 5 runs) (append (blk-kids p) (blk-kids N))))))])])]
      [(move)
       (define p (path-of forest i))
       (define dir (caddr e))
       (reach! (if (pair? (blk-kids (node-at forest p))) 'move-with-children 'move))
       (update-siblings forest (drop-right p 1)
                        (lambda (sibs) (move-unit sibs (last p) dir)))]
      [(relabel)
       (define p (path-of forest i))
       (define label (caddr e))
       (define level (cadddr e))
       (update-at forest p
                  (lambda (n)
                    (cond
                      [(and (equal? (blk-label n) label) (equal? (blk-level n) level)) (list n)]
                      [else
                       (reach! 'relabel)
                       (define list? (equal? label "list_item"))
                       (define was-list? (equal? (blk-label n) "list_item"))
                       (list (blk label (and (equal? label "section_header") (or level 1))
                                  (and list? (if was-list? (blk-marker n) ""))
                                  (and list? was-list? (blk-enum n))
                                  (blk-runs n) (blk-kids n)))])))]
      [(text)
       (update-at forest (path-of forest i)
                  (lambda (n) (list (list-set n 5 (let ([rs (blk-runs n)])
                                                    (if (null? rs) rs (list-set rs (caddr e) (list-set (list-ref rs (caddr e)) 0 (cadddr e)))))))))]))
  (list f (flat-of f)))

;; the list of siblings found at `path` ('() is the top level) replaced by what `f` makes of it
(define (update-siblings forest path f)
  (cond
    [(null? path) (f forest)]
    [else (update-at forest path (lambda (n) (list (with-kids n (f (if (blk? n) (blk-kids n) (grp-kids n)))))))]))

;; Units: each visible sibling with the invisible ones in front of it; the invisible ones after the last
;; visible sibling trail. Move swaps the unit of the sibling at index k with its neighbour's.
(define (units sibs)
  (let loop ([ns sibs] [hidden '()] [us '()])
    (cond [(null? ns) (values (reverse hidden) (reverse us))]
          [(visible? (car ns)) (loop (cdr ns) '() (cons (append (reverse hidden) (list (car ns))) us))]
          [else (loop (cdr ns) (cons (car ns) hidden) us)])))

(define (move-unit sibs k dir)
  (define-values (trail us) (units sibs))
  (define target (list-ref sibs k))
  (define u (for/first ([u us] [j (in-naturals)] #:when (eq? (last u) target)) j))
  (define v (+ u dir))
  (if (or (< v 0) (>= v (length us)))
      sibs
      (append (append* (list-set (list-set us u (list-ref us v)) v (list-ref us u))) trail)))

;; ---- the edits on the file --------------------------------------------------------------------------

(define (put s e)
  (define d (string->jdoc s))
  (define bs (blocks-of d))
  (define es (map (lambda (b) (entry b #f)) bs))
  (define i (cadr e))
  (define es2
    (case (car e)
      [(split) (split-entry d es i (caddr e) (cadddr e))]
      [(merge) (if (mergeable? es i) (let-values ([(x _) (merge-entry es i)]) x) es)]
      [(move) (let-values ([(x _) (move-entry d es i (caddr e))]) x)]
      [(relabel) (relabel-entry es i (caddr e) (cadddr e))]
      [(text) (let* ([b (entry-block (list-ref es i))] [rs (block-runs b)])
                (if (null? rs)
                    es
                    (list-set es i (entry (struct-copy block b [runs (list-set rs (caddr e) (struct-copy run (list-ref rs (caddr e)) [text (cadddr e)]))])
                                          #f))))]))
  (define d2 (blocks->jdoc d (entries-blocks es2) #:shown (map block-ref bs) #:places (entries-places es2)))
  (define problems (tree-problems d2))
  (unless (null? problems) (error 'put "unsound tree after ~a: ~a" (car e) problems))
  (jdoc->string d2))

;; ---- the random edits ---------------------------------------------------------------------------------

(define labels '("text" "section_header" "list_item" "title" "code" "caption" "footnote"))

(define (make-edit rng view)
  (define flat (cadr view))
  (define n (length flat))
  (cond
    [(zero? n) #f]
    [else
     (define i (random n rng))
     (define runs (list-ref (list-ref flat i) 5))
     (case (random 10 rng)
       [(0 1 2) (if (null? runs)
                    (list 'split i 0 0)
                    (let* ([k (random (length runs) rng)] [len (string-length (car (list-ref runs k)))])
                      (list 'split i k (random (add1 len) rng))))]
       [(3 4) (list 'merge i)]
       [(5 6) (list 'move i (if (zero? (random 2 rng)) -1 1))]
       [(7 8) (let ([l (list-ref labels (random (length labels) rng))])
                (list 'relabel i l (and (equal? l "section_header") (add1 (random 3 rng)))))]
       [else (if (null? runs) (list 'split i 0 0) (list 'text i (random (length runs) rng) (random-words rng 3)))])]))

(test-case "structural edits satisfy the laws"
  (define failures
    (lens-law-failures #:seed 20261018 #:runs 600 #:steps 10
                       #:source random-docling-string #:edit make-edit
                       #:get get #:put put #:expect expect
                       #:identity (lambda (view) (list 'relabel 0 (car (car (cadr view))) (cadr (car (cadr view)))))))
  ;; compact: the sources are whole documents
  (for ([f failures])
    (printf "~a at run ~a, step ~a, edit ~s\n" (lens-failure-law f) (lens-failure-run f) (lens-failure-step f) (lens-failure-edit f))
    (when (getenv "RACKMAC_LAW_DUMP")
      (call-with-output-file (getenv "RACKMAC_LAW_DUMP") #:exists 'truncate
        (lambda (o) (write (list (lens-failure-source f) (lens-failure-edit f)) o)))))
  (check-equal? (length failures) 0)
  (for ([what '(split split-with-children split-runs merge merge-with-children move move-with-children relabel)])
    (check-true (>= (hash-ref reached what 0) 5) (format "the random edits reached ~a: ~a" what reached))))
