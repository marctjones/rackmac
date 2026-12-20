#lang racket/base
;; The lens laws for the Docling save half's model (rackmac/docling/sync.rkt), on random
;; documents (docling-gen.rkt), through rackmac-lens: the source is the file's text, the view is
;; what the page shows (each block's label and runs), `get` reads the file, `put` applies one edit
;; of the view and writes the file.
;;
;;   get-put      saving what was read changes nothing (byte for byte)
;;   put-get      reading what an edit wrote gives the edited view
;;   locality     no other block changed, and the references are still a sound tree
;;
;; The edits are the ones the editor's snips can express: a run's text, a formatting flag or a
;; link, a run split in two, two runs merged, a run added, a run dropped.
(require rackunit racket/list racket/string
         "../rackmac-lens/main.rkt" "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt"
         "../rackmac/ext/docling/model/sync.rkt" "docling-gen.rkt")

(define (blocks-of d) (docling-blocks d #:furniture? #t #:invisible? #t))
(define (run-view r) (list (run-text r) (run-bold r) (run-italic r) (run-underline r) (run-strike r) (run-script r) (run-link r)))
(define (block-view b) (list (block-label b) (block-level b) (block-marker b) (block-depth b) (map run-view (block-runs b))))
(define (get s) (map block-view (filter (lambda (b) (eq? (block-kind b) 'text)) (blocks-of (string->jdoc s)))))

(define (view->run v #:ref [ref #f]) (apply run (append v (list ref))))   ; (text bold italic underline strike script link) + ref

;; edits: (list 'text bi ri string) (list 'flag bi ri key) (list 'split bi ri at) (list 'merge bi ri)
;;        (list 'add bi ri string) (list 'drop bi ri)
(define (make-edit rng view)
  (define bi (random (length view) rng))
  (define runs (list-ref (list-ref view bi) 4))
  (define ri (random (length runs) rng))
  (define t (car (list-ref runs ri)))
  (case (random 8 rng)
    [(0 1) (list 'text bi ri (random-words rng 4))]
    [(2) (list 'flag bi ri (list-ref '(bold italic underline strike) (random 4 rng)))]
    [(3) (list 'flag bi ri (list-ref '(super sub link) (random 3 rng)))]
    [(4) (list 'split bi ri (random (add1 (string-length t)) rng))]
    [(5) (if (> (length runs) 1) (list 'merge bi (min ri (- (length runs) 2))) (list 'text bi ri (random-words rng 2)))]
    [(6) (list 'add bi ri (random-words rng 2))]
    [else (if (> (length runs) 1) (list 'drop bi ri) (list 'text bi ri ""))]))

;; the edit on the view's runs (lists of run-view lists)
(define (edit-runs runs e)
  (define ri (caddr e))
  (define (nth k) (list-ref runs k))
  (define (replace k x) (append (take runs k) (list x) (drop runs (add1 k))))
  (define (toggle v key)
    (case key
      [(bold) (list-set v 1 (not (list-ref v 1)))] [(italic) (list-set v 2 (not (list-ref v 2)))]
      [(underline) (list-set v 3 (not (list-ref v 3)))] [(strike) (list-set v 4 (not (list-ref v 4)))]
      [(super) (list-set v 5 (if (eq? (list-ref v 5) 'super) 'baseline 'super))]
      [(sub) (list-set v 5 (if (eq? (list-ref v 5) 'sub) 'baseline 'sub))]
      [(link) (list-set v 6 (if (list-ref v 6) #f "https://example.com/new"))]))
  (case (car e)
    [(text) (replace ri (list-set (nth ri) 0 (cadddr e)))]
    [(flag) (replace ri (toggle (nth ri) (cadddr e)))]
    [(split) (let* ([r (nth ri)] [t (car r)] [at (cadddr e)])
               (append (take runs ri)
                       (list (list-set r 0 (substring t 0 at)) (toggle (list-set r 0 (substring t at)) 'bold))
                       (drop runs (add1 ri))))]
    [(merge) (let* ([a (nth ri)] [b (nth (add1 ri))])
               (append (take runs ri) (list (list-set a 0 (string-append (car a) " " (car b)))) (drop runs (+ ri 2))))]
    [(add) (append (take runs (add1 ri)) (list (list (cadddr e) #f #t #f #f 'baseline #f)) (drop runs (add1 ri)))]
    [(drop) (append (take runs ri) (drop runs (add1 ri)))]))

(define (expect view e)
  (define bi (cadr e))
  (for/list ([b (in-list view)] [i (in-naturals)])
    (if (= i bi) (list-set b 4 (edit-runs (list-ref b 4) e)) b)))

;; the same edit on the document's blocks, runs keeping their items where they had them
(define (put s e)
  (define d (string->jdoc s))
  (define texts (filter (lambda (b) (eq? (block-kind b) 'text)) (blocks-of d)))
  (define target (list-ref texts (cadr e)))
  (define old (block-runs target))
  (define new-views (edit-runs (map run-view old) e))
  ;; the runs that kept their item keep its reference; a split's second half, an added run: none
  (define refs
    (case (car e)
      [(split add) (append (take (map run-ref old) (add1 (caddr e))) (list #f) (drop (map run-ref old) (add1 (caddr e))))]
      [(merge) (append (take (map run-ref old) (add1 (caddr e))) (drop (map run-ref old) (+ 2 (caddr e))))]
      [(drop) (append (take (map run-ref old) (caddr e)) (drop (map run-ref old) (add1 (caddr e))))]
      [else (map run-ref old)]))
  (define edited (struct-copy block target [runs (for/list ([v new-views] [r refs]) (view->run v #:ref r))]))
  (define d2 (blocks->jdoc d (for/list ([b (blocks-of d)]) (if (equal? (block-ref b) (block-ref target)) edited b))))
  (define problems (tree-problems d2))
  (unless (null? problems) (error 'put "unsound tree: ~a" problems))
  (jdoc->string d2))

(define (untouched s s2 e)
  (define a (get s))
  (define b (get s2))
  (and (= (length a) (length b))
       (for/and ([x a] [y b] [i (in-naturals)]) (or (= i (cadr e)) (equal? x y)))))

(test-case "the sample documents satisfy the laws"
  (define failures
    (lens-law-failures #:seed 20261017 #:runs 150 #:steps 6
                       #:source random-docling-string #:edit make-edit
                       #:get get #:put put #:expect expect
                       #:identity (lambda (view) (list 'text 0 0 (car (car (list-ref (car view) 4)))))   ; sets the first run's text to what it is
                       #:untouched untouched))
  (for ([f failures]) (displayln (lens-failure->string f)))
  (check-equal? failures '()))

(test-case "reading and writing a random document with no edit changes nothing"
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed 7))
  (for ([_ 100])
    (define s (random-docling-string rng))
    (define d (string->jdoc s))
    (check-eq? (blocks->jdoc d (blocks-of d)) d)
    (check-equal? (jdoc->string d) s)
    (check-equal? (tree-problems d) '())))
