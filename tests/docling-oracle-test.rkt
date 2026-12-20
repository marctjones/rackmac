#lang racket/base
;; Files the Docling mode saves are accepted by docling-core (tests/docling-oracle.rkt), when it
;; is installed: the fixtures unchanged, then after text edits, formatting that splits an item
;; into an inline group (plain text, heading, list item), and unformatting that merges it back,
;; and random documents (docling-gen.rkt) before and after formatting, and after the structural
;; commands (Enter, Backspace, Move Up and Down, Paragraph Type). A random document that
;; docling-core already rejects unedited is the generator's fault and is skipped.
(require rackunit racket/file racket/list racket/runtime-path
         "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt" "../rackmac/ext/docling/model/sync.rkt"
         "../rackmac/ext/docling/model/format.rkt" "../rackmac/ext/docling/model/structure.rkt" "docling-gen.rkt" "docling-oracle.rkt")

(define-runtime-path fixtures "data/docling")
(define (blocks-of d) (docling-blocks d #:furniture? #t #:invisible? #t))
(define (replace-block d b runs)
  (blocks->jdoc d (for/list ([x (blocks-of d)]) (if (equal? (block-ref x) (block-ref b)) (struct-copy block b [runs runs]) x))))
(define (format-first-word d pick kind)
  (define b (findf pick (blocks-of d)))
  (and b (replace-block d b (toggle-format (block-runs b) 0 1 kind))))
(define (edit-text d)
  (define b (findf (lambda (x) (and (eq? (block-kind x) 'text) (pair? (block-runs x)))) (blocks-of d)))
  (replace-block d b (cons (struct-copy run (car (block-runs b)) [text (string-append (run-text (car (block-runs b))) " edited")])
                           (cdr (block-runs b)))))

(unless (docling-core-available?)
  (displayln "docling-oracle-test: docling-core is not installed; the oracle checks are skipped."))

(test-case "the fixtures, unchanged and edited, are valid Docling documents"
  (define names (for/list ([p (directory-list fixtures #:build? #t)] #:when (regexp-match? #rx"[.]json$" (path->string p))) p))
  (define docs (for/list ([p names]) (string->jdoc (file->string p))))
  (define (text-item? x) (and (eq? (block-kind x) 'text) (equal? (block-label x) "text")))
  (define variants
    (append (map jdoc->string docs)
            (for/list ([d docs]) (jdoc->string (edit-text d)))
            (for*/list ([d docs] [pick (list text-item?
                                             (lambda (x) (equal? (block-label x) "section_header"))
                                             (lambda (x) (equal? (block-label x) "list_item")))]
                        [d2 (in-value (format-first-word d pick 'bold))]
                        #:when d2)
              (check-equal? (tree-problems d2) '())
              (jdoc->string d2))))
  (check-equal? (validate-with-docling-core variants) '()))

(test-case "formatted and unformatted again, a document is valid and as it was"
  (for ([name '("docx_comments.docx.json" "unit_test_formatting.docx.json" "text_document_01.odt.json")])
    (define d (string->jdoc (file->string (build-path fixtures name))))
    (define b (findf (lambda (x) (and (eq? (block-kind x) 'text) (equal? (block-label x) "text") (= 1 (length (block-runs x)))
                                      (regexp-match? #rx" " (run-text (car (block-runs x))))))
                     (blocks-of d)))
    (when b
      (define there (toggle-format (block-runs b) 0 1 'italic))
      (define d2 (replace-block d b there))
      (define d3 (blocks->jdoc d2 (for/list ([x (blocks-of d2)])
                                    (if (member (run-ref (car there)) (map run-ref (block-runs x)))
                                        (struct-copy block x [runs (toggle-format (block-runs x) 0 1 'italic)])
                                        x))))
      (check-equal? (tree-problems d3) '())
      (check-equal? (validate-with-docling-core (list (jdoc->string d2) (jdoc->string d3))) '())
      (check-equal? (map run-text (block-runs (findf (lambda (x) (member (run-ref (car there)) (map run-ref (block-runs x)))) (blocks-of d3))))
                    (list (run-text (car (block-runs b))))))))

(test-case "random documents stay valid after formatting"
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed 31337))
  (define cases
    (for/list ([_ 40])
      (define s (random-docling-string rng))
      (define d (string->jdoc s))
      (define blocks (filter (lambda (x) (eq? (block-kind x) 'text)) (blocks-of d)))
      (define b (list-ref blocks (random (length blocks) rng)))
      (define text (paragraph-text (block-runs b)))
      (define a (random (add1 (string-length text)) rng))
      (define d2 (replace-block d b (toggle-format (block-runs b) a (min (string-length text) (+ a 9))
                                                   (list-ref '(bold italic underline strike super sub) (random 6 rng)))))
      (check-equal? (tree-problems d2) '())
      (cons s (jdoc->string d2))))
  ;; a random document that docling-core rejects unedited is the generator's fault: skipped
  (define bad (map car (validate-with-docling-core (map car cases))))
  (define edited (for/list ([c cases] [i (in-naturals)] #:unless (memv i bad)) (cdr c)))
  (check-equal? (validate-with-docling-core edited) '()))

;; One structural command on the fixtures and on random documents, then every result checked.
(define (structural-variants d rng)
  (define bs (blocks-of d))
  (define es (map (lambda (b) (entry b #f)) bs))
  (define text-indexes (for/list ([b bs] [i (in-naturals)] #:when (and (eq? (block-kind b) 'text) (pair? (block-runs b)))) i))
  (define (write es2) (jdoc->string (blocks->jdoc d (entries-blocks es2) #:shown (map block-ref bs) #:places (entries-places es2))))
  (if (null? text-indexes)
      '()
      (let ([i (list-ref text-indexes (random (length text-indexes) rng))])
        (filter values
                (list (write (split-entry d es i 0 (quotient (string-length (run-text (car (block-runs (list-ref bs i))))) 2)))
                      (and (mergeable? es i) (let-values ([(x _) (merge-entry es i)]) (write x)))
                      (let-values ([(x _) (move-entry d es i 1)]) (write x))
                      (let-values ([(x _) (move-entry d es i -1)]) (write x))
                      (write (relabel-entry es i "section_header" 2))
                      (write (relabel-entry es i "list_item" #f))
                      (write (relabel-entry es i "code" #f))
                      (write (relabel-entry es i "text" #f)))))))

(test-case "structural edits leave valid Docling documents"
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed 4242))
  (define names (for/list ([p (directory-list fixtures #:build? #t)] #:when (regexp-match? #rx"[.]json$" (path->string p))) p))
  (define sources (append (for/list ([p names]) (file->string p))
                          (for/list ([_ 30]) (random-docling-string rng))))
  (define cases
    (for*/list ([s sources] [d (in-value (string->jdoc s))] [v (structural-variants d rng)])
      (check-equal? (tree-problems (string->jdoc v)) '())
      (cons s v)))
  (define bad (map car (validate-with-docling-core (map car cases))))
  (check-equal? (validate-with-docling-core (for/list ([c cases] [i (in-naturals)] #:unless (memv i bad)) (cdr c))) '()))
