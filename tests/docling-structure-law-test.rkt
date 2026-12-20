#lang racket/base
;; The lens laws for structural edits (rackmac/docling/structure.rkt with docling/sync.rkt): on random
;; documents (docling-gen.rkt), the view is the document as a forest (docling-structure-model.rkt),
;; `get` reads a file, `put` applies one structural command to the page's entries and writes the
;; file, and `expect` does the same command to the forest by its own, plainer rules.
;;
;;   put-get      reading what an edit wrote gives the forest the command was meant to make
;;   get-put      a command that changes nothing writes the file byte for byte
;;   soundness    every reference in the written file is a sound tree (tree-problems)
;;
;; The commands: Enter at a place in a paragraph (split), Backspace at the start of one (merge),
;; Move Up and Down, Paragraph Type, and typing. Each is applied to the document the previous one
;; wrote, so the shapes Enter and Backspace make (hosts, groups, taken children) are edited again.
(require rackunit racket/list racket/string
         "../rackmac-lens/main.rkt" "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt"
         "../rackmac/ext/docling/model/sync.rkt" "../rackmac/ext/docling/model/structure.rkt" "docling-gen.rkt"
         "docling-structure-model.rkt")

;; ---- the edits on the file --------------------------------------------------------------------------

(provide put)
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
     (define float? (member (car (list-ref flat i)) '("table" "picture")))
     (define runs (list-ref (list-ref flat i) 5))
     (case (if float? 5 (random 10 rng))            ; only Move applies to a table or picture, as in the editor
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

;; Longer sequences on other seeds found two bugs the first seed did not (a new item put between hidden
;; siblings and the one they precede; a host that lost track of its own group): kept as a regression.
(test-case "longer sequences of structural edits on other seeds satisfy the laws"
  (for ([seed '(77 4096)])
    (define failures
      (lens-law-failures #:seed seed #:runs 700 #:steps 14
                         #:source random-docling-string #:edit make-edit
                         #:get get #:put put #:expect expect))
    (for ([f failures])
      (printf "~a at seed ~a, run ~a, step ~a, edit ~s: ~a\n" (lens-failure-law f) seed (lens-failure-run f) (lens-failure-step f) (lens-failure-edit f) (lens-failure-detail f)))
    (check-equal? (length failures) 0)))

;; ---- two cases the corpus found (tests/docling-corpus-test.rkt) --------------------------------------

(define (doc-of texts groups)
  (string->jdoc
   (string-append
    "{\"schema_name\": \"DoclingDocument\", \"version\": \"1.10.0\", \"name\": \"t\", "
    "\"furniture\": {\"self_ref\": \"#/furniture\", \"children\": [], \"content_layer\": \"furniture\", \"name\": \"_root_\", \"label\": \"unspecified\"}, "
    "\"body\": {\"self_ref\": \"#/body\", \"children\": [{\"$ref\": \"#/groups/0\"}], \"content_layer\": \"body\", \"name\": \"_root_\", \"label\": \"unspecified\"}, "
    "\"groups\": [" groups "], \"texts\": [" texts "], \"pictures\": [], \"tables\": [], \"key_value_items\": [], \"form_items\": [], \"pages\": {}}")))
(define (txt n label parent text [kids ""] [extra ""])
  (format "{\"self_ref\": \"#/texts/~a\", \"parent\": {\"$ref\": \"~a\"}, \"children\": [~a], \"content_layer\": \"body\", \"label\": \"~a\", \"prov\": [], \"orig\": \"~a\", \"text\": \"~a\"~a}"
          n parent kids label text text extra))
(define (grp n parent label kids)
  (format "{\"self_ref\": \"#/groups/~a\", \"parent\": {\"$ref\": \"~a\"}, \"children\": [~a], \"content_layer\": \"body\", \"name\": \"g\", \"label\": \"~a\"}" n parent kids label))
(define (ref r) (format "{\"$ref\": \"~a\"}" r))
(define (write-entries d es shown) (blocks->jdoc d (entries-blocks es) #:shown shown #:places (entries-places es)))

(test-case "a paragraph that was an inline group of runs with their own label keeps the group's label when it becomes one item"
  (define d (doc-of (string-join (list (txt 0 "footnote" "#/groups/0" "Footnote: ") (txt 1 "footnote" "#/groups/0" "www.oasis.org") (txt 2 "footnote" "#/groups/0" "."))  ", ")
                    (grp 0 "#/body" "inline" (string-join (map ref '("#/texts/0" "#/texts/1" "#/texts/2")) ", "))))
  (define bs (blocks-of d))
  (check-equal? (map block-label bs) '("text"))
  (define es (map (lambda (b) (entry b #f)) bs))
  (define d2 (write-entries d (split-entry d es 0 0 10) (map block-ref bs)))
  (check-equal? (tree-problems d2) '())
  (check-equal? (map block-label (blocks-of d2)) '("text" "text"))
  (check-equal? (map (lambda (b) (map run-text (block-runs b))) (blocks-of d2)) '(("Footnote: ") ("www.oasis.org" "."))))

(test-case "a deleted item whose emptied list is promoted into its parent does not trip the ordering"
  (define extra ", \"enumerated\": false, \"marker\": \"\"")
  (define d (doc-of (string-join (list (txt 0 "list_item" "#/groups/0" "a" "" extra)
                                       (txt 1 "list_item" "#/groups/0" "b" (ref "#/groups/1") extra))
                                 ", ")
                    (string-join (list (grp 0 "#/body" "list" (string-join (map ref '("#/texts/0" "#/texts/1")) ", "))
                                       (grp 1 "#/texts/1" "list" ""))
                                 ", ")))
  (define bs (blocks-of d))
  (check-equal? (map (lambda (b) (map run-text (block-runs b))) bs) '(("a") ("b")))
  ;; b is gone and nobody took its children: its empty list moves up to the list b was in
  (define d2 (blocks->jdoc d (list (car bs)) #:shown (map block-ref bs)))
  (check-equal? (tree-problems d2) '())
  (check-equal? (map (lambda (b) (map run-text (block-runs b))) (blocks-of d2)) '(("a"))))
