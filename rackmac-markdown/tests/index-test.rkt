#lang racket/base
;; The index API (design §6.2, mdlib-index-api #328): `index-document` pinned on the extension
;; corpus's note, then checked against what `style-runs` and `markup-tokens` find on their own
;; (every tag, date, wiki link and link is some run's node; every task item has its one
;; task-marker token; every heading has a heading layout) over the spec examples, the extension
;; corpus, the fixtures and generated documents, all with all-extensions.
(require json racket/file racket/list racket/runtime-path rackunit
         "../main.rkt" "../index.rkt" "ext-corpus.rkt" "doc-gen.rkt")

(define-runtime-path spec-path "spec/spec-0.31.2.json")
(define-runtime-path fixtures "fixtures")

(test-case "the extension note, by hand"
  (define d (parse-document ext-note #:extensions all-extensions))
  (define i (index-document d))
  (define (at x) (substring ext-note (inline-start x) (inline-end x)))
  (check-equal? (document-index-front-matter i)
                '(("title" . "Matter review") ("tags" "client" "draft") ("attendees" "Ana" "Bo")))
  (check-equal? (document-front-matter d) (document-index-front-matter i))
  (check-equal? (for/list ([h (document-index-headings i)]) (list (heading-level h) (heading-keyword h)))
                '((1 "TODO") (2 #f) (3 "DONE"))
                "WAITING is no state: the note has no workflow, so the built-in words hold (#762)")
  (check-equal? (for/list ([l (document-index-links i)])
                  (if (wiki-link? l)
                      (list 'wiki (wiki-link-target l) (wiki-link-heading l) (wiki-link-alias l))
                      (list (link-kind l) (link-dest l))))
                '((wiki "Opposing Counsel" #f "counsel") (wiki "Matter 12" "Timeline" #f) (wiki "Notes" #f #f)
                  (literal "http://www.example.com/cases?id=7") (literal "https://example.org/a_(b)")
                  (literal "mailto:ana@example.com") (wiki "Link" #f #f) (wiki "x" #f #f)
                  (autolink "https://example.com/#frag") (inline "http://x.y/#c")))
  (check-equal? (map tag-name (document-index-tags i)) '("urgent" "client/acme" "follow-up" "billing" "tag"))
  (check-equal? (map at (document-index-tags i)) '("#urgent" "#client/acme" "#follow-up" "#billing" "#tag"))
  (check-equal? (for/list ([x (document-index-dates i)]) (list (date-ref-date x) (date-ref-keyword x)))
                '(("2026-09-30" "due") ("2026-10-01" #f) ("2019-04-06" #f) ("2026-10-15" "due") ("2026-09-30" #f)))
  (check-equal? (map at (document-index-dates i))
                '("due 2026-09-30" "2026-10-01" "2019-04-06" "due 2026-10-15" "2026-09-30"))
  (check-equal? (for/list ([t (document-index-tasks i)])
                  (list (list-item-task t) (substring ext-note (block-start t) (+ (block-start t) 6))))
                '((open "- [ ] ") (done "- [x] ") (cancelled "- [-] ") (open "- [ ] ") (open "1. [ ]")))
  (check-equal? (document-tags d) (document-index-tags i))
  (check-equal? (document-links d) (document-index-links i))
  (check-equal? (document-dates d) (document-index-dates i))
  (check-equal? (document-tasks d) (document-index-tasks i))
  (check-equal? (document-headings d) (document-index-headings i)))

(test-case "front matter: none, and beyond the reader"
  (check-false (document-front-matter (parse-document "# x\n" #:extensions all-extensions)))
  (check-false (document-front-matter (parse-document "---\na: 1\n---\n" #:extensions no-extensions)))
  (check-equal? (document-front-matter (parse-document "---\nnot yaml at all {\n---\n" #:extensions all-extensions)) '())
  (check-equal? (document-front-matter (parse-document "---\na: 1\n---\nbody" #:extensions all-extensions))
                '(("a" . "1"))))

;; --- the property ----------------------------------------------------------------------------

(define (by-start xs) (sort xs < #:key (lambda (x) (if (inline? x) (inline-start x) (block-start x)))))
(define (in-order? xs)
  (define ks (map (lambda (x) (if (inline? x) (inline-start x) (block-start x))) xs))
  (equal? ks (sort ks <)))

(define (check-index name md)
  (define d (parse-document md #:extensions all-extensions))
  (define i (index-document d))
  (define nodes (remove-duplicates (filter values (map run-node (style-runs d)))))
  (define (of pred) (by-start (filter pred nodes)))
  (with-check-info (['document name])
    (check-equal? (document-index-tags i) (of tag?))
    (check-equal? (document-index-dates i) (of date-ref?))
    (check-equal? (document-index-links i) (of (lambda (x) (or (link? x) (wiki-link? x)))))
    (check-equal? (for/list ([t (document-index-tasks i)])
                    (for/first ([k (in-list (block-tokens t))] #:when (eq? (token-role k) 'task-marker)) (token-start k)))
                  (for/list ([k (in-list (markup-tokens d))] #:when (eq? (token-role k) 'task-marker)) (token-start k)))
    (check-equal? (length (document-index-headings i))
                  (count (lambda (l) (memq (layout-kind l) '(heading-1 heading-2 heading-3 heading-4 heading-5 heading-6)))
                         (block-layouts d)))
    (for ([xs (in-list (list (document-index-headings i) (document-index-links i) (document-index-tags i)
                             (document-index-tasks i) (document-index-dates i)))])
      (check-true (in-order? xs)))))

(test-case "index-document finds what style-runs and markup-tokens find"
  (for ([e (in-list (call-with-input-file spec-path read-json))])
    (check-index (format "example ~a" (hash-ref e 'example)) (hash-ref e 'markdown)))
  (for ([c (in-list ext-corpus)] [k (in-naturals)]) (check-index (format "corpus ~a" k) c))
  (for ([f (in-list (directory-list fixtures #:build? #t))] #:when (regexp-match? #rx"[.]md$" (path->string f)))
    (check-index (path->string f) (file->string f)))
  (for ([seed (in-range 1 301)]) (check-index (format "seed ~a" seed) (generate-document seed))))
