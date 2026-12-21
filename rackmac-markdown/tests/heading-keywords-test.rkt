#lang racket/base
;; Which words are heading states is part of the note (#762, docs/OUTLINE-FORMAT.md): the keywords of
;; its front matter `workflow:`, else the built-in TODO DOING DONE CANCELLED. No setting and no
;; other thread changes them. A parser object reads them again on each parse, so editing the
;; `workflow:` line re-reads every heading, and editing elsewhere keeps the incremental path.
(require rackunit racket/string "../main.rkt" (only-in "../blocks.rkt" source-heading-keywords))

(define (keywords-of doc) (map heading-keyword (filter heading? (document-children doc))))
(define (parse s) (parse-document s #:extensions all-extensions))

(define plain "# TODO a\n\n# WAITING b\n\n# CANCELLED c\n")
(define custom (string-append "---\nworkflow: TODO WAITING | DOING | DONE | CANCELLED\n---\n" plain))

(test-case "without a workflow, the built-in words; with one, its words"
  (check-false (heading-keywords) "the default is each note's own")
  (check-equal? (keywords-of (parse plain)) '("TODO" #f "CANCELLED"))
  (check-equal? (keywords-of (parse custom)) '("TODO" "WAITING" "CANCELLED"))
  (check-equal? (keywords-of (parse (string-append "---\nworkflow: nonsense\n---\n" plain)))
                '("TODO" #f "CANCELLED") "a workflow that does not read is the built-in one")
  (check-false (ormap values (keywords-of (parse-document custom #:extensions gfm-extensions)))
               "keywords are an extension"))

(test-case "a list given for one extent still wins"
  (parameterize ([heading-keywords '("WAITING")])
    (check-equal? (keywords-of (parse plain)) '(#f "WAITING" #f))))

(test-case "source-heading-keywords reads the front matter only"
  (check-equal? (source-heading-keywords plain) '("TODO" "DOING" "DONE" "CANCELLED"))
  (check-equal? (source-heading-keywords custom) '("TODO" "WAITING" "DOING" "DONE" "CANCELLED"))
  (check-equal? (source-heading-keywords "---\nworkflow: A | | B |\n...\nbody") '("A" "B"))
  (check-equal? (source-heading-keywords "---\nworkflow: A | | B |\n") '("TODO" "DOING" "DONE" "CANCELLED")
                "an unclosed fence is no front matter"))

(test-case "a parser re-reads the keywords when the workflow line changes, and only then"
  (define p (make-parser #:extensions all-extensions))
  (check-equal? (keywords-of (parser-parse! p plain)) '("TODO" #f "CANCELLED"))
  ;; add the front matter: an edit at the start
  (define fm "---\nworkflow: TODO WAITING | DOING | DONE | CANCELLED\n---\n")
  (define-values (d1 r1) (parser-reparse! p custom (edit 0 0 fm)))
  (check-equal? (keywords-of d1) '("TODO" "WAITING" "CANCELLED"))
  (check-equal? d1 (parse custom) "the same document as a whole parse")
  ;; drop WAITING from the workflow
  (define start (+ 4 (string-length "workflow: TODO ")))
  (define text2 (string-replace custom "TODO WAITING |" "TODO |"))
  (define-values (d2 r2) (parser-reparse! p text2 (edit start (+ start 8) "")))
  (check-equal? (keywords-of d2) '("TODO" #f "CANCELLED"))
  (check-equal? d2 (parse text2))
  ;; an edit in the body: same keywords
  (define text3 (string-append text2 "\n# DOING d\n"))
  (define-values (d3 r3) (parser-reparse! p text3 (edit (string-length text2) (string-length text2) "\n# DOING d\n")))
  (check-equal? (keywords-of d3) '("TODO" #f "CANCELLED" "DOING"))
  (check-equal? d3 (parse text3)))
