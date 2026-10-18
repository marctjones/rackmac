#lang racket/base
;; The spec runner (design §5): iterates the vendored spec-0.31.2.json, parses with
;; no-extensions, renders with #:unsafe? #t (as cmark's own spec tests run `cmark --unsafe`), and
;; compares exactly, printing per-section counts. All 652 examples must match exactly
;; (mdlib-conformance, #325): there is no known-failures list, so any spec regression fails CI.
;; The block-structure comparator below is a diagnostic kept from mdlib-blocks: when an example
;; regresses, the printed counts show whether the block tree or only the inline output changed.
(require json racket/list racket/string racket/runtime-path rackunit "../main.rkt")

(define-runtime-path spec-path "spec/spec-0.31.2.json")
(define examples (call-with-input-file spec-path read-json))

(define (example-ref e k) (hash-ref e k))

(define (run-example markdown)
  (with-handlers ([exn:fail? (lambda (e) (format "<<<PARSE-ERROR: ~a>>>" (exn-message e)))])
    (document->html (parse-document markdown) #:unsafe? #t)))

;; Sections mdlib-blocks is scored on (design §6.3's acceptance row).
(define block-structure-sections
  '("Tabs" "Thematic breaks" "ATX headings" "Setext headings" "Indented code blocks"
    "Fenced code blocks" "HTML blocks" "Paragraphs" "Blank lines" "Block quotes"
    "List items" "Lists"))

;; Sections mdlib-inlines is scored on (design §6.3; issue #318).
(define inline-sections
  '("Backslash escapes" "Entity and numeric character references" "Code spans"
    "Emphasis and strong emphasis" "Links" "Images" "Autolinks" "Raw HTML"
    "Hard line breaks" "Soft line breaks" "Textual content"))

;; A block-structure comparator, kept from mdlib-blocks so block results stay comparable across
;; phases: both HTML strings reduced to the ordered block-level tag events (p, h1-6, hr, pre,
;; blockquote, ul, ol, li with attributes) plus exact <pre><code> contents.
(define block-tag-rx
  #px"<(/?)(p|h[1-6]|hr|pre|blockquote|ul|ol|li)((?:\\s[^>]*)?)\\s*/?>")

(define (tag-skeleton html)
  (for/list ([m (in-list (regexp-match* block-tag-rx html #:match-select values))])
    (list (equal? (cadr m) "/") (caddr m) (regexp-replace* #px"\\s+" (cadddr m) " "))))

(define code-content-rx #px"<pre><code[^>]*>((?:.|\n)*?)</code></pre>")
(define (code-contents html) (map cadr (regexp-match* code-content-rx html #:match-select values)))

(define (block-structure-match? actual expected)
  (and (equal? (tag-skeleton actual) (tag-skeleton expected))
       (equal? (code-contents actual) (code-contents expected))))

;; (list number exact? markdown expected actual struct?) per example, by section.
(define results-by-section
  (for/fold ([h (hash)]) ([e (in-list examples)])
    (define md (example-ref e 'markdown))
    (define expected (example-ref e 'html))
    (define actual (run-example md))
    (hash-update h (example-ref e 'section)
                 (lambda (rs) (append rs (list (list (example-ref e 'example) (equal? actual expected)
                                                     md expected actual
                                                     (block-structure-match? actual expected)))))
                 '())))
(define (section-results section) (hash-ref results-by-section section))
(define all-results (append-map section-results (hash-keys results-by-section)))

(define all-sections (remove-duplicates (map (lambda (e) (example-ref e 'section)) examples)))

(printf "\n== rackmac-markdown spec conformance (CommonMark 0.31.2, no-extensions) ==\n")
(printf "exact = byte-for-byte cmark match; struct = block-tag skeleton + <pre><code> contents\n\n")
(define total-exact 0) (define total-struct 0) (define total-count 0)
(for ([section (in-list all-sections)])
  (define results (section-results section))
  (define exact (count second results))
  (define struct-ok (count sixth results))
  (define n (length results))
  (set! total-exact (+ total-exact exact)) (set! total-struct (+ total-struct struct-ok))
  (set! total-count (+ total-count n))
  (printf "~a~a: exact ~a/~a (~a%)  struct ~a/~a (~a%)\n"
          section
          (cond [(member section block-structure-sections) " [mdlib-blocks]"]
                [(member section inline-sections) " [mdlib-inlines]"]
                [else ""])
          exact n (if (> n 0) (round (* 100 (/ exact n))) 0)
          struct-ok n (if (> n 0) (round (* 100 (/ struct-ok n))) 0)))
(printf "\nTOTAL: exact ~a/~a (~a%)  struct ~a/~a (~a%)\n\n"
        total-exact total-count (round (* 100 (/ total-exact total-count)))
        total-struct total-count (round (* 100 (/ total-struct total-count))))

;; --- CI assertions -------------------------------------------------------------------------

(test-case "all 652 CommonMark 0.31.2 examples match exactly"
  (check-equal? (length all-results) 652)
  (define failures (filter (lambda (r) (not (second r))) (sort all-results < #:key first)))
  (unless (null? failures)
    (fail-check
     (string-join
      (for/list ([r (in-list failures)])
        (format "example ~a regressed~a\nmarkdown: ~s\nexpected: ~s\nactual:   ~s"
                (first r) (if (sixth r) " (inline output only)" " (block structure)")
                (third r) (fourth r) (fifth r)))
      "\n\n"))))
