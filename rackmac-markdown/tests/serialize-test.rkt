#lang racket/base
;; The round-trip property (design §5, mdlib-serialize #327): for every CommonMark spec example,
;; every GFM extension example, the extension corpus, the fixtures and the oracle's 1,000
;; generated documents (tests/doc-gen.rkt), parsing the output of
;; `document->markdown` gives the same document modulo positions (tests/skeleton.rkt), and the
;; output is a fixed point (serializing it again changes nothing).
(require json racket/list racket/runtime-path racket/file rackunit
         "../main.rkt" "skeleton.rkt" "ext-corpus.rkt" "doc-gen.rkt")

(define-runtime-path spec-path "spec/spec-0.31.2.json")
(define-runtime-path gfm-path "spec/gfm-0.29-extensions.json")
(define-runtime-path fixtures "fixtures")

;; (values ok? output) for one document
(define (round-trip md exts)
  (define d1 (parse-document md #:extensions exts))
  (define out (document->markdown d1))
  (define d2 (parse-document out #:extensions exts))
  (values (and (equal? (document-skeleton d1) (document-skeleton d2))
               (equal? out (document->markdown d2)))
          out d1 d2))

(define (check-corpus name docs exts)
  (define failures
    (for*/list ([d (in-list docs)]
                [r (in-value (call-with-values (lambda () (round-trip (cdr d) exts)) list))]
                #:unless (first r))
      (list (car d) (cdr d) (second r) (third r) (fourth r))))
  (printf "round trip, ~a: ~a/~a\n" name (- (length docs) (length failures)) (length docs))
  (test-case (format "round trip: ~a" name)
    (unless (null? failures)
      (fail-check
       (apply string-append
              (for/list ([f (in-list (take failures (min 5 (length failures))))])
                (define same? (equal? (document-skeleton (fourth f)) (document-skeleton (fifth f))))
                (format "~a~a\ninput:  ~s\noutput: ~s\n~a\n"
                        (first f) (if same? " (output not a fixed point)" "")
                        (second f) (third f)
                        (if same?
                            (format "again:  ~s" (document->markdown (fifth f)))
                            (format "before: ~s\nafter:  ~s" (document-skeleton (fourth f)) (document-skeleton (fifth f)))))))))))

(define spec (call-with-input-file spec-path read-json))
(define gfm (filter (lambda (e) (not (equal? (hash-ref e 'extension) "tagfilter")))
                    (call-with-input-file gfm-path read-json)))
(define (examples es) (for/list ([e (in-list es)]) (cons (format "example ~a" (hash-ref e 'example)) (hash-ref e 'markdown))))

(check-corpus "CommonMark 0.31.2 examples, no-extensions" (examples spec) no-extensions)
(check-corpus "CommonMark 0.31.2 examples, all-extensions" (examples spec) all-extensions)
(check-corpus "GFM extension examples, gfm-extensions" (examples gfm) gfm-extensions)
(check-corpus "extension corpus, all-extensions"
              (cons (cons "ext-note" ext-note)
                    (for/list ([c (in-list ext-corpus)] [i (in-naturals)]) (cons (format "corpus ~a" i) c)))
              all-extensions)
(define fixture-docs
  (for/list ([f (in-list (sort (map path->string (directory-list fixtures)) string<?))]
             #:when (regexp-match? #rx"[.]md$" f))
    (cons f (file->string (build-path fixtures f)))))
(check-corpus "fixtures, all-extensions" fixture-docs all-extensions)
(check-corpus "fixtures, no-extensions" fixture-docs no-extensions)
(define generated (for/list ([seed (in-range 1 1001)]) (cons (format "seed ~a" seed) (generate-document seed))))
(check-corpus "generated documents, no-extensions" generated no-extensions)
(check-corpus "generated documents, all-extensions" generated all-extensions)

;; Constructed cases for the escaping and layout rules in serialize.rkt: adjacent lists, a
;; thematic break first in an item, an HTML block's own indentation in an item, whitespace kept
;; by references at line and delimiter boundaries, nested and adjacent emphasis, pipes in table
;; code, breaks, ATX closing sequences, destinations and titles needing brackets or references,
;; text after shortcut references and before links, code-span padding, fences inside code,
;; definitions inside items, unclosed HTML, block-start characters at line starts, extension
;; triggers in text.
(define constructed
  '("- a\n- b\n\n\n* c\n" "1. a\n\n\n1) b\n" "- ***\n- x\n" "* ***\n" "- a\n  ***\n- b\n"
    "-   <div>\n  x\n  </div>\n" "&#32;lead and trail&#32;\n" "*&#32;a*\n" "_a*b*_\n" "*a*_b_\n"
    "| a | `b\\|c` |\n|---|---|\n| \\\\| e |\n" "a  \nb\\\nc\n" "x\n&#35; not heading\n"
    "# foo \\#\n" "# #\n" "[a](<b c> \"t\\\"q\")\n" "[a](b&amp;c 'x\ny')\n" "![a *b*](u)\n"
    "[foo]\\(x)\n\n[foo]: /u\n" "\\![a](b)\n" "`` a`b ``\n" "` `` `\n" "```\n```\n" "````\n```\n````\n"
    "~~~ a`b\nx\n~~~\n" "- a\n\n  [x]: /u\n- b\n" "> - a\n>\n> b\n" "<!-- open\n\n- x\n" "- <!--\n  y\n- z\n"
    "10. a\n11. b\n" "a\n<b>c</b>\n" "1\\. x\n" "\\- x\n" "\\+ y\n" "x\n\\=\n" "x\n\\---\n" "#tag &#35;no\n"
    "www\\.example.com\n" "a@b.com and a\\@b.com\n" "due 2026-10-18 and 2026\\-10-18\n" "- [ ] t\n- \\[ ] u\n"
    "Setext *a\nb*\n---\n" "> ```\n> code\n\n> after\n" "-\n  foo\n" "- \n\n  foo\n" "* a\n*\n* b\n"
    "<div>\n*x*\n</div>\n" "  <div>\n" "[[Wiki|al]] [[a#b]]\n" "x ~~y~~ ~z~\n" "| a |\n| - |\n"
    "> a\nlazy\n" "> a\n    - lazy\n" "[a]\n\n[a]: <>\n" "[b]: /u 'it''s'\n" "x[^1]y\n"))
(define constructed-docs (for/list ([c (in-list constructed)] [i (in-naturals)]) (cons (format "case ~a" i) c)))
(check-corpus "constructed cases, no-extensions" constructed-docs no-extensions)
(check-corpus "constructed cases, all-extensions" constructed-docs all-extensions)

(test-case "the house style (design §4.4)"
  (define (md s [e no-extensions]) (document->markdown (parse-document s #:extensions e)))
  (check-equal? (md "Title\n=====\n\nSub\n---\n") "# Title\n\n## Sub\n")
  (check-equal? (md "    code\n") "```\ncode\n```\n")
  (check-equal? (md "* a\n+ b\n") "- a\n\n* b\n") ; two lists stay two lists
  (check-equal? (md "3) x\n7) y\n") "3. x\n4. y\n")
  (check-equal? (md "[a]: /u\n\npara [a]\n") "para [a]\n\n[a]: /u\n")
  (check-equal? (md "> a\nlazy\n") "> a\n> lazy\n")
  (check-equal? (md "- [X] done\n- [ ] open\n" all-extensions) "- [x] done\n- [ ] open\n")
  (check-equal? (md "|a|b|\n|:-|-:|\n|1|2|\n" all-extensions) "| a | b |\n| :-- | --: |\n| 1 | 2 |\n")
  (check-equal? (md "") ""))
