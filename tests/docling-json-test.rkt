#lang racket/base
;; Docling documents' lossless JSON (rackmac/docling/json.rkt, docs/DOCLING-MODE-DESIGN.md):
;; every fixture Docling wrote reads and writes back byte for byte, key order and number
;; spellings survive, strings are escaped the way Python's json.dumps escapes them, and new
;; floats are written as Python's repr() writes them. RACKMAC_DOCLING_CORPUS, if set to a
;; checkout of docling's repository (or any folder of Docling JSON), runs the same round trip
;; over every *.json under its tests/data/**/groundtruth.
(require rackunit racket/file racket/list racket/runtime-path "../rackmac/ext/docling/model/json.rkt")

(define-runtime-path fixtures "data/docling")
(define (fixture-files)
  (sort (for/list ([p (in-list (directory-list fixtures #:build? #t))]
                   #:when (regexp-match? #rx"[.]json$" (path->string p)))
          p)
        string<? #:key path->string))

(test-case "every fixture round-trips byte for byte"
  (check-true (>= (length (fixture-files)) 10))
  (for ([p (in-list (fixture-files))])
    (define s (file->string p))
    (check-equal? (jdoc->string (string->jdoc s)) s (path->string p))))

(test-case "the layout and escaping style are the file's"
  (define rtl (string->jdoc (file->string (build-path fixtures "right_to_left_01.json"))))
  (check-equal? (jdoc-indent rtl) 2)
  (check-true (jdoc-ascii? rtl) "\\u escapes: written by ensure_ascii=True")
  (check-equal? (jdoc-trailing rtl) "" "json.dumps writes no trailing newline")
  (define odt (string->jdoc (file->string (build-path fixtures "text_document_01.odt.json"))))
  (check-false (jdoc-ascii? odt) "raw non-ASCII: written by ensure_ascii=False"))

(test-case "objects keep their key order and numbers their spelling"
  (define d (string->jdoc "{\"b\": 1.50, \"a\": [1e-05, 17045273475060174909, -0.0], \"c\": {}}"))
  (define v (jdoc-value d))
  (check-equal? (map car (jobj-fields v)) '("b" "a" "c"))
  (check-equal? (jnum-text (jref v "b")) "1.50")
  (check-equal? (jnumber (jref v "b")) 1.5)
  (check-equal? (jnumber (second (jref v "a"))) 17045273475060174909 "big integers stay exact")
  (check-equal? (jdoc->string d) "{\"b\": 1.50, \"a\": [1e-05, 17045273475060174909, -0.0], \"c\": {}}"
                "a one-line file stays on one line with its own separators"))

(test-case "a string spelled otherwise than Python would keeps its spelling until it changes"
  ;; Docling's corpus has a file written in two passes: escaped quotes beside a raw bullet.
  (define src "[\"it\\u2019s\", \"●\", \"a\\/b\"]")
  (define d (string->jdoc src))
  (check-false (jdoc-ascii? d))
  (check-equal? (jdoc->string d) src)
  (define edited (struct-copy jdoc d [value (cons (string-append "it" (string (integer->char #x2019)) "s!")
                                                  (cdr (jdoc-value d)))]))
  (check-equal? (jdoc->string edited)
                (string-append "[\"it" (string (integer->char #x2019)) "s!\", \"●\", \"a\\/b\"]")
                "an edited string is escaped in the file's style; the others keep theirs"))

(test-case "strings decode escapes, including surrogate pairs"
  (define v (jdoc-value (string->jdoc "[\"a\\\"b\\\\c\\/d\\n\\t\\u00e9\\ud83d\\ude00\\u0001\"]")))
  (check-equal? (car v) (string-append "a\"b\\c/d\n\t\u00e9" (string (integer->char #x1F600)) (string (integer->char 1)))))

(test-case "strings are escaped the way Python escapes them"
  (define s (string-append "q\"b\\n\n\u00e9\u007f" (string (integer->char #x1F600)) (string (integer->char 1))))
  (check-equal? (json-value->string s #:ascii? #t)
                "\"q\\\"b\\\\n\\n\\u00e9\\u007f\\ud83d\\ude00\\u0001\"")
  (check-equal? (json-value->string s #:ascii? #f)
                (string-append "\"q\\\"b\\\\n\\n\u00e9\u007f" (string (integer->char #x1F600)) "\\u0001\"")
                "without ensure_ascii only controls, quote and backslash are escaped"))

(test-case "values written with Python's indent=2 layout"
  (define v (jobj (list (cons "a" (list 1 2)) (cons "b" (jobj '())) (cons "c" '()) (cons "d" 'null)
                        (cons "e" #t) (cons "f" 2.5))))
  (check-equal? (json-value->string v)
                "{\n  \"a\": [\n    1,\n    2\n  ],\n  \"b\": {},\n  \"c\": [],\n  \"d\": null,\n  \"e\": true,\n  \"f\": 2.5\n}"))

(test-case "new floats are spelled as Python's repr() spells them"
  (for ([x (list 1e21 1.5e-7 1e16 123456789012345680.0 0.0001 1e-5 100.0 -0.0 0.0 72.0 1e15 5e-324 0.1 -2.75)]
        [want (list "1e+21" "1.5e-07" "1e+16" "1.2345678901234568e+17" "0.0001" "1e-05" "100.0" "-0.0"
                    "0.0" "72.0" "1000000000000000.0" "5e-324" "0.1" "-2.75")])
    (check-equal? (python-float->string x) want (format "~a" x))))

(test-case "jset replaces in place or appends; jref* follows paths"
  (define o (jobj (list (cons "x" 1) (cons "y" (list (jobj (list (cons "z" "deep"))))))))
  (check-equal? (map car (jobj-fields (jset o "x" 2))) '("x" "y"))
  (check-equal? (jref (jset o "x" 2) "x") 2)
  (check-equal? (map car (jobj-fields (jset o "w" 3))) '("x" "y" "w"))
  (check-equal? (jref* o "y" 0 "z") "deep")
  (check-false (jref* o "y" 5 "z")))

(test-case "malformed JSON is reported, not guessed at"
  (for ([bad (list "" "{" "{\"a\" 1}" "[1,]" "{\"a\": 01}" "[1] x" "\"open")])
    (check-exn exn:fail:json-syntax? (lambda () (string->jdoc bad)) bad)))

;; ---- the optional full corpus ---------------------------------------------------------------
(define corpus (getenv "RACKMAC_DOCLING_CORPUS"))
(when (and corpus (directory-exists? corpus))
  (test-case "the Docling corpus round-trips byte for byte"
    (define files
      (for/list ([p (in-directory corpus)]
                 #:when (and (regexp-match? #rx"groundtruth.*[.]json$" (path->string p))
                             (not (regexp-match? #rx"[.]meta[.]json$" (path->string p)))))
        p))
    (check-true (pair? files))
    (for ([p (in-list files)])
      (define s (file->string p))
      (check-equal? (jdoc->string (string->jdoc s)) s (path->string p)))))
