#lang racket/base
;; The parts of a program's text that are shown in a colour (rackmac #904): (code-spans 'python text). It looks at words and quotes and knows no grammar, so
;; a text that is only half typed, or no program at all, has its spans too, and nothing here fails on it.
(require racket/contract/base racket/list "marks.rkt" "racket.rkt" "scan.rkt" "yaml.rkt")
(provide
 (contract-out
  [code-languages (listof symbol?)]
  [language-title (-> language/c string?)]
  [language-files (-> language/c (listof string?))]              ; as patterns, such as "*.py"
  [language-of-name (-> string? (or/c #f symbol?))]              ; by the ending of a file's name
  [language-of-word (-> string? (or/c #f symbol?))]              ; by what a person calls it, as after the marks of a block of code in a note
  ;; In order, none over another. kind: 'comment, 'string, 'constant (a number, or a value such as true), 'keyword, or 'name (of what is set or described: a key, a property).
  [code-spans (-> language/c string? (listof span/c))]))

(struct language (name words endings spans))      ; words: what a person calls it
(define languages
  (list (language 'racket "Racket" '("rkt" "rktl" "rktd" "ss" "scm") racket-spans)
        (language 'python "Python" '("py" "pyw") python-spans)
        (language 'json "JSON" '("json" "jsonl" "geojson") json-spans)
        (language 'yaml "YAML" '("yaml" "yml") yaml-spans)
        (language 'shell "Shell" '("sh" "bash" "zsh" "command") shell-spans)
        (language 'sql "SQL" '("sql") sql-spans)
        (language 'html "HTML" '("html" "htm" "xhtml") html-spans)
        (language 'css "CSS" '("css") css-spans)
        (language 'javascript "JavaScript" '("js" "mjs" "ts") javascript-spans)))
(define code-languages (map language-name languages))
(define language/c (apply or/c code-languages))
(define span/c (list/c exact-nonnegative-integer? exact-nonnegative-integer? (or/c 'comment 'string 'constant 'keyword 'name)))

(define (named name) (findf (lambda (l) (eq? (language-name l) name)) languages))
(define (language-title name) (language-words (named name)))
(define (language-files name) (map (lambda (e) (string-append "*." e)) (language-endings (named name))))
(define (language-of-name file)
  (define ending (let ([m (regexp-match #rx"[.]([^.]+)$" file)]) (and m (string-foldcase (cadr m)))))
  (for/first ([l (in-list languages)] #:when (member ending (language-endings l))) (language-name l)))
(define (language-of-word word)
  (define said (string-foldcase word))
  (for/first ([l (in-list languages)] #:when (or (member said (language-endings l)) (string=? said (string-foldcase (language-words l))) (and (eq? (language-name l) 'javascript) (string=? said "typescript"))))
    (language-name l)))
(define (code-spans name text) (merged ((language-spans (named name)) text)))
