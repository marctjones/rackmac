#lang racket/base
;; The languages of programs that are shown in colour: what they are called and what their files end in. It is apart from main.rkt since that is asked at every start, and what reads a
;; text, with DrRacket's lexer among it, is wanted only for one that is open.
(require racket/contract/base racket/list)
(provide
 (contract-out
  [code-languages (listof symbol?)]
  [language-title (-> language/c string?)]
  [language-files (-> language/c (listof string?))]              ; as patterns, such as "*.py"
  [language-of-name (-> string? (or/c #f symbol?))]              ; by the ending of a file's name
  [language-of-word (-> string? (or/c #f symbol?))]              ; by what a person calls it, as after the marks of a block of code in a note
  [language/c contract?]))

(struct language (name words endings))      ; words: what a person calls it
(define languages
  (list (language 'racket "Racket" '("rkt" "rktl" "rktd" "ss" "scm"))
        (language 'python "Python" '("py" "pyw"))
        (language 'json "JSON" '("json" "jsonl" "geojson"))
        (language 'yaml "YAML" '("yaml" "yml"))
        (language 'shell "Shell" '("sh" "bash" "zsh" "command"))
        (language 'sql "SQL" '("sql"))
        (language 'html "HTML" '("html" "htm" "xhtml"))
        (language 'css "CSS" '("css"))
        (language 'javascript "JavaScript" '("js" "mjs" "ts"))))
(define code-languages (map language-name languages))
(define language/c (apply or/c code-languages))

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
