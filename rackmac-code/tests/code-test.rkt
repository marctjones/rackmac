#lang racket/base
;; What of a program is a comment, a string, a word of the language, and so on (rackmac #904).
(require rackunit racket/list racket/string "../main.rkt")

;; The coloured words of a text, each with its kind.
(define (seen language text) (for/list ([s (in-list (code-spans language text))]) (list (third s) (substring text (first s) (second s)))))
(define (of kind language text) (for/list ([s (in-list (seen language text))] #:when (eq? (first s) kind)) (second s)))

(test-case "a file's language is known by its ending"
  (check-equal? (map language-of-name '("a.PY" "b.rkt" "c.tar.gz" "Makefile" "x.yml" "p.html")) '(python racket #f #f yaml html))
  (check-equal? (language-files 'yaml) '("*.yaml" "*.yml"))
  (check-equal? (map language-of-word '("Python" "py" "sh" "SQL" "typescript" "yml" "mermaid" "")) '(python python shell sql javascript yaml #f #f))
  (check-equal? (language-title 'sql) "SQL"))

(test-case "Racket"
  (check-equal? (seen 'racket "#lang racket/base\r\n;; hi\r\n(define x \"a;b\") #;(no) 12")
                '((keyword "#lang racket/base") (comment ";; hi\r") (keyword "define") (string "\"a;b\"") (comment "#;") (constant "12"))
                "also with line ends of two characters")
  (check-equal? (of 'comment 'racket "#| a\nb |# x") '("#| a\nb |#")))

(test-case "Python"
  (check-equal? (seen 'python "@cache\ndef f(x):  # it's\n    return rb'a\\'b' + 1.5e-3")
                '((keyword "@cache") (keyword "def") (comment "# it's") (keyword "return") (string "rb'a\\'b'") (constant "1.5e-3")))
  (check-equal? (of 'string 'python "x = \"\"\"a\n'b\" c\"\"\" + 'open\ny = f\"z\"") '("\"\"\"a\n'b\" c\"\"\"" "'open" "f\"z\""))
  (check-equal? (seen 'python "a @ b; buffer1 = None") '((constant "None"))))

(test-case "JSON tells keys from values"
  (check-equal? (seen 'json "{\"a\\\"b\" : \"c\", \"d\": [true, -1.5, null]}")
                '((name "\"a\\\"b\"") (string "\"c\"") (name "\"d\"") (constant "true") (constant "1.5") (constant "null"))))

(test-case "YAML"
  (check-equal? (seen 'yaml "---\n# note\nname: don't # why\n- on: true\n  url: http://a.b/#c\n  \"q r\": 'it''s'\nlist: [1, two, {k: 3}]\n")
                '((keyword "---") (comment "# note") (name "name") (comment "# why") (name "on") (constant "true") (name "url")
                  (name "\"q r\"") (string "'it''s'") (name "list") (constant "1") (name "k") (constant "3")))
  (check-equal? (seen 'yaml "run: |\n  echo 'a # b\n\n  c: d\nnext: 2026-12-25\n")
                '((name "run") (keyword "|") (string "echo 'a # b") (string "c: d") (name "next") (constant "2026-12-25"))))

(test-case "the shell"
  (check-equal? (seen 'shell "#!/bin/sh\nif [ $# -gt 0 ]; then echo \"a $b\" ${c#d} don\\'t; fi # end")
                '((comment "#!/bin/sh") (keyword "if") (constant "$#") (constant "0") (keyword "then") (keyword "echo") (string "\"a $b\"") (constant "${c#d}") (keyword "fi") (comment "# end")))
  (check-equal? (seen 'shell "cat <<'END' > x\nit's\nEND\necho 1") '((string "<<'END' > x\nit's\nEND") (keyword "echo") (constant "1"))))

(test-case "SQL, in any capitals"
  (check-equal? (seen 'sql "SELECT a from t -- all\nwhere b = 'it''s' and c is NULL /* x\ny */")
                '((keyword "SELECT") (keyword "from") (comment "-- all") (keyword "where") (string "'it''s'") (keyword "and") (keyword "is") (constant "NULL") (comment "/* x\ny */"))))

(test-case "CSS tells a property from a selector"
  (check-equal? (seen 'css "a:hover { color: #fff; margin-top: 1.5em } @media print { #main { top: 0 } }")
                '((name "color") (constant "#fff") (name "margin-top") (constant "1.5em") (keyword "@media") (name "top") (constant "0"))))

(test-case "HTML, with what is in its style and script"
  (check-equal? (seen 'html "<!-- c --><p class=\"x\" id=y>don't &amp; 5 < 6</p><style>a{top:1px}</style><script>let s='</b>';</script>")
                '((comment "<!-- c -->") (keyword "p") (name "class") (string "\"x\"") (name "id") (string "y") (constant "&amp;") (keyword "p") (keyword "style") (name "top") (constant "1px")
                  (keyword "style") (keyword "script") (keyword "let") (string "'</b>'") (keyword "script"))))

(test-case "JavaScript"
  (check-equal? (seen 'javascript "const $a = `x\n${b}`; // done") '((keyword "const") (string "`x\n${b}`") (comment "// done"))))

(test-case "whatever the text, the spans are in it, in order, and none over another"
  (define pieces (vector "\"" "'" "`" "\"\"\"" "#" "//" "/*" "*/" "<!--" "-->" "<" ">" "</script>" "<script>" "<style" "\n" "\r\n" " " "  " "\\" "a" "key:" ":" "- " "|" ">" "&x;" "{" "}" "[" "]" "," "$" "${" "<<EOF" "EOF" "@" "1.5e" "é" "😀" "#|" "|#" "#;" "#\\" "(" ")" "rb'" "---" "%" "*"))
  (define random-state (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator random-state])
    (random-seed 904)
    (for* ([_ 400] [language (in-list code-languages)])
      (define text (string-append* (for/list ([_ (random 30)]) (vector-ref pieces (random (vector-length pieces))))))
      (define spans (code-spans language text))
      (check-true (let ok? ([at 0] [left spans]) (or (null? left) (and (<= at (first (first left))) (< (first (first left)) (second (first left)) (add1 (string-length text))) (ok? (second (first left)) (rest left)))))
                  (format "~a ~s ~s" language text spans)))))
