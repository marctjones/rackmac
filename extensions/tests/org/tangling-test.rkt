#lang racket/base
;; The files that the code of an Org file makes. Compared with org-babel-tangle of Emacs (org/EMACS.md); the cases here are what that showed.
(require rackunit racket/list racket/string "code.rkt" "export.rkt" "parser.rkt" "running.rkt" "tangling.rkt")
(define (block header . lines) (string-append "#+begin_src " header "\n" (string-append* (map (lambda (l) (string-append l "\n")) lines)) "#+end_src\n"))
(define (made . text) (let-values ([(files left) (files-in (read-document (string-append* text)) "notes")]) (append files left)))

(test-case "blocks of one file follow each other, an empty line between them"
  (check-equal? (made (block "python :tangle yes" "" "  a = 1" "" "    b" "") "text\n" (block "python" "no") (block "python :tangle yes" "c") (block "python :tangle yes :padline no" "d"))
                '(("notes.py" "a = 1\n\n  b\n\nc\nd\n" #f)))
  (check-equal? (made (block "text :tangle \"with space.txt\"" ",* star") (block "js :tangle src/x.js" "x")) '(("with space.txt" "* star\n" #f) ("src/x.js" "x\n" #f))))
(test-case "a header of the file or a heading counts, and what is commented out does not"
  (check-equal? (made "#+PROPERTY: header-args:sh :tangle all.sh\n" (block "sh" "a") "* COMMENT x\n" (block "sh" "b") "* y\n:PROPERTIES:\n:header-args: :tangle y.txt\n:END:\n" (block "c" "c") (block "c :tangle no" "d"))
                '(("all.sh" "a\n" #f) ("y.txt" "c\n" #f))))
(test-case "tabs stay, as a Makefile needs them"
  (check-equal? (made (block "make :tangle Makefile" "all:" "\techo")) '(("Makefile" "all:\n\techo\n" #f)))
  (check-equal? (made (block "make :tangle Makefile" "  all:" "  \techo")) '(("Makefile" "all:\n\techo\n" #f))))
(test-case "a program, the values of :var, and the names of lines"
  (check-equal? (made (block "sh :tangle run :shebang \"#!/bin/sh\" :var a=1 b=\"it's\"" "echo $a")) '(("run" "#!/bin/sh\na='1'\nb='it'\"'\"'s'\necho $a\n" #t)))
  (check-equal? (made (block "c -r :tangle a.c" "x; (ref:here)")) '(("a.c" "x;\n" #f)))
  (check-equal? (made (block "c :tangle a.c :var x=1" "x;")) '(("a.c" "x;\n" #f) "the values that :var gives"))
  (check-equal? (made (block "c :tangle (concat \"a\")" "x;")) '("a block whose file is worked out in Emacs Lisp")))
(define parts (string-append "#+name: one\n" (block "c" "1" "2") (block "c :noweb-ref many" "p") (block "c :noweb-ref many" "q") "#+name: round\n" (block "c :noweb yes" "<<round>>")))
(test-case "code of other blocks, by :noweb"
  (check-equal? (made parts (block "c :tangle a :noweb yes" "f(<<one>>) <<many>>" "<<gone>>")) '(("a" "f(1\nf(2) p\n) q\n" #f) "the code of \u201Cgone\u201D, which no block has"))
  (check-equal? (made parts (block "c :tangle a :noweb eval" "<<one>>")) '(("a" "<<one>>\n" #f)))
  (check-equal? (made parts (block "c :tangle a :noweb strip-tangle" "k" "a<<one>>b")) '(("a" "k\nab\n" #f)))
  (check-equal? (made parts (block "c :tangle a :noweb yes" "k<<round>>")) '(("a" "k\n" #f) "the code of \u201Cround\u201D, which no block has")))
(test-case "blocks that name each other many times over end"
  (define many (string-append* (for/list ([i (in-range 30)]) (format "#+name: b~a\n~a" i (block "c :noweb yes" (format "<<b~a>>" (add1 i)) (format "<<b~a>>" (add1 i)))))))
  (check-exn #rx"too much code" (lambda () (made many "#+name: b30\n" (block "c" "x") (block "c :tangle a :noweb yes" "<<b0>>")))))
(test-case "a block that is run or exported has that code too"
  (define text (string-append "#+name: one\n" (block "racket" "(define x 1)") (block "racket :noweb no-export" "<<one>>" "x")))
  (check-equal? (second (code-at (read-document text) (- (string-length text) 12))) "(define x 1)\nx")
  (check-pred string? (code-at (read-document (block "racket :noweb yes" "<<gone>>")) 5))
  (define (shown header) (exported-text (org->markdown (read-document (string-append (block (string-append "racket :noweb " header) "<<one>>") "#+name: one\n" (block "racket :exports none" "1"))) (lambda (_) #f))))
  (check-equal? (shown "yes") "```racket\n1\n```\n")
  (check-equal? (shown "no-export") "```racket\n<<one>>\n```\n")
  (check-equal? (shown "strip-export") "```racket\n\n```\n"))
