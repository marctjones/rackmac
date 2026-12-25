#lang racket/base
(require rackunit "../indent.rkt")
(test-case "the step is what the text has, or what is usual"
  (check-equal? (indent-step '("def f():" "   return 1" "" "      x") 'python) "   ")
  (check-equal? (indent-step '("a" "\tb") 'python) "\t")
  (check-equal? (indent-step '("a" "      ") 'python) "    ")
  (check-equal? (indent-step '() 'racket) "  ")
  (check-equal? (indent-step '("/*" " * one") 'css) "  " "a single space is no step"))
(test-case "a new line begins as the one before, and further in after what opens something"
  (check-equal? (indent-after "  x = 1" 'python "    ") "  ")
  (check-equal? (indent-after "  if x:  # why" 'python "    ") "      ")
  (check-equal? (indent-after "f(a[1:2])" 'python "    ") "")
  (check-equal? (indent-after "  {" 'json "  ") "    ")
  (check-equal? (indent-after "  (define (f x)" 'racket "  ") "  ")
  (check-equal? (indent-after "if true; then" 'shell "    ") "    ")
  (check-equal? (indent-after "" #f "  ") ""))
(test-case "Tab goes to the next stop, and a line goes out by a step at most"
  (check-equal? (to-next-stop "abc" "    ") " ")
  (check-equal? (to-next-stop "abcd" "    ") "    ")
  (check-equal? (to-next-stop "abc" "\t") "\t")
  (check-equal? (one-less "      x" "    ") 4)
  (check-equal? (one-less "  x" "    ") 2)
  (check-equal? (one-less "\t\tx" "    ") 1)
  (check-equal? (one-less "x" "    ") 0))
