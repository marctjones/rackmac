#lang racket/base
;; Formulas under tables (docs/OUTLINE-FORMAT.md, section 13).
(require rackunit racket/file racket/list racket/runtime-path racket/string (prefix-in md: "../../rackmac-markdown/main.rkt") (only-in "../../rackmac-markdown/tables.rkt" table-grid) "../table-formulas.rkt" "../expression.rkt")

(define (lines . all) (string-join all "\n" #:after-last "\n"))
(define (work text #:function [function (lambda (_) #f)])
  (define-values (edits problems) (formula-results (md:parse-document text #:extensions md:all-extensions) #:today "2027-01-08" #:function function))
  (define changed (md:apply-edits text edits))
  (values changed (map problem-words problems)))
(define (cells text)
  (for/list ([l (in-list (string-split text "\n"))] #:when (string-prefix? l "|") #:unless (regexp-match? #px"^[|\\s:-]+$" l))
    (map string-trim (string-split (string-trim l "|") "|" #:trim? #f))))
(define (table-after text #:function [function (lambda (_) #f)])
  (define-values (changed problems) (work text #:function function))
  (check-equal? problems '())
  (cells changed))
(define (problems-of text) (let-values ([(_ p) (work text)]) p))

(define fees
  (lines "| Work | Hours | Rate | Amount |" "|---|---|---|---|" "| June | 10 | 100 | |" "| July | 2.5 | 80 | |" "| Total | | | |" ""
         "```formula" "Amount = Hours * Rate" "Total row = sum of Hours, Amount" "```"))

(test-case "columns and a total row"
  (check-equal? (table-after fees)
                '(("Work" "Hours" "Rate" "Amount") ("June" "10" "100" "1000") ("July" "2.5" "80" "200") ("Total" "12.5" "" "1200"))))
(test-case "a second working out changes nothing"
  (define-values (once _p) (work fees))
  (define-values (twice _q) (work once))
  (check-equal? twice once))
(test-case "formats, and bold that stays"
  (check-equal? (last (table-after (lines "| A | B |" "|---|---|" "| x | 1234.5 |" "| Sum | **0** |" "" "```formula" "Sum row = sum as money" "```")))
                '("Sum" "**1,234.50**")))
(test-case "days"
  (check-equal? (table-after (lines "| Start | Days | End |" "|---|---|---|" "| 2027-01-30 | 3 | |" "" "```formula" "End = Start + Days" "```"))
                '(("Start" "Days" "End") ("2027-01-30" "3" "2027-02-02"))))
(test-case "one cell, and another table by its name"
  (define text
    (lines "| K | V |" "|---|---|" "| a | 4 |" "| b | |" "" "```formula" "table: Base" "V[b] = V[a] * 2" "```" ""
           "| K | W |" "|---|---|" "| c | |" "" "```formula" "W = sum(Base.V)" "```"))
  (check-equal? (table-after text) '(("K" "V") ("a" "4") ("b" "8") ("K" "W") ("c" "12"))))
(test-case "what is wrong is said and changes no cell"
  (define (one formula) (lines "| K | V |" "|---|---|" "| a | 4 |" "" "```formula" formula "```"))
  (for ([formula (in-list '("V = V + 1" "V = Nothing * 2" "V = nosuch(1)" "X = 1" "V = (1" "V = system(\"ls\")"))])
    (define-values (changed problems) (work (one formula)))
    (check-equal? changed (one formula) formula)
    (check-equal? (length problems) 1 formula))
  (check-equal? (length (problems-of (lines "words" "" "```formula" "A = 1" "```"))) 1))
(test-case "a cell that hangs on one that is wrong says nothing of its own"
  (check-equal? (length (problems-of (lines "| K | V | W |" "|---|---|---|" "| a | | |" "" "```formula" "W = V * 2" "V = nosuch(1)" "```"))) 1))
(test-case "nothing divided by nothing is written as a workbook writes it"
  (check-equal? (table-after (lines "| K | V | W |" "|---|---|---|" "| a | 0 | |" "" "```formula" "W = 1 / V" "```")) '(("K" "V" "W") ("a" "0" "#DIV/0!"))))
(test-case "a value of a text cannot become a cell or a row of its own"
  (define-values (changed _p) (work #:function (lambda (_) (lambda _ "a | b\nc")) (lines "| K | V |" "|---|---|" "| a | |" "" "```formula" "V = odd()" "```")))
  (define t (findf md:table? (md:document-children (md:parse-document changed #:extensions md:all-extensions))))
  (check-equal? (length (table-grid t)) 2)
  (check-equal? (map length (table-grid t)) '(2 2))
  (check-true (string-contains? changed "a \\| b")))
(test-case "a text that comes out is words, not markup"
  (define text (lines "| K | V |" "|---|---|" "| a | |" "" "```formula" "V = \"![x](http://example.com/a.png) *b*\"" "```"))
  (define-values (changed _p) (work text))
  (define-values (again _q) (work changed))
  (check-equal? again changed)
  (check-false (regexp-match? #rx"[^\\\\][[*]" (last (last (cells changed))))))
(test-case "a function of an extension is called by its name only"
  (define (function name) (and (equal? name "twice") (lambda (x) (* 2 x))))
  (check-equal? (table-after #:function function (lines "| K | V | W |" "|---|---|---|" "| a | 4 | |" "" "```formula" "W = twice(V)" "```"))
                '(("K" "V" "W") ("a" "4" "8"))))
(test-case "a function that no extension registered is an error, and none of Racket's is reached (#770)"
  (for ([call (in-list '("exit(1)" "system(1)" "eval(1)"))])
    (define asked '())
    (define-values (_changed problems) (work (lines "| K | V |" "|---|---|" "| a | 4 |" "" "```formula" (string-append "V = " call) "```") #:function (lambda (name) (set! asked (cons name asked)) #f)))
    (check-regexp-match #rx"There is no function named" (format "~s" problems))
    (check-equal? (remove-duplicates asked) (list (car (regexp-match #rx"^[a-z]+" call))))))
(test-case "one that is there and not called now leaves its cells, and nothing is wrong"
  (define text (lines "| K | V |" "|---|---|" "| a | 4 |" "" "```formula" "V = slow(1)" "```"))
  (define-values (changed problems) (work text #:function (lambda (_) 'later)))
  (check-equal? changed text)
  (check-equal? problems '()))
(test-case "a problem says where its line is"
  (define text (lines "| K | V |" "|---|---|" "| a | 4 |" "" "```formula" "V = 1" "V = nosuch(" "```"))
  (define-values (_e problems) (formula-results (md:parse-document text #:extensions md:all-extensions) #:today "2027-01-08"))
  (check-equal? (map (lambda (p) (substring text (problem-from p) (problem-to p))) problems) '("V = nosuch(")))
(test-case "expressions"
  (check-equal? (read-expression "1 + 2 * 3") '(+ 1 (* 2 3)))
  (check-equal? (read-expression "2 weeks") 14)
  (check-equal? (number->iso (iso->number "2028-02-29")) "2028-02-29")
  (for ([bad (in-list '("" "1 +" "2027-02-30" "1,000" "#.(exit)" "1 2"))])
    (check-exn exn:fail:user? (lambda () (read-expression bad)) bad))
  (check-exn exn:fail:user? (lambda () (read-expression (string-append (make-string 500 #\() "1" (make-string 500 #\)))))))

;; The numbered examples of docs/OUTLINE-FORMAT.md that are of formulas. Those before them are run by rackmac-markdown/tests/outline-test.rkt.
(define-runtime-path spec "../../docs/OUTLINE-FORMAT.md")
(test-case "the examples of the format's document"
  (define examples (regexp-match* #px"````formula-example (\\d+)\n(.*?)\n=>\n(.*?)\n````" (file->string spec) #:match-select cdr))
  (check-equal? (map (lambda (e) (string->number (first e))) examples) (range 33 (+ 33 (length examples))))
  (check-true (>= (length examples) 3))
  (for ([e (in-list examples)])
    (check-equal? (table-after (second e)) (cells (third e)) (format "example ~a" (first e)))))
