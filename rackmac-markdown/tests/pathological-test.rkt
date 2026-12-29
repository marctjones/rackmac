#lang racket/base
;; Pathological inputs (design §5): the cases of cmark's test/pathological_tests.py, at cmark's
;; repetition counts (10^4-10^5), must each parse, relocate every inline and render as they
;; should, in a time that grows with the length of the text and not with its square (before the
;; fixes that came with this test: nested block quotes 39 s, many references 159 s).
;; The times are printed, to compare with earlier ones (studies/redesign/results/); none is a limit.
;; Inline cases are mdlib-inlines' (#318) acceptance; the block cases ride along so the phase-1
;; parser is watched too. Each case also checks the output shape where it is cheap to state.
(require racket/string racket/list rackunit "../main.rkt")

(define (rep s n) (string-append* (for/list ([i (in-range n)]) s)))

;; (name size markdown expected-html-regexp-or-#f): markdown makes the text of a size, or is the text when there is none.
(define inline-cases
  (list
   (list "nested strong emph" 65000
         (lambda (n) (string-append (rep "*a **a " n) "b" (rep " a** a*" n)))
         (pregexp (string-append "^<p>" (rep "<em>a <strong>a " 10))))
   (list "many emph closers with no openers" 65000 (lambda (n) (rep "a_ " n)) #px"^<p>(a_ ){20}")
   (list "many emph openers with no closers" 65000 (lambda (n) (rep "_a " n)) #px"^<p>(_a ){20}")
   (list "many link closers with no openers" 65000 (lambda (n) (rep "a]" n)) #px"^<p>(a\\]){20}")
   (list "many link openers with no closers" 65000 (lambda (n) (rep "[a" n)) #px"^<p>(\\[a){20}")
   (list "mismatched openers and closers" 50000 (lambda (n) (rep "*a_ " n)) #px"^<p>([*]a_ ){20}")
   (list "openers and closers multiple of 3" 50000 (lambda (n) (string-append "a**b" (rep "c* " n))) #px"^<p>a[*][*]b(c[*] ){20}")
   (list "link openers and emph closers" 50000 (lambda (n) (rep "[ a_" n)) #px"^<p>(\\[ a_){20}")
   (list "pattern [ (]( repeated" 80000 (lambda (n) (rep "[ (](" n)) #px"^<p>(\\[ \\(\\]\\(){20}")
   (list "pattern ![[]() repeated" 160000 (lambda (n) (rep "![[]()" n)) #px"^<p>(!\\[<a href=\"\"></a>){20}")
   (list "hard link/emph case" #f "**x [a*b**c*](d)"
         #px"^<p>[*][*]x <a href=\"d\">a<em>b[*][*]c</em></a></p>\n$")
   (list "nested brackets" 50000 (lambda (n) (string-append (rep "[" n) "a" (rep "]" n))) #px"^<p>\\[{50000}a\\]{50000}</p>\n$")
   (list "backticks" 5000 (lambda (n) (string-append* (for/list ([i (in-range 1 n)]) (string-append "e" (make-string i #\`)))))
         #px"^<p>e`e``e```")
   (list "unclosed links A" 30000 (lambda (n) (rep "[a](<b" n)) #px"^<p>(\\[a\\]\\(&lt;b){20}")
   (list "unclosed links B" 30000 (lambda (n) (rep "[a](b" n)) #px"^<p>(\\[a\\]\\(b){20}")
   (list "unclosed <!--" 30000 (lambda (n) (string-append "</" (rep "<!--" n))) #px"^<p>&lt;/(&lt;!--){20}")
;; (a leading "x " keeps these inline: at a line start they would open HTML blocks 3-5)
   (list "unclosed <?" 30000 (lambda (n) (string-append "x " (rep "<?" n))) #px"^<p>x (&lt;[?]){20}")
   (list "unclosed <![CDATA[" 30000 (lambda (n) (string-append "x " (rep "<![CDATA[" n))) #px"^<p>x (&lt;!\\[CDATA\\[){20}")
   (list "unclosed <!A" 30000 (lambda (n) (string-append "x " (rep "<!A " n))) #px"^<p>x (&lt;!A ){20}")
   (list "many entities and escapes" 30000 (lambda (n) (rep "&amp;\\*&#35;&#x41;" n)) #px"^<p>(&amp;[*]#A){20}")
   (list "U+0000 in input" #f (string-append "abc\u0000de\u0000" (rep "x" 100)) #px"^<p>abc�de�")))

(define block-cases
  (list
   (list "nested block quotes" 50000 (lambda (n) (string-append (rep ">" n) "a")) #px"^(<blockquote>\n){20}")
   (list "deeply nested lists" 1000 (lambda (n) (string-append* (for/list ([i (in-range n)]) (string-append (make-string (* 2 i) #\space) "* a\n"))))
         #px"^<ul>\n<li>a\n<ul>")
   (list "many references" 50000
         (lambda (n) (string-append (string-append* (for/list ([i (in-range n)]) (format "[~a]: u\n" i))) (rep "[0] " (quotient n 50))))
         #px"^<p>(<a href=\"u\">0</a> ){20}")))


;; mdlib-ext (#320): the extensions' scanners stay linear too.
(define extension-cases
  (list
   (list "tildes with no closers" 65000 (lambda (n) (rep "~a " n)) #px"^<p>(~a ){20}")
   (list "mismatched tilde runs" 40000 (lambda (n) (rep "~~a~ " n)) #f)
   (list "wiki openers" 80000 (lambda (n) (rep "[[" n)) #px"^<p>(\\[){40}")
   (list "unclosed wiki links" 50000 (lambda (n) (rep "[[a|b " n)) #px"^<p>(\\[\\[a\\|b ){20}")
   (list "many wiki links" 50000 (lambda (n) (rep "[[a#b|c]] " n)) #px"^<p>(<a class=\"wiki\" href=\"a#b\">c</a> ){20}")
   (list "many www links" 40000 (lambda (n) (rep "www.a.b " n)) #px"^<p>(<a href=\"http://www.a.b\">www.a.b</a> ){20}")
   (list "scheme without a domain" 30000 (lambda (n) (rep "http://aaaa " n)) #px"^<p>(http://aaaa ){20}")
   (list "trailing parentheses" 100000 (lambda (n) (string-append "www.a.b/" (rep ")" n))) #px"^<p><a href=\"http://www.a.b/\">")
   (list "trailing entity-like runs" 50000 (lambda (n) (string-append "www.a.b/" (rep "&x;" n))) #px"^<p><a href=\"http://www.a.b/\">")
   (list "failing emails" 50000 (lambda (n) (rep "a@b " n)) #px"^<p>(a@b ){20}")
   (list "one long local part" 200000 (lambda (n) (string-append (make-string n #\a) "@")) #f)
   (list "many tags" 60000 (lambda (n) (rep "#t " n)) #px"^<p>(<span class=\"tag\">#t</span> ){20}")
   (list "many dates" 30000 (lambda (n) (rep "due 2026-09-30 " n)) #px"^<p>(<time datetime=\"2026-09-30\">due 2026-09-30</time> ){20}")
   (list "digit runs" 50000 (lambda (n) (rep "2026-09-3 " n)) #f)))

(define extension-block-cases
  (list
   (list "many table rows" 20000 (lambda (n) (string-append "| a | b |\n| - | - |\n" (rep "| x | y |\n" n))) #px"^<table>")
   (list "a wide table row" 20000 (lambda (n) (string-append (rep "| a " n) "|\n" (rep "| - " n) "|\n")) #px"^<table>")
   (list "many task items" 20000 (lambda (n) (rep "- [ ] x\n" n)) #px"^<ul>\n<li><input disabled=")
   (list "long front matter" 50000 (lambda (n) (string-append "---\n" (rep "k: v\n" n) "---\nbody\n")) #px"^<p>body</p>")))

;; The HTML of a text, and the ms of processor time it took, collecting garbage included: not the
;; time on the clock, because other work shares the machine.
(define (run md exts)
  (define t0 (current-process-milliseconds))
  (define doc (parse-document md #:extensions exts))
  ;; Force the absolute (relocated) trees as well: consumers pay for those, not just HTML.
  (let walk ([bs (document-blocks doc)])
    (for ([b (in-list bs)])
      (cond [(leaf-block? b) (block-inlines b)]
            [(block-quote? b) (walk (block-quote-children b))]
            [(list-block? b) (walk (list-block-children b))]
            [(list-item? b) (walk (list-item-children b))]
            [(table? b) (walk (append (table-head b) (apply append (table-rows b))))])))
  (define html (document->html doc #:unsafe? #t))
  (values html (- (current-process-milliseconds) t0)))

;; How many times as long a text takes as its length again in shorter texts of the same kind, each
;; made with a quarter of its size: about 1 when the time grows with the length, 4 when it grows
;; with the square (16 for the two cases whose length itself goes with the square of the size).
;; It comes out alike on a fast machine and a slow one.
(define (growth whole-text whole-ms markdown size exts)
  (define part (markdown (quotient size 4)))
  (define parts (max 1 (round (/ (string-length whole-text) (string-length part)))))
  (define parts-ms (for/sum ([_ (in-range parts)]) (let-values ([(_html ms) (run part exts)]) ms)))
  (/ whole-ms (max 1 parts-ms) 1.0))
(define most-growth 2.5)

(define (time-case! name size markdown expected [exts no-extensions])
  (define md (if size (markdown size) markdown))
  (define-values (html ms) (run md exts))
  ;; Other work on the machine can slow one side of a measurement, so a bad one is taken again.
  (define grows
    (and size
         (let again ([ms ms] [left 4] [best +inf.0])
           (define least (min best (growth md ms markdown size exts)))
           (cond [(or (<= least most-growth) (zero? left)) least]
                 [else (define-values (_html ms) (run md exts))
                       (again ms (sub1 left) least)]))))
  (printf "  ~a: ~a ms (~a chars)~a\n" name ms (string-length md)
          (if grows (format ", growth ~a" (/ (round (* 100 grows)) 100)) ""))
  (test-case (format "pathological: ~a" name)
    (when grows
      (check-true (<= grows most-growth)
                  (format "~a takes ~a times as long as the same length in quarters" name grows)))
    (when expected
      (check-true (regexp-match? expected html)
                  (format "~a: unexpected output ~s..." name (substring html 0 (min 200 (string-length html))))))))

(printf "\n== pathological inputs (cmark's pathological_tests.py) ==\ninline:\n")
(for ([c (in-list inline-cases)]) (apply time-case! c))
(printf "block:\n")
(for ([c (in-list block-cases)]) (apply time-case! c))
(printf "all extensions on, the cases above and the extensions' own:\n")
(for ([c (in-list (append inline-cases block-cases))])
  (time-case! (string-append (car c) " (extensions)") (cadr c) (caddr c) #f all-extensions))
(for ([c (in-list (append extension-cases extension-block-cases))])
  (time-case! (car c) (cadr c) (caddr c) (cadddr c) all-extensions))
