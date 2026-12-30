#lang racket/base
;; Citations in an export and the files of sources that they come from. Compared with Emacs (org/EMACS.md), and what is for LaTeX was run with natbib, biblatex and BibTeX.
(require rackunit racket/list racket/string "bibliography.rkt" "export.rkt" "latex.rkt" "parser.rkt")
(define bib #<<END
@string{oup = "Oxford University Press"}
@comment{jabref-meta: x}
@book{knuth, author = {Donald E. Knuth}, title = {The {\TeX}book}, publisher = {Addison-Wesley}, year = 1984}
@article{both, author = "Smith, Ann and Jones, Bob", title = "On {DNA} \& things", journal = {Nature}, year = {2020}, volume = 12, number = 3, pages = {1--10}, doi={https://doi.org/10.1000/x_y}}
@incollection{part, author = {M{\"u}ller, J{\'e}r{\^o}me and van der Berg, Jan and Lee, C. and Roe, R.}, title={A part}, crossref={whole}}
@book{whole, title={The Book}, publisher="The " # oup, year=1999}
@misc{nobody, title = {Anonymous thing}, year=2001}
@report{who, author={{World Health Organization}}, title={T}, date={2010-05-01}}
@article{ann1, author={Smith, Ann}, title={One}, journal={J}, date={2021}}
@article{ann2, author={Smith, Ann}, title={Two}, journal={J}, date={2021}}
@book{broken, title={No end
END
  )
(define json "[{\"id\":\"csl\",\"type\":\"article-journal\",\"title\":\"A <i>title</i> \\u00e9\\ud83d\\ude00\",\"author\":[{\"family\":\"Doe\",\"given\":\"Jane\"}],\"issued\":{\"date-parts\":[[2015,3]]},\"container-title\":\"J\",\"volume\":\"4\",\"page\":\"5-9\"}]")
(define (file name from) (cond [from "is not named in the document"] [(equal? name "refs.bib") (cons 1 bib)] [(equal? name "z.json") (cons 2 json)] [else "is not there"]))
(define (read text) (read-document text default-settings))
(define (markdown text) (org->markdown (read (string-append "#+bibliography: refs.bib\n#+bibliography: z.json\n" text)) (lambda (_) #f) #:file file))
(define (words text) (string-trim (exported-text (markdown text))))
(define (tex text) (exported-text (org->latex (read (string-append "#+bibliography: refs.bib\n#+OPTIONS: toc:nil\n" text)) (lambda (_) #f) #:file file)))
(define (tex-line text rx) (findf (lambda (l) (regexp-match? rx l)) (string-split (tex text) "\n")))
(define (the key) (findf (lambda (w) (equal? key (work-key w))) (append (read-bibliography "refs.bib" bib) (read-bibliography "z.json" json))))

(test-case "a file of BibTeX: names, accents, joined words, and what a part takes from its whole"
  (check-equal? (map work-key (read-bibliography "refs.bib" bib)) '("knuth" "both" "part" "whole" "nobody" "who" "ann1" "ann2" "broken"))
  (check-equal? (work-authors (the "part")) (list (person "M\u00FCller" "J\u00E9r\u00F4me") (person "van der Berg" "Jan") (person "Lee" "C.") (person "Roe" "R.")))
  (check-equal? (work-authors (the "knuth")) (list (person "Knuth" "Donald E.")))
  (check-equal? (work-authors (the "who")) (list (person "World Health Organization" "")))
  (define part (work-fields (the "part")))
  (check-equal? (map (lambda (k) (hash-ref part k #f)) '("booktitle" "publisher" "year")) '("The Book" "The Oxford University Press" "1999"))
  (check-equal? (hash-ref (work-fields (the "both")) "title") "On DNA & things")
  (check-equal? (plain-tex "\\v{S}koda \\c c \\o{} \\'{\\i} --- \\emph{x}~y") "\u0160koda \u00E7 \u00F8 \u00ED \u2014 x\u00A0y"))
(test-case "a file of CSL"
  (check-equal? (hash-ref (work-fields (the "csl")) "title") "A title \u00E9\U1F600")
  (check-equal? (read-bibliography "z.json" "[{\"id\": 1, ") '())
  (check-equal? (read-bibliography "z.json" "{\"a\": tru}") '()))
(test-case "a citation in each form"
  (check-equal? (words "[cite:@knuth]") "(Knuth 1984)")
  (check-equal? (words "[cite:see @knuth p. 5; also @both]") "(see Knuth 1984, p. 5; also Smith and Jones 2020)")
  (check-equal? (words "[cite:all;@knuth, 3;and *so* on]") "(all Knuth 1984, 3, and **so** on)")
  (check-equal? (words "[cite/t:@both p. 2] says") "Smith and Jones (2020, p. 2) says")
  (check-equal? (words "[cite/a:@part] [cite/na:@part] [cite/na/b:@part]") "M\u00FCller et al. (1999) 1999")
  (check-equal? (words "[cite//b:@who] [cite:@nobody] [cite:@ann1;@ann2]") "World Health Organization 2010 (*Anonymous thing* 2001) (Smith 2021a; Smith 2021b)"))
(test-case "the list of what is cited, by name"
  (check-equal? (words "[cite:@both] [cite/n:@csl;@part]\n\n* No :noexport:\n[cite:@who]\n* Works\n#+print_bibliography:\n")
                (string-append "(Smith and Jones 2020)\n\n# Works\n\nDoe, Jane. 2015. \u201CA title \u00E9\U1F600.\u201D *J* 4: 5\u20139.\n\n"
                               "M\u00FCller, J\u00E9r\u00F4me, Jan van der Berg, C. Lee, and R. Roe. 1999. \u201CA part.\u201D In *The Book*. The Oxford University Press.\n\n"
                               "Smith, Ann, and Bob Jones. 2020. \u201COn DNA & things.\u201D *Nature* 12 (3): 1\u201310. <https://doi.org/10.1000/x_y>")))
(test-case "by numbers, and in notes, which stand after the sign that ends the words"
  (check-equal? (words "#+cite_export: basic numeric\n[cite:@knuth;@both]\n\n#+print_bibliography:\n")
                "(1, 2)\n\n[1] Knuth, Donald E. 1984. *The TeXbook*. Addison-Wesley.\n\n[2] Smith, Ann, and Bob Jones. 2020. \u201COn DNA & things.\u201D *Nature* 12 (3): 1\u201310. <https://doi.org/10.1000/x_y>")
  (check-equal? (words "#+cite_export: basic author-year note\nA [cite:@knuth], b[fn:1].\n\n[fn:1] See [cite:@both].\n") "A,[^1] b[^2].\n\n[^1]: Knuth 1984.\n\n[^2]: See Smith and Jones 2020."))
(test-case "what is not there is said"
  (define e (markdown "#+bibliography: gone.bib\n#+cite_export: csl chicago.csl\n[cite:@who;@nowhere]\n"))
  (check-equal? (string-trim (exported-text e)) "(World Health Organization 2010; @nowhere)")
  (check-equal? (length (exported-missing e)) 3)
  (check-true (string-contains? (string-join (exported-missing e)) "gone.bib")))
(test-case "for LaTeX as text, or as a package has it"
  (check-equal? (tex-line "[cite:@nobody p. 2]" #rx"Anonymous") "(\\emph{Anonymous thing} 2001, p. 2)")
  (check-equal? (tex-line "#+cite_export: natbib\nx [cite:see @knuth p. 5]" #rx"^x") "x \\citep[see][p. 5]{knuth}")
  (check-equal? (tex-line "#+cite_export: natbib\nx [cite:see @knuth; @both p. 1]" #rx"^x") "x \\citetext{\\citealp[see][]{knuth}; \\citealp[p. 1]{both}}")
  (check-equal? (tex-line "#+cite_export: biblatex\nx [cite/t:@knuth 3;@both]" #rx"^x") "x \\textcites[][3]{knuth}[][]{both}")
  (check-equal? (tex-line "#+cite_export: biblatex\nx [cite//bc:@knuth;@both]" #rx"^x") "x \\Cite{knuth,both}")
  (define made (tex "#+cite_export: biblatex authoryear\n[cite:@knuth]\n\n#+print_bibliography: :keyword a,b\n"))
  (for ([w (in-list '("\\usepackage[style=authoryear]{biblatex}\n\\addbibresource{refs.bib}\n" "\\printbibliography[keyword=a,keyword=b]\n"))]) (check-true (string-contains? made w) w))
  (check-true (string-contains? (tex "#+cite_export: natbib\n[cite:@knuth]\n\n#+print_bibliography:\n") "\\bibliographystyle{plainnat}\n\\bibliography{refs}\n")))
