#lang racket/base
;; What an Org file becomes for LaTeX. It was compared with what Emacs writes (org/EMACS.md) and run through pdflatex; the cases here are what that showed.
(require rackunit racket/file racket/list racket/runtime-path racket/string "latex.rkt" "export.rkt" "parser.rkt")
(define-runtime-path files "files")
(define-runtime-path hostile "hostile")
(define known (hash "alpha" "\u03B1" "amp" "&" "eacute" "\u00E9" "Prime" "\u2033"))
(define (character name) (hash-ref known name #f))
(define settings (settings-with-entities default-settings (lambda (n) (and (character n) #t))))
(define (latex text) (exported-text (org->latex (read-document text settings) character)))
;; What stands between the table of contents and the end
(define (body text) (string-trim (second (regexp-match #rx"\\\\tableofcontents\n(.*)\\\\end{document}\n$" (latex text)))))
(define (lines . all) (string-join all "\n"))
(define-check (check-body org wanted)
  (define its (body org))
  (unless (string=? its wanted) (with-check-info (['given its] ['wanted wanted]) (fail-check))))

(test-case "marks, and signs that mean something to LaTeX"
  (check-body "*b* /i/ _u_ +s+ =v_#= x_1 y^{2} 5% & {a}...\n"
              "\\textbf{b} \\emph{i} \\uline{u} \\sout{s} \\texttt{v\\_\\#} x\\textsubscript{1} y\\textsuperscript{2} 5\\% \\& \\{a\\}\\ldots{}")
  (check-body "\\alpha{}s \\eacute \\Prime $x_1$ C:\\dir~\n" "\\(\\alpha\\)s \u00E9 \\(\\prime\\prime\\) \\(x_1\\) C:\\dir\\textasciitilde{}"))
(test-case "headings and what refers to them"
  (check-body "* TODO One :a:\nt\n** Two\n[[*One]]\n"
              (lines "\\section{{\\bfseries\\sffamily TODO} One\\hfill{}\\textsc{a}}" "\\label{sec:1}" "" "t" "" "\\subsection{Two}" "\\label{sec:2}" "" "\\ref{sec:1}"))
  (check-false (string-contains? (latex "* A :noexport:\nsecret\n") "secret"))
  (check-true (string-contains? (latex "#+OPTIONS: num:nil toc:nil\n* A\n") "\\section*{A}")))
(test-case "lists"
  (check-body "- [ ] a\n- [X] b\n" (lines "\\begin{itemize}" "\\item[{$\\square$}] a" "\\item[{$\\boxtimes$}] b" "\\end{itemize}"))
  (check-body "3. [@4] a\n4. b\n" (lines "\\begin{enumerate}" "\\setcounter{enumi}{3}" "\\item a" "\\item b" "\\end{enumerate}")))
(test-case "a table with a caption, and links"
  (check-body "#+CAPTION: Cap\n#+NAME: t\n| a | 1 |\n|---+---|\n| b_1 | 2 |\n\nSee [[t]] and [[https://e.com/a_b?x=1%20][the /site/]].\n"
              (lines "\\begin{table}[htbp]" "\\caption{\\label{tab:t}Cap}" "\\centering" "\\begin{tabular}{lr}" "a & 1\\\\[0pt]" "\\hline" "b\\textsubscript{1} & 2\\\\[0pt]"
                     "\\end{tabular}" "\\end{table}" "" "See \\ref{tab:t} and \\href{https://e.com/a\\_b?x=1\\%20}{the \\emph{site}}.")))
(test-case "a footnote keeps its paragraphs, and stands behind what may hold none"
  (check-body "a[fn:1] b\n\n[fn:1] One.\n\n  Two.\n" (lines "a\\footnote{One." "\\par" "Two.} b"))
  (check-body "* [fn:: n]\n" (lines "\\section[]{\\footnote{n}}" "\\label{sec:1}"))
  (check-body "+s[fn:: n]+\n" "\\sout{s\\footnotemark{}}\\footnotetext[1]{n}"))
(test-case "blocks"
  (check-body "#+begin_src python\nif x_1:\n  y\n#+end_src\n" (lines "\\begin{verbatim}" "if x_1:" "  y" "\\end{verbatim}"))
  (check-body "#+begin_verse\n a\n   b\n#+end_verse\n" (lines "\\begin{verse}" "a\\\\[0pt]" "\\hspace*{2em}b\\\\[0pt]" "\\end{verse}"))
  (check-body "#+LATEX: \\foo\n#+HTML: no\n\n@@latex:\\bar@@ @@html:n@@\n" (lines "\\foo" "" "\\bar"))
  (check-body "[[file:x.pdf]]\n" (lines "\\begin{center}" "\\includegraphics[width=.9\\linewidth]{x.pdf}" "\\end{center}")))
(test-case "what the file says about the document"
  (define made (latex "#+TITLE: T & U\n#+AUTHOR: A\n#+LATEX_CLASS: report\n#+LATEX_CLASS_OPTIONS: [a4paper]\n#+LATEX_HEADER: \\usepackage{x}\n"))
  (for ([w (in-list '("\\documentclass[a4paper]{report}" "\\usepackage{x}" "\\author{A}" "\\title{T \\& U}" "\\maketitle"))]) (check-true (string-contains? made w) w)))
(test-case "every sample ends, with its braces and environments in pairs where the file has no LaTeX of its own"
  (for* ([folder (in-list (list files hostile))] [f (in-list (directory-list folder #:build? #t))] #:when (regexp-match? #rx"[.]org$" (path->string f)))
    (define text (bytes->string/utf-8 (file->bytes f) #\?))
    (define made (latex text))
    (check-true (string-suffix? made "\\end{document}\n") (path->string f))
    (unless (regexp-match? #rx"\\\\|[$]|(?i:latex)|begin_" text)
      (define (count-of rx) (length (regexp-match* rx made)))
      (check-equal? (count-of #rx"\\\\begin{") (count-of #rx"\\\\end{") (path->string f)))))
