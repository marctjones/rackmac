#lang rackmac/part
;; What a block of code needs in each language that Rackmac runs: how a value of `:var` is written there, and what stands around the block so that its value is printed. Nothing runs here,
;; and all that is added is text, so that whoever is asked whether the code may run reads all of it.
;; A value is a number as (number words), a text, or a list of these; a table whose head counts begins with (head name ...).
(require racket/list racket/string "parser.rkt")
(provide language-of language-title shell? given for-value none-in as-python as-racket number-value? in-single-quotes in-lines)

;; What the first line of a block calls it -> the language, or #f
(define (language-of n) (and (pair? (node-facts n)) (first (node-facts n)) (hash-ref names (string-downcase (first (node-facts n))) #f)))
(define names
  (hash "python" "python" "python3" "python" "racket" "racket" "js" "javascript" "javascript" "javascript" "ruby" "ruby" "perl" "perl" "r" "r"
        "sh" "sh" "bash" "bash" "zsh" "zsh" "shell" "shell"))
(define (language-title) "Python, JavaScript, Ruby, Perl, R, Racket and shells")
(define (shell? language) (and (member language '("sh" "bash" "zsh" "shell")) #t))

;; ------------------------------------------------------------------------------------------------ values

(define (number-value? v) (and (pair? v) (eq? (first v) 'number)))
(define (head? v) (and (pair? v) (eq? (first v) 'head)))
(define (words-of v) (if (number-value? v) (second v) v))
(define (plain-number v) (regexp-replace #px"[.]$" (regexp-replace #px"^([-+]?)0+(?=[0-9])" (second v) "\\1") ".0"))
(define (escaped text pairs) (for/fold ([t text]) ([p (in-list pairs)]) (string-replace t (first p) (second p))))
(define (in-quotes text [more '()]) (string-append "\"" (escaped text (append '(("\\" "\\\\") ("\"" "\\\"") ("\n" "\\n") ("\r" "\\r") ("\t" "\\t")) more)) "\""))
(define (written v text) (cond [(number-value? v) (plain-number v)] [(string? v) (text v)] [else (string-append "[" (string-join (map (lambda (x) (written x text)) v) ", ") "]")]))

(define (as-python v)
  (cond [(number-value? v) (regexp-replace #px"^([-+]?)0+(?=[0-9])" (second v) "\\1")] [(string? v) (in-quotes v)] [else (string-append "[" (string-join (map as-python v) ", ") "]")]))
(define (as-racket v)
  (cond [(number-value? v) (regexp-replace #px"[.]$" (second v) ".0")] [(string? v) (in-quotes v)] [else (string-append "(list" (string-append* (map (lambda (x) (string-append " " (as-racket x))) v)) ")")]))
(define (as-ruby v) (written v (lambda (s) (in-quotes s '(("#" "\\#"))))))     ; "#{...}" would run
(define (as-perl v) (if (or (string? v) (number-value? v)) (string-append "'" (escaped (words-of v) '(("\\" "\\\\") ("'" "\\'"))) "'") (string-append "[" (string-join (map as-perl v) ", ") "]")))

;; R: a table or a list is a data frame, whose columns have the names in the head
(define (as-r v)
  (cond
    [(number-value? v) (r-number v)]
    [(string? v) (in-quotes v)]
    [else
     (define-values (names rows) (if (and (pair? v) (head? (first v))) (values (rest (first v)) (rest v)) (values '() v)))
     (define lines (for/list ([r (in-list rows)]) (if (or (string? r) (number-value? r)) (list r) r)))
     (define columns
       (for/list ([i (in-range (apply max 1 (map length (cons names lines))))])
         (define cells (for/list ([l (in-list lines)]) (if (< i (length l)) (list-ref l i) "")))
         (define numbers? (andmap (lambda (c) (or (number-value? c) (equal? c ""))) cells))
         (string-append (in-quotes (if (and (< i (length names)) (not (string=? "" (list-ref names i)))) (list-ref names i) (format "V~a" (add1 i))))
                        " = c(" (string-join (for/list ([c (in-list cells)]) (cond [(not numbers?) (in-quotes (words-of c))] [(equal? c "") "NA"] [else (r-number c)])) ", ") ")")))
     (string-append "data.frame(" (string-join columns ", ") ")")]))
(define (r-number v) (if (regexp-match? #px"^[-+]?[0-9]{1,9}$" (second v)) (string-append (plain-number v) "L") (plain-number v)))

;; A shell has only texts: a table has a tab between its cells. bash has it as an array, by the first cell of each row when there are more, which its own 3.2 on a Mac cannot.
(define (in-single-quotes text) (string-append "'" (string-replace text "'" "'\"'\"'") "'"))
(define (in-lines v) (cond [(or (string? v) (number-value? v)) (words-of v)] [else (string-join (for/list ([r (in-list v)]) (if (or (string? r) (number-value? r)) (words-of r) (string-join (map words-of r) "\t"))) "\n")]))
(define (shell-lines language name v)
  (define (one? r) (or (string? r) (number-value? r)))
  (define (quoted w) (in-single-quotes (words-of w)))
  (cond
    [(or (one? v) (not (string=? language "bash"))) (list (string-append name "=" (in-single-quotes (in-lines v))))]
    [(andmap (lambda (r) (or (one? r) (null? (rest r)))) v)
     (list (string-append "declare -a " name "=(" (string-join (for/list ([r (in-list v)]) (quoted (if (one? r) r (first r)))) " ") ")"))]
    [else
     (cons (string-append "declare -A " name)
           (for/list ([r (in-list v)]) (string-append name "[" (quoted (first r)) "]=" (in-single-quotes (string-join (map words-of (rest r)) "\n")))))]))

;; all: list of (name . value) -> the lines that give them
(define (given language all)
  (append*
   (for/list ([v (in-list all)])
     (define-values (name its) (values (car v) (cdr v)))
     (define (line start as end) (list (string-append start name "=" (as its) end)))
     (cond [(shell? language) (shell-lines language name its)]
           [else (case language
                   [("python") (line "" as-python "")]
                   [("racket") (list (format "(define ~a ~a)" name (as-racket its)))]
                   [("javascript") (line "var " as-python* ";")]
                   [("ruby") (line "" as-ruby "")]
                   [("perl") (line "my $" as-perl ";")]
                   [("r") (list (string-append name " <- " (as-r its)))]
                   [else '()])]))))
(define (as-python* v) (written v in-quotes))

;; ------------------------------------------------------------------------------------------------ the value of a block

;; Org takes such a block for the body of a function. -> the text that runs it and prints what it gives, and nothing that it prints itself (in JavaScript that too, as in Emacs);
;; or #f for a language whose block gives what it prints. heads?: the names of columns go before a table.
(define (for-value language lines heads?)
  (define (around before after) (string-append before "\n" (string-join lines "\n") "\n" after))
  (case language
    [("python") (around "def main():" (string-append "\n" python-end))]
    [("javascript") (around "function main() {" (string-append "}\n" javascript-end))]
    [("ruby") (around "def main()" (string-append "end\n" ruby-end))]
    [("perl") (around "sub main {" (string-append "}\n" perl-end))]
    [("r") (around "main <- function() {" (string-append "}\n" (r-end heads?)))]
    [else #f]))
(define python-end "import contextlib, io\nwith contextlib.redirect_stdout(io.StringIO()):\n    value = main()\nprint(value)")
(define javascript-end
  "const value = main();\nconsole.log(typeof value === \"string\" ? value : require(\"util\").inspect(value, { depth: null, maxArrayLength: null, maxStringLength: null }));")
(define ruby-end
  "require \"stringio\"\nbegin\n  $stdout = StringIO.new\n  value = main()\nensure\n  $stdout = STDOUT\nend\nputs(value.is_a?(String) ? value : value.inspect)")
(define perl-end
  (string-append "open(my $shown, '>&', \\*STDOUT); close(STDOUT); open(STDOUT, '>', \\my $unseen);\n"
                 "sub listed {\n  my $v = shift;\n  return '[' . join(', ', map { listed($_) } @$v) . ']' if ref $v eq 'ARRAY';\n"
                 "  $v = '' unless defined $v;\n  return $v if $v =~ /^-?\\d+(\\.\\d+)?$/;\n  $v =~ s/([\\\\'])/\\\\$1/g;\n  $v =~ s/\\n/\\\\n/g;\n  return \"'$v'\";\n}\n"
                 "my $value = main();\nprint {$shown} (ref $value eq 'ARRAY' ? listed($value) : defined $value ? $value : '', \"\\n\");"))
(define (r-end heads?)
  (string-append "invisible(capture.output(value <- main()))\n"
                 "if (!is.null(value)) tryCatch(\n"
                 "  write.table(value, sep = \"\\t\", na = \"\", quote = FALSE, row.names = FALSE, col.names = " (if heads? "TRUE" "FALSE") "),\n"
                 "  error = function(e) print(value))"))

;; What a list has for nothing, which between the rows of a table is a line
(define (none-in language) (case language [("python") "None"] [("ruby") "nil"] [("javascript") "null"] [else #f]))
