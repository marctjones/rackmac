#lang rackmac/part
;; The code of an Org file as files of its own, each block in the file that `:tangle` in its header names, as Emacs writes them (org-babel-tangle). Nothing is written or run here, and it
;; knows nothing of Rackmac.
(require racket/list racket/string "parser.rkt" "edits.rkt" "links.rkt" "code.rkt" "running.rkt")
(provide files-in)

;; name: of the Org file, without its ending. -> list of (list name text program?), in the order in which the file names them, and what is not in them, each a few words
(define (files-in d name)
  (define s (org-text-text d))
  (define tree (org-text-tree d))
  (define header (headers-of s tree))
  (define blocks (nodes-of tree 'src-block))
  (define filled (references-of s blocks header))
  (define left '())
  (define (without! words) (set! left (cons words left)))
  (define pieces                       ; (list file lines first-line apart? program?)
    (for*/list ([n (in-list (not-commented s tree))] [h (in-value (header n))]
                [file (in-value (file-of (hash-ref h ":tangle" "no") n name without!))] #:when file)
      (define (said key) (hash-ref h key ""))
      (define-values (lines unknown) (filled (without-labels s n (block-lines s n)) n 'write))
      (for ([u (in-list unknown)]) (without! (format "the code of \u201C~a\u201D, which no block has" u)))
      (unless (member (string-downcase (said ":comments")) '("" "no")) (without! "the comments that :comments asks for"))
      (define values-of (given d n (said ":var") without!))
      (define own (string-trim (string-join lines "\n") #px"(?:[ \t]*\n)+" #:repeat? #t))
      (define first-line (string-trim (said ":shebang") "\""))
      (list file
            (filter (lambda (l) l) (list (own-words (said ":prologue")) (and (pair? values-of) (string-join values-of "\n")) own (own-words (said ":epilogue"))))
            (and (not (string=? first-line "")) first-line)
            (not (string-ci=? (said ":padline") "no"))
            (or (not (string=? first-line "")) (regexp-match? #px"[1357]" (said ":tangle-mode"))))))
  (define files
    (for/list ([its (in-list (group-by first pieces))])
      (define start (ormap third its))
      (define lines-of-code (append* (for/list ([p (in-list its)] [i (in-naturals)]) (append (if (and (fourth p) (> i 0)) '("") '()) (second p)))))
      (list (first (first its)) (string-append (if start (string-append start "\n") "") (string-join lines-of-code "\n") "\n") (and (ormap fifth its) #t))))
  (values files (remove-duplicates (reverse left))))
(define (own-words w) (let ([its (string-trim w "\"")]) (and (not (string=? its "")) its)))

(define (not-commented s tree)
  (append* (for/list ([c (in-list (node-children tree))])
             (cond [(eq? (node-type c) 'headline) (if (or (fifth (node-facts c)) (commented? s c)) '() (not-commented s c))] [else (nodes-of c 'src-block)]))))

;; -> the name of its file, or #f for none
(define (file-of asked n name without!)
  (define words (string-trim (string-trim asked) "\""))
  (define language (and (pair? (node-facts n)) (first (node-facts n))))
  (cond [(member words '("no" "")) #f]
        [(regexp-match? #px"^\\(" words) (without! "a block whose file is worked out in Emacs Lisp") #f]
        [(not (string=? words "yes")) words]
        [(not language) (without! "a block with :tangle yes that says no language") #f]
        [else (string-append name "." (hash-ref endings (string-downcase language) language))]))
(define endings
  (hash "python" "py" "python3" "py" "racket" "rkt" "emacs-lisp" "el" "elisp" "el" "shell" "sh" "bash" "sh" "zsh" "sh" "javascript" "js" "typescript" "ts" "ruby" "rb" "perl" "pl" "haskell" "hs" "rust" "rs"
        "c++" "cpp" "clojure" "clj" "latex" "tex" "markdown" "md" "ocaml" "ml" "scheme" "scm" "lisp" "lisp" "julia" "jl" "kotlin" "kt" "csharp" "cs" "fortran" "f90" "yaml" "yaml" "matlab" "m" "octave" "m" "text" "txt"))

;; With the switch -r the names of lines, `(ref:here)`, are not part of the code.
(define (without-labels s n lines)
  (if (regexp-match? #px"(?mi:^[ \t]*#\\+begin_src[^\r\n:]*[ \t]-r(?:[ \t]|\r?$))" (substring s (node-begin n) (node-end n)))
      (for/list ([l (in-list lines)]) (regexp-replace #px"[ \t]*\\(ref:[-A-Za-z0-9_ ]+\\)[ \t]*$" l ""))
      lines))

;; The lines that give the names of `:var` their values
(define (given d n words without!)
  (define language (string-downcase (or (and (pair? (node-facts n)) (first (node-facts n))) "")))
  (define its (if (string=? words "") '() (variables d words)))
  (define shell? (member language '("sh" "bash" "shell" "zsh")))
  (define (no) (without! "the values that :var gives") '())
  (cond [(string? its) (no)]
        [(null? its) '()]
        [(equal? (language-of n) "python") (for/list ([v (in-list its)]) (string-append (car v) "=" (as-python (cdr v))))]
        [(equal? (language-of n) "racket") (for/list ([v (in-list its)]) (format "(define ~a ~a)" (car v) (as-racket (cdr v))))]
        [(and shell? (andmap (lambda (v) (or (string? (cdr v)) (number-value? (cdr v)))) its))
         (for/list ([v (in-list its)]) (string-append (car v) "='" (string-replace (if (string? (cdr v)) (cdr v) (second-of-number (cdr v))) "'" "'\"'\"'") "'"))]
        [else (no)]))
