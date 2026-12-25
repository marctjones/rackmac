#lang racket/base
;; One scanner for the languages whose comments, quotes and words are told apart by how they start, and one for tags.
(require racket/list racket/string "marks.rkt")
(provide python-spans json-spans shell-spans sql-spans css-spans javascript-spans html-spans)

;; lines: what starts a comment to the end of the line. blocks: (open close) of the others. quotes: (open close escape one-line?), the longest first.
;; part?: whether a character belongs to a word. word: is given the text, where a word starts and ends, and gives its kind or #f.
;; special: is given the text and a place that is in no word, and gives (list from to kind), or #f: asked before anything else.
(define (scan s #:lines [lines '()] #:blocks [blocks '()] #:quotes [quotes '()] #:part? [part? word-char?] #:word [word (lambda (_s _from _to) #f)] #:special [special (lambda (_s _i) #f)])
  (define n (string-length s))
  (define (word-end i) (if (and (< i n) (part? (string-ref s i))) (word-end (add1 i)) i))
  (define (number-end i)
    (cond [(>= i n) i]
          [(or (word-char? (string-ref s i)) (char=? (string-ref s i) #\%)) (number-end (add1 i))]
          [(and (char=? (string-ref s i) #\.) (< (add1 i) n) (char-numeric? (string-ref s (add1 i)))) (number-end (add1 i))]
          [(and (memv (string-ref s i) '(#\+ #\-)) (memv (string-ref s (sub1 i)) '(#\e #\E)) (< (add1 i) n) (char-numeric? (string-ref s (add1 i)))) (number-end (add1 i))]
          [else i]))
  (define (opening of i) (findf (lambda (o) (at? s i (first o))) of))
  (let loop ([i 0] [spans '()])
    (cond
      [(>= i n) (reverse spans)]
      [(char-whitespace? (string-ref s i)) (loop (add1 i) spans)]
      [(special s i) => (lambda (its) (loop (max (add1 i) (second its)) (if (third its) (cons its spans) spans)))]
      [(ormap (lambda (l) (at? s i l)) lines) (let ([to (line-end s i)]) (loop to (cons (list i to 'comment) spans)))]
      [(opening blocks i) => (lambda (b) (let ([to (after s (+ i (string-length (first b))) (second b))]) (loop to (cons (list i to 'comment) spans))))]
      [(opening quotes i)
       => (lambda (q)
            (define to (after s (+ i (string-length (first q))) (second q) #:escape (third q) #:one-line? (fourth q)))
            (define kind (word s i to))         ; a key can be in quotes
            (loop to (cons (list i to (if (eq? kind 'name) 'name 'string)) spans)))]
      [(char-numeric? (string-ref s i)) (let ([to (number-end i)]) (loop to (cons (list i to 'constant) spans)))]
      [(part? (string-ref s i))
       (define to (word-end i))
       (define kind (word s i to))
       (loop to (if kind (cons (list i to kind) spans) spans))]
      [else (loop (add1 i) spans)])))

(define (words . lines) (for*/hash ([l (in-list lines)] [w (in-list (string-split l))]) (values w #t)))
(define ((by-list keywords constants [fold values]) s from to)
  (define w (fold (substring s from (min to (+ from 30)))))
  (cond [(hash-ref keywords w #f) 'keyword] [(hash-ref constants w #f) 'constant] [else #f]))
;; The first character from i on that is no blank, or #f.
(define (next-char s i) (for/first ([c (in-string s (min i (string-length s)))] #:unless (char-whitespace? c)) c))

;; ---- Python -----------------------------------------------------------------------------------------

(define python-word
  (by-list (words "and as assert async await break class continue def del elif else except finally for from global if import in is lambda match nonlocal not or pass raise return try while with yield")
           (words "True False None self")))
(define python-quotes '(("\"\"\"" "\"\"\"" #\\ #f) ("'''" "'''" #\\ #f) ("\"" "\"" #\\ #t) ("'" "'" #\\ #t)))
(define (python-spans s)
  (define n (string-length s))
  (define (special s i)
    (define c (string-ref s i))
    (cond
      [(and (char=? c #\@) (for/and ([k (in-range (sub1 i) -1 -1)] #:break (char=? (string-ref s k) #\newline)) (char-whitespace? (string-ref s k))))
       (list i (let loop ([k (add1 i)]) (if (and (< k n) (or (word-char? (string-ref s k)) (char=? (string-ref s k) #\.))) (loop (add1 k)) k)) 'keyword)]
      ;; letters before a quote, as in rb"..."
      [(memv (char-downcase c) '(#\r #\b #\f #\u))
       (define at (if (and (< (add1 i) n) (memv (char-downcase (string-ref s (add1 i))) '(#\r #\b #\f))) (+ i 2) (add1 i)))
       (define q (and (or (zero? i) (not (word-char? (string-ref s (sub1 i))))) (findf (lambda (q) (at? s at (first q))) python-quotes)))
       (and q (list i (after s (+ at (string-length (first q))) (second q) #:escape #\\ #:one-line? (fourth q)) 'string))]
      [else #f]))
  (scan s #:lines '("#") #:quotes python-quotes #:word python-word #:special special))

;; ---- JSON and JavaScript ----------------------------------------------------------------------------

(define json-constants (words "true false null"))
(define (json-spans s)
  (scan s #:quotes '(("\"" "\"" #\\ #t))
        #:word (lambda (s from to)
                 (cond [(char=? (string-ref s from) #\") (and (eqv? (next-char s to) #\:) 'name)]
                       [else (and (hash-ref json-constants (substring s from (min to (+ from 30))) #f) 'constant)]))))

(define javascript-word
  (by-list (words "async await break case catch class const continue debugger default delete do else export extends finally for from function if import in instanceof interface let new of return static super switch throw try type typeof var void while with yield")
           (words "true false null undefined NaN Infinity this")))
(define (javascript-spans s)
  (scan s #:lines '("//") #:blocks '(("/*" "*/")) #:quotes '(("`" "`" #\\ #f) ("\"" "\"" #\\ #t) ("'" "'" #\\ #t)) #:word javascript-word
        #:part? (lambda (c) (or (word-char? c) (char=? c #\$)))))

;; ---- the shell --------------------------------------------------------------------------------------

(define shell-word
  (by-list (words "case coproc do done elif else esac fi for function if in select then until while time alias cd declare echo eval exec exit export local read readonly return set shift source test trap typeset unset")
           (words "true false")))
(define (shell-spans s)
  (define n (string-length s))
  (define (special s i)
    (define c (string-ref s i))
    (define (before) (if (zero? i) #\newline (string-ref s (sub1 i))))
    (cond
      [(char=? c #\\) (list i (min n (+ i 2)) #f)]
      ;; $# and ${x#y} have none
      [(char=? c #\#) (if (or (char-whitespace? (before)) (memv (before) '(#\; #\( #\&))) (list i (line-end s i) 'comment) (list i (add1 i) #f))]
      [(char=? c #\$)
       (cond [(at? s i "${") (list i (after s i "}" #:one-line? #t) 'constant)]
             [(and (< (add1 i) n) (word-char? (string-ref s (add1 i)))) (list i (let loop ([k (add1 i)]) (if (and (< k n) (word-char? (string-ref s k))) (loop (add1 k)) k)) 'constant)]
             [(and (< (add1 i) n) (memv (string-ref s (add1 i)) '(#\@ #\* #\# #\? #\$ #\!))) (list i (+ i 2) 'constant)]
             [else #f])]
      ;; <<WORD: the lines below it, to one that has only WORD
      [(and (at? s i "<<") (not (at? s i "<<<")) (not (char=? (before) #\<)) (regexp-match #px"^<<-?[ \t]*(['\"\\\\]?)([[:alpha:]_][[:alnum:]_]*)" (substring s i (min n (+ i 80)))))
       => (lambda (m)
            (define ending (third m))
            (define first-line (line-end s i))
            (let look ([at (add1 first-line)])
              (cond [(>= at n) (list i (min n (+ i (string-length (first m)))) 'keyword)]        ; no such line: then it is not one
                    [(string=? (string-trim (substring s at (line-end s at))) ending) (list i (line-end s at) 'string)]
                    [else (look (add1 (line-end s at)))])))]
      [else #f]))
  (scan s #:quotes '(("\"" "\"" #\\ #f) ("'" "'" #f #f) ("`" "`" #\\ #f)) #:word shell-word #:special special #:part? (lambda (c) (or (word-char? c) (char=? c #\-)))))

;; ---- SQL --------------------------------------------------------------------------------------------

(define sql-word
  (by-list (words "add all alter and any as asc begin between by cascade case check column commit constraint create cross database default delete desc distinct drop else end except exists fetch foreign from full function"
                  "grant group having if in index inner insert intersect into is join key left like limit natural not offset on or order outer over partition primary procedure references replace returning returns revoke right rollback select set"
                  "table temporary then to transaction trigger truncate union unique update using values view when where with"
                  "bigint boolean char date decimal double float int integer numeric real smallint text time timestamp varchar")
           (words "null true false") string-foldcase))
(define (sql-spans s)
  (scan s #:lines '("--") #:blocks '(("/*" "*/")) #:quotes '(("'" "'" #f #f) ("\"" "\"" #f #t) ("`" "`" #f #t)) #:word sql-word))

;; ---- CSS --------------------------------------------------------------------------------------------

(define (css-part? c) (or (word-char? c) (char=? c #\-)))
;; A property has its value and then ; or } behind it, and a selector such as a:hover has {.
(define (property? s to)
  (and (eqv? (next-char s to) #\:)
       (not (eqv? #\{ (for/first ([c (in-string s to (min (string-length s) (+ to 400)))] #:when (memv c '(#\; #\} #\{))) c)))))
(define (css-spans s)
  (define n (string-length s))
  (define (special s i)
    (case (string-ref s i)
      [(#\@) (list i (let loop ([k (add1 i)]) (if (and (< k n) (css-part? (string-ref s k))) (loop (add1 k)) k)) 'keyword)]
      [(#\#) (let ([m (regexp-match #px"^#(?:[0-9a-fA-F]{8}|[0-9a-fA-F]{6}|[0-9a-fA-F]{3,4})(?![[:alnum:]_-])" (substring s i (min n (+ i 12))))])
               (and m (list i (+ i (string-length (first m))) 'constant)))]
      [else #f]))
  (scan s #:blocks '(("/*" "*/")) #:quotes '(("\"" "\"" #\\ #t) ("'" "'" #\\ #t)) #:part? css-part? #:special special
        #:word (lambda (s from to) (and (css-part? (string-ref s from)) (property? s to) 'name))))

;; ---- HTML -------------------------------------------------------------------------------------------

(define (html-spans s)
  (define n (string-length s))
  (define (name-char? c) (or (css-part? c) (char=? c #\:)))
  (define (name-end i) (if (and (< i n) (name-char? (string-ref s i))) (name-end (add1 i)) i))
  ;; what is in <script> and <style>, to the tag that ends it
  (define (inside i tag)
    (define ending (string-append "</" tag))
    (let loop ([k i]) (cond [(>= k n) n] [(and (char=? (string-ref s k) #\<) (<= (+ k (string-length ending)) n) (string-ci=? (substring s k (+ k (string-length ending))) ending)) k] [else (loop (add1 k))])))
  (define (moved spans by) (map (lambda (p) (list (+ by (first p)) (+ by (second p)) (third p))) spans))
  (let loop ([i 0] [spans '()])
    (cond
      [(>= i n) (reverse spans)]
      [(at? s i "<!--") (let ([to (after s (+ i 4) "-->")]) (loop to (cons (list i to 'comment) spans)))]
      [(and (char=? (string-ref s i) #\<) (< (add1 i) n) (or (char-alphabetic? (string-ref s (add1 i))) (memv (string-ref s (add1 i)) '(#\/ #\! #\?))))
       (define from (if (char-alphabetic? (string-ref s (add1 i))) (add1 i) (+ i 2)))
       (define to (name-end from))
       (define tag (string-foldcase (substring s from to)))
       (let attribute ([i (max to (add1 i))] [spans (if (< from to) (cons (list from to 'keyword) spans) spans)])
         (cond
           [(>= i n) (loop i spans)]
           [(char=? (string-ref s i) #\>)
            (cond [(and (member tag '("script" "style")) (not (char=? (string-ref s (sub1 from)) #\/)))
                   (define end (inside (add1 i) tag))
                   (loop end (append (reverse (moved ((if (string=? tag "style") css-spans javascript-spans) (substring s (add1 i) end)) (add1 i))) spans))]
                  [else (loop (add1 i) spans)])]
           [(char=? (string-ref s i) #\<) (loop i spans)]       ; a tag that was not ended
           [(memv (string-ref s i) '(#\" #\')) (let ([end (after s (add1 i) (string (string-ref s i)))]) (attribute end (cons (list i end 'string) spans)))]
           [(name-char? (string-ref s i)) (let ([end (name-end i)]) (attribute end (cons (list i end (if (char=? (string-ref s (sub1 i)) #\=) 'string 'name)) spans)))]
           [else (attribute (add1 i) spans)]))]
      [(char=? (string-ref s i) #\&)
       (define m (regexp-match #px"^&(?:#?[[:alnum:]]{1,31});" (substring s i (min n (+ i 40)))))
       (if m (loop (+ i (string-length (first m))) (cons (list i (+ i (string-length (first m))) 'constant) spans)) (loop (add1 i) spans))]
      [else (loop (add1 i) spans)])))
