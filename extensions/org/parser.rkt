#lang rackmac/part
;; Reads Org text: written from the syntax description at https://orgmode.org/worg/org-syntax.html and from what Emacs
;; answers for files of our own (tests/). Nobody who works on this opens Org's own code.
;;
;; A document is a list of chunks: the text before the first heading, then each heading with what is under it up to the
;; next one. A heading is known by its line alone, so a chunk is read without the others. Positions in a chunk count
;; from its start.
(require racket/list racket/string)
(provide (struct-out node) (struct-out settings) settings-todo settings-done (struct-out chunk) (struct-out org-text)
         default-settings chunk-nodes org-text-edit org-text-text read-document org-text-tree each-heading whole-headings split-chunks read-chunk text-settings settings-with-entities node-shift line-end)

;; type: symbol. begin, end: with the blank lines or spaces after it. inside, inside-end: its contents, or #f.
;; blank: how many blank lines (an element) or spaces (an object) stand after it. facts: a list, by type.
(struct node (type begin end inside inside-end blank facts children) #:transparent)

;; What stands elsewhere in the file and changes how a line is read.
;; states: the sequences of a task's states, each as (list words-of-open-ones words-of-done-ones). links: words before a colon that make a link. abbreviations: name -> address.
;; radio: texts of radio targets. entity?: is this a named character.
;; base: the settings from before the file was read, or #f.
(struct settings (states links abbreviations radio entity? base))
(define link-types
  '("shell" "news" "mailto" "https" "http" "ftp" "help" "shortdoc" "file" "elisp" "doi" "w3m" "bbdb" "bibtex" "docview" "gnus" "info" "irc" "mhe" "rmail" "eww"
            "id" "file+sys" "file+emacs"))
(define (settings-todo s) (append* (map append* (settings-states s))))
(define (settings-done s) (append* (map cadr (settings-states s))))
(define default-settings (settings '((("TODO") ("DONE"))) link-types (hash) '() (lambda (name) #f) #f))

;; s, and which names mean a character.
(define (settings-with-entities s entity?) (settings (settings-states s) (settings-links s) (settings-abbreviations s) (settings-radio s) entity? (settings-base s)))

;; level: 0 for the text before the first heading. head: what is read of its first lines: the heading with its planning and
;; property drawer, or the file's own drawer. start: where its elements begin. body: the elements after that.
;; radio?: whether <<< stands in it.
(struct chunk (text level head start body radio?))
(struct org-text (settings chunks))
;; An element of a body. Its node counts from its own start, so an edit before it changes nothing in it. size: its length.
;; reach: how far it was looked at, from its start.
(struct piece (node size reach))

;; ------------------------------------------------------------------------------------------------ characters

(define (space? c) (or (char=? c #\space) (char=? c #\tab)))
(define (white? c) (or (space? c) (char=? c #\newline) (char=? c #\return)))
(define (word? c) (or (char-alphabetic? c) (char-numeric? c)))
;; Whether c joins the word after it. Between Chinese, Japanese or Korean and Latin letters Emacs sees the edge of a word.
(define (link-word? c) (or (and (word? c) (not (char<? #\u2E7F c #\uFFDD))) (memv c '(#\' #\$ #\%))))
(define (gap? c) (or (char-whitespace? c) (char=? c #\u200B)))
(define (before-mark? c) (or (gap? c) (memv c '(#\- #\( #\{ #\' #\"))))
(define (after-mark? c) (or (gap? c) (memv c '(#\- #\. #\, #\; #\: #\! #\? #\' #\) #\} #\[ #\" #\\))))
(define (skip-spaces s i end) (if (and (< i end) (space? (string-ref s i))) (skip-spaces s (add1 i) end) i))
(define (skip-white s i end) (if (and (< i end) (white? (string-ref s i))) (skip-white s (add1 i) end) i))
(define (back-over-spaces s i start) (if (and (> i start) (space? (string-ref s (sub1 i)))) (back-over-spaces s (sub1 i) start) i))
(define (back-over-white s i start) (if (and (> i start) (white? (string-ref s (sub1 i)))) (back-over-white s (sub1 i) start) i))
(define (line-end s i end) (if (and (< i end) (not (char=? (string-ref s i) #\newline))) (line-end s (add1 i) end) i))
(define (at? s i end word)
  (define n (string-length word))
  (and (<= (+ i n) end)
       (let loop ([k 0]) (or (= k n) (and (char=? (string-ref s (+ i k)) (string-ref word k)) (loop (add1 k)))))))
;; Where `word` starts at or after i, or #f.
(define (find s i end word) (cond [(> (+ i (string-length word)) end) #f] [(at? s i end word) i] [else (find s (add1 i) end word)]))
(define (matched rx s i end) (regexp-match-positions rx s i end))
(define (group s m k) (define p (list-ref m k)) (and p (substring s (car p) (cdr p))))
;; The place after the bracket that closes the one at i, or #f.
(define (closing s i end open close [deepest 1000000])
  (let loop ([k i] [depth 0])
    (cond [(>= k end) #f]
          [(char=? (string-ref s k) open) (and (< depth deepest) (loop (add1 k) (add1 depth)))]
          [(char=? (string-ref s k) close) (if (= depth 1) (add1 k) (loop (add1 k) (sub1 depth)))]
          [else (loop (add1 k) depth)])))


;; The same for what follows _ or ^. Emacs allows brackets three deep, and in the second row either all of them hold
;; brackets or none does. The syntax description does not say so.
(define (script-end s i end open close)
  (define e (closing s i end open close 3))
  (and e
       (let loop ([k (add1 i)] [depth 1] [holds '()])          ; holds: for each bracket of the second row, whether it holds one
         (cond [(= k (sub1 e)) (or (null? holds) (andmap values holds) (not (ormap values holds)))]
               [(char=? (string-ref s k) open) (loop (add1 k) (add1 depth) (if (= depth 1) (cons #f holds) (cons #t (cdr holds))))]
               [(char=? (string-ref s k) close) (loop (add1 k) (sub1 depth) holds)]
               [else (loop (add1 k) depth holds)]))
       e))
;; Where a link without brackets around it ends whose path starts at i, or #f. Brackets come in pairs, at most two deep,
;; of any kind; the last character is of a word, a dash, a slash or a closed pair.
(define (path-end s i end)
  (let loop ([k i] [depth 0] [good #f])
    (define c (if (< k end) (string-ref s k) #\space))
    (cond [(char-whitespace? c) good]
          [(memv c '(#\( #\[ #\<)) (if (< depth 2) (loop (add1 k) (add1 depth) good) good)]
          [(memv c '(#\) #\] #\>)) (if (> depth 0) (loop (add1 k) (sub1 depth) (if (= depth 1) (add1 k) good)) good)]
          [(> depth 0) (loop (add1 k) depth good)]
          [(or (word? c) (memv c '(#\- #\/))) (loop (add1 k) 0 (add1 k))]
          [else (loop (add1 k) 0 good)])))

;; ------------------------------------------------------------------------------------------------ lines

;; The starts of the lines of s, and at the end its length once more.
(define (line-starts s)
  (define n (string-length s))
  (define starts
    (let loop ([i 0] [acc '(0)])
      (cond [(= i n) acc]
            [(char=? (string-ref s i) #\newline) (loop (add1 i) (cons (add1 i) acc))]
            [else (loop (add1 i) acc)])))
  (list->vector (reverse (if (= (car starts) n) starts (cons n starts)))))

;; A text as it is read: a line that ends as in Windows ends with a space instead, which means nothing there. So every place stays the same.
;; Looked for a character at a time, which takes less than a regular expression does.
(define (as-read s)
  (define last (sub1 (string-length s)))
  (define (windows-end? i) (and (char=? (string-ref s i) #\return) (< i last) (char=? (string-ref s (add1 i)) #\newline)))
  (if (for/or ([i (in-range last)]) (windows-end? i))
      (build-string (add1 last) (lambda (i) (if (windows-end? i) #\space (string-ref s i))))
      s))
;; What reading a chunk goes by. hints: for a kind of ending, the first line from which on there is none.
(struct source (s starts settings hints reach))   ; reach: a box, the last line that was looked at
(define (start-of src k) (vector-ref (source-starts src) k))
(define (end-of src k)                 ; without its newline
  (define e (start-of src (add1 k)))
  (if (and (> e (start-of src k)) (char=? (string-ref (source-s src) (sub1 e)) #\newline)) (sub1 e) e))
(define (blank? src k) (= (skip-white (source-s src) (start-of src k) (end-of src k)) (end-of src k)))
(define (skip-blank src k hi) (if (and (< k hi) (blank? src k)) (skip-blank src (add1 k) hi) k))
(define (match-line rx src k) (matched rx (source-s src) (start-of src k) (end-of src k)))
;; The first line in [k, hi) that rx matches, or #f. `key` names rx.
(define (find-line src key rx k hi)
  (define none (hash-ref (source-hints src) key #f))
  (define (looked-to! i) (when (> i (unbox (source-reach src))) (set-box! (source-reach src) i)))
  (cond [(and none (>= k (car none)) (<= hi (cdr none))) (looked-to! hi) #f]
        [else
         (define found (let loop ([i k]) (cond [(>= i hi) #f] [(match-line rx src i) i] [else (loop (add1 i))])))
         (looked-to! (or found hi))
         (unless found (hash-set! (source-hints src) key (cons k hi)))
         found]))
(define (indentation src k)
  (define s (source-s src))
  (let loop ([i (start-of src k)] [column 0])
    (cond [(= i (end-of src k)) column]
          [(char=? (string-ref s i) #\space) (loop (add1 i) (add1 column))]
          [(char=? (string-ref s i) #\tab) (loop (add1 i) (* 8 (add1 (quotient column 8))))]
          [else column])))

;; ------------------------------------------------------------------------------------------------ elements

(define affiliated-rx #px"^[ \t]*#\\+(?i:(caption|results)(\\[.*\\])?|data|header|headers|name|plot|srcname|tblname|label|result|source|resname|attr_[-_A-Za-z0-9]+):")
(define keyword-rx #px"^[ \t]*#\\+([^\\s\u00A0]+):(.*)$")
(define begin-rx #px"^[ \t]*#\\+(?i:begin)_(\\S+)")
(define dynamic-rx #px"^[ \t]*#\\+(?i:begin):[ \t]*(\\S+)")
(define dynamic-end-rx #px"^[ \t]*#\\+(?i:end):?[ \t]*$")
(define drawer-rx #px"^[ \t]*:((?:[-_$%']|\\p{L}|\\p{N})+):[ \t]*$")
(define end-rx #px"^[ \t]*:(?i:end):[ \t]*$")
(define property-rx #px"^[ \t]*:(\\S+):(?:[ \t]+(.*?))?[ \t]*$")
(define item-rx #px"^([ \t]*)([-+*]|[0-9]+[.)])(?:([ \t]+)|$)")
(define footnote-rx #px"^\\[fn:((?:[-_$%']|\\p{L}|\\p{N})+)\\]")
(define environment-rx #px"^[ \t]*\\\\begin\\{([A-Za-z0-9*]+)\\}")
(define clock-rx #px"^[ \t]*(?i:clock):[ \t]*(\\[.*?)?(?:[ \t]*=>[ \t]+\\d+:\\d\\d)?[ \t]*$")
(define planning-rx #px"^[ \t]*(?i:DEADLINE|SCHEDULED|CLOSED):")
(define rule-rx #px"^[ \t]*-----+[ \t]*$")
(define lone-star-rx #px"^\\*(?:[ \t]|$)")
(define grid-rx #px"^[ \t]*\\+(?:-+\\+)+[ \t]*$")
(define formula-rx #px"^[ \t]*#\\+(?i:tblfm):[ \t]")

;; An element that starts at line k and may reach to hi, as a list: type, the line after its last one without the blank
;; ones, and a procedure that makes the node from the place where it begins, where it ends and its blank lines.
;; #f when only a paragraph can start there.
(define (element-at src k hi)
  (define s (source-s src))
  (define start (start-of src k))
  (define stop (end-of src k))
  (define i (skip-spaces s start stop))
  (cond
    [(= i stop) #f]
    [else
     (case (string-ref s i)
       [(#\#) (hash-line src k hi i stop)]
       [(#\:) (colon-line src k hi i stop)]
       [(#\|) (table-at src k hi)]
       [(#\+) (or (and (match-line grid-rx src k) (grid-at src k hi)) (list-at src k hi))]
       [(#\-) (if (match-line rule-rx src k) (simple 'horizontal-rule (add1 k)) (list-at src k hi))]
       [(#\*) (list-at src k hi)]
       [(#\%) (and (= i start) (at? s i stop "%%(") (simple 'diary-sexp (add1 k)))]
       [(#\[) (and (= i start) (footnote-at src k hi))]
       [(#\\) (environment-at src k hi)]
       [(#\c #\C) (or (clock-at src k) (list-at src k hi))]
       [else (list-at src k hi)])]))

(define (simple type after [facts '()]) (list type after (lambda (b e blank) (node type b e #f #f blank facts '()))))
;; Contents from line `from` to line `to`, or none.
(define (container src type after from to facts children)
  (list type after
        (lambda (b e blank)
          (if (< from to)
              (node type b e (start-of src from) (start-of src to) blank facts (children))
              (node type b e #f #f blank facts '())))))

(define (hash-line src k hi i stop)
  (define s (source-s src))
  (cond
    [(or (= (add1 i) stop) (white? (string-ref s (add1 i))))
     (simple 'comment (let loop ([n (add1 k)]) (if (and (< n hi) (comment-line? src n)) (loop (add1 n)) n)))]
    [(not (char=? (string-ref s (add1 i)) #\+)) #f]
    [(match-line begin-rx src k) => (lambda (m) (block-at src k hi (group s m 1) (cdr (car m))))]
    [(match-line dynamic-rx src k)
     (define last (find-line src 'dynamic dynamic-end-rx (add1 k) hi))
     (if last (container src 'dynamic-block (add1 last) (add1 k) last '() (lambda () (elements src (add1 k) last))) #f)]
    [(at? s (+ i 2) stop "call:") (simple 'babel-call (add1 k))]
    [(at? s (+ i 2) stop "CALL:") (simple 'babel-call (add1 k))]
    [else (keyword-at src k)]))
(define (comment-line? src k)
  (define s (source-s src))
  (define stop (end-of src k))
  (define i (skip-spaces s (start-of src k) stop))
  (and (< i stop) (char=? (string-ref s i) #\#) (or (= (add1 i) stop) (white? (string-ref s (add1 i))))))
(define (keyword-at src k)
  (define m (match-line keyword-rx src k))
  (and m
       (let ([key (string-upcase (group (source-s src) m 1))])
         (if (string=? key "CALL")
             (simple 'babel-call (add1 k))
             (simple 'keyword (add1 k) (list key (string-trim (group (source-s src) m 2))))))))

(define (block-at src k hi name after-name)
  (define kind (string-downcase name))
  (define last (find-line src kind (pregexp (string-append "^[ \t]*#\\+(?i:end_" (regexp-quote name) ")[ \t]*$")) (add1 k) hi))
  (define s (source-s src))
  (define (inside type facts) (container src type (add1 last) (add1 k) last facts (lambda () (elements src (add1 k) last))))
  (and last
       (case kind
         [("comment") (simple 'comment-block (add1 last))]
         [("example") (simple 'example-block (add1 last))]
         [("export") (simple 'export-block (add1 last))]
         [("src") (simple 'src-block (add1 last)
                          (list (let ([m (matched #px"^[ \t]+(\\S+)" s after-name (end-of src k))]) (and m (group s m 1)))))]
         [("verse") (list 'verse-block (add1 last)
                          (lambda (b e blank)
                            (define from (start-of src (add1 k)))
                            (define to (start-of src last))
                            (node 'verse-block b e from to blank '() (objects src from to standard))))]
         [("center") (inside 'center-block '())]
         [("quote") (inside 'quote-block '())]
         [else (inside 'special-block (list name))])))

(define (colon-line src k hi i stop)
  (define s (source-s src))
  (define m (match-line drawer-rx src k))
  (define last (and m (find-line src 'drawer end-rx (add1 k) hi)))
  (cond [last (define from (skip-blank src (add1 k) last))
               (container src 'drawer (add1 last) from last (list (group s m 1)) (lambda () (rows src from last)))]
        [(fixed-line? src k) (simple 'fixed-width (let loop ([n (add1 k)]) (if (and (< n hi) (fixed-line? src n)) (loop (add1 n)) n)))]
        [else #f]))
(define (fixed-line? src k)
  (define s (source-s src))
  (define stop (end-of src k))
  (define i (skip-spaces s (start-of src k) stop))
  (and (< i stop) (char=? (string-ref s i) #\:) (or (= (add1 i) stop) (char=? (string-ref s (add1 i)) #\space))))

(define (first-char src k)
  (define i (skip-spaces (source-s src) (start-of src k) (end-of src k)))
  (and (< i (end-of src k)) (string-ref (source-s src) i)))
(define (table-at src k hi)
  (define rows (let loop ([n (add1 k)]) (if (and (< n hi) (eqv? (first-char src n) #\|)) (loop (add1 n)) n)))
  (define after (let loop ([n rows]) (if (and (< n hi) (match-line formula-rx src n)) (loop (add1 n)) n)))
  (container src 'table after k rows '(org) (lambda () (for/list ([n (in-range k rows)]) (table-row src n)))))
(define (grid-at src k hi)
  (define rows (let loop ([n (add1 k)]) (if (and (< n hi) (memv (first-char src n) '(#\| #\+))) (loop (add1 n)) n)))
  (and (> rows (add1 k)) (match-line grid-rx src (sub1 rows))
       (simple 'table (let loop ([n rows]) (if (and (< n hi) (match-line formula-rx src n)) (loop (add1 n)) n)) '(table.el))))
(define (table-row src k)
  (define s (source-s src))
  (define stop (end-of src k))
  (define i (add1 (skip-spaces s (start-of src k) stop)))
  (define last (back-over-spaces s stop i))
  (if (at? s i stop "-")
      (node 'table-row (start-of src k) (start-of src (add1 k)) #f #f 0 '(rule) '())
      (node 'table-row (start-of src k) (start-of src (add1 k)) i last 0 '(standard)
            (let loop ([b i])
              (cond
                [(>= b last) '()]
                [else
                 (define bar (or (find s b last "|") last))
                 (define from (skip-spaces s b bar))
                 (define to (back-over-spaces s bar from))
                 (cons (node 'table-cell b (min last (add1 bar)) from to 0 '() (objects src from to in-cell))
                       (loop (add1 bar)))])))))

(define (footnote-at src k hi)
  (define s (source-s src))
  (define m (match-line footnote-rx src k))
  (and m
       (let* ([after (let loop ([n (add1 k)])
                       (cond [(>= n hi) hi]
                             [(match-line footnote-rx src n) n]
                             [(and (blank? src n) (< (add1 n) hi) (blank? src (add1 n))) n]
                             [else (loop (add1 n))]))]
              [trimmed (let loop ([n after]) (if (and (> n (add1 k)) (blank? src (sub1 n))) (loop (sub1 n)) n))]
              [from (contents-start src (cdr (car m)) k trimmed)]
              [to (start-of src trimmed)])
         (list 'footnote-definition trimmed
               (lambda (b e blank)
                 (if (< from to)
                     (node 'footnote-definition b e from to blank (list (group s m 1)) (elements-from src from k trimmed))
                     (node 'footnote-definition b e #f #f blank (list (group s m 1)) '())))))))

(define (environment-at src k hi)
  (define m (match-line environment-rx src k))
  (define name (and m (group (source-s src) m 1)))
  (define last (and m (find-line src (string-append "\\" name) (pregexp (string-append "\\\\end\\{" (regexp-quote name) "\\}[ \t]*$")) k hi)))
  (and last (simple 'latex-environment (add1 last))))

(define (clock-at src k)
  (define m (match-line clock-rx src k))
  (define place (and m (cadr m)))
  (define stamp (and place (timestamp (source-s src) (car place) (cdr place))))
  (and m
       (if place
           (and stamp (= (node-end stamp) (cdr place)) (memq (car (node-facts stamp)) '(inactive inactive-range)))
           (regexp-match? #rx"=>" (source-s src) (start-of src k) (end-of src k)))
       (simple 'clock (add1 k))))

;; ------------------------------------------------------------------------------------------------ lists

(define (item-line src k)
  (define c (first-char src k))
  (and c
       (or (memv c '(#\- #\+ #\*)) (char-numeric? c))
       (let ([m (match-line item-rx src k)])
         (and m
              (not (and (char=? c #\*) (char=? (string-ref (source-s src) (start-of src k)) #\*)))
              m))))
;; The line after a block, or drawer that starts at k, or #f.
(define (closed-after src k hi)
  (case (first-char src k)
    [(#\# #\:)
     (define e (and (not (match-line end-rx src k)) (element-at src k hi)))
     (and e (memq (car e) '(comment-block example-block export-block src-block verse-block center-block quote-block special-block dynamic-block drawer))
          (cadr e))]
    [else #f]))
;; The line where the item at k ends: the next one of its list, or what ends the list.
(define (item-end src k hi)
  (define mine (indentation src k))
  (let loop ([n (add1 k)])
    (cond [(>= n hi) hi]
          [(blank? src n) (if (and (< (add1 n) hi) (blank? src (add1 n))) n (loop (add1 n)))]
          [(<= (indentation src n) mine) n]
          [(closed-after src n hi) => loop]
          [else (loop (add1 n))])))
(define (list-at src k hi)
  (define mine (and (item-line src k) (indentation src k)))
  (and mine
       (let loop ([n k] [items '()])
         (define after (item-end src n hi))
         (define next (skip-blank src after hi))
         (cond
           ;; Two blank lines end the list; item-end stops before them.
           [(and (< after hi) (= next after) (item-line src after) (= (indentation src after) mine)) (loop after (cons (cons n after) items))]
           [else
            (define last (let back ([m after]) (if (and (> m (add1 n)) (blank? src (sub1 m))) (back (sub1 m)) m)))
            (define all (reverse (cons (cons n last) items)))
            (define kind (list-kind src k))
            (list 'plain-list last
                  (lambda (b e blank)
                    (node 'plain-list b e (start-of src k) (start-of src last) blank (list kind)
                          (for/list ([i (in-list all)]) (item src (car i) (cdr i))))))]))))
(define box-rx #px"^\\[([ Xx-])\\](?:[ \t]+|$)")
(define counter-rx #px"^\\[@(?:start:)?([0-9]+|[A-Za-z])\\][ \t]*")
(define tag-rx #px"^(.*)[ \t]+::(?:[ \t]+|$)")
(define (list-kind src k)
  (define s (source-s src))
  (define m (item-line src k))
  (cond [(regexp-match? #px"[0-9A-Za-z]" (group s m 2)) 'ordered]
        [(let* ([stop (end-of src k)]
                [counter (matched counter-rx s (cdr (car m)) stop)]
                [i (if counter (cdr (car counter)) (cdr (car m)))]
                [box (matched box-rx s i stop)])
           (matched #px"^\\S.*[ \t]+::(?:[ \t]+|$)|^::[ \t]+::" s (if box (cdr (car box)) i) stop)) 'descriptive]
        [else 'unordered]))
(define (item src k after)
  (define s (source-s src))
  (define m (item-line src k))
  (define stop (end-of src k))
  (define bullet-end (cdr (car m)))
  (define counter (matched counter-rx s bullet-end stop))
  (define i1 (if counter (cdr (car counter)) bullet-end))
  (define box (matched box-rx s i1 stop))
  (define i2 (if box (cdr (car box)) i1))
  (define tag (and (not (regexp-match? #px"[0-9A-Za-z]" (group s m 2))) (matched tag-rx s i2 stop)))
  (define i3 (if tag (cdr (car tag)) i2))
  (define last (let back ([n after]) (if (and (> n (add1 k)) (blank? src (sub1 n))) (back (sub1 n)) n)))
  (define from (contents-start src i3 k last))
  (define tags (if tag (objects src (car (cadr tag)) (cdr (cadr tag)) in-title) '()))
  (define facts (list (substring s (car (caddr m)) bullet-end)
                      (and box (case (string-ref s (car (cadr box))) [(#\X) 'on] [(#\-) 'trans] [(#\space) 'off] [else #f]))
                      (and counter (let ([c (group s counter 1)]) (or (string->number c) (- (char->integer (char-upcase (string-ref c 0))) 64))))))
  (define e (start-of src after))
  (define to (start-of src last))
  (if (< from to)
      (node 'item (start-of src k) e from to (- after last) facts (append tags (elements-from src from k last)))
      (node 'item (start-of src k) e #f #f (- after k) facts tags)))   ; Emacs counts its own line too)

;; ------------------------------------------------------------------------------------------------ rows of elements

;; The elements of lines [k, hi). The first begins at `from`: at the start of a line, or inside line k, after an item's
;; bullet or a footnote's label. What begins inside a line is a paragraph, whatever it looks like.
(define (elements src k hi) (rows src (skip-blank src k hi) hi))
(define (elements-from src from k hi)
  (cond [(= from (start-of src k)) (elements src k hi)]
        [(>= from (end-of src k)) (elements src (add1 k) hi)]
        [else
         (define e (paragraph-at src k hi from))
         (define next (skip-blank src (cadr e) hi))
         (cons ((caddr e) from (start-of src next) (- next (cadr e))) (rows src next hi))]))
;; Where the contents begin that follow place i in line k: there, or at the next line that is not blank. hi: where they end.
(define (contents-start src i k hi)
  (define j (skip-spaces (source-s src) i (end-of src k)))
  (if (< j (end-of src k)) j (start-of src (skip-blank src (min hi (add1 k)) hi))))

(define (rows src k hi)
  (cond
    [(>= k hi) '()]
    [else
     (define-values (one next) (one-element src k hi))
     (cons one (rows src next hi))]))
;; The element that starts at line k, which is not blank, and the line after it.
(define (one-element src k hi)
  (define after-words (let loop ([n k]) (if (and (< n hi) (match-line affiliated-rx src n)) (loop (add1 n)) n)))
  (define owner
    (and (> after-words k) (< after-words hi) (not (blank? src after-words))
         (let ([e (or (element-at src after-words hi) (paragraph-at src after-words hi))])
           (and (not (memq (car e) '(comment clock))) e))))
  (define e (or owner (element-at src k hi) (paragraph-at src k hi)))
  (define next (skip-blank src (cadr e) hi))
  (values ((caddr e) (start-of src k) (start-of src next) (- next (cadr e))) next))

(define (paragraph-at src k hi [from (start-of src k)])
  (define after
    (let loop ([n (add1 k)])
      (cond [(or (>= n hi) (blank? src n) (interrupts? src n hi)) n]
            [else (loop (add1 n))])))
  (list 'paragraph after
        (lambda (b e blank)
          (define to (start-of src after))
          (node 'paragraph b e from to blank '() (objects src from to standard)))))
;; Whether line k ends the paragraph before it. A keyword with brackets in its name does not, unless it belongs to what follows.
(define (interrupts? src k hi)
  (define m (and (eqv? (first-char src k) #\#) (match-line keyword-rx src k)))
  (and (not (and m (regexp-match? #rx"[[]" (group (source-s src) m 1)) (not (match-line affiliated-rx src k)) (not (match-line begin-rx src k))
                 (not (regexp-match? #px"^(?i:call:)" (group (source-s src) m 1)))))
       (starts-element? src k hi)))
(define (starts-element? src k hi)
  (case (first-char src k)
    [(#\+) (and (or (match-line grid-rx src k) (element-at src k hi)) #t)]
    [(#\# #\: #\| #\- #\* #\% #\[ #\\ #\c #\C) (and (or (element-at src k hi) (and (eqv? (first-char src k) #\#) (match-line dynamic-rx src k))
                                                                        (match-line lone-star-rx src k)) #t)]
    [else (and (item-line src k) #t)]))

;; ------------------------------------------------------------------------------------------------ headings and chunks

(define heading-rx #px"^(\\*+)(?: +|$)")
(define (heading? s i end)
  (define n (let loop ([k i]) (if (and (< k end) (char=? (string-ref s k) #\*)) (loop (add1 k)) k)))
  (and (> n i) (< n end) (char=? (string-ref s n) #\space) (- n i)))

;; The text cut before each heading: a list of (cons level text), of which the first has level 0.
(define (split-chunks s)
  (define n (string-length s))
  (let loop ([start 0] [level (or (heading? s 0 n) 0)] [i 0] [acc (if (heading? s 0 n) (list (cons 0 "")) '())])
    (define e (line-end s i n))
    (define next (min n (add1 e)))
    (cond [(= next n) (reverse (cons (cons level (substring s start n)) acc))]
          [(and (char=? (string-ref s next) #\*) (heading? s next n))
           => (lambda (l) (loop next l next (cons (cons level (substring s start next)) acc)))]
          [else (loop start level next acc)])))

(define (read-chunk level s the-settings)
  (define src (source (as-read s) (line-starts s) the-settings (make-hash) (box 0)))
  (define hi (sub1 (vector-length (source-starts src))))
  (define-values (head next) (if (= level 0) (zeroth src hi) (heading src level hi)))
  (chunk s level head (start-of src next) (pieces src next hi) (regexp-match? #rx"<<<" s)))

;; The elements of lines [k, hi) as pieces.
(define (pieces src k hi)
  (cond [(>= k hi) '()]
        [else (define-values (one next) (piece-at src k hi)) (cons one (pieces src next hi))]))
(define (piece-at src k hi)            ; -> piece, the line after it
  (set-box! (source-reach src) 0)
  (define-values (one next) (one-element src k hi))
  (define place (start-of src k))
  (values (piece (node-shift one (- place)) (- (start-of src next) place)
                 (- (start-of src (min hi (max (+ next 2) (add1 (unbox (source-reach src)))))) place))
          next))

;; The chunk with [a, b) of its text replaced by `new`, or #f when more than its elements may have changed. An element
;; depends on nothing before it. So those stay that were read without looking as far as the edit, and all that follow
;; once a new one ends where an old one ended. Only a window of the text is read, and a wider one when that is too small.
(define (chunk-edit c a b new the-settings)
  (define s (chunk-text c))
  (define n (string-length s))
  (define text (string-append (substring s 0 a) new (substring s b)))
  (define by (- (string-length new) (- b a)))
  (define-values (kept from rest)      ; kept: backwards
    (let loop ([ps (chunk-body c)] [at (chunk-start c)] [kept '()])
      (if (and (pair? ps) (< (+ at (piece-reach (car ps))) a))
          (loop (cdr ps) (+ at (piece-size (car ps))) (cons (car ps) kept))
          (values kept at ps))))
  (define (try more)
    ;; The window: up to the edit's end and `more` characters on, to the end of a piece.
    (define-values (end _)
      (let loop ([ps rest] [at from]) (if (and (pair? ps) (< at (+ b more))) (loop (cdr ps) (+ at (piece-size (car ps)))) (values at ps))))
    (define all? (= end n))
    (define window (substring text from (+ end by)))
    (define src (source (as-read window) (line-starts window) the-settings (make-hash) (box 0)))
    (define hi (sub1 (vector-length (source-starts src))))
    (let loop ([k 0] [found '()] [old rest] [old-at from])
      (define place (+ from (start-of src k)))           ; in the new text
      (define-values (next-old next-at)
        (let skip ([o old] [at old-at]) (if (and (pair? o) (or (< at b) (< (+ at by) place))) (skip (cdr o) (+ at (piece-size (car o)))) (values o at))))
      (cond
        [(and (>= k hi) all?) (append (reverse kept) (reverse found))]
        [(and (pair? found) (>= place (+ b by)) (pair? next-old) (= place (+ next-at by))) (append (reverse kept) (reverse found) next-old)]
        [(>= k hi) (try (* 4 more))]
        [(blank? src k) #f]
        [else
         (define-values (one next) (piece-at src k hi))
         (if (and (not all?) (>= (+ (start-of src k) (piece-reach one)) (string-length window))) (try (* 4 more)) (loop next (cons one found) next-old next-at))])))
  (and (pair? rest) (> a (first-lines-end s (chunk-start c)))
       (let ([body (try 400)]) (and body (chunk text (chunk-level c) (chunk-head c) (chunk-start c) body (chunk-radio? c))))))

;; Up to where an edit can make a planning line or a property drawer of what stands at `start`: the first line that is no
;; comment, and all of the text when that line opens a property drawer that is not closed yet.
(define (first-lines-end s start)
  (define n (string-length s))
  (define e (line-end s start n))
  (define i (skip-spaces s start e))
  (cond [(and (< i e) (char=? (string-ref s i) #\#) (< e n)) (first-lines-end s (add1 e))]
        [(regexp-match? #px"^[ \t]*:(?i:properties):" s start e) n]
        [else e]))

;; What a chunk holds as nodes: the heading with a section in it, or the elements.
(define (chunk-nodes c)
  (define elements
    (let loop ([ps (chunk-body c)] [at (chunk-start c)])
      (if (null? ps) '() (cons (node-shift (piece-node (car ps)) at) (loop (cdr ps) (+ at (piece-size (car ps))))))))
  (cond [(= (chunk-level c) 0) (append (chunk-head c) elements)]
        [else ((chunk-head c) elements (string-length (chunk-text c)))]))

(define (zeroth src hi)                ; -> nodes, the line after them
  (define k (skip-blank src 0 hi))
  (define-values (before next)
    (if (and (< k hi) (comment-line? src k)) (let-values ([(c n) (one-element src k hi)]) (values (list c) n)) (values '() k)))
  (define drawer (and (< next hi) (property-drawer src next hi)))
  (if drawer
      (let ([after (skip-blank src (cadr drawer) hi)])
        (values (append before (list ((caddr drawer) (start-of src next) (start-of src after) (- after (cadr drawer))))) after))
      (values '() k)))

(define (property-drawer src k hi)
  (define m (match-line drawer-rx src k))
  (and m (string-ci=? (group (source-s src) m 1) "properties")
       (let ([last (let loop ([n (add1 k)])
                     (cond [(>= n hi) #f] [(match-line end-rx src n) n] [(match-line property-rx src n) (loop (add1 n))] [else #f]))])
         (and last
              (container src 'property-drawer (add1 last) (add1 k) last '()
                         (lambda ()
                           (for/list ([n (in-range (add1 k) last)])
                             (define p (match-line property-rx src n))
                             (node 'node-property (start-of src n) (start-of src (add1 n)) #f #f 0
                                   (list (group (source-s src) p 1) (or (group (source-s src) p 2) "")) '()))))))))

(define tags-rx #px"[ \t]+(:(?:[_@#%:]|\\p{L}|\\p{N})+:)[ \t]*$")
(define priority-rx #px"\\[#([A-Za-z]|[0-9]+)\\][ \t]*")
(define (heading src level hi)          ; -> a procedure from its elements and the chunk's length to nodes, the line after its first lines
  (define s (source-s src))
  (define stop (end-of src 0))
  (define i0 (skip-spaces s level stop))
  (define word (for/first ([w (in-list (settings-todo (source-settings src)))]
                           #:when (and (at? s i0 stop w)
                                       (let ([e (+ i0 (string-length w))]) (or (= e stop) (space? (string-ref s e))))))
                 w))
  (define i1 (if word (skip-spaces s (+ i0 (string-length word)) stop) i0))
  ;; Emacs takes the first priority wherever it stands, and what is before it is no part of the title.
  (define p (let loop ([i i1])
              (define m (matched priority-rx s i stop))
              (and m (let ([n (string->number (group s m 1))]) (if (and n (> n 64)) (loop (cdr (car m))) m)))))
  (define i2 (if p (cdr (car p)) i1))
  (define comment? (and (at? s i2 stop "COMMENT") (or (= (+ i2 7) stop) (space? (string-ref s (+ i2 7))))))
  (define i3 (if comment? (skip-spaces s (+ i2 7) stop) i2))
  (define t (matched tags-rx s (max 0 (sub1 i3)) stop))
  (define title-end (back-over-spaces s (if t (car (car t)) stop) i3))
  (define facts (list level word (and p (let ([x (group s p 1)]) (or (string->number x) (char->integer (string-ref x 0)))))
                      (if t (string-split (group s t 1) ":") '()) comment?))
  (define title (if (< i3 title-end) (objects src i3 title-end in-title) '()))
  (define planning (and (< 1 hi) (match-line planning-rx src 1) #t))
  (define k (if planning 2 1))
  (define drawer-line (if planning (skip-blank src k hi) k))
  (define drawer (and (< drawer-line hi) (property-drawer src drawer-line hi)))
  (define (finish e line) (define after (skip-blank src (cadr e) hi)) (list ((caddr e) (start-of src line) (start-of src after) (- after (cadr e))) after))
  (define plan (and planning (finish (simple 'planning 2) 1)))
  (define props (and drawer (finish drawer drawer-line)))
  (define next (cond [props (cadr props)] [plan (cadr plan)] [else (skip-blank src 1 hi)]))
  (define first-ones (append (if plan (list (car plan)) '()) (if props (list (car props)) '())))
  (define from (start-of src (skip-blank src 1 hi)))
  (values
   (lambda (elements end)
     (define inside (append first-ones elements))
     (list (node 'headline 0 end (and (< from end) from) (and (< from end) end) (if (< from end) 0 (sub1 hi)) facts
                 (append title (if (pair? inside) (list (node 'section from end from end 0 '() inside)) '())))))
   next))

;; ------------------------------------------------------------------------------------------------ objects

(define minimal '(bold code entity italic latex-fragment strike-through subscript superscript underline verbatim))
(define standard (append minimal '(citation export-snippet footnote-reference inline-babel-call inline-src-block line-break link macro radio-target
                                            statistics-cookie target timestamp)))
(define in-title (remq 'line-break standard))
(define in-cell (append minimal '(citation export-snippet footnote-reference link macro radio-target target timestamp)))
(define in-link (append minimal '(export-snippet inline-babel-call inline-src-block macro statistics-cookie)))

(define (objects src lo hi allowed)
  (define s (source-s src))
  (define radio (settings-radio (source-settings src)))
  (define (ok? type) (memq type allowed))
  ;; An object from i to `to`, with the spaces after it.
  (define (make type i to from inside-end facts children)
    (define e (skip-spaces s to hi))
    (node type i e from inside-end (- e to) facts children))
  (define (try i)
    (define c (string-ref s i))
    (case c
      [(#\*) (and (ok? 'bold) (markup i c 'bold #t))]
      [(#\/) (and (ok? 'italic) (markup i c 'italic #t))]
      [(#\+) (and (ok? 'strike-through) (markup i c 'strike-through #t))]
      [(#\=) (and (ok? 'verbatim) (markup i c 'verbatim #f))]
      [(#\~) (and (ok? 'code) (markup i c 'code #f))]
      [(#\_) (or (and (ok? 'underline) (markup i c 'underline #t)) (and (ok? 'subscript) (script i 'subscript)))]
      [(#\^) (and (ok? 'superscript) (script i 'superscript))]
      [(#\\) (backslash i)]
      [(#\$) (and (ok? 'latex-fragment) (dollar i))]
      [(#\@) (and (ok? 'export-snippet) (snippet i))]
      [(#\{) (and (ok? 'macro) (macro i))]
      [(#\[) (bracket i)]
      [(#\<) (angle i)]
      [else #f]))
  (define (markup i c type nested?)
    (and (or (= i lo) (before-mark? (string-ref s (sub1 i))))
         (< (+ i 2) hi)
         (not (gap? (string-ref s (add1 i))))
         (let loop ([k (+ i 2)])
           (cond
             [(>= k hi) #f]
             [(and (char=? (string-ref s k) c) (not (gap? (string-ref s (sub1 k))))
                   (or (= (add1 k) hi) (after-mark? (string-ref s (add1 k)))))
              (if nested?
                  (make type i (add1 k) (add1 i) k '() (objects src (add1 i) k standard))
                  (make type i (add1 k) #f #f '() '()))]
             [else (loop (add1 k))]))))
  (define (script i type)
    (and (> i lo) (not (white? (string-ref s (sub1 i)))) (< (add1 i) hi)
         (case (string-ref s (add1 i))
           [(#\*) (make type i (+ i 2) (add1 i) (+ i 2) '() '())]
           [(#\{) (let ([e (script-end s (add1 i) hi #\{ #\})]) (and e (make type i e (+ i 2) (sub1 e) '() (objects src (+ i 2) (sub1 e) standard))))]
           [(#\() (let ([e (script-end s (add1 i) hi #\( #\))]) (and e (make type i e (add1 i) e '() (objects src (add1 i) e standard))))]
           [else
            (define m (matched #px"^[-+]?(?:[.,\\\\]|\\p{L}|\\p{N})*(?:\\p{L}|\\p{N})" s (add1 i) (line-end s i hi)))
            (and m (make type i (cdr (car m)) (add1 i) (cdr (car m)) '() (objects src (add1 i) (cdr (car m)) standard)))])))
  (define (backslash i)
    (define e (line-end s i hi))
    (cond
      [(and (ok? 'line-break) (at? s i hi "\\\\") (not (and (> i lo) (char=? (string-ref s (sub1 i)) #\\)))
            (= (skip-spaces s (+ i 2) e) e))
       (node 'line-break i (min hi (add1 e)) #f #f 0 '() '())]
      [(and (ok? 'entity) (matched #px"^\\\\_ +" s i e)) => (lambda (m) (make 'entity i (cdr (car m)) #f #f '() '()))]
      [(at? s i hi "\\(") (let ([k (and (ok? 'latex-fragment) (find s (+ i 2) hi "\\)"))]) (and k (make 'latex-fragment i (+ k 2) #f #f '() '())))]
      [(at? s i hi "\\[") (let ([k (and (ok? 'latex-fragment) (find s (+ i 2) hi "\\]"))]) (and k (make 'latex-fragment i (+ k 2) #f #f '() '())))]
      [(matched #px"^\\\\([A-Za-z]+[0-9]+|[A-Za-z]+)" s i e)
       => (lambda (m)
            (define entity? (settings-entity? (source-settings src)))
            (define letters (let loop ([k (add1 i)]) (if (and (< k hi) (regexp-match? #px"[A-Za-z]" (string (string-ref s k)))) (loop (add1 k)) k)))
            (define name-end (if (entity? (group s m 1)) (cdr (car m)) letters))
            (define name (substring s (add1 i) name-end))
            (cond
              [(and (ok? 'entity) (entity? name)
                    (or (= name-end hi) (not (char-alphabetic? (string-ref s name-end)))))
               (make 'entity i (if (at? s name-end hi "{}") (+ name-end 2) name-end) #f #f '() '())]
              [(ok? 'latex-fragment)
               (define f (matched #px"^\\\\[A-Za-z]+\\*?(?:\\[[^][\n{}]*\\]|\\{[^{}\n]*\\})*" s i e))
               (make 'latex-fragment i (cdr (car f)) #f #f '() '())]
              [else #f]))]
      [else #f]))
  (define (dollar i)
    (define before (and (> i lo) (string-ref s (sub1 i))))
    (cond
      [(at? s i hi "$$") (let ([k (find s (+ i 2) hi "$$")]) (and k (make 'latex-fragment i (+ k 2) #f #f '() '())))]
      [(eqv? before #\$) #f]
      [(or (>= (+ i 2) hi) (white? (string-ref s (add1 i))) (memv (string-ref s (add1 i)) '(#\. #\, #\;))) #f]
      [else
       (define k (find s (add1 i) hi "$"))
       (and k (> k (add1 i))
            (not (white? (string-ref s (sub1 k)))) (not (memv (string-ref s (sub1 k)) '(#\. #\,)))
            (or (= (add1 k) hi) (let ([a (string-ref s (add1 k))]) (or (white? a) (not (or (word? a) (memv a '(#\$ #\% #\& #\* #\+ #\- #\/ #\= #\\ #\_ #\| #\~)))))))
            (make 'latex-fragment i (add1 k) #f #f '() '()))]))
  (define (snippet i)
    (define m (matched #px"^@@([-A-Za-z0-9]+):" s i (line-end s i hi)))
    (define k (and m (find s (cdr (car m)) hi "@@")))
    (and k (make 'export-snippet i (+ k 2) #f #f (list (group s m 1)) '())))
  (define (macro i)
    (define m (matched #px"^\\{\\{\\{([A-Za-z][-_A-Za-z0-9]*)" s i (line-end s i hi)))
    (define after (and m (cdr (car m))))
    (define e (cond [(not m) #f]
                    [(at? s after hi "}}}") (+ after 3)]
                    [(at? s after hi "(") (let ([k (find s after hi ")}}}")]) (and k (+ k 4)))]
                    [else #f]))
    (and e (make 'macro i e #f #f (list (string-downcase (group s m 1))) '())))
  (define (bracket i)
    (define c (if (< (add1 i) hi) (string-ref s (add1 i)) #\space))
    (cond
      [(char=? c #\[) (and (ok? 'link) (regular-link i))]
      [(at? s i hi "[fn:") (and (ok? 'footnote-reference) (footnote i))]
      [(at? s i hi "[cite") (and (ok? 'citation) (citation i))]
      [(and (or (char-numeric? c) (memv c '(#\/ #\%)))
            (or (and (ok? 'timestamp) (stamp i))
                (and (ok? 'statistics-cookie)
                     (let ([m (matched #px"^\\[[0-9]*(?:%|/[0-9]*)\\]" s i hi)])
                       (and m (make 'statistics-cookie i (cdr (car m)) #f #f (list (group s m 0)) '())))))) => values]
      [else #f]))
  (define (regular-link i)
    (define m (matched #px"^\\[\\[((?:[^][\\\\]|\\\\(?:\\\\\\\\)*[][]|\\\\+[^][\\\\])+)\\](?:\\[(.+?)\\])?\\]" s i hi))
    (and m
         (let ([inside (caddr m)])
           (make 'link i (cdr (car m)) (and inside (car inside)) (and inside (cdr inside))
                 (list (link-type (group s m 1)) 'bracket)
                 (if inside (objects src (car inside) (cdr inside) in-link) '())))))
  (define (link-type path)
    (define p (string-trim (regexp-replace* #px"[ \t]*\n[ \t]*" path " ")))
    (define m (regexp-match #px"^([^:]+)(?::|$)" p))
    (define expanded (and m (hash-ref (settings-abbreviations (source-settings src)) (cadr m) #f)))
    (cond [expanded (link-type (string-append expanded (substring p (string-length (car m)))))]
          [(regexp-match? #px"^(?:/|\\.\\.?/|~[^ /]*/)" p) "file"]
          [(and m (link-type? (cadr m)) (not (string=? (cadr m) "id")))
           (plain-type (cadr m))]
          [(regexp-match? #px"^id:" p) "id"]
          [(regexp-match? #px"^#" p) "custom-id"]
          [(regexp-match? #px"^\\(.*\\)$" p) "coderef"]
          [else "fuzzy"]))
  (define (footnote i)
    (define e (closing s i hi #\[ #\]))
    (define m (and e (matched #px"^\\[fn:((?:[-_$%']|\\p{L}|\\p{N})*)(:?)" s i e)))
    (define after (and m (cdr (car m))))
    (define label (and m (let ([l (group s m 1)]) (and (not (string=? l "")) l))))
    (cond [(not m) #f]
          [(and label (= (add1 after) e)) (make 'footnote-reference i e #f #f (list label 'standard) '())]
          [(string=? (group s m 2) ":")
           (make 'footnote-reference i e after (sub1 e) (list label 'inline) (objects src after (sub1 e) standard))]
          [else #f]))
  (define key-rx #px"@((?:[-.:?!`'/*@+|(){}<>&_^$#%~]|\\p{L}|\\p{N})+)")
  (define (citation i)
    (define e (closing s i hi #\[ #\]))
    (define m (and e (matched #px"^\\[cite((?:/(?:[-_]|\\p{L}|\\p{N})+)?(?:/(?:[-_/]|\\p{L}|\\p{N})+)?):\\s*" s i e)))
    (define from (and m (cdr (car m))))
    (define to (and m (back-over-white s (sub1 e) from)))
    (cond
      [(not (and m (matched key-rx s from to))) #f]
      [else
       ;; The pieces between the semicolons, as (cons from to).
       (define pieces (let loop ([b from]) (define k (find s b to ";")) (if k (cons (cons b k) (loop (add1 k))) (list (cons b to)))))
       (define (key? p) (matched key-rx s (car p) (cdr p)))
       (define prefix (and (not (key? (first pieces))) (first pieces)))
       (define suffix (and (pair? (cdr pieces)) (not (key? (last pieces))) (last pieces)))
       (define references (filter key? pieces))
       (define style (let ([x (group s m 1)]) (and (not (string=? x "")) (substring x 1))))
       (define inside (car (first references)))
       (define inside-end (min to (if suffix (add1 (cdr (last references))) (cdr (last references)))))
       (make 'citation i e inside inside-end (list style)
             (append (if prefix (objects src (car prefix) (cdr prefix) standard) '())
                     (for/list ([r (in-list references)])
                       (define k (key? r))
                       (node 'citation-reference (car r) (min inside-end (add1 (cdr r))) #f #f 0 (list (group s k 1))
                             (append (objects src (car r) (car (car k)) minimal) (objects src (cdr (car k)) (cdr r) minimal))))
                     (if suffix (objects src (car suffix) (cdr suffix) standard) '())))]))
  (define (angle i)
    (cond
      [(and (ok? 'radio-target) (matched #px"^<<<([^<>\n\\s](?:[^<>\n]*[^<>\n\\s])?)>>>" s i (line-end s i hi)))
       => (lambda (m) (make 'radio-target i (cdr (car m)) (car (cadr m)) (cdr (cadr m)) '() (objects src (car (cadr m)) (cdr (cadr m)) minimal)))]
      [(and (ok? 'target) (matched #px"^<<([^<>\n\\s](?:[^<>\n]*[^<>\n\\s])?)>>" s i (line-end s i hi)))
       => (lambda (m) (make 'target i (cdr (car m)) #f #f '() '()))]
      [(and (ok? 'timestamp) (stamp i)) => values]
      [(ok? 'link)
       (define m (matched #px"^<([A-Za-z0-9+]+):([^>\n]*(?:\n[ \t]*[^> \t\n][^>\n]*)*)>" s i hi))
       (and m (link-type? (group s m 1))
            (make 'link i (cdr (car m)) #f #f (list (plain-type (group s m 1)) 'angle) '()))]
      [else #f]))
  (define (link-type? t) (member (string-downcase t) (settings-links (source-settings src))))
  (define (plain-type t) (if (regexp-match? #px"^(?i:file)(?:\\+|$)" t) "file" t))
  (define (stamp i) (timestamp s i hi))
  ;; Links without brackets, code calls and inline code: they begin with a letter, at the start of a word.
  (define (word-object i)
    (define word-end (let loop ([k i]) (if (and (< k hi) (or (word? (string-ref s k)) (char=? (string-ref s k) #\+))) (loop (add1 k)) k)))
    (define next (if (< word-end hi) (string-ref s word-end) #\space))
    (cond
      [(and (char=? next #\:) (ok? 'link) (link-type? (substring s i word-end)))
       (define e (path-end s (add1 word-end) hi))
       (and e (> e (+ word-end 2)) (make 'link i e #f #f (list (plain-type (substring s i word-end)) 'plain) '()))]
      [(and (char=? next #\_) (ok? 'inline-babel-call) (string=? (substring s i word-end) "call"))
       (define m (matched #px"^call_([^[ \t\n(]+)" s i (line-end s i hi)))
       (define a (and m (cdr (car m))))
       (define b (and a (< a hi) (if (char=? (string-ref s a) #\[) (closing s a hi #\[ #\]) a)))
       (define c (and b (< b hi) (char=? (string-ref s b) #\() (closing s b hi #\( #\))))
       (define d (and c (or (and (< c hi) (char=? (string-ref s c) #\[) (closing s c hi #\[ #\])) c)))
       (and d (make 'inline-babel-call i d #f #f '() '()))]
      [(and (char=? next #\_) (ok? 'inline-src-block) (string=? (substring s i word-end) "src"))
       (define m (matched #px"^src_([^ \t\n\\[{]+)" s i (line-end s i hi)))
       (define a (and m (cdr (car m))))
       (define b (and a (< a hi) (if (char=? (string-ref s a) #\[) (closing s a hi #\[ #\]) a)))
       (define c (and b (< b hi) (char=? (string-ref s b) #\{) (closing s b hi #\{ #\})))
       (and c (make 'inline-src-block i c #f #f '() '()))]
      [else #f]))
  (define (radio-link i)
    (and (pair? radio) (ok? 'link)
         (for/or ([r (in-list radio)])
           (define e (same-words r i))
           (and e (or (= e hi) (not (word? (string-ref s e))))
                (make 'link i e i e (list "radio" 'plain) (objects src i e minimal))))))
  ;; Where the text r ends when it stands at i, in any case and with any white space between its words.
  (define (same-words r i)
    (define n (string-length r))
    (let loop ([k 0] [j i])
      (cond [(= k n) j]
            [(>= j hi) #f]
            [(white? (string-ref r k)) (and (white? (string-ref s j)) (loop (skip-white r k n) (skip-white s j hi)))]
            [(char=? (char-downcase (string-ref r k)) (char-downcase (string-ref s j))) (loop (add1 k) (add1 j))]
            [else #f])))
  (let loop ([i lo])
    (cond
      [(>= i hi) '()]
      [else
       (define c (string-ref s i))
       (define starts-word? (or (= i lo) (not (word? (string-ref s (sub1 i))))))
       (define found
         (or (and starts-word? (radio-link i))
             (if (char-alphabetic? c)
                 (and (or (= i lo) (not (link-word? (string-ref s (sub1 i))))) (memv (char-downcase c) '(#\s #\n #\m #\h #\f #\e #\d #\w #\b #\g #\i #\r #\c)) (word-object i))
                 (try i))))
       (if found (cons found (loop (node-end found))) (loop (add1 i)))])))

(define one-stamp "\\d{4}-\\d\\d-\\d\\d(?:[ \t](?:[ \t]*[^]+0-9>\n \t-]+)?(?:[ \t]*\\d{1,2}:\\d\\d(-\\d{1,2}:\\d\\d)?)?[^]>\n]*?)?[]>]")
(define stamp-rx (pregexp (string-append "^[[<]" one-stamp "(--[[<]" one-stamp ")?")))
(define (timestamp s i hi)
  (define e (line-end s i hi))
  (define active? (char=? (string-ref s i) #\<))
  (define (make to type) (define after (skip-spaces s to hi)) (node 'timestamp i after #f #f (- after to) (list type (substring s i to)) '()))
  (cond
    [(and active? (matched #px"^<%%\\([^]>\n]+[]>]" s i e)) => (lambda (m) (make (cdr (car m)) 'diary))]
    [(matched stamp-rx s i e)
     => (lambda (m)
          (define range? (or (list-ref m 1) (list-ref m 2)))
          (make (cdr (car m)) (if active? (if range? 'active-range 'active) (if range? 'inactive-range 'inactive))))]
    [else #f]))

;; ------------------------------------------------------------------------------------------------ the whole file

;; What the file says about itself, on top of `base`.
(define (text-settings s base)
  (define n (string-length s))
  (define-values (todo links)
    (let loop ([i 0] [todo '()] [links (settings-abbreviations base)])
      (cond
        [(>= i n) (values todo links)]
        [else
         (define e (line-end s i n))
         (define k (skip-spaces s i e))
         (define m (and (at? s k e "#+") (matched keyword-rx s i e)))
         (define key (and m (string-upcase (group s m 1))))
         (define value (and m (string-trim (group s m 2))))
         (loop (add1 e)
               (if (and m (member key '("TODO" "SEQ_TODO" "TYP_TODO"))) (append todo (map (lambda (its) (cons key its)) (sequence-of value))) todo)
               (let ([l (and m (string=? key "LINK") (regexp-match #px"^(\\S+)[ \t]+(.+)$" value))]) (if l (hash-set links (cadr l) (caddr l)) links))
               )])))
  ;; Emacs has those of #+TYP_TODO first and those of #+SEQ_TODO last, wherever they stand.
  (define (of key) (for/list ([t (in-list todo)] #:when (string=? (car t) key)) (cdr t)))
  (settings (if (null? todo) (settings-states base) (append (of "TYP_TODO") (of "TODO") (of "SEQ_TODO"))) (settings-links base) links
            '() (settings-entity? base) base))
(define (settings-of-base s) (or (settings-base s) s))
;; The texts of the radio targets in chunks, the longest first.
(define (radio-texts chunks)
  (define (within s n)
    (append (if (eq? (node-type n) 'radio-target) (list (substring s (node-inside n) (node-inside-end n))) '())
            (append* (map (lambda (c) (within s c)) (node-children n)))))
  (define all (append* (for/list ([c (in-list chunks)] #:when (regexp-match? #rx"<<<" (chunk-text c)))
                         (append* (map (lambda (n) (within (chunk-text c) n)) (chunk-nodes c))))))
  (sort (remove-duplicates all) (lambda (a b) (> (string-length a) (string-length b)))))
;; -> a list of one sequence, or of none when there are no words. Without a bar the last word is the one for done.
(define (sequence-of value)
  (define words (string-split value))
  (define (plain l) (for/list ([w (in-list l)] #:unless (string=? w "|")) (regexp-replace #px"\\(.*\\)$" w "")))
  (define bar (index-of words "|"))
  (define-values (open done) (if bar (split-at words bar) (split-at words (max 0 (sub1 (length words))))))
  (if (null? (plain words)) '() (list (list (plain open) (plain done)))))

(define (read-document s [base default-settings])
  (define own (text-settings s base))
  (define (read-all with) (for/list ([c (in-list (split-chunks s))]) (read-chunk (car c) (cdr c) with)))
  (define chunks (read-all own))
  (define radio (radio-texts chunks))
  (cond [(null? radio) (org-text own chunks)]
        [else (define with (with-radio own radio)) (org-text with (read-all with))]))
(define (with-radio s radio) (settings (settings-states s) (settings-links s) (settings-abbreviations s) radio (settings-entity? s) (settings-base s)))

(define (node-shift n by)
  (define (move p) (and p (+ p by)))
  (node (node-type n) (move (node-begin n)) (move (node-end n)) (move (node-inside n)) (move (node-inside-end n)) (node-blank n) (node-facts n)
        (for/list ([c (in-list (node-children n))]) (node-shift c by))))

;; The same, with its text too but without the headings under it: (list node text place).
(define (whole-headings d)
  (define-values (all _end)
    (for/fold ([all '()] [at 0]) ([c (in-list (org-text-chunks d))])
      (define s (chunk-text c))
      (values (if (> (chunk-level c) 0) (cons (list (car (chunk-nodes c)) s at) all) all) (+ at (string-length s)))))
  (reverse all))
;; The whole as one tree, with headings inside headings and positions from the start of the file.
;; Each heading by itself, without what is under it: proc is given its node and its text, in which the node starts at 0, and where that is in the file.
(define (each-heading d proc)
  (define-values (all _end)
    (for/fold ([all '()] [at 0]) ([c (in-list (org-text-chunks d))])
      (define s (chunk-text c))
      (values (if (= (chunk-level c) 0) all (cons (proc (car ((chunk-head c) '() (string-length s))) s at) all)) (+ at (string-length s)))))
  (reverse all))
(define (org-text-tree d)
  (define-values (placed total)
    (for/fold ([acc '()] [at 0] #:result (values (reverse acc) at)) ([c (in-list (org-text-chunks d))])
      (values (cons (cons (chunk-level c) (for/list ([n (in-list (chunk-nodes c))]) (node-shift n at))) acc) (+ at (string-length (chunk-text c))))))
  ;; Headings of at least `level`: the nested ones, and the rest.
  (define (nest rest level)
    (cond [(or (null? rest) (< (car (car rest)) level)) (values '() rest)]
          [else
           (define-values (inner after) (nest (cdr rest) (add1 (car (car rest)))))
           (define-values (more left) (nest after level))
           (define h (cadr (car rest)))
           (define whole
             (if (null? inner) h
                 (node 'headline (node-begin h) (node-end (last inner)) (or (node-inside h) (node-begin (first inner))) (node-end (last inner))
                       0 (node-facts h) (append (node-children h) inner))))
           (values (cons whole more) left)]))
  (define before (cdr (first placed)))
  (define-values (headings _) (nest (rest placed) 1))
  (define first-end (string-length (chunk-text (first (org-text-chunks d)))))
  (define children (append (if (null? before) '() (list (node 'section (node-begin (first before)) first-end (node-begin (first before)) first-end 0 '() before))) headings))
  (node 'org-data 0 total (if (pair? children) (node-begin (first children)) total) total 0 '() children))
;; ------------------------------------------------------------------------------------------------ edits

(define (org-text-text d) (apply string-append (map chunk-text (org-text-chunks d))))
(define settings-rx #px"#\\+(?i:todo|seq_todo|typ_todo|link):|<<<")
;; The document with its text from `from` to `to` replaced by `new`.
(define (org-text-edit d from to new)
  (define-values (before at c after)   ; before: backwards
    (let loop ([cs (org-text-chunks d)] [at 0] [before '()])
      (define next (+ at (string-length (chunk-text (car cs)))))
      (if (or (null? (cdr cs)) (< from next)) (values before at (car cs) (cdr cs)) (loop (cdr cs) next (cons (car cs) before)))))
  (define s (chunk-text c))
  (define n (string-length s))
  (define a (- from at))
  (define b (- to at))
  ;; The usual edit: inside one chunk, and no line that it touches was or becomes a heading or a setting.
  (define (plain? t i j)
    (define start (let back ([k i]) (if (and (> k 0) (not (char=? (string-ref t (sub1 k)) #\newline))) (back (sub1 k)) k)))
    (define lines (substring t start (line-end t j (string-length t))))
    (not (or (regexp-match? settings-rx lines) (regexp-match? #px"(?:^|\n)\\*+ " lines))))
  (define changed
    (and (or (< b n) (and (= b n) (null? after))) (> a 0) (null? (settings-radio (org-text-settings d))) (not (chunk-radio? c))
         (plain? s a b)
         (plain? (string-append (substring s (max 0 (- a 1000)) a) new (substring s b (min n (+ b 1000)))) (min a 1000) (+ (min a 1000) (string-length new)))
         (chunk-edit c a b new (org-text-settings d))))
  (if changed
      (org-text (org-text-settings d) (append (reverse before) (cons changed after)))
      (edit-chunks d from to new)))

;; The same for any edit: the chunks that it touches are read again, and the whole file when it changes a setting.
(define (edit-chunks d from to new)
  (define (size c) (string-length (chunk-text c)))
  (define same (org-text-settings d))
  ;; An edit in a heading's own line, or right before one, can join two chunks.
  (define-values (kept at rest)        ; kept: backwards
    (let loop ([cs (org-text-chunks d)] [at 0] [kept '()])
      (define next (+ at (size (car cs))))
      (if (or (null? (cdr cs)) (< from next) (<= from (+ next (line-end (chunk-text (cadr cs)) 0 (size (cadr cs))))))
          (values kept at cs)
          (loop (cdr cs) next (cons (car cs) kept)))))
  (define-values (touched after)
    (let loop ([cs rest] [place at] [touched '()])
      (if (or (null? cs) (and (pair? touched) (< to place)))
          (values (reverse touched) cs)
          (loop (cdr cs) (+ place (size (car cs))) (cons (car cs) touched)))))
  (define old (apply string-append (map chunk-text touched)))
  (define text (string-append (substring old 0 (- from at)) new (substring old (- to at))))
  (define parts (let ([p (split-chunks text)]) (if (and (pair? kept) (= 0 (car (car p))) (string=? (cdr (car p)) "")) (cdr p) p)))
  (define result (org-text same (append (reverse kept) (for/list ([p (in-list parts)]) (read-chunk (car p) (cdr p) same)) after)))
  (cond
    [(or (regexp-match? settings-rx old) (regexp-match? settings-rx text))
     (define whole (org-text-text result))
     (define now (text-settings whole (settings-of-base same)))
     (if (and (equal? (settings-states now) (settings-states same)) (equal? (settings-abbreviations now) (settings-abbreviations same))
              (equal? (radio-texts (org-text-chunks result)) (settings-radio same)))
         result
         (read-document whole (settings-of-base same)))]
    [else result]))
