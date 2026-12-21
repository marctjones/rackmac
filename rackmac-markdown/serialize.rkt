#lang racket/base
;; The Markdown serializer (design §4.4, mdlib-serialize #327): `document->markdown` is a
;; normalizing pretty-printer for the block structure -- ATX headings (setext only for a
;; heading whose content has a line break, which ATX cannot hold), `-` bullets, `N.` numbering
;; from the list's start, fenced code, one blank line between blocks, reference definitions at
;; the end -- with inline content as written (see "Inline content" below), so that parsing the
;; output gives the same document modulo positions (tests/serialize-test.rkt). It takes a
;; document from the parser: inline content comes from its leaves' content strings. It is not
;; used to save the user's file: the file is the truth (design §4.4).
(require racket/list racket/string "ast.rkt" "blocks.rkt" "inlines.rkt")
(provide document->markdown)

;; ============================================================================================
;; Inline content
;; ============================================================================================
;; Every inline node prints as written: its slice of the leaf's content string, which is what
;; parsed into this very node in this context. Re-escaping decoded text instead keeps changing
;; what the inline parser sees -- the length of a delimiter run (`***a*b*`), a backtick run
;; split into closers, a bracket group turned into a label, the character next to a tag -- so
;; only the block context is repaired, where normalizing the blocks changed it:
;; - a paragraph's later lines lost their indentation (content strings start after it) and a
;;   lazy line now sits inside its container, so a line that could open a block (`    ***`,
;;   `    # x`, a lazy `===`) is indented four spaces, which a continuation line drops and which
;;   no block start allows (`risky-line?`, block-lines);
;; - a paragraph whose first line could open a block is the rest of a paragraph that began
;;   with definitions (`[a]: /u` then `2. x`): its first character is escaped, or when that
;;   cannot be done (raw HTML) the definitions stay right above it (blocks-lines);
;; - an ATX heading written for a setext one, whose text could end in a closing sequence;
;; - a table cell, whose pipes the parser unescaped before inline parsing.
;; Emphasis is the one node built from parts, its delimiters as the source wrote them, so
;; that its children get the same repairs.

(define (ascii-punct? c)
  (and (char<? c #\u80) (or (char<=? #\! c #\/) (char<=? #\: c #\@) (char<=? #\[ c #\`) (char<=? #\{ c #\~))))

(define (slice content x) (substring content (inline-start x) (inline-end x)))

;; Is content position i inside one of a text node's escapes or references?
(define (zoned? x i)
  (for/or ([z (in-list (inline-tokens x))])
    (or (and (<= (token-start z) i) (< i (token-end z)))
        (and (eq? (token-role z) 'escape) (= (token-end z) i)))))

(define rx-ordered-start #px"^[0-9]{1,9}[.)]")

;; A text node as written; `last?`: it ends an ATX heading's text, where a trailing `#` run
;; after a space (or alone) would be a closing sequence, so the run's first `#` is escaped.
(define (text-markdown x content #:last? last?)
  (define s (inline-start x))
  (define str (slice content x))
  (define n (string-length str))
  (define trimmed (let loop ([k n]) (if (and (> k 0) (memv (string-ref str (sub1 k)) '(#\space #\tab))) (loop (sub1 k)) k)))
  (define run-start
    (let loop ([k trimmed])
      (if (and (> k 0) (eqv? (string-ref str (sub1 k)) #\#) (not (zoned? x (+ s (sub1 k))))) (loop (sub1 k)) k)))
  (if (and last? (< run-start trimmed) (or (= run-start 0) (memv (string-ref str (sub1 run-start)) '(#\space #\tab))))
      (string-append (substring str 0 run-start) "\\" (substring str run-start))
      str))

;; Could this line, at the start of a container's content, open a block?
(define (risky-line? l)
  (and (> (string-length l) 0)
       (or (memv (string-ref l 0) '(#\# #\> #\- #\+ #\* #\_ #\= #\~ #\` #\| #\: #\<))
           (regexp-match? #px"^[0-9]{1,9}[.)]" l))))

(define (break? x) (or (soft-break? x) (hard-break? x)))

;; Writes inline nodes `xs` (content-relative). `last?`: the last ends an ATX heading.
(define (write-inlines xs content out #:last? [last? #f])
  (define n (length xs))
  (for ([x (in-list xs)] [i (in-naturals)])
    (define last-here? (and last? (= i (sub1 n))))
    (cond
      [(text? x) (write-string (text-markdown x content #:last? last-here?) out)]
      [(soft-break? x) (write-string "\n" out)]
      [(or (emph? x) (strong? x) (strike? x))
       (define ts (inline-tokens x))
       (define kids (cond [(emph? x) (emph-children x)] [(strong? x) (strong-children x)] [else (strike-children x)]))
       (write-string (if (pair? ts) (substring content (token-start (car ts)) (token-end (car ts))) "*") out)
       (write-inlines kids content out #:last? last-here?)
       (write-string (if (pair? ts) (substring content (token-start (last ts)) (token-end (last ts))) "*") out)]
      ;; hard breaks (spaces or a backslash, then the line end), code spans, links, images,
      ;; raw HTML and the extension nodes: as written
      [else (write-string (slice content x) out)])))

;; A leaf's inline content as Markdown.
(define (cell-markdown cell #:atx? [atx? #f])
  (define out (open-output-string))
  (write-inlines (cell-relative-inlines cell) (inline-cell-content cell) out #:last? atx?)
  (get-output-string out))

;; A reference definition's destination and title, written afresh (a definition moves to the
;; end, and its source may span lines inside a container): bare when the destination can be,
;; else in angle brackets; backslashes for the characters that would end or escape them,
;; references for control characters (a newline would end the line).
(define (num-entity c) (format "&#~a;" (char->integer c)))

(define (dest-markdown d)
  (define bare? (and (> (string-length d) 0)
                     (for/and ([c (in-string d)]) (not (or (char<=? c #\space) (memv c '(#\< #\> #\u7f)))))))
  (if bare?
      (apply string-append (for/list ([c (in-string d)])
                             (if (memv c '(#\\ #\& #\( #\))) (string #\\ c) (string c))))
      (string-append "<"
                     (apply string-append (for/list ([c (in-string d)])
                                            (cond [(memv c '(#\\ #\< #\> #\&)) (string #\\ c)]
                                                  [(char<? c #\space) (num-entity c)]
                                                  [else (string c)])))
                     ">")))

(define (title-markdown t)
  (string-append "\""
                 (apply string-append (for/list ([c (in-string t)])
                                        (cond [(memv c '(#\\ #\" #\&)) (string #\\ c)]
                                              [(char<? c #\space) (num-entity c)]
                                              [else (string c)])))
                 "\""))

(define (string-lines s) (string-split s "\n" #:trim? #f))

;; ============================================================================================
;; Blocks
;; ============================================================================================
;; Each block becomes a list of lines (strings without "\n"); containers prefix them.

(define (document->markdown doc)
  (define source (document-text doc))
  (define ext (document-extensions doc))
  (define defs '())
  (define (collect-def! d) (set! defs (cons d defs)))

  (define (def-line d)
    (string-append "[" (link-ref-def-label d) "]: " (dest-markdown (link-ref-def-dest d))
                   (if (link-ref-def-title d) (string-append " " (title-markdown (link-ref-def-title d))) "")))
  (define (line-text l) (string-append (make-string (third l) #\space) (substring source (first l) (second l))))

  ;; A fence longer than any run of its character opening a content line.
  (define (fence-for lines info)
    (define ch (if (and info (regexp-match? #rx"`" info)) #\~ #\`))
    (define longest
      (for/fold ([m 0]) ([l (in-list lines)])
        (define t (string-trim l #:right? #f))
        (define k (let loop ([i 0]) (if (and (< i (string-length t)) (eqv? (string-ref t i) ch)) (loop (add1 i)) i)))
        (max m k)))
    (make-string (max 3 (add1 longest)) ch))

  (define (continuation-safe ls)
    (if (null? ls) ls (cons (car ls) (for/list ([l (in-list (cdr ls))]) (if (risky-line? l) (string-append "    " l) l)))))

  ;; `first-in-item`: the bullet character of the item this block opens, if any (for the
  ;; thematic-break choice).
  (define (block-lines b first-in-item)
    (cond
      [(paragraph? b) (continuation-safe (string-lines (cell-markdown (paragraph-inlines b))))]
      [(heading? b)
       (define cell (heading-inlines b))
       ;; more than one line (a break, or a code span or link across the line end)
       (define has-break? (for/or ([c (in-string (inline-cell-content cell))]) (eqv? c #\newline)))
       (cond
         [has-break?
          (append (continuation-safe (string-lines (cell-markdown cell)))
                  (list (if (= (heading-level b) 1) "===" "---")))]
         [else
          (define body (cell-markdown cell #:atx? #t))
          (define hashes (make-string (heading-level b) #\#))
          (list (if (string=? body "") hashes (string-append hashes " " body)))])]
      [(thematic-break? b) (list (if (eqv? first-in-item #\*) "---" "***"))]
      [(code-block? b)
       (define lines (map line-text (code-block-lines b)))
       (define info (let ([i (code-block-info b)]) (and i (> (string-length i) 0) i)))
       (define fence (fence-for lines info))
       (append (list (string-append fence (or info ""))) lines (list fence))]
      [(html-block? b) (map line-text (html-block-lines b))]
      [(link-ref-def? b) (collect-def! b) '()] ; not reached: blocks-lines takes definitions
      [(block-quote? b)
       (define ls (blocks-lines (block-quote-children b) #f))
       (if (null? ls)
           (list ">") ; an empty quote is still a block
           (for/list ([l (in-list ls)]) (if (string=? l "") ">" (string-append "> " l))))]
      [(list-block? b) (list-lines b #\-)]
      [(table? b) (table-lines b)]
      [(front-matter? b)
       (string-lines (substring source (block-start b) (block-end b)))]
      [else '()]))

  ;; Would `line`, alone, open something other than a paragraph?
  (define (opens-block? line)
    (define kids (document-children (parse-blocks line #:extensions ext)))
    (not (and (pair? kids) (paragraph? (car kids)))))

  ;; The lines of paragraph `p`, which follows reference definitions that move to the end: its
  ;; first line was their continuation and may open a block now (`2. x`, `- x`). Then its first
  ;; character, when literal punctuation (for `2.` the delimiter), is escaped; #f when that
  ;; does not do (the line opens with raw HTML, say).
  (define (paragraph-after-defs p)
    (define ls (block-lines p #f))
    (cond
      [(not (opens-block? (car ls))) ls]
      [else
       (define cell (paragraph-inlines p))
       (define content (inline-cell-content cell))
       (define x (let ([xs (cell-relative-inlines cell)]) (and (pair? xs) (car xs))))
       (define at
         (and x (text? x) (= (inline-start x) 0) (> (inline-end x) 0) (not (zoned? x 0))
              (cond [(ascii-punct? (string-ref content 0)) 0]
                    [(regexp-match-positions #px"^[0-9]{1,9}[.)]" content)
                     => (lambda (m) (and (not (zoned? x (sub1 (cdar m)))) (sub1 (cdar m))))]
                    [else #f])))
       (define first (and at (string-append (substring (car ls) 0 at) "\\" (substring (car ls) at))))
       (and first (not (opens-block? first)) (cons first (cdr ls)))]))

  ;; Blocks separated by one blank line (`tight?`: none). A list right after a list of the same
  ;; kind takes the other marker family (`-`/`.` and `*`/`)`), or the two would merge.
  ;; Reference definitions are collected for the end as they come (`run`: those just passed),
  ;; except that a paragraph `paragraph-after-defs` cannot repair keeps them right above it,
  ;; as the source had them.
  (define (blocks-lines bs tight? #:first-bullet [first-bullet #f])
    (define (sep acc) (if (or (null? acc) tight?) acc (cons '("") acc)))
    (let loop ([bs bs] [prev-list #f] [acc '()] [first? #t] [run '()])
      (cond
        [(null? bs) (for-each collect-def! (reverse run)) (apply append (reverse acc))]
        [(link-ref-def? (car bs)) (loop (cdr bs) prev-list acc first? (cons (car bs) run))]
        [(and (pair? run) (paragraph? (car bs)))
         (define ls (paragraph-after-defs (car bs)))
         (cond
           [ls (for-each collect-def! (reverse run))
               (loop (cdr bs) #f (cons ls (sep acc)) #f '())]
           [else
            (define group (append (map def-line (reverse run)) (block-lines (car bs) #f)))
            (loop (cdr bs) #f (cons group (sep acc)) #f '())])]
        [else
         (for-each collect-def! (reverse run))
         (define b (car bs))
         ;; `*` after a `-` list of the same kind, and first in a `-` item (`- - -` would be a
         ;; thematic break)
         (define bullet
           (and (list-block? b)
                (if (or (and prev-list (eq? (car prev-list) (list-block-ordered? b)) (eqv? (cdr prev-list) #\-))
                        (and first? (eqv? first-bullet #\-) (not (list-block-ordered? b))))
                    #\* #\-)))
         ;; an HTML block keeps its own indentation, so a list before one is written with a
         ;; content column past it, or the HTML would continue the list's last item
         (define html-indent
           (and (pair? (cdr bs)) (html-block? (cadr bs)) (pair? (html-block-lines (cadr bs)))
                (string-length (car (regexp-match #rx"^ *" (line-text (car (html-block-lines (cadr bs)))))))))
         (define ls (if bullet
                        (list-lines b bullet #:min-width (if html-indent (add1 html-indent) 0))
                        (block-lines b (and first? first-bullet))))
         (loop (cdr bs) (and bullet (cons (list-block-ordered? b) bullet)) (cons ls (sep acc)) #f '())])))

  ;; `bullet` #\- writes `-` bullets or `N.` numbers, #\* writes `*` or `N)`.
  (define (list-lines b bullet #:min-width [min-width 0])
    (define ordered? (list-block-ordered? b))
    (define tight? (list-block-tight? b))
    (define start (or (list-block-start-number b) 1))
    (define delim (if (eqv? bullet #\-) "." ")"))
    (define items
      (for/list ([item (in-list (list-block-children b))] [k (in-naturals)])
        (define marker (if ordered? (string-append (number->string (+ start k)) delim) (string bullet)))
        (define task (case (list-item-task item) [(open) "[ ] "] [(in-progress) "[/] "] [(done) "[x] "] [(cancelled) "[-] "] [else ""]))
        (define body (blocks-lines (list-item-children item) tight?
                                   #:first-bullet (if ordered? #f bullet)))
        (define pad (make-string (max (add1 (string-length marker)) min-width) #\space))
        (define gap (substring pad (string-length marker)))
        (define (indent ls) (for/list ([l (in-list ls)]) (if (string=? l "") "" (string-append pad l))))
        (cond
          [(null? body) (list marker)]
          ;; content starting with whitespace (an HTML block's own indentation) would move the
          ;; item's content column, so such an item starts with an empty line
          [(regexp-match? #rx"^[ \t]" (car body)) (cons marker (indent body))]
          [else (cons (string-append marker gap task (car body)) (indent (cdr body)))])))
    (apply append (if tight? items (add-between items '("")))))

  (define (table-lines b)
    (define (row cells)
      (string-append "|"
                     (apply string-append
                            (for/list ([c (in-list cells)])
                              (define s (cell-markdown (table-cell-inlines c)))
                              (string-append " " (string-replace s "|" "\\|") " |")))))
    (define delims
      (string-append "|"
                     (apply string-append
                            (for/list ([a (in-list (table-alignments b))])
                              (case a [(left) " :-- |"] [(center) " :-: |"] [(right) " --: |"] [else " --- |"])))))
    (append (list (row (table-head b)) delims) (map row (table-rows b))))

  (define body (blocks-lines (document-children doc) #f))
  (define def-lines (map def-line (reverse defs)))
  (define all (cond [(null? def-lines) body]
                    [(null? body) def-lines]
                    [else (append body '("") def-lines)]))
  (if (null? all) "" (string-append (string-join all "\n") "\n")))
