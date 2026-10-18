#lang racket/base
;; The Markdown serializer (design §4.4, mdlib-serialize #327): `document->markdown` is a
;; normalizing pretty-printer. Blocks are rewritten in one house style -- ATX headings (setext
;; only for a heading whose content has a line break, which ATX cannot hold), `-` bullets, `N.`
;; numbering from the list's start, fenced code, one blank line between blocks, reference
;; definitions at the end -- and inline content is printed from the inline tree, escaped just
;; enough that parsing the output gives the same tree modulo positions (tests/serialize-test.rkt).
;; It is not used to save the user's file: the file is the truth (design §4.4).
;;
;; Inline choices that keep the round trip exact:
;; - emphasis keeps the delimiter character the source used (`*` or `_`), since whether a run
;;   can open or close depends on its neighbours and the source's choice is known to work there;
;;   `*` when there is no source token;
;; - shortcut and collapsed references print their label as written: printing the link text
;;   from the tree could change the label's normalized form and lose the definition;
;; - nodes the parser takes verbatim (autolinks, raw HTML, autolink literals, wiki links, tags,
;;   dates, heading keywords) print their content slice;
;; - escapes are also how text is kept from becoming an extension construct: the literal pass
;;   skips escape zones, so `\#`, `\-` in a date, `\.` after `www` and `\@` stay text.
(require racket/list racket/string "ast.rkt" "inlines.rkt")
(provide document->markdown)

;; ============================================================================================
;; Inline content
;; ============================================================================================

(define (ascii-punct? c)
  (and (char<? c #\u80) (or (char<=? #\! c #\/) (char<=? #\: c #\@) (char<=? #\[ c #\`) (char<=? #\{ c #\~))))

(define (num-entity c) (format "&#~a;" (char->integer c)))

;; Characters escaped wherever text appears: inline syntax openers, plus the extension triggers
;; whose extension is on.
(define (always-escape? c ext cell?)
  (case c
    [(#\\ #\` #\* #\_ #\[ #\] #\< #\&) #t]
    [(#\~) (extension-set-strike ext)]
    [(#\|) (and (extension-set-tables ext) (not cell?))] ; cells escape every pipe afterwards
    [(#\#) (extension-set-tags ext)]
    [(#\@) (extension-set-autolink-literal ext)]
    [else #f]))

(define rx-date #px"[0-9]{4}-[0-9]{2}-[0-9]{2}")
(define rx-url-start #px"(?:www[.]|(?:https?|ftp):)")
(define rx-ordered-start #px"^[0-9]{1,9}[.)]")

;; A text node's value as Markdown. `line-start?`: the text begins a line (block-start
;; characters there are escaped, leading whitespace is written as references, which the parser
;; would otherwise strip); `line-end?`: it ends one (trailing whitespace likewise); `flank-start?`
;; and `flank-end?`: it sits right inside an emphasis delimiter, where whitespace would stop the
;; run from opening or closing; `heading?`: inside an ATX heading, where a trailing `#` run would
;; be a closing sequence; `after-shortcut?`: it follows a shortcut reference, where `(` or `:`
;; would turn the reference into an inline link or a definition.
(define (escape-text s ext #:line-start? line-start? #:line-end? line-end? #:flank-start? flank-start?
                     #:flank-end? flank-end? #:heading? heading? #:cell? cell? #:after-shortcut? after-shortcut?
                     #:before-link? before-link? #:after-literal? after-literal?
                     #:raw-head [raw-head 0] #:raw-tail [raw-tail 0])
  (define n (string-length s))
  ;; positions whose character must be backslash-escaped beyond always-escape?
  (define extra (make-hasheqv))
  (when (and (extension-set-dates ext))
    (for ([m (in-list (regexp-match-positions* rx-date s))]) (hash-set! extra (+ (car m) 4) #t)))
  (when (extension-set-autolink-literal ext)
    (for ([m (in-list (regexp-match-positions* rx-url-start s))]) (hash-set! extra (sub1 (cdr m)) #t)))
  (when (and line-start? (> n 0))
    (define first-non-ws (or (for/first ([i (in-range n)] #:unless (memv (string-ref s i) '(#\space #\tab))) i) n))
    (when (< first-non-ws n)
      (define c (string-ref s first-non-ws))
      (cond
        [(memv c '(#\# #\> #\- #\+ #\= #\~ #\: #\|)) (hash-set! extra first-non-ws #t)]
        [(regexp-match-positions rx-ordered-start s first-non-ws)
         => (lambda (m) (hash-set! extra (sub1 (cdar m)) #t))])))
  (when (and after-shortcut? (> n 0) (memv (string-ref s 0) '(#\( #\:))) (hash-set! extra 0 #t))
  (when (and before-link? (> n 0) (eqv? (string-ref s (sub1 n)) #\!)) (hash-set! extra (sub1 n) #t))
  ;; whitespace at a line or delimiter boundary is written as numeric references
  (define lead-ws (if (or line-start? flank-start?)
                      (let loop ([i 0]) (if (and (< i n) (memv (string-ref s i) '(#\space #\tab))) (loop (add1 i)) i))
                      0))
  (define trail-ws (if (or line-end? flank-end?)
                       (let loop ([i n]) (if (and (> i lead-ws) (memv (string-ref s (sub1 i)) '(#\space #\tab))) (loop (sub1 i)) i))
                       n))
  ;; right after an autolink literal, a character the URL or address could run on into is
  ;; written as a reference, which the literal pass treats as a boundary (as the source did)
  (define stop-literal? (and after-literal? (> n 0) (not (char-whitespace? (string-ref s 0)))))
  (define out (open-output-string))
  (for ([c (in-string s)] [i (in-naturals)])
    (cond
      [(or (< i raw-head) (>= i (- n raw-tail))) (write-char c out)]
      [(or (< i lead-ws) (>= i trail-ws) (and stop-literal? (= i 0))) (write-string (num-entity c) out)]
      [(memv c '(#\newline #\return)) (write-string (num-entity c) out)]
      [(or (always-escape? c ext cell?) (hash-ref extra i #f) (and heading? (eqv? c #\#)))
       (write-char #\\ out) (write-char c out)]
      [else (write-char c out)]))
  (get-output-string out))

;; A code span: a backtick run no run inside the value has, padded with a space on each side
;; when the value starts or ends with a backtick, or starts and ends with a space (the parser
;; strips one space from each end then) without being all spaces.
(define (code-span-markdown v)
  (define runs (for/list ([m (in-list (regexp-match* #rx"`+" v))]) (string-length m)))
  (define k (let loop ([k 1]) (if (memv k runs) (loop (add1 k)) k)))
  (define fence (make-string k #\`))
  (define n (string-length v))
  (define pad? (and (> n 0)
                    (or (eqv? (string-ref v 0) #\`) (eqv? (string-ref v (sub1 n)) #\`)
                        (and (eqv? (string-ref v 0) #\space) (eqv? (string-ref v (sub1 n)) #\space)
                             (not (for/and ([c (in-string v)]) (eqv? c #\space)))))))
  (string-append fence (if pad? " " "") v (if pad? " " "") fence))

;; A link destination: bare when it can be, else in angle brackets.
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

(define (break? x) (or (soft-break? x) (hard-break? x)))

(define (contains-break? xs)
  (for/or ([x (in-list xs)])
    (or (break? x)
        (contains-break? (cond [(emph? x) (emph-children x)] [(strong? x) (strong-children x)]
                               [(strike? x) (strike-children x)] [(link? x) (link-children x)]
                               [(image? x) (image-children x)] [else '()])))))

;; Writes inline nodes `xs` (content-relative, from `content`). `line-start?`/`line-end?` say
;; whether the first node begins and the last ends a line; `flank?` whether they sit inside an
;; emphasis delimiter.
(define (write-inlines xs content ext out #:line-start? line-start? #:line-end? line-end?
                       #:flank? [flank? #f] #:heading? [heading? #f] #:cell? [cell? #f])
  (define v (list->vector xs))
  (define n (vector-length v))
  (for ([x (in-vector v)] [i (in-naturals)])
    (define prev (and (> i 0) (vector-ref v (sub1 i))))
    (define next (and (< (add1 i) n) (vector-ref v (add1 i))))
    (define starts-line? (if prev (break? prev) line-start?))
    (define ends-line? (if next (break? next) line-end?))
    (write-inline x content ext out
                  #:line-start? starts-line? #:line-end? ends-line?
                  #:flank-start? (and (not prev) flank?) #:flank-end? (and (not next) flank?)
                  #:heading? heading? #:cell? cell?
                  #:after-shortcut? (and prev (or (link? prev) (image? prev))
                                         (eq? (if (link? prev) (link-kind prev) (image-kind prev)) 'shortcut))
                  #:before-link? (and next (link? next))
                  #:after-literal? (and prev (link? prev) (eq? (link-kind prev) 'literal))
                  #:raw-head (if (text? x) (leftover-run x prev content #:before? #f) 0)
                  #:raw-tail (if (text? x) (leftover-run x next content #:before? #t) 0))))

(define (emphasis? x) (or (emph? x) (strong? x) (strike? x)))

;; Delimiter characters left over from a run that also opened or closed an adjacent emphasis
;; (`***a*b*` is `*` then an emph holding an emph): in the source they are part of that run,
;; and the run's length decides how its neighbours pair (the rule of 3), so they are written
;; raw, as the source had them. Counts the unescaped characters of text `x` that touch
;; emphasis `y`'s delimiter token in the source: at x's end when y follows (`before?`), at its
;; start when y precedes.
(define (leftover-run x y content #:before? before?)
  (cond
    [(not (and y (emphasis? y) (pair? (inline-tokens y)))) 0]
    [else
     (define t (if before? (car (inline-tokens y)) (last (inline-tokens y))))
     (define d (string-ref content (token-start t)))
     (define zones (inline-tokens x)) ; escapes (the backslash only) and entities inside the text
     (define (zoned? i)
       (for/or ([z (in-list zones)])
         (or (and (<= (token-start z) i) (< i (token-end z)))
             (and (eq? (token-role z) 'escape) (= (token-end z) i)))))
     (cond
       [(and before? (= (inline-end x) (token-start t)))
        (let loop ([i (sub1 (inline-end x))] [k 0])
          (if (and (>= i (inline-start x)) (eqv? (string-ref content i) d) (not (zoned? i))) (loop (sub1 i) (add1 k)) k))]
       [(and (not before?) (= (inline-start x) (token-end t)))
        (let loop ([i (inline-start x)] [k 0])
          (if (and (< i (inline-end x)) (eqv? (string-ref content i) d) (not (zoned? i))) (loop (add1 i) (add1 k)) k))]
       [else 0])]))

(define (slice content x) (substring content (inline-start x) (inline-end x)))

;; The delimiter a node's source used, from its first token (`*`, `_`, `~` runs), else `dflt`.
(define (delimiter-of x content dflt)
  (define t (and (pair? (inline-tokens x)) (car (inline-tokens x))))
  (if t (substring content (token-start t) (token-end t)) dflt))

(define (write-inline x content ext out #:line-start? ls? #:line-end? le? #:flank-start? fs? #:flank-end? fe?
                      #:heading? heading? #:cell? cell? #:after-shortcut? after-shortcut? #:before-link? before-link?
                      #:after-literal? after-literal? #:raw-head raw-head #:raw-tail raw-tail)
  (define (children xs #:flank? [flank? #f])
    (write-inlines xs content ext out #:line-start? (and ls? (not flank?)) #:line-end? (and le? (not flank?))
                   #:flank? flank? #:heading? heading? #:cell? cell?))
  (define (delimited x kids dflt)
    (define d (delimiter-of x content dflt))
    (write-string d out) (children kids #:flank? #t) (write-string d out))
  (cond
    [(text? x)
     (write-string (escape-text (text-value x) ext #:line-start? ls? #:line-end? le? #:flank-start? fs?
                                #:flank-end? fe? #:heading? heading? #:cell? cell?
                                #:after-shortcut? after-shortcut? #:before-link? before-link?
                                #:after-literal? after-literal? #:raw-head raw-head #:raw-tail raw-tail)
                   out)]
    [(soft-break? x) (write-string "\n" out)]
    [(hard-break? x) (write-string "\\\n" out)]
    [(code-span? x) (write-string (code-span-markdown (code-span-value x)) out)]
    [(emph? x) (delimited x (emph-children x) "*")]
    [(strong? x) (delimited x (strong-children x) "**")]
    [(strike? x) (delimited x (strike-children x) "~~")]
    [(or (link? x) (image? x))
     (define-values (kind dest title kids label)
       (if (link? x)
           (values (link-kind x) (link-dest x) (link-title x) (link-children x) (link-label x))
           (values (image-kind x) (image-dest x) (image-title x) (image-children x) (image-label x))))
     (define bang (if (image? x) "!" ""))
     (case kind
       [(autolink literal) (write-string (slice content x) out)]
       [(shortcut) (write-string (string-append bang "[" label "]") out)]
       [(collapsed) (write-string (string-append bang "[" label "][]") out)]
       [else
        (write-string bang out) (write-string "[" out)
        (write-inlines kids content ext out #:line-start? #f #:line-end? #f #:heading? heading? #:cell? cell?)
        (write-string "]" out)
        (if (eq? kind 'full)
            (write-string (string-append "[" label "]") out)
            (write-string (string-append "(" (dest-markdown dest)
                                         (if title (string-append " " (title-markdown title)) "")
                                         ")")
                          out))])]
    [(or (raw-html? x) (wiki-link? x) (tag? x) (date-ref? x) (state-keyword? x))
     (write-string (slice content x) out)]
    [else (void)]))

;; A leaf's inline content as Markdown lines.
(define (cell-markdown cell ext #:heading? [heading? #f] #:cell? [cell? #f])
  (define out (open-output-string))
  (write-inlines (cell-relative-inlines cell) (inline-cell-content cell) ext out
                 #:line-start? (not cell?) #:line-end? #t #:heading? heading? #:cell? cell?)
  (get-output-string out))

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

  ;; `ctx`: 'top, 'quote or a list item's bullet character (for the thematic-break choice).
  (define (block-lines b first-in-item)
    (cond
      [(paragraph? b) (string-lines (cell-markdown (paragraph-inlines b) ext))]
      [(heading? b)
       (define cell (heading-inlines b))
       (define has-break? (contains-break? (cell-relative-inlines cell)))
       (cond
         [has-break?
          (append (string-lines (cell-markdown cell ext))
                  (list (if (= (heading-level b) 1) "===" "---")))]
         [else
          (define body (cell-markdown cell ext #:heading? #t))
          (define hashes (make-string (heading-level b) #\#))
          (list (if (string=? body "") hashes (string-append hashes " " body)))])]
      [(thematic-break? b) (list (if (eqv? first-in-item #\*) "---" "***"))]
      [(code-block? b)
       (define lines (map line-text (code-block-lines b)))
       (define info (let ([i (code-block-info b)]) (and i (> (string-length i) 0) i)))
       (define fence (fence-for lines info))
       (append (list (string-append fence (or info ""))) lines (list fence))]
      [(html-block? b) (map line-text (html-block-lines b))]
      [(link-ref-def? b) (collect-def! b) #f]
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

  ;; Blocks separated by one blank line (`tight?`: none). A list right after a list of the same
  ;; kind takes the other marker family (`-`/`.` and `*`/`)`), or the two would merge.
  (define (blocks-lines bs tight? #:first-bullet [first-bullet #f])
    (let loop ([bs bs] [prev-list #f] [acc '()] [first? #t])
      (cond
        [(null? bs) (apply append (reverse acc))]
        [else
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
         (if (not ls)
             (loop (cdr bs) prev-list acc first?)
             (loop (cdr bs) (and bullet (cons (list-block-ordered? b) bullet))
                   (cons ls (if (or (null? acc) tight?) acc (cons '("") acc)))
                   #f))])))

  ;; `bullet` #\- writes `-` bullets or `N.` numbers, #\* writes `*` or `N)`.
  (define (list-lines b bullet #:min-width [min-width 0])
    (define ordered? (list-block-ordered? b))
    (define tight? (list-block-tight? b))
    (define start (or (list-block-start-number b) 1))
    (define delim (if (eqv? bullet #\-) "." ")"))
    (define items
      (for/list ([item (in-list (list-block-children b))] [k (in-naturals)])
        (define marker (if ordered? (string-append (number->string (+ start k)) delim) (string bullet)))
        (define task (case (list-item-task item) [(open) "[ ] "] [(done) "[x] "] [(cancelled) "[-] "] [else ""]))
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
                              (define s (cell-markdown (table-cell-inlines c) ext #:cell? #t))
                              (string-append " " (string-replace s "|" "\\|") " |")))))
    (define delims
      (string-append "|"
                     (apply string-append
                            (for/list ([a (in-list (table-alignments b))])
                              (case a [(left) " :-- |"] [(center) " :-: |"] [(right) " --: |"] [else " --- |"])))))
    (append (list (row (table-head b)) delims) (map row (table-rows b))))

  (define body (blocks-lines (document-children doc) #f))
  (define def-lines
    (for/list ([d (in-list (reverse defs))])
      (string-append "[" (link-ref-def-label d) "]: " (dest-markdown (link-ref-def-dest d))
                     (if (link-ref-def-title d) (string-append " " (title-markdown (link-ref-def-title d))) ""))))
  (define all (cond [(null? def-lines) body]
                    [(null? body) def-lines]
                    [else (append body '("") def-lines)]))
  (if (null? all) "" (string-append (string-join all "\n") "\n")))
