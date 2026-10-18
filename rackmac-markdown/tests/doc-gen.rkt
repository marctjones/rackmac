#lang racket/base
;; A grammar-based generator of CommonMark documents (design §5, mdlib-oracle #326): headings
;; (ATX and setext), paragraphs with emphasis soup, code spans, links (inline, full, collapsed,
;; shortcut), images, autolinks, entities, escapes and hard breaks; block quotes with lazy
;; lines; bullet and ordered lists nested to depth 4, tight and loose, with varied marker
;; spacing; fenced and indented code; thematic breaks; reference definitions; tabs. Any string
;; is valid Markdown, so the generator aims at inputs where parsers tend to differ, not at
;; "correct" documents. Left out, because the oracle package departs from cmark there (see
;; oracle-regressions.rktd, which pins cmark's behaviour for each): raw HTML (the comment and
;; block rules changed in CommonMark 0.31); a tab opening a fenced-code line (the package
;; expands it); a tab in a line's trailing whitespace (cmark strips it, the package keeps it);
;; indented code directly inside a list item (a blank line it absorbs makes cmark's list loose,
;; not the package's); a setext underline right after a definition (cmark and the spec text
;; differ there, so neither is a fair oracle); a reference definition inside a list item (the
;; package does not count the blank line after an item left empty by one); an unclosed fence
;; (its content would take later lines' tabs); a soft break inside an image description (cmark
;; writes a space in the alt text, the package a newline).
;; `(generate-document seed)` is deterministic in `seed`.
(require racket/list racket/string)
(provide generate-document)

(define words '("foo" "bar" "baz" "qux" "matter" "client" "a" "b" "x1" "naïve" "Œuvre" "end."))

(define (generate-document seed)
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed seed))
  (define (rnd n) (random n rng))
  (define (chance p) (< (random rng) p))
  (define (pick xs) (list-ref xs (rnd (length xs))))
  (define labels '("ref" "Foo Bar" "x" "*em*" "ü"))

  ;; --- inlines ---------------------------------------------------------------------------
  (define (inline-bit depth)
    (case (rnd 24)
      [(0 1) (string-append (pick '("*" "_" "**" "__" "***")) (pick words))]
      [(2 3) (string-append (pick words) (pick '("*" "_" "**" "__" "***")))]
      [(4) (format "*~a ~a*" (pick words) (pick words))]
      [(5) (format "__~a__" (pick words))]
      [(6) (format "`~a`" (pick '("code" "a`b" " x " "*no*" "<t>")))]
      [(7) (format "``~a``" (pick '("a`b" "`" " ` ")))]
      [(8) (if (> depth 1) (pick words)
               (format "[~a](~a~a)" (inline-run (add1 depth) 2) (pick '("/u" "<a b>" "/p(q)" "" "http://x.y/ü"))
                       (pick '("" " \"t\"" " 'q'" " (p)"))))]
      [(9) (if (> depth 1) (pick words) (format "[~a][~a]" (inline-run (add1 depth) 2) (pick labels)))]
      [(10) (format "[~a]" (pick labels))]
      [(11) (format "[~a][]" (pick labels))]
      [(12) (format "![~a](/img.png~a)" (inline-run (add1 depth) 2) (pick '("" " \"title\"")))]
      [(13) (pick '("<http://a.b/c?d=e&f>" "<mailto:x@y.z>" "<x@y.z>" "< not a link >"))]
      [(14) (pick '("&amp;" "&copy;" "&#35;" "&#x22;" "&nbsp;" "&bogus;" "&#0;"))]
      [(15) (pick '("\\*" "\\_" "\\[" "\\\\" "\\`" "\\#" "\\a"))]
      [(16) (pick '("[" "]" "(" ")" "<" ">" "!"))]
      [(17) "\t"]
      [(18) (pick '("~" "|" "#" "-" "+" "1."))]
      [else (pick words)]))
  ;; trimmed, and never opening a fence: leading and trailing whitespace is added on purpose
  ;; where wanted, not by accident
  (define (inline-run depth n)
    (define r (string-trim (string-join (for/list ([_ (in-range (add1 (rnd n)))]) (inline-bit depth)) (pick '(" " " " "" "  ")))))
    (cond [(string=? r "") (pick words)]
          [(regexp-match? #rx"^(```|~~~)" r) (string-append (pick words) " " r)]
          [else r]))
  (define (paragraph-lines)
    (for/list ([k (in-range (add1 (rnd 3)))])
      (string-append (if (and (> k 0) (chance 0.15)) (pick '(" " "   " "\t")) "")
                     (inline-run 0 5)
                     (if (chance 0.1) (pick '("  " "\\")) ""))))

  ;; --- blocks: each a list of (lazy-ok? . line) ------------------------------------------
  (define (plain ls) (map (lambda (l) (cons #f l)) ls))
  ;; `in-item?`: directly inside a list item, where indented code is not generated
  (define (block depth in-item?)
    (case (rnd (if (< depth 4) 14 9))
      [(0 1 2) (let ([ls (paragraph-lines)]) (cons (cons #f (car ls)) (map (lambda (l) (cons #t l)) (cdr ls))))]
      [(3) (plain (list (string-append (make-string (add1 (rnd 6)) #\#) (pick '(" " "  " "\t"))
                                       (inline-run 0 3) (pick '("" " #" " ##" "#")))))]
      [(4) (plain (list (inline-run 0 3) (pick '("===" "---" "  ==" "- -"))))]
      [(5) (plain (list (pick '("***" "- - -" "___" " **  * ** * ** * **" "*-*"))))]
      [(6) (let ([f (pick '("```" "~~~" "````"))])
             (plain (append (list (string-append f (pick '("" "racket" " a b" "{.x}"))))
                            (for/list ([_ (in-range (rnd 3))])
                              (pick (if (equal? f "```") '("x = *1*" "  indented" "a\ttab" "" "<b>")
                                        '("x = *1*" "  indented" "a\ttab" "" "```" "<b>"))))
                            (list f))))]
      [(7) (if in-item? (plain (list (pick words))) (plain (for/list ([_ (in-range (add1 (rnd 3)))]) (string-append (pick '("    " "\t" "     ")) (pick words)))))]
      [(8) (if in-item? (plain (list (pick words))) (plain (list (format "[~a]: ~a~a" (pick labels) (pick '("/u" "<a b>" "/v")) (pick '("" " \"T\"" "\n  'two'"))))))]
      [(9 10) (quote-block depth)]
      [else (list-block depth)]))
  ;; blocks separated by a blank line, or (one time in five) not; always after a definition
  (define (blocks depth n [in-item? #f])
    (let loop ([k (add1 (rnd n))] [acc '()] [after-def? #f])
      (if (= k 0) acc
          (let* ([b (block depth in-item?)]
                 [def? (and (pair? b) (regexp-match? #rx"^\\[[^]]*\\]: " (cdr (car b))))])
            (loop (sub1 k)
                  (append acc (if (null? acc) '() (if (or after-def? (chance 0.8)) (plain '("")) '())) b)
                  def?)))))
  ;; one prefix per quote, so its content stays aligned
  (define (quote-block depth)
    (define prefix (pick '("> " ">" " > ")))
    (for/list ([l (in-list (blocks (add1 depth) 3))])
      (cond [(and (car l) (chance 0.3)) l] ; a lazy continuation line
            [(string=? (cdr l) "") (cons #f (pick '(">" "> ")))]
            [else (cons #f (string-append prefix (cdr l)))])))
  (define (list-block depth)
    (define ordered? (chance 0.4))
    (define bullet (pick '("-" "*" "+")))
    (define delim (pick '("." ")")))
    (define start (pick '(1 1 0 3 10)))
    (define loose? (chance 0.3))
    (apply append
           (for/list ([i (in-range (add1 (rnd 4)))])
             (define marker (if ordered? (format "~a~a" (+ start i) delim) bullet))
             (define gap (pick '(" " " " "  " "   ")))
             (define pad (make-string (+ (string-length marker) (string-length gap)) #\space))
             (define body (if (chance 0.05) '() (blocks (add1 depth) 2 #t)))
             (define lines
               (if (null? body)
                   (plain (list marker))
                   ;; the gap alone sets the content column (a quote's ` > ` would widen it)
                   (cons (cons (car (car body)) (string-append marker gap (string-trim (cdr (car body)) #:right? #f)))
                         (for/list ([l (in-list (cdr body))])
                           (cond [(string=? (cdr l) "") l]
                                 [(and (car l) (chance 0.2)) l]
                                 [else (cons (car l) (string-append pad (cdr l)))])))))
             (if (and loose? (> i 0)) (cons (cons #f "") lines) lines))))

  (string-append (string-join (map cdr (blocks 0 6)) "\n") "\n"))
