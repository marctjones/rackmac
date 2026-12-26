#lang racket/base
;; Numbering labels (docs/RICH-DOCUMENTS-DESIGN.md §3.2): the "Article I", "Section 1.01", "(a)"
;; and "(i)" a lawyer reads before a paragraph, computed in one pass over the body the way Word
;; displays them.
;;
;; A paragraph is numbered by its w:numPr (w:numId, w:ilvl), given directly or through its style
;; and the styles it is based on. A w:numId names a w:num, which points at a w:abstractNum (through
;; a numbering style when the abstract definition has a w:numStyleLink) and may override levels:
;; a w:lvlOverride with a w:startOverride restarts that level the first time the w:num numbers it;
;; one with a w:lvl replaces the level's definition and restarts at its start. Counters belong to the abstract definition,
;; so two w:num instances of one definition continue each other unless an override restarts them.
;; A level restarts when a shallower level is numbered, or, with w:lvlRestart w:val="R", only when
;; one of the first R levels is (0: never). w:lvlText's %1...%9 are the counters of levels 1-9,
;; each in its own level's format, or all in Arabic numerals when the level has w:isLgl.
;;
;; The cases the specification leaves open -- counters across w:num instances, restarts against
;; overrides, tracked deletions of numbered paragraphs -- are to be checked against Word's own
;; output (design §7.2.3). Until then: the caller chooses the view (pass the accepted or rejected
;; body), and a paragraph whose numbering uses anything modelled here not at all gets the label
;; "?" with `unsupported?` set, never a guessed number.
(require racket/list racket/string "xml.rkt" "package.rkt" "model.rkt" "revisions.rkt" "symbols.rkt")
(provide (struct-out label) numbering-labels make-numbering format-number docx-numbering-labels level-ppr part-root)

;; suffix: 'tab 'space 'nothing. template: the level's w:lvlText ("Section %1.%2") or #f; number:
;; the label from its first placeholder to its last ("1.01" of "Section 1.01"), what a
;; cross-reference without its context shows -- used to recognise cached cross-reference text.
(struct label (text suffix level num-id unsupported? template number) #:transparent)
;; font: that of its label, or #f
(struct lvl (start fmt text restart legal? suffix font) #:transparent)
(struct numdef (abstract overrides) #:transparent) ; overrides: hash ilvl -> (cons start-or-#f lvl-or-#f)

(define (val e name) (let ([k (and e (x-kid e name))]) (and k (x-attr k 'w:val))))
(define (int s [default #f]) (or (and s (string->number s 10)) default))

;; ---- parsing numbering.xml and styles.xml ---------------------------------------------------

(define (parse-lvl e)
  (lvl (int (val e 'w:start) 0)
       (or (val e 'w:numFmt) "decimal")
       (val e 'w:lvlText)
       (int (val e 'w:lvlRestart))
       (let ([k (x-kid e 'w:isLgl)]) (and k (not (member (x-attr k 'w:val) '("0" "false" "off")))))
       (case (val e 'w:suff) [("space") 'space] [("nothing") 'nothing] [else 'tab])
       (let* ([rpr (x-kid e 'w:rPr)] [fonts (and rpr (x-kid rpr 'w:rFonts))]) (and fonts (or (x-attr fonts 'w:ascii) (x-attr fonts 'w:hAnsi))))))

(define (parse-numbering root)
  (define abstracts (make-hash))   ; id -> (cons levels-hash style-link)
  (define nums (make-hash))        ; numId -> numdef
  (for ([e (in-list (if root (x-elements root) '()))])
    (case (x-name e)
      [(w:abstractNum)
       (define levels (for/hash ([l (in-list (x-kids-named e 'w:lvl))]) (values (int (x-attr l 'w:ilvl) 0) (parse-lvl l))))
       (hash-set! abstracts (x-attr e 'w:abstractNumId) (cons levels (val e 'w:numStyleLink)))]
      [(w:num)
       (hash-set! nums (x-attr e 'w:numId)
                  (numdef (val e 'w:abstractNumId)
                          (for/hash ([o (in-list (x-kids-named e 'w:lvlOverride))])
                            (values (int (x-attr o 'w:ilvl) 0)
                                    (cons (int (val o 'w:startOverride))
                                          (let ([l (x-kid o 'w:lvl)]) (and l (parse-lvl l))))))))]))
  (values abstracts nums))

;; style id -> (list based-on num-id ilvl), for paragraph and numbering styles.
(define (parse-styles root)
  (for/hash ([e (in-list (if root (x-kids-named root 'w:style) '()))])
    (define ppr (x-kid e 'w:pPr))
    (define numpr (and ppr (x-kid ppr 'w:numPr)))
    (values (x-attr e 'w:styleId)
            (list (val e 'w:basedOn) (and numpr (val numpr 'w:numId)) (and numpr (int (val numpr 'w:ilvl)))))))

(define (part-root d type-suffix)
  (define r (for/first ([r (in-list (part-rels (docx-pkg d) (docx-main d)))]
                        #:when (regexp-match? (pregexp (string-append "/" type-suffix "$")) (or (rel-type r) "")))
              r))
  (define xd (and r (package-xdoc (docx-pkg d) (resolve-target (docx-main d) (rel-target r)))))
  (and xd (xdoc-root xd)))

;; ---- formats ---------------------------------------------------------------------------------

(define (roman n)
  (let loop ([n n] [pairs '((1000 . "m") (900 . "cm") (500 . "d") (400 . "cd") (100 . "c") (90 . "xc")
                            (50 . "l") (40 . "xl") (10 . "x") (9 . "ix") (5 . "v") (4 . "iv") (1 . "i"))] [acc ""])
    (cond [(null? pairs) acc]
          [(>= n (caar pairs)) (loop (- n (caar pairs)) pairs (string-append acc (cdar pairs)))]
          [else (loop n (cdr pairs) acc)])))

(define (letter n)                        ; Word's: A..Z, then AA, BB, ... ZZ, then AAA
  (define c (integer->char (+ 97 (modulo (sub1 n) 26))))
  (make-string (add1 (quotient (sub1 n) 26)) c))

(define small '("zero" "one" "two" "three" "four" "five" "six" "seven" "eight" "nine" "ten" "eleven"
                "twelve" "thirteen" "fourteen" "fifteen" "sixteen" "seventeen" "eighteen" "nineteen"))
(define tens '("" "" "twenty" "thirty" "forty" "fifty" "sixty" "seventy" "eighty" "ninety"))
(define (cardinal n)
  (cond [(< n 20) (list-ref small n)]
        [(< n 100) (let ([t (list-ref tens (quotient n 10))] [u (remainder n 10)])
                     (if (zero? u) t (string-append t "-" (list-ref small u))))]
        [else #f]))
(define (ordinal-word n)
  (define c (cardinal n))
  (and c
       (let ([irregular '(("one" . "first") ("two" . "second") ("three" . "third") ("five" . "fifth")
                          ("eight" . "eighth") ("nine" . "ninth") ("twelve" . "twelfth"))])
         (define parts (string-split c "-"))
         (define lastw (last parts))
         (define fixed (cond [(assoc lastw irregular) => cdr]
                             [(string-suffix? lastw "y") (string-append (substring lastw 0 (sub1 (string-length lastw))) "ieth")]
                             [else (string-append lastw "th")]))
         (string-join (append (drop-right parts 1) (list fixed)) "-"))))
(define (capitalize s) (if (string=? s "") s (string-append (string-upcase (substring s 0 1)) (substring s 1))))

;; -> string, or #f for a format this engine does not model.
(define (format-number n fmt)
  (case fmt
    [("decimal") (number->string n)]
    [("decimalZero") (if (< n 10) (format "0~a" n) (number->string n))]
    [("upperRoman") (and (> n 0) (string-upcase (roman n)))]
    [("lowerRoman") (and (> n 0) (roman n))]
    [("upperLetter") (and (> n 0) (string-upcase (letter n)))]
    [("lowerLetter") (and (> n 0) (letter n))]
    [("ordinal") (let ([suffix (cond [(memv (remainder n 100) '(11 12 13)) "th"]
                                     [else (case (remainder n 10) [(1) "st"] [(2) "nd"] [(3) "rd"] [else "th"])])])
                   (format "~a~a" n suffix))]
    [("cardinalText") (let ([c (cardinal n)]) (and c (capitalize c)))]
    [("ordinalText") (let ([c (ordinal-word n)]) (and c (capitalize c)))]
    [("decimalEnclosedParen") (format "(~a)" n)]
    [("decimalEnclosedCircle") (and (<= 1 n 20) (string (integer->char (+ #x2460 (sub1 n)))))]
    [("chicago") (let ([marks (vector "*" (string (integer->char #x2020)) (string (integer->char #x2021)) (string (integer->char #xA7)))])
                   (and (> n 0) (make-string* (add1 (quotient (sub1 n) 4)) (vector-ref marks (modulo (sub1 n) 4)))))]
    [("none") ""]
    [else #f]))
(define (make-string* k s) (string-append* (for/list ([i (in-range k)]) s)))

;; A bullet's text with the signs of its font as characters. One that nothing is known of is a usual bullet.
(define (bullet-text s font)
  (cond
    [(not s) (string (integer->char #x2022))]
    [else (list->string (for/list ([c (in-string s)])
                          (cond [(font-sign font c)] [(place-in-font? c) (or (and (not font) (font-sign "Wingdings" c)) #\u2022)] [else c])))]))

;; ---- the pass ----------------------------------------------------------------------------------

;; A part's root parsed once: roots are immutable, and a document projected again after each edit
;; (projection.rkt's cache) passes the same ones.
(define parses (make-weak-hasheq))
(define (parsed root parse) (if root (hash-ref! parses root (lambda () (parse root))) (parse root)))

;; Counts the numbered paragraphs of one text, which are given in order. -> two procedures:
;;   (its-numbering ppr)       the w:numId and level that a w:pPr or #f gives a paragraph, itself or by its style; #f for none
;;   (next-label! num-id ilvl) the label of the next paragraph of that list and level
(define (make-numbering numbering-root styles-root)
  (define-values (abstracts nums) (apply values (parsed numbering-root (lambda (r) (call-with-values (lambda () (parse-numbering r)) list)))))
  (define styles (parsed styles-root parse-styles))
  (define counters (make-hash))       ; abstract id -> mutable vector of 10 (#f or count)
  (define started (make-hash))        ; (cons numId ilvl) -> #t once the num has numbered that level
  (define (style-numbering sid [depth 0])
    (define s (and sid (< depth 20) (hash-ref styles sid #f)))
    (cond [(not s) (values #f #f)]
          [(cadr s) (values (cadr s) (caddr s))]
          [else (style-numbering (car s) (add1 depth))]))
  (define (its-numbering ppr)
    (define numpr (and ppr (x-kid ppr 'w:numPr)))
    (define-values (snum silvl) (style-numbering (val ppr 'w:pStyle)))
    (define num (or (and numpr (val numpr 'w:numId)) snum))
    (define ilvl (max 0 (min 8 (or (and numpr (int (val numpr 'w:ilvl))) silvl 0))))   ; Word has nine levels
    (values (and (not (equal? num "0")) num) ilvl))
  ;; numId -> (values abstract-id levels) following one numStyleLink.
  (define (resolve-abstract num-id [depth 0])
    (define nd (hash-ref nums num-id #f))
    (define ab (and nd (hash-ref abstracts (numdef-abstract nd) #f)))
    (cond
      [(not ab) (values #f #f)]
      [(and (cdr ab) (< depth 3))
       (define-values (snum _) (style-numbering (cdr ab)))
       (if (and snum (not (equal? snum num-id))) (resolve-abstract snum (add1 depth)) (values (numdef-abstract nd) (car ab)))]
      [else (values (numdef-abstract nd) (car ab))]))
  (define (effective-lvl num-id levels k)
    (define nd (hash-ref nums num-id #f))
    (define ov (and nd (hash-ref (numdef-overrides nd) k #f)))
    (or (and ov (cdr ov)) (hash-ref levels k #f)))
  (define (next-label! num-id ilvl)
    (define-values (abs-id levels) (resolve-abstract num-id))
    (define L (and levels (effective-lvl num-id levels ilvl)))
    (cond
      [(not L) (label "?" 'tab ilvl num-id #t #f #f)]
      [else
       (define cs (hash-ref! counters abs-id (lambda () (make-vector 10 #f))))
       (define nd (hash-ref nums num-id))
       (define ov (hash-ref (numdef-overrides nd) ilvl #f))
       (define first-use? (not (hash-ref started (cons num-id ilvl) #f)))
       (hash-set! started (cons num-id ilvl) #t)
       ;; First use of a w:num whose override restarts the level (a w:startOverride, or a w:lvl
       ;; of its own, taken to restart at that w:lvl's start: to verify against Word).
       (vector-set! cs ilvl (cond [(and first-use? ov (or (car ov) (and (cdr ov) (lvl-start (cdr ov))))) => values]
                                  [(vector-ref cs ilvl) => add1]
                                  [else (lvl-start L)]))
       (for ([m (in-range (add1 ilvl) 10)])
         (define Lm (effective-lvl num-id levels m))
         (define r (and Lm (lvl-restart Lm)))
         (when (cond [(not r) #t] [(zero? r) #f] [else (< ilvl r)])
           (vector-set! cs m #f)))
       (cond
         [(equal? (lvl-fmt L) "bullet") (label (bullet-text (lvl-text L) (lvl-font L)) (lvl-suffix L) ilvl num-id #f #f #f)]
         [else
          (define unsupported? #f)
          (define (substitute template)
            (regexp-replace* #rx"%([1-9])" template
                             (lambda (all k)
                               (define j (sub1 (string->number k)))
                               (define Lj (effective-lvl num-id levels j))
                               (define n (or (vector-ref cs j) (and Lj (lvl-start Lj)) 1))
                               (define fmt (if (and (lvl-legal? L) (< j ilvl)) "decimal" (if Lj (lvl-fmt Lj) "decimal")))
                               (or (format-number n fmt) (begin (set! unsupported? #t) "?")))))
          (define template (or (lvl-text L) ""))
          (define text (substitute template))
          (define span (regexp-match-positions #rx"%[1-9](?:.*%[1-9])?" template))
          (define number (and span (substitute (substring template (caar span) (cdar span)))))
          (if unsupported?
              (label "?" (lvl-suffix L) ilvl num-id #t #f #f)
              (label text (lvl-suffix L) ilvl num-id #f template number))])]))
  (values its-numbering next-label!))

;; blocks: the body in the view to number (pass (accept-all body) for the accepted view).
;; -> hash para-id -> label, for every numbered paragraph with an id.
(define (numbering-labels blocks numbering-root styles-root)
  (define-values (its-numbering next-label!) (make-numbering numbering-root styles-root))
  (for*/fold ([out (hash)]) ([p (in-list (all-paragraphs blocks))])
    (define-values (num-id ilvl) (its-numbering (para-ppr p)))
    (define lab (and num-id (next-label! num-id ilvl)))
    (if (and lab (para-id p)) (hash-set out (para-id p) lab) out)))

;; The paragraph properties a numbering level gives its paragraphs (the w:lvl's own w:pPr, usually
;; its indents), or #f: from the w:num's level override when it has a w:lvl, else the abstract
;; definition. Abstract definitions reached through w:numStyleLink are not followed here.
(define (level-ppr numbering-root num-id ilvl)
  (define kids (if numbering-root (x-elements numbering-root) '()))
  (define num (for/first ([e (in-list kids)] #:when (and (eq? (x-name e) 'w:num) (equal? (x-attr e 'w:numId) num-id))) e))
  (define (lvl-in e) (for/first ([l (in-list (x-kids-named e 'w:lvl))] #:when (equal? (int (x-attr l 'w:ilvl) 0) ilvl)) l))
  (define override
    (and num (for/first ([o (in-list (x-kids-named num 'w:lvlOverride))] #:when (equal? (int (x-attr o 'w:ilvl) 0) ilvl))
               (x-kid o 'w:lvl))))
  (define abs-id (and num (val num 'w:abstractNumId)))
  (define abstract (and abs-id (for/first ([e (in-list kids)] #:when (and (eq? (x-name e) 'w:abstractNum) (equal? (x-attr e 'w:abstractNumId) abs-id))) e)))
  (define l (or override (and abstract (lvl-in abstract))))
  (and l (x-kid l 'w:pPr)))

(define (docx-numbering-labels d #:view [view 'accepted])
  (numbering-labels (if (eq? view 'accepted) (accept-all (docx-body d)) (reject-all (docx-body d)))
                    (part-root d "numbering") (part-root d "styles")))
