#lang racket/base
;; Numbering labels (docs/RICH-DOCUMENTS-DESIGN.md §3.2). These pin the specification's rules
;; with the outlines lawyers use; Word's own PDF output is the oracle the design names for the
;; open cases (§7.2.3), run where Word is installed.
(require racket/list racket/string racket/runtime-path rackunit
         "../model.rkt" "../numbering.rkt" "build.rkt")

(define-runtime-path corpus-dir "corpus")

(define (numbering-xml . defs)
  (string-append "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>"
                 "<w:numbering " wml-namespaces ">" (string-append* defs) "</w:numbering>"))
(define (lvl ilvl fmt text #:start [start 1] #:legal [legal #f] #:restart [restart #f] #:suff [suff #f])
  (format "<w:lvl w:ilvl=\"~a\"><w:start w:val=\"~a\"/><w:numFmt w:val=\"~a\"/>~a~a<w:lvlText w:val=\"~a\"/>~a</w:lvl>"
          ilvl start fmt (if restart (format "<w:lvlRestart w:val=\"~a\"/>" restart) "") (if legal "<w:isLgl/>" "") text
          (if suff (format "<w:suff w:val=\"~a\"/>" suff) "")))
(define (abstract id . lvls) (format "<w:abstractNum w:abstractNumId=\"~a\">~a</w:abstractNum>" id (string-append* lvls)))
(define (num id abs #:overrides [ovs ""]) (format "<w:num w:numId=\"~a\"><w:abstractNumId w:val=\"~a\"/>~a</w:num>" id abs ovs))
(define (np level text #:num [n 1] #:style [style #f])
  (format "<w:p><w:pPr>~a~a</w:pPr><w:r><w:t>~a</w:t></w:r></w:p>"
          (if style (format "<w:pStyle w:val=\"~a\"/>" style) "")
          (if level (format "<w:numPr><w:ilvl w:val=\"~a\"/><w:numId w:val=\"~a\"/></w:numPr>" level n) "")
          text))
(define (labels-of body numbering #:styles [styles #f])
  (define d (open-docx (make-package (doc-xml body) #:parts (append (list (cons "word/numbering.xml" numbering))
                                                                       (if styles (list (cons "word/styles.xml" styles)) '())))))
  (define h (docx-numbering-labels d))
  (for/list ([p (in-list (all-paragraphs (docx-body d)))])
    (define l (hash-ref h (para-id p) #f))
    (and l (label-text l))))

(define legal-outline
  (abstract 0 (lvl 0 "upperRoman" "Article %1") (lvl 1 "decimalZero" "Section %1.%2" #:legal #t)
              (lvl 2 "lowerLetter" "(%3)") (lvl 3 "lowerRoman" "(%4)")))

(test-case "Article I / Section 1.01 / (a) / (i)"
  (check-equal? (labels-of (string-append (np 0 "Definitions") (np 1 "Terms") (np 2 "first") (np 3 "sub") (np 3 "sub")
                                          (np 2 "second") (np 1 "Interpretation") (np 0 "Term") (np 1 "Commencement")
                                          (np 1 "Renewal") (np #f "plain text") (np 2 "item"))
                           (numbering-xml legal-outline (num 1 0)))
                '("Article I" "Section 1.01" "(a)" "(i)" "(ii)" "(b)" "Section 1.02" "Article II" "Section 2.01"
                  "Section 2.02" #f "(a)")))

(test-case "a start value, and w:lvlRestart"
  (check-equal? (labels-of (string-append (np 0 "a") (np 1 "b") (np 0 "c") (np 1 "d"))
                           (numbering-xml (abstract 0 (lvl 0 "decimal" "%1." #:start 5) (lvl 1 "decimal" "%1.%2" #:restart 0)) (num 1 0)))
                '("5." "5.1" "6." "6.2")
                "w:lvlRestart 0: level 2 never restarts"))

(test-case "two lists of one definition continue each other; a w:startOverride restarts"
  (define defs (numbering-xml (abstract 0 (lvl 0 "decimal" "%1."))
                              (num 1 0) (num 2 0)
                              (num 3 0 #:overrides "<w:lvlOverride w:ilvl=\"0\"><w:startOverride w:val=\"1\"/></w:lvlOverride>")))
  (check-equal? (labels-of (string-append (np 0 "a" #:num 1) (np 0 "b" #:num 1) (np 0 "c" #:num 2) (np 0 "d" #:num 3) (np 0 "e" #:num 3)) defs)
                '("1." "2." "3." "1." "2.")))

(test-case "a w:lvlOverride with its own w:lvl replaces the level"
  (check-equal? (labels-of (string-append (np 0 "a" #:num 1) (np 0 "b" #:num 2))
                           (numbering-xml (abstract 0 (lvl 0 "decimal" "%1."))
                                          (num 1 0)
                                          (num 2 0 #:overrides (format "<w:lvlOverride w:ilvl=\"0\">~a</w:lvlOverride>" (lvl 0 "upperLetter" "%1)" #:start 3)))))
                '("1." "C)")))

(test-case "numbering through a style and the styles it is based on"
  (define styles (string-append "<?xml version=\"1.0\"?><w:styles " wml-namespaces ">"
                                "<w:style w:type=\"paragraph\" w:styleId=\"Article\"><w:pPr><w:numPr><w:numId w:val=\"1\"/></w:numPr></w:pPr></w:style>"
                                "<w:style w:type=\"paragraph\" w:styleId=\"ArticleBold\"><w:basedOn w:val=\"Article\"/></w:style>"
                                "<w:style w:type=\"paragraph\" w:styleId=\"Section\"><w:pPr><w:numPr><w:ilvl w:val=\"1\"/><w:numId w:val=\"1\"/></w:numPr></w:pPr></w:style>"
                                "</w:styles>"))
  (check-equal? (labels-of (string-append (np #f "x" #:style "Article") (np #f "y" #:style "Section") (np #f "z" #:style "ArticleBold"))
                           (numbering-xml legal-outline (num 1 0)) #:styles styles)
                '("Article I" "Section 1.01" "Article II")))

(test-case "formats"
  (check-equal? (for/list ([n '(1 4 9 14 40 1990)]) (format-number n "upperRoman")) '("I" "IV" "IX" "XIV" "XL" "MCMXC"))
  (check-equal? (for/list ([n '(1 26 27 28 53)]) (format-number n "lowerLetter")) '("a" "z" "aa" "bb" "aaa"))
  (check-equal? (for/list ([n '(1 2 3 4 11 12 13 21 22 101)]) (format-number n "ordinal"))
                '("1st" "2nd" "3rd" "4th" "11th" "12th" "13th" "21st" "22nd" "101st"))
  (check-equal? (map (lambda (n) (format-number n "cardinalText")) '(1 13 20 42)) '("One" "Thirteen" "Twenty" "Forty-two"))
  (check-equal? (map (lambda (n) (format-number n "ordinalText")) '(1 2 3 5 12 20 21 42)) '("First" "Second" "Third" "Fifth" "Twelfth" "Twentieth" "Twenty-first" "Forty-second"))
  (check-equal? (format-number 7 "decimalZero") "07")
  (check-equal? (format-number 12 "decimalZero") "12")
  (check-equal? (format-number 3 "decimalEnclosedParen") "(3)")
  (check-equal? (format-number 2 "chicago") (string (integer->char #x2020)))
  (check-equal? (format-number 5 "chicago") "**")
  (check-false (format-number 3 "japaneseCounting")))

(test-case "bullets, and what the engine does not model shows ?"
  (check-equal? (labels-of (string-append (np 0 "a") (np 1 "b") (np 0 "c" #:num 9))
                           (numbering-xml (abstract 0 (format "<w:lvl w:ilvl=\"0\"><w:numFmt w:val=\"bullet\"/><w:lvlText w:val=\"~a\"/></w:lvl>" (string (integer->char #xF0B7)))
                                                      (lvl 1 "japaneseCounting" "%2."))
                                          (num 1 0)))
                (list (string (integer->char #x2022)) "?" "?")))

(test-case "a bullet is the sign that its font has there"
  (define (bullet font place)
    (first (labels-of (np 0 "a")
                      (numbering-xml (abstract 0 (format "<w:lvl w:ilvl=\"0\"><w:numFmt w:val=\"bullet\"/><w:lvlText w:val=\"~a\"/><w:rPr><w:rFonts w:ascii=\"~a\" w:hAnsi=\"~a\"/></w:rPr></w:lvl>" place font font))
                                     (num 1 0)))))
  (check-equal? (for/list ([its '(("Symbol" "\uF0B7") ("Symbol" "\uF0A8") ("Symbol" "-") ("Wingdings" "\uF0A7") ("Wingdings" "\uF0D8") ("Wingdings 2" "\uF0A3") ("Courier New" "o") ("Wingdings" "\uF024"))])
                  (bullet (first its) (second its)))
                '("\u2022" "\u2666" "\u2212" "\u25AA" "\u27A2" "\u25A1" "o" "\u2022")))

(test-case "the corpus contract: pandoc's lists"
  (define d (open-docx (path->string (build-path corpus-dir "pandoc-contract.docx"))))
  (define h (docx-numbering-labels d))
  (define labelled (for/list ([p (in-list (all-paragraphs (docx-body d)))] #:when (hash-ref h (para-id p) #f))
                     (cons (label-text (hash-ref h (para-id p))) (substring (para-text p) 0 (min 12 (string-length (para-text p)))))))
  (check-equal? (map car labelled) '("1." "2." "a." "b." "c." "3.")))
