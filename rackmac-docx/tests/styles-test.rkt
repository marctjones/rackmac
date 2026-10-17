#lang racket/base
;; Effective formatting: defaults, style chains, numbering indents, direct formatting, and the
;; toggle rule for bold, italic and the like.
(require racket/list racket/runtime-path racket/string rackunit
         "../xml.rkt" "../model.rkt" "../styles.rkt" "build.rkt")

(define-runtime-path corpus-dir "corpus")

(define styles-xml
  (string-append
   "<?xml version=\"1.0\"?><w:styles " wml-namespaces ">"
   "<w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\"/><w:sz w:val=\"24\"/></w:rPr></w:rPrDefault>"
   "<w:pPrDefault><w:pPr><w:spacing w:after=\"200\" w:line=\"276\" w:lineRule=\"auto\"/></w:pPr></w:pPrDefault></w:docDefaults>"
   "<w:style w:type=\"paragraph\" w:default=\"1\" w:styleId=\"Normal\"><w:name w:val=\"Normal\"/><w:pPr><w:jc w:val=\"both\"/></w:pPr></w:style>"
   "<w:style w:type=\"paragraph\" w:styleId=\"Heading1\"><w:name w:val=\"heading 1\"/><w:basedOn w:val=\"Normal\"/>"
   "<w:pPr><w:keepNext/><w:spacing w:before=\"240\" w:after=\"60\"/><w:jc w:val=\"left\"/></w:pPr><w:rPr><w:b/><w:sz w:val=\"32\"/></w:rPr></w:style>"
   "<w:style w:type=\"paragraph\" w:styleId=\"Heading1Plain\"><w:basedOn w:val=\"Heading1\"/><w:rPr><w:b w:val=\"0\"/></w:rPr></w:style>"
   "<w:style w:type=\"paragraph\" w:styleId=\"Quote\"><w:basedOn w:val=\"Normal\"/><w:rPr><w:i/></w:rPr></w:style>"
   "<w:style w:type=\"character\" w:styleId=\"Strong\"><w:name w:val=\"Strong\"/><w:rPr><w:b/></w:rPr></w:style>"
   "<w:style w:type=\"character\" w:styleId=\"Emphasis\"><w:rPr><w:i/></w:rPr></w:style>"
   "<w:style w:type=\"character\" w:styleId=\"EmphasisRed\"><w:basedOn w:val=\"Emphasis\"/><w:rPr><w:color w:val=\"C00000\"/></w:rPr></w:style>"
   "<w:style w:type=\"paragraph\" w:styleId=\"Loop\"><w:basedOn w:val=\"Loop2\"/></w:style>"
   "<w:style w:type=\"paragraph\" w:styleId=\"Loop2\"><w:basedOn w:val=\"Loop\"/></w:style>"
   "</w:styles>"))

(define numbering-xml
  (string-append "<?xml version=\"1.0\"?><w:numbering " wml-namespaces ">"
                 "<w:abstractNum w:abstractNumId=\"0\"><w:lvl w:ilvl=\"0\"><w:numFmt w:val=\"decimal\"/><w:lvlText w:val=\"%1.\"/>"
                 "<w:pPr><w:ind w:left=\"720\" w:hanging=\"360\"/></w:pPr></w:lvl></w:abstractNum>"
                 "<w:num w:numId=\"1\"><w:abstractNumId w:val=\"0\"/></w:num></w:numbering>"))

(define (r text [rpr ""]) (format "<w:r>~a<w:t>~a</w:t></w:r>" (if (string=? rpr "") "" (format "<w:rPr>~a</w:rPr>" rpr)) text))
(define (p ppr . runs) (format "<w:p>~a~a</w:p>" (if (string=? ppr "") "" (format "<w:pPr>~a</w:pPr>" ppr)) (string-append* runs)))

(define body
  (string-append
   (p "" (r "plain") (r "strong" "<w:rStyle w:val=\"Strong\"/>"))                                            ; 0
   (p "<w:pStyle w:val=\"Heading1\"/>" (r "heading") (r "strong in heading" "<w:rStyle w:val=\"Strong\"/>")
      (r "direct bold" "<w:b/>") (r "direct not bold" "<w:b w:val=\"0\"/>"))                                  ; 1
   (p "<w:pStyle w:val=\"Heading1Plain\"/>" (r "inherits the override"))                                     ; 2
   (p "<w:pStyle w:val=\"Quote\"/>" (r "quote") (r "emphasis in quote" "<w:rStyle w:val=\"EmphasisRed\"/>"))  ; 3
   (p "<w:numPr><w:ilvl w:val=\"0\"/><w:numId w:val=\"1\"/></w:numPr>" (r "numbered"))                       ; 4
   (p "<w:numPr><w:ilvl w:val=\"0\"/><w:numId w:val=\"1\"/></w:numPr><w:ind w:left=\"1440\"/>" (r "numbered, own indent")) ; 5
   (p "<w:pStyle w:val=\"Loop\"/>" (r "cycle"))))                                                              ; 6

(define d (open-docx (make-package (doc-xml body) #:parts (list (cons "word/styles.xml" styles-xml) (cons "word/numbering.xml" numbering-xml)))))
(define f (docx-formatting d))
(define ps (all-paragraphs (docx-body d)))
(define (pf i) (paragraph-format f (list-ref ps i)))
(define (rf i j) (run-format f (list-ref ps i) (list-ref (filter run? (para-kids (list-ref ps i))) j)))

(test-case "paragraphs: defaults, then the style chain, then direct formatting"
  (check-equal? (hash-ref (pf 0) 'jc) "both" "the default paragraph style applies without a w:pStyle")
  (check-equal? (hash-ref (pf 0) 'style) "Normal")
  (check-equal? (hash-ref (pf 0) 'spacing-after) 200 "from w:docDefaults")
  (check-equal? (hash-ref (pf 0) 'line) 276)
  (check-equal? (hash-ref (pf 1) 'jc) "left" "Heading1 overrides Normal")
  (check-equal? (hash-ref (pf 1) 'spacing-after) 60)
  (check-equal? (hash-ref (pf 1) 'spacing-before) 240)
  (check-equal? (hash-ref (pf 1) 'keep-next) #t)
  (check-equal? (hash-ref (pf 1) 'line) 276 "what the style does not set comes from the defaults")
  (check-equal? (style-display-name (formatting-styles f) "Heading1") "heading 1"))

(test-case "a numbering level's indents sit between the style and direct formatting"
  (check-equal? (list (hash-ref (pf 4) 'ind-left) (hash-ref (pf 4) 'ind-hanging)) '(720 360))
  (check-equal? (list (hash-ref (pf 5) 'ind-left) (hash-ref (pf 5) 'ind-hanging)) '(1440 360)))

(test-case "runs: defaults and styles; direct formatting is absolute"
  (check-equal? (hash-ref (rf 0 0) 'size) 24)
  (check-equal? (hash-ref (rf 0 0) 'font) "Times New Roman")
  (check-false (hash-ref (rf 0 0) 'bold))
  (check-true (hash-ref (rf 0 1) 'bold) "Strong in a plain paragraph is bold")
  (check-true (hash-ref (rf 1 0) 'bold) "Heading1 is bold")
  (check-equal? (hash-ref (rf 1 0) 'size) 32)
  (check-false (hash-ref (rf 1 1) 'bold) "a bold character style in a bold heading toggles bold off")
  (check-true (hash-ref (rf 1 2) 'bold) "direct w:b sets bold whatever the styles say")
  (check-false (hash-ref (rf 1 3) 'bold) "direct w:b w:val=0 clears it")
  (check-false (hash-ref (rf 2 0) 'bold) "a based-on style's w:b w:val=0 overrides the bold it inherits"))

(test-case "character style chains inherit; italic toggles against the paragraph style"
  (check-true (hash-ref (rf 3 0) 'italic))
  (check-false (hash-ref (rf 3 1) 'italic) "Emphasis (italic) inside Quote (italic) reads upright")
  (check-equal? (hash-ref (rf 3 1) 'color) "C00000" "EmphasisRed adds its color to what Emphasis gives"))

(test-case "a basedOn cycle does not hang"
  (check-equal? (hash-ref (pf 6) 'style) "Loop")
  (check-false (hash-ref (rf 6 0) 'bold)))

(test-case "the corpus: pandoc's own styles"
  (define c (open-docx (path->string (build-path corpus-dir "pandoc-contract.docx"))))
  (define cf (docx-formatting c))
  (define cps (all-paragraphs (docx-body c)))
  (define title (for/first ([p cps] #:when (equal? (hash-ref (paragraph-format cf p) 'style #f) "Title")) p))
  (check-equal? (hash-ref (paragraph-format cf title) 'jc) "center")
  (define h1 (for/first ([p cps] #:when (equal? (hash-ref (paragraph-format cf p) 'style #f) "Heading1")) p))
  (check-true (hash-ref (paragraph-format cf h1) 'keep-next))
  (check-equal? (hash-ref (paragraph-format cf h1) 'outline-level) 0)
  (define body-run (for*/first ([p cps] #:when (equal? (hash-ref (paragraph-format cf p) 'style #f) "FirstParagraph")
                                [k (para-kids p)] #:when (run? k))
                     (run-format cf p k)))
  (check-equal? (and body-run (hash-ref body-run 'size)) 24 "body text keeps the default 12 pt")
  (check-equal? (and body-run (hash-ref body-run 'font)) "Aptos" "the theme's minor font, resolved")
  (check-equal? (and body-run (hash-ref body-run 'font-theme)) "minorHAnsi")
  (define note-ref (for*/first ([p cps] [k (para-kids p)]
                                #:when (and (run? k) (ormap (lambda (it) (and (x? it) (eq? (x-name it) 'w:footnoteReference))) (run-items k))))
                     (run-format cf p k)))
  (check-equal? (and note-ref (hash-ref note-ref 'vert-align)) "superscript" "the footnote reference style raises it")
  (for* ([p cps] [k (para-kids p)] #:when (run? k))     ; and every run of the corpus resolves
    (check-true (hash? (run-format cf p k)))))

(test-case "theme fonts and colours, tab stops, borders and shading"
  (define theme-xml
    (string-append "<?xml version=\"1.0\"?><a:theme xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\"><a:themeElements>"
                   "<a:clrScheme name=\"x\"><a:dk1><a:sysClr val=\"windowText\" lastClr=\"000000\"/></a:dk1><a:lt1><a:srgbClr val=\"FFFFFF\"/></a:lt1>"
                   "<a:dk2><a:srgbClr val=\"0E2841\"/></a:dk2><a:lt2><a:srgbClr val=\"E8E8E8\"/></a:lt2><a:accent1><a:srgbClr val=\"156082\"/></a:accent1></a:clrScheme>"
                   "<a:fontScheme name=\"x\"><a:majorFont><a:latin typeface=\"Garamond\"/></a:majorFont><a:minorFont><a:latin typeface=\"Book Antiqua\"/></a:minorFont></a:fontScheme>"
                   "</a:themeElements></a:theme>"))
  (define st (string-append "<?xml version=\"1.0\"?><w:styles " wml-namespaces ">"
                            "<w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:asciiTheme=\"minorHAnsi\" w:hAnsiTheme=\"minorHAnsi\"/></w:rPr></w:rPrDefault></w:docDefaults>"
                            "<w:style w:type=\"paragraph\" w:default=\"1\" w:styleId=\"Normal\"><w:pPr><w:tabs><w:tab w:val=\"left\" w:pos=\"720\"/>"
                            "<w:tab w:val=\"right\" w:leader=\"dot\" w:pos=\"9360\"/></w:tabs></w:pPr></w:style>"
                            "<w:style w:type=\"paragraph\" w:styleId=\"Title\"><w:basedOn w:val=\"Normal\"/><w:rPr><w:rFonts w:asciiTheme=\"majorHAnsi\"/></w:rPr></w:style>"
                            "</w:styles>"))
  (define bd (string-append
              "<w:p><w:pPr><w:pStyle w:val=\"Title\"/></w:pPr><w:r><w:rPr><w:color w:val=\"156082\" w:themeColor=\"accent1\"/></w:rPr><w:t>T</w:t></w:r></w:p>"
              "<w:p><w:pPr><w:tabs><w:tab w:val=\"clear\" w:pos=\"720\"/><w:tab w:val=\"center\" w:pos=\"4680\"/></w:tabs>"
              "<w:pBdr><w:bottom w:val=\"single\" w:sz=\"6\" w:color=\"auto\"/><w:top w:val=\"nil\"/></w:pBdr><w:shd w:val=\"clear\" w:fill=\"D9D9D9\"/></w:pPr>"
              "<w:r><w:rPr><w:color w:themeColor=\"text2\"/><w:shd w:val=\"clear\" w:fill=\"FFFF00\"/></w:rPr><w:t>Signature</w:t></w:r></w:p>"))
  (define d (open-docx (make-package (doc-xml bd) #:parts (list (cons "word/styles.xml" st) (cons "word/theme/theme1.xml" theme-xml)))))
  (define f (docx-formatting d))
  (define ps (all-paragraphs (docx-body d)))
  (define (run-of i) (run-format f (list-ref ps i) (car (filter run? (para-kids (list-ref ps i))))))
  (check-equal? (hash-ref (run-of 0) 'font) "Garamond" "the heading's major theme font")
  (check-equal? (hash-ref (run-of 1) 'font) "Book Antiqua" "the defaults' minor theme font")
  (check-equal? (hash-ref (run-of 0) 'color) "156082")
  (check-equal? (hash-ref (run-of 1) 'color) "0E2841" "text2 maps to dark2 without a mapping in settings")
  (check-equal? (hash-ref (run-of 1) 'shading) "FFFF00")
  (define pp (paragraph-format f (list-ref ps 1)))
  (check-equal? (hash-ref pp 'tabs) '(("center" 4680 #f) ("right" 9360 "dot")) "inherited stops kept, 720 cleared, 4680 added")
  (check-equal? (hash-ref (paragraph-format f (list-ref ps 0)) 'tabs) '(("left" 720 #f) ("right" 9360 "dot")))
  (check-equal? (hash-ref pp 'borders) (hasheq 'bottom '("single" 6 "auto")) "a nil border is no border")
  (check-equal? (hash-ref pp 'shading) "D9D9D9"))
