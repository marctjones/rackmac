#lang racket/base
;; The XML layer: what parsing keeps, what writing produces, and what canonical equality
;; (docs/RICH-DOCUMENTS-DESIGN.md §2.3) ignores and does not.
(require rackunit "../xml.rkt")

(define (rt s) (bytes->xdoc (xdoc->bytes (bytes->xdoc (string->bytes/utf-8 s)))))
(define (doc s) (bytes->xdoc (string->bytes/utf-8 s)))

(test-case "declaration and the gap after it are kept verbatim"
  (define d (doc "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n<a/>"))
  (check-equal? (xdoc-decl d) "version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"")
  (check-equal? (xdoc-gap d) "\r\n")
  (check-equal? (xdoc->bytes d) #"<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n<a/>")
  (check-equal? (xdoc-before d) '() "the declaration is not also a processing instruction"))

(test-case "character data merges: text, entities, character references, CDATA"
  (define d (doc "<w:t xmlns:w=\"u\">a &amp; b &lt; &#233;<![CDATA[<raw>]]>z</w:t>"))
  (check-equal? (x-kids (xdoc-root d)) (list (string-append "a & b < " (string (integer->char 233)) "<raw>z")))
  (check-true (canonical=? d (rt "<w:t xmlns:w=\"u\">a &amp; b &lt; &#233;<![CDATA[<raw>]]>z</w:t>"))))

(test-case "prefixes, attribute order and values survive"
  (define d (doc "<w:p xmlns:w=\"u\" w14:paraId=\"1A\" w:rsidR=\"00\"><mc:AlternateContent/></w:p>"))
  (check-equal? (x-name (xdoc-root d)) 'w:p)
  (check-equal? (map car (x-attrs (xdoc-root d))) '(xmlns:w w14:paraId w:rsidR))
  (check-equal? (x-name (car (x-kids (xdoc-root d)))) 'mc:AlternateContent)
  (check-equal? (x-attr (xdoc-root (rt "<a v=\"x &amp; &quot;y&quot; &#9;z\"/>")) 'v) "x & \"y\" \tz"))

(test-case "each namespace has its usual prefix once it is read, and every prefix is declared once it is written"
  (define (usual s) (xdoc->bytes (let ([d (doc s)]) (struct-copy xdoc d [root (with-usual-prefixes (xdoc-root d))]))))
  (define w "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  (define rels "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
  (check-equal? (usual (format "<w:a xmlns:w=\"~a\" xmlns:q=\"~a\" xmlns:r=\"urn:mine\" q:id=\"1\" r:x=\"2\"/>" w rels))
                (string->bytes/utf-8 (format "<w:a xmlns:w=\"~a\" xmlns:r=\"~a\" xmlns:other-r=\"urn:mine\" r:id=\"1\" other-r:x=\"2\"/>" w rels)))
  ;; the default namespace holds for elements alone, and until there is another
  (check-equal? (usual (format "<a xmlns=\"~a\" v=\"1\"><b xmlns=\"urn:mine\"><c/></b><d/></a>" w))
                (string->bytes/utf-8 (format "<w:a xmlns:w=\"~a\" v=\"1\"><b xmlns=\"urn:mine\"><c/></b><w:d/></w:a>" w)))
  (check-equal? (xdoc->bytes (doc (format "<w:a xmlns:w=\"~a\"><w:b r:id=\"1\"/></w:a>" w)))
                (string->bytes/utf-8 (format "<w:a xmlns:w=\"~a\" xmlns:r=\"~a\"><w:b r:id=\"1\"/></w:a>" w rels)))
  (define newer (xdoc-root (bytes->xdoc (xdoc->bytes (doc (format "<w:a xmlns:w=\"~a\" w14:paraId=\"1\"/>" w))))))
  (check-equal? (x-attr newer 'mc:Ignorable) "w14")
  (check-true (and (x-attr newer 'xmlns:w14) (x-attr newer 'xmlns:mc) #t))
  ;; what declares all it uses stays as it is
  (define whole (format "<w:a xmlns:w=\"~a\"><b:c xmlns:b=\"urn:mine\" b:d=\"1\"/></w:a>" w))
  (check-equal? (usual whole) (string->bytes/utf-8 whole)))

(test-case "comments and processing instructions are kept"
  (define d (rt "<a><!-- note --><?pi data?></a>"))
  (check-equal? (x-kids (xdoc-root d)) (list (xcomment " note ") (xpi 'pi "data"))))

(test-case "canonical equality ignores attribute order and separators between elements"
  (check-true (canonical=? (doc "<a x=\"1\" y=\"2\"><b/></a>") (doc "<a y=\"2\" x=\"1\">\n  <b/>\n</a>")))
  (check-false (canonical=? (doc "<a><b/></a>") (doc "<a><b x=\"1\"/></a>")))
  (check-false (canonical=? (doc "<a><b/><c/></a>") (doc "<a><c/><b/></a>")) "order of elements matters"))

(test-case "canonical equality keeps text exactly, and whitespace under xml:space=preserve"
  (check-false (canonical=? (doc "<w:t> a</w:t>") (doc "<w:t>a</w:t>")) "leaf text is compared exactly")
  (check-false (canonical=? (doc "<p xml:space=\"preserve\"><b/> <c/></p>") (doc "<p xml:space=\"preserve\"><b/><c/></p>")))
  (check-true (canonical=? (doc "<p><b/> <c/></p>") (doc "<p><b/><c/></p>"))))

(test-case "canonical-difference says where"
  (check-false (canonical-difference (doc "<a><b/></a>") (doc "<a> <b/> </a>")))
  (check-regexp-match #rx"attributes differ at a/0/b" (canonical-difference (doc "<a><b/></a>") (doc "<a><b x=\"1\"/></a>")))
  (check-regexp-match #rx"declarations differ"
                      (canonical-difference (doc "<?xml version=\"1.0\"?><a/>") (doc "<?xml version=\"1.0\" standalone=\"yes\"?><a/>"))))

(test-case "the writer escapes what it must"
  (check-equal? (x->string (x 'a '((v . "<\"&\t>")) (list "1 < 2 & 3 > 0")))
                "<a v=\"&lt;&quot;&amp;&#9;&gt;\">1 &lt; 2 &amp; 3 &gt; 0</a>")
  (check-equal? (x->string (x 'w:b '() '())) "<w:b/>"))

(test-case "UTF-8 with a byte-order mark and UTF-16 round-trip with their encoding"
  (define bom (bytes-append #"\357\273\277" #"<a>x</a>"))
  (check-equal? (xdoc-encoding (bytes->xdoc bom)) 'utf-8-bom)
  (check-equal? (xdoc->bytes (bytes->xdoc bom)) bom)
  (define u16 (bytes-append #"\377\376" (let ([c (bytes-open-converter "UTF-8" "UTF-16LE")])
                                          (define-values (b n s) (bytes-convert c #"<a>caf\303\251</a>"))
                                          b)))
  (define d (bytes->xdoc u16))
  (check-equal? (xdoc-encoding d) 'utf-16le)
  (check-equal? (x-kids (xdoc-root d)) (list (string-append "caf" (string (integer->char 233)))))
  (check-equal? (xdoc->bytes d) u16))
