#lang racket/base
;; Files of .doc, read. Those in files/ are made up: macos.doc is from macOS's textutil, the others from LibreOffice 24.2, none from Word itself.
(require rackunit racket/file racket/list racket/runtime-path racket/string "../doc.rkt" (only-in "../settings.rkt" read-letter-settings read-paragraph-settings) "../../rackmac-docx/main.rkt" (only-in "../../rackmac-docx/package.rkt" package-names package-ref read-package) "../../rackmac-compound/main.rkt")
(define-runtime-path files "files")
(define (bytes-of name) (file->bytes (build-path files name)))
(define (read name) (docx->text (open-docx (doc->docx (bytes-of name)))))
;; The words that have a setting, each with what it says.
(define (having t key)
  (define s (word-text-string t))
  (for/list ([p (in-list (word-text-settings t))] #:when (equal? key (if (pair? (third p)) (car (third p)) (third p)))) (cons (substring s (first p) (second p)) (fourth p))))

(test-case "letters, headings, lists and a table"
  (define t (read "report.doc"))
  (check-true (string-prefix? (word-text-string t) "Quarterly report\nPlain, bold, italic and accents: \u00E9 \u00FC \u00F1 \u20AC \u201Cquotes\u201D \u65E5\u672C\u8A9E \u03A9\u03BB.\nNumbers\nFirst point\n"))
  (check-equal? (having t 'heading) '(("Quarterly report" . 1) ("Numbers" . 2)))
  (check-equal? (having t 'italic) '(("italic" . #t)))
  (check-equal? (map (lambda (n) (third (cdr n))) (having t 'word-number)) '("\u2022" "\u2022" "1." "2."))
  (check-equal? (length (filter (lambda (e) (eq? (cdr e) 'row)) (having t 'ends))) 3)
  (check-false (string-contains? (word-text-string t) "Header text")))

(test-case "a file that macOS wrote, with letters that take two places"
  (check-regexp-match #rx"^The title\nPlain, bold, italic, under and a link[.] Caf\u00E9 \u4F60\u597D \U1F600[.]\n" (word-text-string (read "macos.doc"))))

(test-case "links, notes, comments, tracked changes and hidden words"
  (define t (read "rich.doc"))
  (define s (word-text-string t))
  (check-equal? (having t 'link) '(("web link" . "https://example.com/page") ("mail link" . "mailto:someone@example.com")))
  (check-false (string-contains? s "HYPERLINK"))
  (check-equal? (map (lambda (c) (list (car c) (cadr c) (cadddr c))) (having t 'comment))
                '(("t" "Alex Example" "Comment at a point.") ("one on several words" "Robin Sample" "Comment on several words.")))
  (check-equal? (map car (having t 'inserted)) '("inserted words "))
  (check-equal? (map car (having t 'deleted)) '("removed words "))
  (check-true (string-contains? s "Symbol: \u263A."))
  (check-false (string-contains? s "Footnote one")))

(test-case "what a copy keeps that the text does not show"
  (define parts (doc->docx (bytes-of "rich.doc")))
  (define (part name) (bytes->string/utf-8 (package-ref (read-package parts) name)))
  (define (some-part rx) (map part (filter (lambda (n) (regexp-match? rx n)) (package-names (read-package parts)))))
  (check-true (ormap (lambda (s) (string-contains? s "Sample header")) (some-part #rx"^word/header")))
  (check-true (ormap (lambda (s) (regexp-match? #rx"<w:instrText[^>]*> PAGE </w:instrText>" s)) (some-part #rx"^word/footer")))
  (check-regexp-match #rx"Footnote one[.]" (part "word/footnotes.xml"))
  (check-regexp-match #rx"<w:vanish/>" (part "word/document.xml")))

;; pages.doc: two sections with their own paper, margins and headers, a picture in a line and one beside the text, a box of words, a check box, tab stops
;; and a page break. LibreOffice wrote it from a .docx made up for this.
(test-case "sections, headers, pictures, boxes and tab stops"
  (define its (read-package (doc->docx (bytes-of "pages.doc"))))
  (define (part name) (bytes->string/utf-8 (package-ref its name)))
  (define document (part "word/document.xml"))
  (define (all rx) (regexp-match* rx document))
  (define sections (regexp-match* #rx"<w:sectPr>.*?</w:sectPr>" document))
  (check-equal? (length sections) 2)
  (check-regexp-match #rx"<w:pgSz w:w=\"11906\" w:h=\"16838\"/><w:pgMar w:top=\"1134\" w:right=\"1134\" w:bottom=\"1134\" w:left=\"1134\"" (first sections))
  (check-regexp-match #rx"<w:pgSz w:w=\"15840\" w:h=\"12240\" w:orient=\"landscape\"/><w:pgMar w:top=\"1440\"" (second sections))
  (define (header-of section)
    (define id (second (regexp-match #rx"<w:headerReference w:type=\"default\" r:id=\"([^\"]*)\"" section)))
    (part (string-append "word/" (second (regexp-match (string-append "Id=\"" id "\"[^>]*Target=\"([^\"]*)\"") (part "word/_rels/document.xml.rels"))))))
  (check-regexp-match #rx"First header" (header-of (first sections)))
  (check-regexp-match #rx"Second header" (header-of (second sections)))
  (check-equal? (length (all #rx"<wp:inline")) 1)
  (check-equal? (length (all #rx"<wp:anchor")) 1)
  (check-regexp-match #rx"<wp:extent cx=\"914400\" cy=\"457200\"/>" document)
  (check-regexp-match #rx"<wp:posOffset>1828800</wp:posOffset>" document)
  (for ([name '("word/media/image1.png" "word/media/image2.png")]) (check-regexp-match #rx#"^\211PNG" (package-ref its name)))
  (check-regexp-match #rx"<w:txbxContent>.*Words in a box.*</w:txbxContent>" document)
  (check-regexp-match #rx"<w:checkBox><w:sizeAuto/><w:default w:val=\"1\"/></w:checkBox>" document)
  (check-regexp-match #rx"<w:tab w:val=\"left\" w:pos=\"2880\"/><w:tab w:val=\"right\" w:leader=\"dot\" w:pos=\"7200\"/>" document)
  (check-regexp-match #px"<w:pageBreakBefore/>.{0,120}Kept on a new page" document)
  (check-regexp-match #rx"Second section" (word-text-string (read "pages.doc"))))

(test-case "lists whose length counts their levels too"
  (define c (open-compound (bytes-of "report.doc")))
  (define changed
    (for/list ([n (in-list (node-children (compound-root c)))] #:when (eq? (node-kind n) 'stream))
      (define its (bytes-copy (read-stream c n)))
      (when (string=? (node-name n) "WordDocument")
        (define at (+ 158 (* 8 73)))
        (integer->integer-bytes (+ 400 (integer-bytes->integer its #f #f at (+ at 4))) 4 #f #f its at))
      (cons (node-name n) its)))
  (check-equal? (docx->text (open-docx (doc->docx (write-compound changed)))) (read "report.doc")))

(test-case "marks of tracked changes that say the opposite of the style"
  (define-values (as-one as-opposite) (values (bytes #x00 #x08 1 #x01 #x08 1) (bytes #x00 #x08 129 #x01 #x08 129)))
  (check-equal? (read-letter-settings as-opposite) (read-letter-settings as-one))
  (check-equal? (hash-ref (read-letter-settings as-opposite) 'deleted) #t)
  (check-equal? (hash-ref (read-letter-settings (bytes #x00 #x08 128)) 'deleted) #f))

(test-case "files that cannot be read say why"
  (define (says rx bytes) (check-regexp-match rx (doc->docx bytes)))
  (says #rx"password" (bytes-of "secret.doc"))
  (says #rx"[.]rtf" #"{\\rtf1 hello}")
  (says #rx"[.]html" #"<html><body>Hello</body></html>")
  (says #rx"not a [.]doc file" #"plain words")
  (says #rx"not a [.]doc file" (write-compound '(("Workbook" . #"abc"))))
  (says #rx"password" (write-compound '(("EncryptedPackage" . #"abc") ("EncryptionInfo" . #"abc"))))
  (define old (make-bytes 2048 0))
  (bytes-copy! old 0 (bytes #xDC #xA5 #x68 0))
  (says #rx"before Word 97" (write-compound (list (cons "WordDocument" old))))
  (check-equal? (doc->docx #"PK\3\4rest") #"PK\3\4rest"))

(test-case "a damaged file is a sentence or a document, soon"
  (for ([name '("rich.doc" "pages.doc")])
   (define good (bytes-of name))
   (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed 608)
    (for ([_ (in-range 300)])
      (define bad (bytes-copy good))
      (for ([_ (in-range 12)]) (bytes-set! bad (+ 512 (random (- (bytes-length bad) 512))) (random 256)))
      (define from (current-inexact-milliseconds))
      (define made (with-handlers ([exn:fail? exn-message]) (doc->docx bad)))
      (check-true (or (string? made) (bytes? made)))
      (check-true (< (- (current-inexact-milliseconds) from) 3000))
      (when (bytes? made) (check-not-exn (lambda () (docx->text (open-docx made)))))))))

(test-case "lines beside a paragraph and the colour behind it, as Word 97 writes them and as later ones do (#990)"
  (define old (bytes #x24 #x64 6 1 0 1  #x26 #x64 12 3 6 13  #x25 #x64 255 255 255 255  #x2D #x44 #xE0 0))
  (define its (read-paragraph-settings old))
  (check-equal? (hash-ref its 'line-above) '("single" 6 #f 1))
  (check-equal? (hash-ref its 'line-below) '("double" 12 "FF0000" 13))
  (check-equal? (hash-ref its 'line-left 'none) #f "a line that is taken away is not one that nothing is said of")
  (check-false (hash-has-key? its 'line-right))
  (check-equal? (hash-ref its 'ground) "FFFF00")
  (define new (bytes #x4E #xC6 8 #x12 #x34 #x56 0 8 1 4 0  #x4D #xC6 10 0 0 0 255 #xC0 #xC0 #xC0 0 0 0))
  (check-equal? (hash-ref (read-paragraph-settings new) 'line-above) '("single" 8 "123456" 4))
  (check-equal? (hash-ref (read-paragraph-settings new) 'ground) "c0c0c0"))
