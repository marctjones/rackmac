#lang racket/base
;; The language of text, set in an editor and written into a .docx (rackmac #1014).
(require racket/list racket/string rackunit "../main.rkt" (only-in "../package.rkt" package-ref) "build.rkt")

(define (r s [properties ""]) (string-append "<w:r><w:rPr>" properties "</w:rPr><w:t xml:space=\"preserve\">" s "</w:t></w:r>"))
(define (p . inside) (string-append "<w:p>" (string-append* inside) "</w:p>"))
(define (opened body [styles #f])
  (open-docx (docx-bytes body #:parts (if styles (list (cons "word/styles.xml" (string-append "<?xml version=\"1.0\"?><w:styles " wml-namespaces ">" styles "</w:styles>"))) '()))))
;; from..to in this language, and no other said there
(define (in-language t from to tag)
  (word-text (word-text-string t)
             (cons (list from to 'word-language tag)
                   (append* (for/list ([s (in-list (word-text-settings t))])
                              (define-values (a b) (values (first s) (second s)))
                              (cond [(or (not (eq? (third s) 'word-language)) (<= b from) (<= to a)) (list s)]
                                    [else (append (if (< a from) (list (list* a from (cddr s))) '()) (if (< to b) (list (list* to b (cddr s))) '()))]))))))
(define (saved d t) (open-docx (docx->bytes (docx-with-text d t))))
(define (languages-of d) (sort (for/list ([s (in-list (word-text-settings (docx->text d)))] #:when (eq? (third s) 'word-language)) (list (first s) (second s) (fourth s))) < #:key first))
(define (written d) (regexp-replace* #rx"(?s:^.*<w:body>|<w:sectPr.*$)" (bytes->string/utf-8 (package-ref (docx-pkg d) "word/document.xml")) ""))

(test-case "words and the ends of paragraphs get a language, and keep what else is said of them"
  (define d (opened (string-append (p (r "one two" "<w:b/><w:lang w:val=\"en-US\" w:eastAsia=\"ja-JP\"/>")) (p))))
  (define new (saved d (in-language (docx->text d) 4 9 "de-DE")))
  (check-equal? (languages-of new) '((0 4 "en-US") (4 9 "de-DE")))
  (check-regexp-match #rx"<w:b/><w:lang w:val=\"de-DE\" w:eastAsia=\"ja-JP\"/>" (written new)))

(test-case "what the styles say already is not said again"
  (define d (opened (p (r "one" "<w:lang w:val=\"fr-FR\"/>")) "<w:docDefaults><w:rPrDefault><w:rPr><w:lang w:val=\"de-DE\"/></w:rPr></w:rPrDefault></w:docDefaults>"))
  (define new (saved d (in-language (docx->text d) 0 4 "de-DE")))
  (check-equal? (languages-of new) '((0 4 "de-DE")))
  (check-false (regexp-match? #rx"w:lang" (written new))))

(test-case "spelling is not to be checked, and is again, also where a style says that it is not"
  (define d (opened (p "<w:pPr><w:pStyle w:val=\"Code\"/></w:pPr>" (r "one")) "<w:style w:type=\"paragraph\" w:styleId=\"Code\"><w:name w:val=\"Code\"/><w:rPr><w:noProof/></w:rPr></w:style>"))
  (check-equal? (languages-of d) '((0 4 none)))
  (define checked (saved d (in-language (docx->text d) 0 4 "en-GB")))
  (check-equal? (languages-of checked) '((0 4 "en-GB")))
  (check-regexp-match #rx"<w:noProof w:val=\"0\"/><w:lang w:val=\"en-GB\"/>" (written checked))
  (define not-checked (saved checked (in-language (docx->text checked) 0 4 'none)))
  (check-equal? (languages-of not-checked) '((0 4 none))))

(test-case "where the text says no language the file keeps its own"
  (define d (opened (p (r "one" "<w:lang w:val=\"fr-FR\"/>"))))
  (define t (docx->text d))
  (check-equal? (docx-with-text d (word-text (word-text-string t) (filter (lambda (s) (not (eq? (third s) 'word-language))) (word-text-settings t)))) d))
