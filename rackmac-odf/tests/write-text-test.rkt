#lang racket/base
;; OpenDocument texts that are changed in the .docx document made of them and written back (rackmac-odf/from-word.rkt).
(require racket/list racket/string rackunit "../../rackmac-docx/main.rkt" (only-in "../../rackmac-docx/office-file.rkt" office-part-names) "../as-word.rkt" "../from-word.rkt" "../package.rkt" "../../rackmac-docx/made-of.rkt" "build.rkt" "editing.rkt")

(define (p s [style #f]) (if style (format "<text:p text:style-name=\"~a\">~a</text:p>" style s) (format "<text:p>~a</text:p>" s)))
(define (item . s) (format "<text:list-item>~a</text:list-item>" (string-append* s)))
(define (cell s [more ""]) (format "<table:table-cell~a>~a</table:table-cell>" more s))
(define numbers
  (string-append "<text:list-style style:name=\"L\"><text:list-level-style-number text:level=\"1\" style:num-format=\"1\" style:num-suffix=\".\"/>"
                 "<text:list-level-style-number text:level=\"2\" style:num-format=\"a\" style:num-suffix=\")\" text:display-levels=\"2\"/></text:list-style>"))
;; One of everything: spaces, links, lists that go on, joined cells and a table in one, tracked changes, comments, a note, a picture, a text box, fields and marks.
(define info "<office:change-info><dc:creator>Ann</dc:creator><dc:date>2026-01-02T03:04:05</dc:date></office:change-info>")
(define (region kind id . x) (format "<text:changed-region xml:id=\"~a\" text:id=\"~a\"><text:~a>~a~a</text:~a></text:changed-region>" id id kind info (string-append* x) kind))
(define png #"\211PNG\r\n\32\nnot all of one")
(define rich
  (odf 'text #:more (list (cons "Pictures/a.png" png) (cons "Thumbnails/thumbnail.png" png))
       #:common "<style:style style:name=\"Standard\" style:family=\"paragraph\"/><style:style style:name=\"Base\" style:family=\"paragraph\" style:parent-style-name=\"Standard\"><style:paragraph-properties fo:margin-left=\"72pt\" fo:text-align=\"center\"/><style:text-properties fo:font-size=\"20pt\" fo:font-weight=\"bold\"/></style:style><style:style style:name=\"Heading_20_1\" style:display-name=\"Heading 1\" style:family=\"paragraph\" style:parent-style-name=\"Standard\" style:default-outline-level=\"1\"/><style:style style:name=\"Strong\" style:family=\"text\"><style:text-properties fo:font-weight=\"bold\"/></style:style><text:outline-style style:name=\"Outline\"><text:outline-level-style text:level=\"1\" style:num-format=\"1\" style:num-suffix=\".\"/></text:outline-style>"
       #:automatic (string-append numbers "<style:style style:name=\"P1\" style:family=\"paragraph\" style:parent-style-name=\"Base\"><style:paragraph-properties fo:text-align=\"end\" fo:break-before=\"page\"/></style:style><style:style style:name=\"T1\" style:family=\"text\"><style:text-properties fo:font-size=\"50%\" fo:font-weight=\"normal\" style:text-position=\"super 58%\"/></style:style>")
       (string-append
        "<text:tracked-changes>" (region "insertion" "i") (region "deletion" "d" (p "gone")) (region "deletion" "dd" (p "one") (p "two") (p "three")) (region "format-change" "f") "</text:tracked-changes><text:sequence-decls/>"
        "<text:h text:style-name=\"Heading_20_1\" text:outline-level=\"1\">Title</text:h>"
        (p "big<text:span text:style-name=\"T1\">small <text:span text:style-name=\"Strong\">both</text:span></text:span>" "P1")
        (p "  a  \n b<text:s text:c=\"3\"/>c<text:tab/>d<text:line-break/>e <text:a xlink:type=\"simple\" xlink:href=\"https://example.com\" text:style-name=\"Link\">here</text:a> <text:a xlink:href=\"#Part|outline\">there</text:a><text:soft-page-break/>")
        "<text:list xml:id=\"one\" text:style-name=\"L\">" (item (p "a") (p "more")) (item (p "b") "<text:list>" (item (p "c")) (item (p "d")) "</text:list>") "</text:list>"
        (p "between") "<text:list text:style-name=\"L\" text:continue-list=\"one\">" (item (p "e")) "</text:list>"
        "<text:list text:style-name=\"L\">" (item (p "f")) "<text:list-item text:start-value=\"7\">" (p "seven") "</text:list-item>" (item (p "eight")) "</text:list>"
        "<table:table table:name=\"T\"><table:table-column table:number-columns-repeated=\"3\"/><table:table-row>"
        (cell (p "wide") " table:number-columns-spanned=\"2\" table:number-rows-spanned=\"2\"") "<table:covered-table-cell/>" (cell (string-append (p "x") (p "y"))) "</table:table-row>"
        "<table:table-row><table:covered-table-cell/><table:covered-table-cell/>" (cell (string-append "<table:table><table:table-row>" (cell (p "in")) "</table:table-row></table:table>")) "</table:table-row></table:table>"
        (p "a<text:change-start text:change-id=\"i\"/>new<text:change-end text:change-id=\"i\"/>b<text:change text:change-id=\"d\"/>c")
        (p "x<text:change text:change-id=\"dd\"/>y")
        (p "<text:change-start text:change-id=\"f\"/>fmt<text:change-end text:change-id=\"f\"/> t")
        (p "<office:annotation office:name=\"n\"><dc:creator>Bo</dc:creator><dc:date>2026-01-02</dc:date><text:p>Why?</text:p></office:annotation>said<office:annotation-end office:name=\"n\"/> and<text:note text:id=\"ftn1\" text:note-class=\"footnote\"><text:note-citation>1</text:note-citation><text:note-body><text:p>Below</text:p></text:note-body></text:note> z")
        (p "pt<office:annotation><dc:creator>Bo</dc:creator><dc:date>2026-01-02</dc:date><text:p>Here</text:p></office:annotation>after")
        (p (string-append "x<draw:frame svg:width=\"72pt\" svg:height=\"36pt\"><draw:image xlink:href=\"Pictures/a.png\"/><svg:desc>A cat</svg:desc></draw:frame>" "<draw:frame><draw:text-box>" (p "boxed") "</draw:text-box></draw:frame>y"))
        "<text:section text:name=\"S\">" (p "in <text:date>1 May</text:date> field") "</text:section><text:table-of-content><text:index-body><text:index-title>" (p "Contents") "</text:index-title>" (p "One 1") "</text:index-body></text:table-of-content>"
        (p "a<text:bookmark text:name=\"m\"/>b<text:bookmark-start text:name=\"k\"/>q<text:bookmark-end text:name=\"k\"/><draw:custom-shape/>c<draw:frame><draw:object/></draw:frame><text:reference-mark text:name=\"r\"/>"))))
(define me '("Me" "2026-02-02T03:04:05Z"))
(define (at s) (place rich s))
(define (after s) (+ (at s) (string-length s)))
(define (has? bytes . all) (for ([s (in-list all)]) (check-true (string-contains? (content bytes) s) (format "~a is not in ~a" s (cadr (regexp-match #rx"<text:h (.*)" (string-append (content bytes) "<text:h ")))))))
(define (refused rx thunk) (check-exn (lambda (e) (and (exn:fail:user? e) (regexp-match? rx (exn-message e)))) thunk))

(test-case "a file that is not changed keeps its bytes"
  (for ([b (in-list (list rich (sample "report.odt") (empty-odf-bytes 'text)))]) (check-equal? (edited b) b)))

(test-case "a heading in a new document, which has no styles yet, looks as headings do"
  (define b (edited (empty-odf-bytes 'text) (typed 0 0 "Scope\nWords") (set-to 0 6 'word-style "Heading1") (set-to 0 6 'word-size 16) (set-to 0 6 'bold #t)))
  (check-equal? (map (lambda (s) (take s 2)) (settings-of b 'bold)) '((0 6)))
  (check-false (string-contains? (content b) "text:span")))

(test-case "a letter typed in any paragraph and taken away again leaves all of the rest as it is written"
  (define b (sample "report.odt"))
  (define before (canonical-content b))
  (for ([line (in-list (settings-of b 'word-paragraph))])
    (define one (edited b (typed (first line) (first line) "x")))
    (check-not-equal? (canonical-content one) before)
    (check-equal? (canonical-content (edited one (typed (first line) (add1 (first line)) ""))) before)))

(test-case "what is beside the place of a change stays"
  (define typed-in (edited rich (typed (at "\nboxed") (at "\nboxed") "z") (typed (after "said") (after "said") "!")))
  (has? typed-in "Why?" "said!<office:annotation-end office:name=\"n\"/>" "text:id=\"ftn1\"" "<draw:image xlink:href=\"Pictures/a.png\"/><svg:desc>A cat</svg:desc>" "boxed" "yz</text:p>"
        "<text:section text:name=\"S\">" "<text:date>1 May</text:date>" "<text:table-of-content>")
  (define marks (edited rich (typed (sub1 (string-length (words rich))) (sub1 (string-length (words rich))) "end")))
  (has? marks "<text:bookmark text:name=\"m\"/>" "<text:bookmark-start text:name=\"k\"/>q<text:bookmark-end text:name=\"k\"/><draw:custom-shape/>" "<draw:object/>" "<text:reference-mark text:name=\"r\"/>"))

(test-case "the package: the type first and as it is, every part but the small picture of the old first page, and each id once"
  (define b (edited rich (typed 0 0 "x")))
  (check-equal? (subbytes b 0 4) #"PK\3\4")
  (check-equal? (bytes->list (subbytes b 8 10)) '(0 0) "stored")
  (check-equal? (subbytes b 28 77) (bytes-append #"\0\0mimetype" #"application/vnd.oasis.opendocument.text"))
  (check-equal? (part-text b "Thumbnails/thumbnail.png") #f)
  ;; LibreOffice does not open a file whose list of parts is missing
  (for ([file (in-list (list b (edited (sample "report.odt") (typed 0 0 "x")) (edited (empty-odf-bytes 'text) (typed 0 0 "x"))))])
    (define listed (map cadr (regexp-match* #rx"manifest:full-path=\"([^\"]*)\"" (or (part-text file "META-INF/manifest.xml") "") #:match-select values)))
    (define there (filter (lambda (n) (not (or (string=? n "mimetype") (string-prefix? n "META-INF/")))) (office-part-names (open-odf file 'text))))
    (check-false (check-duplicates listed))
    (check-equal? (sort (filter (lambda (n) (not (string-suffix? n "/"))) listed) string<?) (sort there string<?))
    (check-not-false (member "/" listed)))
  (check-true (string? (part-text b "styles.xml")))
  (define xml-ids (map cadr (regexp-match* #rx"xml:id=\"([^\"]*)\"" (content b) #:match-select values)))
  (check-false (check-duplicates xml-ids)))

(test-case "spaces, tabs and ends of lines are written as the format has them"
  (define b (edited (empty-odf-bytes 'text) (typed 0 0 " a   b\tc \n")))
  (has? b "<text:s/>a <text:s text:c=\"2\"/>b<text:tab/>c")
  (check-equal? (words b) " a   b\tc \n\n"))

(test-case "looks of letters and paragraphs"
  (define two (edited (empty-odf-bytes 'text) (typed 0 0 "Hello world\nSecond")))
  (define b (edited two (set-to 0 5 'bold #t) (set-to 6 11 'word-size 14) (set-to 11 12 'align 'center) (set-to 12 18 'link "https://e.org/")))
  (check-equal? (settings-of b 'bold) '((0 5 #t)))
  (check-equal? (filter (lambda (r) (= (third r) 14)) (settings-of b 'word-size)) '((6 11 14)))
  (check-equal? (settings-of b 'align) '((11 12 center)))
  (has? b "xlink:href=\"https://e.org/\"")
  ;; a field has one look: on all of it that is kept, and on a part of it nothing is lost in silence
  (define day (at "1 May"))
  (has? (edited rich (set-to day (+ day 5) 'bold #t)) "<text:date>1 May</text:date></text:span>")
  (refused #rx"one look" (lambda () (edited rich (set-to (+ day 2) (+ day 5) 'bold #t))))
  ;; a size that is a part of another says how much it is where the paragraph gets another style
  (define under (edited rich (set-to (at "\na b ") (add1 (at "\na b ")) 'word-style "Standard")))
  (check-equal? (map third (filter (lambda (r) (<= (first r) (at "small") (sub1 (second r)))) (settings-of under 'word-size))) '(10)))

(test-case "lists: Return makes an item, and an item can go one level down, or out"
  (define more (edited rich (typed (after "\nc") (after "\nc") "\nnew")))
  (has? more (string-append (item (p "c")) (item (p "new")) (item (p "d"))))
  (define e (third (findf (lambda (r) (= (first r) (after "between\ne"))) (settings-of rich 'word-number))))
  (define down (edited rich (set-to (after "between\ne") (add1 (after "between\ne")) 'word-number (list-set e 1 1))))
  (check-equal? (second (third (findf (lambda (r) (= (first r) (after "between\ne"))) (settings-of down 'word-number)))) 1)
  (define out (edited rich (set-to (after "between\ne") (add1 (after "between\ne")) 'word-number #f)))
  (has? out (string-append (p "between") (p "e")))
  (define made (edited (edited (empty-odf-bytes 'text) (typed 0 0 "One\nTwo")) (set-to 3 4 'word-number '("numbers-1" 0 "1." tab)) (set-to 7 8 'word-number '("numbers-1" 0 "2." tab))))
  (check-equal? (map third (map third (settings-of made 'word-number))) '("1." "2.")))

(test-case "tracked changes"
  (define b (edited rich (set-to (at "eight") (after "eight") 'deleted me) (typed (at "tween") (at "tween") "NEW") (set-to (at "tween") (+ 3 (at "tween")) 'inserted me)))
  (check-equal? (words b) (string-replace (words rich) "between" "beNEWtween"))
  (check-not-false (member (list (at "tween") (+ 3 (at "tween")) '("Me" "2026-02-02T03:04:05")) (settings-of b 'inserted)))
  (has? b "<text:p>eight</text:p></text:deletion>" "<dc:creator>Me</dc:creator>" "<text:p>one</text:p><text:p>two</text:p><text:p>three</text:p>")
  ;; over the ends of paragraphs, from within a link
  (define over (edited rich (set-to (at "here\n") (after "between") 'deleted me)))
  (check-equal? (words over) (words rich))
  (check-equal? (for/or ([r (in-list (settings-of over 'deleted))]) (and (equal? (first (third r)) "Me") (first r))) (at "here\n"))
)

(test-case "notes, comments and page breaks"
  (define (through f) (word->odt (docx->bytes (f (open-docx (odt->word rich))))))
  (define place-in (+ 3 (at "between")))
  (has? (through (lambda (d) (with-footnote d place-in "New note" #f))) ">New note</text:p></text:note-body></text:note>ween" "Below")
  (has? (through (lambda (d) (with-note-changed d (at "\uFFFC z") "Other"))) "<text:p>Other</text:p>")
  (has? (edited rich (set-to (at "field") (after "field") '(comment . "n1") '("Me" "2026-02-02T03:04:05Z" "One\nTwo" #f #f))) "<text:p>One</text:p><text:p>Two</text:p></office:annotation>field<office:annotation-end")
  (define before (through (lambda (d) (with-page-break d (at "between") #f))))
  (check-equal? (string-replace (words before) "\n\fbetween" "between") (words rich))
  (check-true (string-contains? (words (through (lambda (d) (with-page-break d place-in #f)))) "d\nbet\n\fween\n")))

(test-case "any edits come back as they were made, or are refused in a sentence"
  (random-seed 7)
  (define (pick . l) (list-ref l (random (length l))))
  (define refusals
    (for/fold ([b rich] [refusals 0] #:result refusals) ([_ (in-range 150)])
      (define s (words b))
      (define rows (append (settings-of b 'word-row) (settings-of b 'word-table)))
      (define ends (map first (append (settings-of b 'ends) rows)))
      (define a (let again () (define a (random (string-length s))) (if (assv a rows) (again) a)))
      (define z (let ([z (min (sub1 (string-length s)) (+ a (random 12)))]) (if (ormap (lambda (e) (<= a e (sub1 z))) ends) a z)))
      (define change
        (case (random 6)
          [(0 1) (typed a a (pick "x" " " "\n" "a\nb" "\t"))]
          [(2) (typed a z "")]
          [(3) (set-to a z (pick 'bold 'italic 'underline) (pick #t #f))]
          [(4) (set-to a z 'word-size (pick 14 7.5))]
          [(5) (set-to a z (pick 'inserted 'deleted) (pick me #f))]))
      (define new (with-handlers ([exn:fail:user? (lambda (e) #f)]) (edited b change)))
      (values (or new b) (if new refusals (add1 refusals)))))
  (check-true (< refusals 30) (format "~a of 150" refusals)))

(test-case "a signed text is only shown, and a copy of it as a .docx document can be changed"
  (define b (odf 'text (p "Signed") #:more (list (cons "META-INF/documentsignatures.xml" "<document-signatures/>"))))
  (check-equal? (edited b) b)
  (refused #rx"cannot be (saved|changed)" (lambda () (edited b (typed 0 0 "x"))))
  (define copy (open-docx (word-alone (odt->word b))))
  (check-equal? (word-text-string (docx->text (docx-with-text copy ((typed 0 0 "x") (docx->text copy))))) "xSigned\n"))

(test-case "a .docx document of its own has nothing of the other format"
  (define alone (word-alone (odt->word rich)))
  (check-false (word-original alone))
  ;; but for what Word has nothing of: a shape and an object without a picture
  (check-equal? (word-text-string (docx->text (open-docx alone))) (string-replace (words rich) "abq\uFFFCc\uFFFC" "abqc"))
  (refused #rx"was not read from" (lambda () (word->odt alone))))

(test-case "what files of others have: a heading's style based on another, usual letters under a span, rows with fewer cells"
  (define (style name parent more) (format "<style:style style:name=\"~a\" style:family=\"paragraph\" style:parent-style-name=\"~a\"~a/>" name parent more))
  (define headed
    (odf 'text "<text:h text:style-name=\"Mine\" text:outline-level=\"3\">Terms</text:h><text:p>End</text:p>"
         #:common (string-append (style "Heading_20_3" "Standard" " style:display-name=\"Heading 3\" style:default-outline-level=\"3\"") (style "Mine" "Heading_20_3" ""))))
  (has? (edited headed (typed 5 5 "x")) "<text:h text:style-name=\"Mine\" text:outline-level=\"3\">Termsx</text:h>")
  (define usual
    (odf 'text "<text:p><text:span text:style-name=\"T\">Ab<text:line-break/></text:span></text:p>"
         #:common "<style:default-style style:family=\"paragraph\"><style:text-properties fo:font-family=\"Calibri\" fo:font-size=\"11pt\"/></style:default-style>"
         #:automatic "<style:style style:name=\"T\" style:family=\"text\"><style:text-properties fo:font-family=\"Times\" fo:font-size=\"12pt\"/></style:style>"))
  (check-equal? (words (edited usual (typed 3 3 "x"))) "Ab\nx\n")
  (define (row . cells) (format "<table:table-row>~a</table:table-row>" (string-append* (for/list ([c cells]) (format "<table:table-cell><text:p>~a</text:p></table:table-cell>" c)))))
  (define short (odf 'text (string-append "<table:table><table:table-column table:number-columns-repeated=\"3\"/>" (row "a" "b" "c") (row "d") "</table:table><text:p>End</text:p>")))
  (check-equal? (words short) "a\nb\nc\n\nd\n\n\n\n\nEnd\n")
  (define filled (edited short (typed 9 9 "x")))
  (check-equal? (words filled) "a\nb\nc\n\nd\nx\n\n\n\nEnd\n")
  (has? filled "<text:p>d</text:p></table:table-cell><table:table-cell><text:p>x</text:p></table:table-cell></table:table-row>"))

(test-case "a template that has only styles is not called damaged"
  (refused #rx"only styles" (lambda () (odt->word (odf-bytes 'text (list (cons "styles.xml" "<x/>")) #:type #"application/vnd.oasis.opendocument.text-template")))))

(define (text-style name . attributes) (format "<style:style style:name=\"~a\" style:family=\"text\"><style:text-properties~a/></style:style>" name (string-append* attributes)))
(define (span style s) (format "<text:span text:style-name=\"~a\">~a</text:span>" style s))
(define many-languages
  (odf 'text
       #:common "<style:default-style style:family=\"paragraph\"><style:text-properties fo:language=\"en\" fo:country=\"US\"/></style:default-style><style:style style:name=\"Standard\" style:family=\"paragraph\"/><style:style style:name=\"Quote\" style:family=\"paragraph\" style:parent-style-name=\"Standard\"><style:text-properties fo:language=\"fr\" fo:country=\"FR\"/></style:style>"
       #:automatic (string-append (text-style "De" " fo:language=\"de\" fo:country=\"CH\"") (text-style "No" " fo:language=\"zxx\" fo:country=\"none\"") (text-style "Cy" " fo:language=\"cy\" fo:country=\"none\"")
                                  (text-style "Sr" " fo:language=\"sr\" fo:script=\"Latn\" fo:country=\"RS\" style:rfc-language-tag=\"sr-Latn-RS\"") (text-style "Ca" " fo:language=\"ca\" fo:country=\"ES\" style:rfc-language-tag=\"ca-ES-valencia\"")
                                  (text-style "At" " fo:country=\"AT\"") (text-style "Bold" " fo:font-weight=\"bold\""))
       (string-append (p (string-append "one " (span "De" "zwei") (span "No" "xq") (span "Cy" "tri") (span "Sr" "cet") (span "Ca" "cinc") (span "De" (span "At" "vier") ) (span "De" (span "Bold" "acht")))) (p "deux" "Quote") (p "" "Quote"))))

(test-case "the languages that styles name are read, through all of their chain"
  (check-equal? (words many-languages) "one zweixqtricetcincvieracht\ndeux\n\n")
  (check-equal? (settings-of many-languages 'word-language)
                '((0 4 "en-US") (4 8 "de-CH") (8 10 none) (10 13 "cy") (13 16 "sr-Latn-RS") (16 20 "ca-ES-valencia") (20 24 "de-AT") (24 28 "de-CH") (28 29 "en-US") (29 35 "fr-FR")))
  (check-equal? (edited many-languages) many-languages)
  ;; a file that LibreOffice wrote has one for all of its text
  (check-equal? (remove-duplicates (map third (settings-of (sample "report.odt") 'word-language))) '("en-US")))

(test-case "a language is written, and the others stay"
  (define b (edited many-languages (set-to 0 3 'word-language "de-DE") (set-to 13 16 'word-language "pt-BR") (set-to 16 20 'word-language 'none) (set-to 29 33 'word-language "en-US") (set-to 34 35 'word-language "it-IT")))
  (check-equal? (settings-of b 'word-language)
                '((0 3 "de-DE") (3 4 "en-US") (4 8 "de-CH") (8 10 none) (10 13 "cy") (13 16 "pt-BR") (16 20 none) (20 24 "de-AT") (24 28 "de-CH") (28 33 "en-US") (33 34 "fr-FR") (34 35 "it-IT")))
  (define c (part-text b "content.xml"))
  (check-true (string-contains? c "fo:language=\"de\" fo:country=\"DE\""))
  (check-false (regexp-match? #rx"=\"#f\"" c))
  ;; checked again, and a tag that the format has no other place for
  (define again (edited b (set-to 16 20 'word-language "ca-ES-valencia") (set-to 8 10 'word-language "sr-Cyrl-RS")))
  (check-equal? (filter (lambda (s) (memv (first s) '(8 16))) (settings-of again 'word-language)) '((8 10 "sr-Cyrl-RS") (16 20 "ca-ES-valencia"))))
