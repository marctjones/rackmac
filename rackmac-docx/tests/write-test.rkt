#lang racket/base
;; A changed text back into its document (write.rkt): the words, their formatting, and what must stay.
(require racket/list racket/string rackunit "../looks.rkt" "../model.rkt" "../text.rkt" "../write.rkt" "../xml.rkt" "build.rkt")

(define (p . inside) (string-append "<w:p>" (string-append* inside) "</w:p>"))
(define (r s [properties ""]) (string-append "<w:r><w:rPr>" properties "</w:rPr><w:t xml:space=\"preserve\">" s "</w:t></w:r>"))
(define (opened . paragraphs) (open-docx (make-package (doc-xml (string-append* paragraphs)))))
(define (words d) (word-text-string (docx->text d)))
(define (ids t) (for/list ([s (in-list (word-text-settings t))] #:when (eq? (third s) 'word-paragraph)) s))

;; The document with from..to of its text replaced, as an editor would: what is said of the places after moves along.
(define (typed d from to new)
  (define t (docx->text d))
  (define s (word-text-string t))
  (define by (- (string-length new) (- to from)))
  (define (moved at) (cond [(<= at from) at] [(>= at to) (+ at by)] [else from]))
  (define settings
    (for*/list ([x (in-list (word-text-settings t))] [a (in-value (moved (first x)))] [b (in-value (moved (second x)))] #:when (< a b)) (list* a b (cddr x))))
  (define breaks (for/list ([c (in-string new)] [i (in-naturals from)] #:when (char=? c #\newline)) (list i (add1 i) 'word-paragraph 'new)))
  (docx-with-text d (word-text (string-append (substring s 0 from) new (substring s to)) (append breaks settings))))

(test-case "nothing changed gives the document itself"
  (define d (opened (p (r "One")) (p (r "Two"))))
  (check-eq? (docx-with-text d (docx->text d)) d))

(test-case "typing changes its paragraph and leaves the others the very ones they were"
  (define d (opened (p (r "One")) (p (r "Two"))))
  (define after (typed d 3 3 " more"))
  (check-equal? (words after) "One more\nTwo\n")
  (check-eq? (second (docx-body after)) (second (docx-body d))))

(test-case "a bookmark and a comment's range stay in a paragraph that is typed in"
  (define d (opened (p (r "One ") "<w:bookmarkStart w:id=\"7\" w:name=\"here\"/>" (r "two") "<w:bookmarkEnd w:id=\"7\"/>" (r " three"))))
  (define after (typed d 4 7 "2"))
  (check-equal? (words after) "One 2 three\n")
  (check-equal? (length (filter (lambda (k) (and (x? k) (memq (x-name k) '(w:bookmarkStart w:bookmarkEnd)))) (para-kids (first (docx-body after))))) 2))

(test-case "the half of a bookmark that stands in a paragraph taken away with its neighbours stays"
  (define (marks d) (for*/list ([q (in-list (docx-body d))] [k (in-list (para-kids q))] #:when (and (x? k) (memq (x-name k) '(w:bookmarkStart w:bookmarkEnd w:permStart w:permEnd)))) (cons (x-name k) (x-attr k 'w:id))))
  (define d (opened (p (r "One")) (p "<w:bookmarkStart w:id=\"7\" w:name=\"here\"/><w:permStart w:id=\"8\"/>" (r "Two")) (p (r "Three")) (p (r "Four") "<w:bookmarkEnd w:id=\"7\"/><w:permEnd w:id=\"8\"/>")))
  (define after (typed d 0 14 ""))
  (check-equal? (words after) "Four\n")
  (check-equal? (marks after) (marks d)))

(test-case "letters that run from the right are bold and italic by properties of their own"
  (define right "<w:rtl/>")
  (define d (opened (p (r "abc" right) (r "def" "<w:b/>") (r "ghi" "<w:b/><w:rtl/>") (r "jkl" "<w:bCs/><w:szCs w:val=\"40\"/><w:rtl/>"))))
  (define t (docx->text d))
  (define (stretches t key) (for/list ([s (in-list (word-text-settings t))] #:when (eq? (third s) key)) (list (first s) (second s) (fourth s))))
  (check-equal? (stretches t 'bold) '((3 6 #t) (9 12 #t)))
  (check-not-false (member '(9 12 20) (stretches t 'word-size)))
  (define bold (docx-with-text d (word-text (word-text-string t) (list* '(0 3 bold #t) '(0 3 italic #t) (word-text-settings t)))))
  (check-equal? (map x-name (filter x? (x-kids (run-rpr (first (para-kids (first (docx-body bold)))))))) '(w:b w:bCs w:i w:iCs w:rtl))
  (check-equal? (first (stretches (docx->text bold) 'bold)) '(0 6 #t))
  (define plain (docx-with-text d (word-text (word-text-string t) (filter (lambda (s) (not (eq? (third s) 'bold))) (word-text-settings t)))))
  (check-equal? (stretches (docx->text plain) 'bold) '()))

(test-case "Enter makes two paragraphs, and a deleted break one"
  (define d (opened (p (r "One two")) (p (r "Three"))))
  (check-equal? (words (typed d 3 4 "\n")) "One\ntwo\nThree\n")
  (check-equal? (length (docx-body (typed d 3 4 "\n"))) 3)
  (check-equal? (length (docx-body (typed d 7 8 " "))) 1))

(test-case "text below the last paragraph is a new one"
  (define d (opened (p (r "One"))))
  (check-equal? (words (typed d 4 4 "Two\n")) "One\nTwo\n"))

(test-case "words typed in a link are in the link"
  (define d (opened (p "<w:hyperlink w:anchor=\"t\">" (r "link") "</w:hyperlink>")))
  (define kids (para-kids (first (docx-body (typed d 2 2 "XX")))))
  (check-equal? (length kids) 1)
  (check-true (wrap? (first kids))))

(test-case "bold on, and off where a style has it on"
  (define d (opened (p (r "plain bold" ))))
  (define t (docx->text d))
  (define after (docx-with-text d (word-text (word-text-string t) (cons '(6 10 bold #t) (word-text-settings t)))))
  (check-equal? (for/list ([s (in-list (word-text-settings (docx->text after)))] #:when (eq? (third s) 'bold)) (take s 2)) '((6 10)))
  (define back (docx-with-text after (word-text (word-text-string t) (word-text-settings t))))
  (check-false (for/or ([s (in-list (word-text-settings (docx->text back)))]) (eq? (third s) 'bold))))

(test-case "alignment"
  (define d (opened (p (r "One"))))
  (define t (docx->text d))
  (define after (docx-with-text d (word-text (word-text-string t) (cons '(3 4 align center) (word-text-settings t)))))
  (check-not-false (member '(3 4 align center) (word-text-settings (docx->text after)))))

(test-case "a part that is only shown cannot be changed"
  (define d (opened (p (r "One")) "<w:sdt><w:sdtContent><w:p><w:r><w:t>Two</w:t></w:r></w:p></w:sdtContent></w:sdt>" (p (r "Three"))))
  (check-equal? (length (ids (docx->text d))) 2)
  (check-exn exn:fail:user? (lambda () (typed d 5 5 "x"))))

;; The paragraph whose break is at `at` with these properties in place of what is said of them there.
(define (said-of d at . pairs)
  (define t (docx->text d))
  (define keys (map car pairs))
  (docx-with-text d (word-text (word-text-string t)
                               (append (for/list ([p (in-list pairs)] #:when (cdr p)) (list at (add1 at) (car p) (cdr p)))
                                       (filter (lambda (s) (not (and (= (first s) at) (memq (third s) keys)))) (word-text-settings t))))))
(define (its d at key) (for/first ([s (in-list (word-text-settings (docx->text d)))] #:when (and (<= (first s) at) (< at (second s)) (eq? (third s) key))) (fourth s)))

(test-case "a style that the file has not is put in it, once"
  (define d (opened (p (r "One")) (p (r "Two"))))
  (define after (said-of d 3 '(word-style . "Heading1")))
  (check-equal? (its after 3 'word-style) "Heading1")
  (check-equal? (its after 3 'word-outline) 1)
  (check-equal? (its (said-of after 7 '(word-style . "Heading1")) 7 'word-outline) 1)
  (check-equal? (docx-style-looks after) (docx-style-looks d)))

(test-case "a list that the file has not is put in it, and a paragraph taken out of it"
  (define d (opened (p (r "One")) (p (r "Two"))))
  (define after (said-of d 3 '(word-number "numbers-1" 0 "" tab)))
  (check-equal? (third (its after 3 'word-number)) "1.")
  (check-false (its after 7 'word-number))
  (check-false (its (said-of after 3 '(word-number . #f)) 3 'word-number)))

(test-case "labels are counted anew, each list by itself"
  (define d (opened (p (r "One"))))
  (check-equal? (docx-labels d '(("numbers-1" 0) ("numbers-1" 1) ("numbers-1" 0) ("numbers-2" 0))) '("1." "a." "2." "1.")))

;; The document with a link on from..to of its text, or none there for #f. No link may be there in part.
(define (with-link d from to target)
  (define t (docx->text d))
  (docx-with-text d (word-text (word-text-string t)
                               (append (if target (list (list from to 'link target)) '())
                                       (filter (lambda (s) (not (and (eq? (third s) 'link) (<= from (first s)) (<= (second s) to)))) (word-text-settings t))))))
(define (links d) (for/list ([s (in-list (word-text-settings (docx->text d)))] #:when (eq? (third s) 'link)) (list (first s) (second s) (fourth s))))

(test-case "a link put on, changed and taken off"
  (define d (opened (p (r "One two three"))))
  (define on (with-link d 4 7 "https://example.org/"))
  (check-equal? (links on) '((4 7 "https://example.org/")))
  (check-equal? (links (with-link on 4 7 "#place")) '((4 7 "#place")))
  (define off (with-link on 4 7 #f))
  (check-equal? (links off) '())
  (check-false (ormap wrap? (para-kids (first (docx-body off))))))

(test-case "space chosen by hand is written, and the line spacing beside it stays"
  (define d (opened (p "<w:pPr><w:spacing w:before=\"100\" w:line=\"360\"/></w:pPr>" (r "One"))))
  (define after (said-of d 3 '(word-spacing 240 #f)))
  (check-equal? (its after 3 'space-before) 16)
  (check-equal? (its after 3 'word-line-spacing) '(360 "auto")))

(test-case "line spacing chosen by hand is written, and the space beside it stays"
  (define d (opened (p "<w:pPr><w:spacing w:before=\"100\" w:line=\"360\"/></w:pPr>" (r "One"))))
  (define after (said-of d 3 '(word-line-spacing . (480 "auto"))))
  (check-equal? (its after 3 'word-line-spacing) '(480 "auto"))
  (check-equal? (its after 3 'space-before) (its d 3 'space-before)))

(test-case "a body with nothing in it can be typed in"
  (define d (opened "<w:sectPr/>"))
  (check-equal? (words d) "\n")
  (define after (typed d 0 0 "Hello"))
  (check-equal? (words after) "Hello\n")
  (check-equal? (words (open-docx (docx->bytes after))) "Hello\n"))

(test-case "a restricted document with a table is saved as it is"
  (define table "<w:tbl><w:tblGrid><w:gridCol w:w=\"2000\"/></w:tblGrid><w:tr><w:tc><w:p><w:r><w:t>Cell</w:t></w:r></w:p></w:tc></w:tr></w:tbl>")
  (define settings (string-append "<w:settings " wml-namespaces "><w:documentProtection w:edit=\"readOnly\" w:enforcement=\"1\"/></w:settings>"))
  (define d (open-docx (make-package (doc-xml (string-append table (p (r "After")))) #:parts (list (cons "word/settings.xml" settings)))))
  (check-regexp-match #rx"Cell" (words d))
  (check-eq? (docx-with-text d (docx->text d)) d))

(test-case "a document with several bodies is read whole, and written with one"
  (define d (open-docx (make-package (regexp-replace #rx"</w:body>" (doc-xml (p (r "One"))) (string-append "</w:body><w:body>" (p (r "Two")) "</w:body>")))))
  (check-equal? (words d) "One\nTwo\n")
  (define again (open-docx (docx->bytes (typed d 3 3 " more"))))
  (check-equal? (words again) "One more\nTwo\n"))
