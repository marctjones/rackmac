#lang racket/base
;; Formatting commands on a .docx document (rd-surface-edit, #449): each command writes the right
;; property, survives a save and a re-read, and is one undo step.
(require racket/list racket/string rackunit
         "../xml.rkt" "../package.rkt" "../model.rkt" "../projection.rkt" "../styles.rkt"
         "../ops.rkt" "../format.rkt" "../track.rkt" "../revisions.rkt" "build.rkt")

(define styles-xml
  (string-append
   "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">"
   "<w:docDefaults><w:rPrDefault><w:rPr><w:sz w:val=\"22\"/></w:rPr></w:rPrDefault></w:docDefaults>"
   "<w:style w:type=\"paragraph\" w:default=\"1\" w:styleId=\"Normal\"><w:name w:val=\"Normal\"/></w:style>"
   "<w:style w:type=\"paragraph\" w:styleId=\"Heading1\"><w:name w:val=\"heading 1\"/><w:basedOn w:val=\"Normal\"/>"
   "<w:pPr><w:keepNext/></w:pPr><w:rPr><w:b/><w:sz w:val=\"32\"/></w:rPr></w:style>"
   "</w:styles>"))
(define numbering-xml
  (string-append
   "<w:numbering xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">"
   "<w:abstractNum w:abstractNumId=\"0\"><w:lvl w:ilvl=\"0\"><w:start w:val=\"1\"/><w:numFmt w:val=\"bullet\"/><w:lvlText w:val=\"•\"/></w:lvl></w:abstractNum>"
   "<w:num w:numId=\"1\"><w:abstractNumId w:val=\"0\"/></w:num>"
   "</w:numbering>"))

(define (r text [rpr ""])
  (format "<w:r>~a<w:t xml:space=\"preserve\">~a</w:t></w:r>" (if (string=? rpr "") "" (format "<w:rPr>~a</w:rPr>" rpr)) text))
(define (p id #:ppr [ppr ""] . inner)
  (format "<w:p w14:paraId=\"~a\">~a~a</w:p>" id (if (string=? ppr "") "" (format "<w:pPr>~a</w:pPr>" ppr)) (string-append* inner)))
(define (st-of body #:parts [parts (list (cons "word/styles.xml" styles-xml))])
  (make-edit-state (open-docx (docx-bytes body #:parts parts))))
(define (d-of st) (edit-state-docx st))
(define (para-ref st id) (for/first ([q (in-list (all-paragraphs (docx-body (d-of st))))] #:when (equal? (para-id q) id)) q))
(define (pxml st id) (x->string (block->x (para-ref st id))))
(define (op1 f st . args) (let-values ([(s c) (apply f st args)]) s))
(define (reload st) (open-docx (edit-state->bytes st)))
(define (reloaded-state st) (make-edit-state (reload st)))
(define (find-view st id)
  (for/first ([v (in-list (projection-paragraphs (projection-blocks (docx-projection (d-of st)))))] #:when (equal? (para-view-id v) id)) v))
(define (props-at st id i) (span-props (list-ref (para-view-spans (find-view st id)) i)))
(define (rng id a b) (cons (cons id a) (cons id b)))
(define (contains? s sub) (and (regexp-match? (regexp-quote sub) s) #t))

(test-case "bold: on, off, and the round trip"
  (define st (st-of (p "A" (r "Hello world"))))
  (define s1 (op1 toggle-run-format st (rng "A" 0 5) 'bold))
  (check-true (contains? (pxml s1 "A") "<w:b/>"))
  (check-true (hash-ref (props-at s1 "A" 0) 'bold))
  (check-false (hash-ref (props-at s1 "A" 1) 'bold) "the rest stays plain")
  (check-equal? (hash-ref (selection-format s1 (rng "A" 0 5)) 'bold) #t)
  (check-equal? (hash-ref (selection-format s1 (rng "A" 0 11)) 'bold) 'mixed)
  ;; save and re-read: the property is in the file
  (define again (reloaded-state s1))
  (check-true (hash-ref (props-at again "A" 0) 'bold))
  ;; toggling again removes the property (no leftover empty w:rPr)
  (define s2 (op1 toggle-run-format s1 (rng "A" 0 5) 'bold))
  (check-false (contains? (pxml s2 "A") "<w:b"))
  (check-equal? (para-text (para-ref s2 "A")) "Hello world" "the runs stay split, the text is the same")
  ;; mixed selection turns bold on for all of it
  (define s3 (op1 toggle-run-format s1 (rng "A" 0 11) 'bold))
  (check-equal? (hash-ref (selection-format s3 (rng "A" 0 11)) 'bold) #t))

(test-case "bold: undo and redo are one step each"
  (define st (st-of (p "A" (r "Hello world"))))
  (define s1 (op1 toggle-run-format st (rng "A" 6 11) 'italic))
  (define-values (u ch) (undo s1))
  (check-equal? (edit-state->bytes u) (edit-state->bytes st) "undo gives the original file")
  (define-values (rd ch2) (redo u))
  (check-equal? (edit-state->bytes rd) (edit-state->bytes s1)))

(test-case "turning off bold that a style gives writes w:val=0"
  (define st (st-of (p "H" #:ppr "<w:pStyle w:val=\"Heading1\"/>" (r "Title text"))))
  (check-true (hash-ref (props-at st "H" 0) 'bold) "the style makes it bold")
  (define s1 (op1 toggle-run-format st (rng "H" 0 5) 'bold))
  (check-false (hash-ref (props-at s1 "H" 0) 'bold))
  (check-true (contains? (pxml s1 "H") "w:val=\"0\""))
  (check-true (hash-ref (props-at s1 "H" 1) 'bold) "the rest of the heading stays bold")
  (check-false (hash-ref (props-at (reloaded-state s1) "H" 0) 'bold)))

(test-case "underline and strikethrough"
  (define st (st-of (p "A" (r "Hello world"))))
  (define s1 (op1 toggle-run-format st (rng "A" 0 5) 'underline))
  (check-true (contains? (pxml s1 "A") "<w:u w:val=\"single\"/>"))
  (check-equal? (hash-ref (props-at s1 "A" 0) 'underline) "single")
  (define s2 (op1 toggle-run-format s1 (rng "A" 0 5) 'underline))
  (check-false (contains? (pxml s2 "A") "<w:u"))
  (define s3 (op1 toggle-run-format st (rng "A" 0 5) 'strike))
  (check-true (contains? (pxml s3 "A") "<w:strike/>")))

(test-case "an empty range changes nothing"
  (define st (st-of (p "A" (r "Hello"))))
  (define-values (s ch) (toggle-run-format st (rng "A" 2 2) 'bold))
  (check-eq? s st))

(test-case "alignment writes w:jc to every paragraph of the range, as one step"
  (define st (st-of (string-append (p "A" (r "one")) (p "B" (r "two")) (p "C" (r "three")))))
  (define s1 (op1 set-alignment st (cons '("A" . 1) '("B" . 1)) "center"))
  (check-true (contains? (pxml s1 "A") "<w:jc w:val=\"center\"/>"))
  (check-true (contains? (pxml s1 "B") "<w:jc w:val=\"center\"/>"))
  (check-false (contains? (pxml s1 "C") "w:jc"))
  (check-equal? (para-state-jc (paragraph-state (reloaded-state s1) (rng "A" 0 0))) "center")
  (define-values (u ch) (undo s1))
  (check-equal? (edit-state->bytes u) (edit-state->bytes st)))

(test-case "indent moves w:ind left by half an inch and keeps the other attributes"
  (define st (st-of (p "A" #:ppr "<w:ind w:left=\"720\" w:hanging=\"360\"/>" (r "text"))))
  (define s1 (op1 change-indent st (rng "A" 0 0) 1))
  (check-true (contains? (pxml s1 "A") "w:left=\"1440\""))
  (check-true (contains? (pxml s1 "A") "w:hanging=\"360\""))
  (define s2 (op1 change-indent (op1 change-indent s1 (rng "A" 0 0) -1) (rng "A" 0 0) -1))
  (check-true (contains? (pxml s2 "A") "w:left=\"0\""))
  (define-values (s3 ch) (change-indent s2 (rng "A" 0 0) -1))
  (check-eq? s3 s2 "never below zero"))

(test-case "line spacing keeps space before and after"
  (define st (st-of (p "A" #:ppr "<w:spacing w:before=\"120\" w:after=\"60\"/>" (r "text"))))
  (define s1 (op1 set-line-spacing st (rng "A" 0 0) 1.5))
  (check-true (contains? (pxml s1 "A") "w:line=\"360\""))
  (check-true (contains? (pxml s1 "A") "w:lineRule=\"auto\""))
  (check-true (contains? (pxml s1 "A") "w:before=\"120\""))
  (check-true (contains? (pxml s1 "A") "w:after=\"60\"")))

(test-case "space before and after toggle"
  (define st (st-of (p "A" (r "text"))))
  (define s1 (op1 toggle-space st (rng "A" 0 0) 'after))
  (check-true (contains? (pxml s1 "A") "w:after=\"240\""))
  (define s2 (op1 toggle-space s1 (rng "A" 0 0) 'after))
  (check-true (contains? (pxml s2 "A") "w:after=\"0\"")))

(test-case "styles: found by name, applied to paragraphs, Normal removes the direct style"
  (define st (st-of (p "A" (r "text"))))
  (define d (d-of st))
  (check-equal? (style-id-for d "Heading 1") "Heading1")
  (check-equal? (style-id-for d "heading 1") "Heading1")
  (check-false (style-id-for d "Title"))
  (define s1 (op1 set-paragraph-style st (rng "A" 0 0) "Heading1"))
  (check-true (contains? (pxml s1 "A") "<w:pStyle w:val=\"Heading1\"/>"))
  (check-false (contains? (pxml s1 "A") "w:rStyle"))
  (define s2 (op1 set-paragraph-style s1 (rng "A" 0 0) "Normal"))
  (check-false (contains? (pxml s2 "A") "w:pStyle")))

(test-case "lists: reuse an existing bullet definition; again removes it; levels"
  (define st (st-of (p "A" (r "one")) #:parts (list (cons "word/styles.xml" styles-xml) (cons "word/numbering.xml" numbering-xml))))
  (define s1 (op1 toggle-list st (rng "A" 0 0) 'bullet))
  (check-true (contains? (pxml s1 "A") "<w:numId w:val=\"1\"/>"))
  (check-eq? (list-kind-of (d-of s1) (para-ref s1 "A")) 'bullet)
  (define s2 (op1 change-indent s1 (rng "A" 0 0) 1))
  (check-true (contains? (pxml s2 "A") "<w:ilvl w:val=\"1\"/>"))
  (check-false (contains? (pxml s2 "A") "<w:ind"))
  (define s3 (op1 toggle-list s2 (rng "A" 0 0) 'bullet))
  (check-false (contains? (pxml s3 "A") "w:numPr")))

(test-case "lists: a numbered list is defined when the document has none, and survives a save"
  (define st (st-of (p "A" (r "one")) #:parts (list (cons "word/styles.xml" styles-xml) (cons "word/numbering.xml" numbering-xml))))
  (define s1 (op1 toggle-list st (rng "A" 0 0) 'number))
  (check-true (contains? (pxml s1 "A") "<w:numId w:val=\"2\"/>"))
  (check-eq? (list-kind-of (d-of s1) (para-ref s1 "A")) 'number)
  (define again (reloaded-state s1))
  (check-eq? (list-kind-of (d-of again) (para-ref again "A")) 'number "the new definition is in the file")
  (define-values (u ch) (undo s1))
  (check-equal? (edit-state->bytes u) (edit-state->bytes st)))

(test-case "lists: a document with no numbering part gets one"
  (define st (st-of (p "A" (r "one")) #:parts '()))
  (define s1 (op1 toggle-list st (rng "A" 0 0) 'bullet))
  (check-true (contains? (pxml s1 "A") "<w:numId w:val=\"1\"/>"))
  (define again (reloaded-state s1))
  (check-eq? (list-kind-of (d-of again) (para-ref again "A")) 'bullet)
  (check-not-false (member "word/numbering.xml" (package-names (docx->package (d-of again)))))
  (define-values (u ch) (undo s1))
  (check-equal? (edit-state->bytes u) (edit-state->bytes st)))

(test-case "links: wrap whole runs in w:hyperlink with an external relationship; change; remove"
  (define st (st-of (p "A" (r "Read the contract here today"))))
  (define s1 (op1 set-hyperlink st (rng "A" 9 17) "https://example.com/c"))
  (check-true (contains? (pxml s1 "A") "<w:hyperlink"))
  (check-equal? (hyperlink-at s1 '("A" . 10)) "https://example.com/c")
  (check-false (hyperlink-at s1 '("A" . 2)))
  (check-equal? (para-text (para-ref s1 "A")) "Read the contract here today")
  (define again (reloaded-state s1))
  (check-equal? (hyperlink-at again '("A" . 10)) "https://example.com/c" "the relationship is in the file")
  (define s2 (op1 set-hyperlink s1 (rng "A" 9 17) "https://example.com/d"))
  (check-equal? (hyperlink-at s2 '("A" . 10)) "https://example.com/d")
  (define s3 (op1 set-hyperlink s2 (rng "A" 9 17) #f))
  (check-false (contains? (pxml s3 "A") "<w:hyperlink"))
  (check-false (hyperlink-at s3 '("A" . 10)))
  (define-values (u ch) (undo s1))
  (check-equal? (edit-state->bytes u) (edit-state->bytes st)))

;; ---- track mode: §3.3 rule 6 ---------------------------------------------------------------------

(define (tracked st [who "Sam"]) (set-tracking st (tracking-handlers who)))

(test-case "track mode: bold writes w:rPrChange holding the old properties; accept keeps, reject restores"
  (define st (tracked (st-of (p "A" (r "Hello world" "<w:i/>")))))
  (define s1 (op1 toggle-run-format st (rng "A" 0 5) 'bold))
  (check-true (contains? (pxml s1 "A") "<w:rPrChange"))
  (check-true (contains? (pxml s1 "A") "w:author=\"Sam\""))
  (check-true (hash-ref (props-at s1 "A" 0) 'bold))
  (check-true (hash-ref (props-at s1 "A" 0) 'italic))
  (check-equal? (length (list-revisions (docx-body (d-of s1)))) 1)
  (define acc (op1 accept s1 'all))
  (check-false (contains? (pxml acc "A") "rPrChange"))
  (check-true (hash-ref (props-at acc "A" 0) 'bold))
  (define rej (op1 reject s1 'all))
  (check-false (contains? (pxml rej "A") "rPrChange"))
  (check-false (hash-ref (props-at rej "A" 0) 'bold))
  (check-true (hash-ref (props-at rej "A" 0) 'italic) "the old properties come back, italic included")
  ;; one more format change by the same author keeps the first record
  (define s2 (op1 toggle-run-format s1 (rng "A" 0 5) 'underline))
  (check-equal? (length (regexp-match* #rx"<w:rPrChange" (pxml s2 "A"))) 1)
  (check-false (hash-ref (props-at (op1 reject s2 'all) "A" 0) 'bold))
  ;; the file keeps it
  (check-equal? (length (list-revisions (docx-body (reload s1)))) 1)
  ;; undo
  (define-values (u ch) (undo s1))
  (check-equal? (edit-state->bytes u) (edit-state->bytes st)))

(test-case "track mode: paragraph properties write w:pPrChange; reject restores the old properties"
  (define st (tracked (st-of (p "A" #:ppr "<w:jc w:val=\"left\"/><w:ind w:left=\"720\"/>" (r "text")))))
  (define s1 (op1 set-alignment st (rng "A" 0 0) "center"))
  (check-true (contains? (pxml s1 "A") "<w:pPrChange"))
  (check-equal? (para-state-jc (paragraph-state s1 (rng "A" 0 0))) "center")
  (check-equal? (para-state-jc (paragraph-state (op1 reject s1 'all) (rng "A" 0 0))) "left")
  (check-equal? (para-state-jc (paragraph-state (op1 accept s1 'all) (rng "A" 0 0))) "center")
  (check-false (contains? (pxml (op1 accept s1 'all) "A") "pPrChange"))
  (check-true (contains? (pxml (op1 reject s1 'all) "A") "w:left=\"720\"") "other properties survive")
  ;; styles and lists are paragraph properties too
  (define s2 (op1 set-paragraph-style s1 (rng "A" 0 0) "Heading1"))
  (check-true (contains? (pxml s2 "A") "<w:pStyle w:val=\"Heading1\"/>"))
  (check-equal? (length (regexp-match* #rx"<w:pPrChange" (pxml s2 "A"))) 1)
  (check-false (contains? (pxml (op1 reject s2 'all) "A") "pStyle")))

(test-case "track mode: links are refused with a reason"
  (define st (tracked (st-of (p "A" (r "Hello")))))
  (check-exn exn:fail:docx-op? (lambda () (set-hyperlink st (rng "A" 0 5) "https://example.com"))))
