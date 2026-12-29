#lang racket/base
;; The assistant in Word documents, .odt and .rtf files (rackmac #969, docs/ASSISTANT.md): it changes the text of the open document, what it leaves keeps its look, and
;; what is saved is read again and says the same. The model is a stand-in.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/runtime-path racket/string
         (only-in "../../rally/rally/main.rkt" document-save!)
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-set->list decoration-to selection-single)
         (only-in "../../rackmac-docx/main.rkt" docx->text open-docx word-text-settings word-text-string) (only-in "../../rackmac-odf/tests/build.rkt" odf) (only-in "../../rackmac-docx/tests/build.rkt" docx-bytes file-faults)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-properties property-set->list property-set-at) (rename-in "../../rackmac-llm/main.rkt" [said said-by-person])
         "../assistant.rkt" (only-in "../docx.rkt" other-format->docx) "../files.rkt" "../settings.rkt" "../workspace.rkt")
(define-runtime-path corpus "../../rackmac-docx/tests/corpus")

(define heard '())
(define script '())
(ask-with! (lambda (_m turns #:system _system #:tools _tools #:on-text on-text #:on-call on-call)
             (set! heard turns)
             (define r (if (null? script) (reply "Done." '() 'end (hasheq)) (begin0 (first script) (set! script (rest script)))))
             (on-text (reply-text r))
             (for ([c (in-list (reply-calls r))]) (on-call c))
             r))
(define (calls name . fields) (reply "" (list (tool-call "c1" name (apply hasheq fields))) 'tools (hasheq)))
(define (given-back) (first (results-all (last heard))))
(define (ask! . then)
  (set! script then) (send! "Do it") (until "the answer" (lambda () (not (hash-ref (assistant-now) 'busy?)))) (turns))

(start-shell!)
(set-setting! 'assistant.service 'openai)
(set-setting! 'assistant.model "a-model")

(define (opened name bytes)
  (define view (or (open-file! (put! name bytes)) (error 'opened "~a: ~a" name (messages))))
  (run! view 'assistant-new) (turns)
  view)
(define (number-of view) (view-state-ref (view-of (current-workspace) view)))
(define (read! view) (ask! (calls "read_document" 'document (number-of view))) (tool-result-text (given-back)))
;; old new old new ...; what the model is told. ok?: whether it is to have worked
(define (change! view #:ok? [ok? #t] . words)
  (ask! (calls "change_document" 'document (number-of view)
               'changes (let loop ([w words]) (if (null? w) '() (cons (hasheq 'old_text (first w) 'new_text (second w)) (loop (cddr w)))))))
  (check-equal? (tool-result-error? (given-back)) (not ok?) (tool-result-text (given-back)))
  (tool-result-text (given-back)))
(define (document-of view) (document-record-value (view-record (current-workspace) view)))
(define (said-at view words [after 0])
  (property-set-at (document-properties (document-of view)) (+ after (caar (regexp-match-positions (regexp-quote words) (text-in view))))))
(define (said view words key [after 0]) (hash-ref (said-at view words after) key #f))
(define (all-of view) (list (text-in view) (for/hash ([s (in-list (property-set->list (document-properties (document-of view))))]) (values s #t))))
(define (save-and-check! view name)
  (document-save! (file-of view))
  (check-false (unsaved? view) (format "~a" (messages)))
  (check-equal? (file-faults (file->bytes (file name))) '())
  (define read (docx->text (open-docx (file->bytes (file name)))))
  (check-equal? (word-text-string read) (text-in view))
  read)

(define (p . inside) (string-append "<w:p>" (string-append* inside) "</w:p>"))
(define (r s [properties ""]) (string-append "<w:r><w:rPr>" properties "</w:rPr><w:t xml:space=\"preserve\">" s "</w:t></w:r>"))
(define centred "<w:pPr><w:jc w:val=\"center\"/></w:pPr>")
(define heading "<w:pPr><w:outlineLvl w:val=\"0\"/><w:keepNext/></w:pPr>")
(define memo
  (docx-bytes (string-append (p heading (r "Terms" "<w:b/>")) (p centred (r "The office ") (r "closes" "<w:b/>") (r " at noon on ") (r "Friday" "<w:i/>") (r ".")) (p (r "Second thing")) (p (r "Regards")))))

(test-case "words are changed in the open document and keep the look of those round them; the file has it"
  (define view (opened "memo.docx" memo))
  (check-false (regexp-match? #rx"not changed" (first (string-split (read! view) "\n"))))
  (define before (all-of view))
  (change! view "The office closes at noon on Friday." "The office shuts at one o'clock on Monday." "Second thing" "Another thing")
  (check-equal? (text-in view) "Terms\nThe office shuts at one o'clock on Monday.\nAnother thing\nRegards\n")
  (check-true (said view "shuts" 'bold))
  (check-true (said view "Monday" 'italic))
  (check-false (said view "one" 'bold))
  (check-equal? (said view "Monday" 'align 7) 'center)
  (check-true (pair? (hash-ref (assistant-now) 'changes)))
  (define its (word-text-settings (save-and-check! view "memo.docx")))
  (check-true (and (findf (lambda (s) (and (eq? (third s) 'bold) (= (second s) (+ 6 11 5)))) its) #t))
  (run! view 'undo) (turns)
  (check-equal? (all-of view) before "one step of Undo, with all formatting")
  (close-all!))

(test-case "what it changed is marked in the document"
  (define view (opened "marked.docx" memo))
  (change! view "noon" "one")
  (until "the marks" (lambda () (hash-ref (document-record-derived (view-record (current-workspace) view)) 'assistant-changes #f)))
  (define marks (decoration-set->list (hash-ref (document-record-derived (view-record (current-workspace) view)) 'assistant-changes)))
  (check-not-false (member '(27 30) (map (lambda (d) (list (decoration-from d) (decoration-to d))) marks)))
  (close-all!))

(test-case "new paragraphs: after a heading they are like the text below it, and elsewhere like the one before"
  (define view (opened "new.docx" memo))
  (change! view "Terms\n" "Terms\nFirst of all.\n")
  (check-equal? (said view "First of all." 'align 13) 'center)
  (check-false (said view "First of all." 'heading))
  (check-false (said view "First of all." 'bold))
  (check-true (and (said view "Terms" 'word-outline 5) #t) "the heading stays one")
  (change! view "Friday.\n" "Friday.\nMore.\nAnd more.\n")
  (check-equal? (said view "And more." 'align 9) 'center)
  (check-false (said view "Second" 'align 12))
  (change! view "\nRegards" "\nRegards\nAnn")
  (check-equal? (text-in view) "Terms\nFirst of all.\nThe office closes at noon on Friday.\nMore.\nAnd more.\nSecond thing\nRegards\nAnn\n")
  (save-and-check! view "new.docx")
  (close-all!))

(test-case "below a heading with nothing under it, in the style that its own asks for"
  (define view (opened "last.docx" (docx-bytes (string-append (p (r "Text")) (p heading (r "One")) (p heading (r "Two"))))))
  (change! view "One\nTwo" "One\nUnder one.\nMore.\nTwo\nUnder two.")
  (check-equal? (text-in view) "Text\nOne\nUnder one.\nMore.\nTwo\nUnder two.\n")
  (save-and-check! view "last.docx")
  (close-all!))

(test-case "a paragraph goes with its own break, so that the others keep their look"
  (define view (opened "less.docx" memo))
  (change! view "Friday.\nSecond thing\nRegards" "Friday.\nRegards")
  (check-equal? (text-in view) "Terms\nThe office closes at noon on Friday.\nRegards\n")
  (check-equal? (said view "Friday" 'align 7) 'center)
  (check-false (said view "Regards" 'align 7))
  (change! view "Friday.\nRegards" "Friday.")
  (check-equal? (text-in view) "Terms\nThe office closes at noon on Friday.\n")
  (save-and-check! view "less.docx")
  (close-all!))

(define (cell . inside) (string-append "<w:tc><w:tcPr><w:tcW w:w=\"2000\" w:type=\"dxa\"/></w:tcPr>" (string-append* inside) "</w:tc>"))
(define table
  (string-append "<w:tbl><w:tblPr/><w:tblGrid><w:gridCol w:w=\"2000\"/><w:gridCol w:w=\"2000\"/></w:tblGrid>"
                 "<w:tr>" (cell (p (r "Rent"))) (cell (p (r "100" "<w:b/>"))) "</w:tr><w:tr>" (cell (p (r "Heat"))) (cell (p (r "20"))) "</w:tr></w:tbl>"))
(test-case "in a table it changes what is in the cells, and no cells"
  (define view (opened "table.docx" (docx-bytes (string-append (p (r "Costs")) table (p (r "End"))))))
  (define told (read! view))
  (check-true (string-contains? told "Rent\u27e6cell\u27e7100\u27e6cell\u27e7\u27e6row\u27e7\nHeat\u27e6cell\u27e720\u27e6cell\u27e7\u27e6row\u27e7\n\u27e6end of table\u27e7\nEnd") told)
  (change! view "Rent\u27e6cell\u27e7100" "Rent and heat\u27e6cell\u27e7120")
  (check-equal? (text-in view) "Costs\nRent and heat\n120\n\nHeat\n20\n\n\nEnd\n")
  (check-true (said view "120" 'bold))
  (define before (all-of view))
  (check-regexp-match #rx"rows and columns" (change! view #:ok? #f "Heat\u27e6cell\u27e720\u27e6cell\u27e7\u27e6row\u27e7\n" ""))
  (check-regexp-match #rx"cannot be written" (change! view #:ok? #f "Heat" "Heat\u27e6cell\u27e7x"))
  (check-equal? (all-of view) before)
  (save-and-check! view "table.docx")
  (close-all!))

(define (tracked kind s) (format "<w:~a w:id=\"~a\" w:author=\"Bob\" w:date=\"2026-01-01T00:00:00Z\"><w:r><w:~a xml:space=\"preserve\">~a</w:~a></w:r></w:~a>" kind (string-length s) (if (equal? kind "del") "delText" "t") s (if (equal? kind "del") "delText" "t") kind))
(test-case "words that a tracked change has deleted are not shown to the model, and stay"
  (define view (opened "redline.docx" (docx-bytes (p (r "Pay ") (tracked "del" "ten ") (tracked "ins" "twenty ") (r "euros now.")))))
  (check-true (string-contains? (read! view) "Pay twenty euros now."))
  (change! view "Pay twenty euros now." "Pay thirty dollars now.")
  (check-equal? (text-in view) "Pay ten thirty dollars now.\n")
  (check-equal? (first (said view "ten" 'deleted)) "Bob")
  (save-and-check! view "redline.docx")
  (close-all!))

(test-case "while changes are tracked, the assistant's are tracked as its own"
  (define view (opened "tracking.docx" memo))
  (check-equal? (run! view 'wordprocessor-track-changes) 'done)
  (change! view "noon" "one" "Second thing" "Third thing")
  (check-equal? (first (said view "noon" 'deleted)) "Assistant")
  (check-equal? (first (said view "one on" 'inserted)) "Assistant")
  (check-true (string-contains? (read! view) "closes at one on"))
  (save-and-check! view "tracking.docx")
  (close-all!))

(test-case "words of a field stay, and the model is told so; so does a document that is only to be read"
  (define view (opened "field.docx" (docx-bytes (p (r "See ") "<w:fldSimple w:instr=\" REF there \">" (r "Clause 7") "</w:fldSimple>" (r " and more.")))))
  (check-regexp-match #rx"Not all of this" (change! view #:ok? #f "Clause 7 and more" "Clause 8 and less"))
  (check-equal? (text-in view) "See Clause 7 and less.\n")
  (close-all!))

(test-case "what the selection is said to be fits what the model reads"
  (define view (opened "caret.docx" (docx-bytes (p (r "Pay ") (tracked "del" "ten ") (r "euros now.")))))
  (update-view! view #:selection (selection-single 8 13))
  (ask!)
  (check-true (string-contains? (said-text (last heard)) "from line 1, column 5 to line 1, column 10") (said-text (last heard)))
  (close-all!))

(test-case "an .odt and an .rtf file are changed and saved in the same way"
  (for ([format (in-list '(odt rtf))] [name (in-list '("memo.odt" "memo.rtf"))]
        [bytes (in-list (list (odf 'text "<text:p>The first line</text:p><text:p>The <text:span text:style-name=\"B\">second</text:span> line</text:p>"
                                   #:automatic "<style:style style:name=\"B\" style:family=\"text\"><style:text-properties fo:font-weight=\"bold\"/></style:style>")
                              #"{\\rtf1\\ansi{\\fonttbl{\\f0 Helvetica;}}\\f0 The first line\\par The {\\b second} line\\par}"))])
    (define view (opened name bytes))
    (change! view "second line" "last line")
    (document-save! (file-of view))
    (define back (docx->text (open-docx (other-format->docx format (file->bytes (file name))))))
    (check-equal? (word-text-string back) "The first line\nThe last line\n")
    (check-not-false (findf (lambda (s) (and (eq? (third s) 'bold) (equal? (take s 2) '(19 23)))) (word-text-settings back)) name)
    (close-all!)))

(test-case "a change in each file of the corpus is made, saved, and taken back"
  (for ([path (in-list (directory-list corpus #:build? #t))])
    (define name (let-values ([(_a n _b) (split-path path)]) (path->string n)))
    (define view (opened name (file->bytes path)))
    (define before (all-of view))
    (define words (read! view))
    ;; a word that is there once
    (define all (regexp-match* #px"\\p{L}{6,}" (string-join (rest (rest (string-split words "\n" #:trim? #f))) "\n")))
    (define once (findf (lambda (w) (= 1 (length (regexp-match* (regexp-quote w) words)))) all))
    (when once
      (change! view once "replacement")
      (check-true (string-contains? (text-in view) "replacement"))
      (save-and-check! view name)
      (run! view 'undo) (turns)
      (check-equal? (all-of view) before name))
    (close-all!)))
