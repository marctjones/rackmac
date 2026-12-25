#lang racket/base
;; Spelling in .docx documents (rackmac #1014): in the language that the document says, not in what is deleted, and with corrections that keep what is said of
;; the word. The dictionaries are isolated.rkt's: the system's checker is never asked.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/string
         (only-in "../../rally/rally/main.rkt" document-save!) (only-in "../../rally/rally/editor.rkt" decoration-from decoration-set->list decoration-to selection-cursor)
         (only-in "../../rackmac-docx/main.rkt" docx->text open-docx word-text-settings word-text-string) "../../rackmac-docx/tests/build.rkt"
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-properties property-set->list property-set-at)
         "../files.rkt" "../spelling.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(void (open-shell!))
(define (record-of view) (view-record (current-workspace) view))
(define (p . inside) (string-append "<w:p>" (string-append* inside) "</w:p>"))
(define (r s [properties ""]) (string-append "<w:r><w:rPr>" properties "</w:rPr><w:t xml:space=\"preserve\">" s "</w:t></w:r>"))
(define (lang tag) (format "<w:lang w:val=\"~a\"/>" tag))
(define (deleted s) (string-append "<w:del w:id=\"90\" w:author=\"Ann\"><w:r><w:delText xml:space=\"preserve\">" s "</w:delText></w:r></w:del>"))
(define (inserted . inside) (string-append "<w:ins w:id=\"91\" w:author=\"Ann\">" (string-append* inside) "</w:ins>"))
(define (opened name body #:language [language #f])
  (define styles
    (and language (list (cons "word/styles.xml" (string-append "<?xml version=\"1.0\"?><w:styles " wml-namespaces "><w:docDefaults><w:rPrDefault><w:rPr>" (lang language)
                                                               "</w:rPr></w:rPrDefault></w:docDefaults></w:styles>")))))
  (or (open-file! (put! name (docx-bytes body #:parts (or styles '())))) (error 'opened "~a: ~a" name (messages))))
(define (wrong view) (map misspelled-word (misspellings-of (record-of view))))
(define (caret! view at) (update-view! view #:selection (selection-cursor at)) (turns))
(define (place view words) (caar (regexp-match-positions (regexp-quote words) (text-in view))))
(define (hand view) (call-service 'documents 'hand (document-record-ref (record-of view)) '(read commit-one)))
(define (correct! view at word) (caret! view at) (check-equal? (run! view 'correct-spelling word (hand view)) 'done (format "~a" (messages))) (turns 5))
(define (said view at key) (hash-ref (property-set-at (document-properties (document-record-value (record-of view))) at) key #f))
;; The file, read again by itself, has these words and says the same of them.
(define (check-saved view name . keys)
  (document-save! (file-of view))
  (define read (docx->text (open-docx (file->bytes (file name)))))
  (check-equal? (word-text-string read) (text-in view))
  (define (of settings) (sort (for/list ([s (in-list settings)] #:when (member (if (pair? (third s)) 'comment (third s)) keys)) (list (first s) (second s) (if (pair? (third s)) 'comment (third s)))) < #:key first))
  (check-equal? (of (word-text-settings read)) (of (property-set->list (document-properties (document-record-value (record-of view)))))))

(test-case "each word is looked up in the language the document says it is in"
  (define view
    (opened "languages.docx" #:language "de-DE"
            (string-append (p (r "das haus ") (r "the cat colour " (lang "en-GB")) (r "colour " (lang "en-US")) (r "haus"))
                           (p (r "the ") (r "gwyrdd ffôn " (lang "cy-GB")) (r "xq " "<w:noProof/>") (r "xq " (lang "x-none")) (r "hier")))))
  (check-equal? (wrong view) '("colour" "the") "one in American English, one in German; there is no Welsh dictionary")
  (check-false (spelling-problem) "and that does not turn the check off")
  (define all (misspellings-of (record-of view)))
  (check-equal? (map misspelled-language all) '("en" "de"))
  (check-equal? (misspelled-from (first all)) (string-length "das haus the cat colour ")))

(test-case "a word that two languages share is in that of its first letter"
  (check-equal? (wrong (opened "shared.docx" (p (r "the ca" (lang "en")) (r "t haus" (lang "de"))))) '()))

(test-case "deleted text is not looked at, also between the letters of a word"
  (define view (opened "deleted.docx" (string-append (p (r "the ") (deleted "caat ") (r "c") (deleted "ie") (inserted (r "a")) (r "t ") (r "m") (deleted "xx") (r "zt"))
                                                     (p (deleted "xq") (r "sat")))))
  (check-equal? (wrong view) '("mzt"))
  (define m (first (misspellings-of (record-of view))))
  (define at (place view "mxxzt"))
  (check-equal? (misspelled-letters m) (list (cons at (add1 at)) (cons (+ at 3) (+ at 5))) "the mark is on its letters alone")
  (define (marks) (let ([all (hash-ref (document-record-derived (record-of view)) 'spelling #f)]) (and all (for/list ([d (in-list (decoration-set->list all))]) (cons (decoration-from d) (decoration-to d))))))
  (until "the marks" (lambda () (equal? (marks) (misspelled-letters m))))
  (correct! view (add1 at) "mat")
  (check-equal? (wrong view) '())
  (check-true (string-contains? (text-in view) "xx") "what was deleted is still there")
  (check-saved view "deleted.docx" 'deleted 'inserted))

(test-case "the results of fields and addresses are not looked at"
  (define view
    (opened "fields.docx"
            (string-append (p "<w:fldSimple w:instr=\"AUTHOR\">" (r "Xq") "</w:fldSimple>" (r " caat"))
                           (p "<w:hyperlink w:anchor=\"a\">" (r "www.xqq.example") "</w:hyperlink>" (r " ") "<w:hyperlink w:anchor=\"b\">" (r "the mzt") "</w:hyperlink>"))))
  (check-equal? (wrong view) '("caat" "mzt")))

(test-case "a corrected word keeps its look, its link and its comment"
  (define view
    (opened "look.docx" (string-append (p (r "the ") (r "ca" "<w:b/>") (r "at") (r " sat"))
                                       (p (r "on ") "<w:hyperlink w:anchor=\"a\">" (r "maat" "<w:i/>") "</w:hyperlink>" (r " and")))))
  (correct! view 5 "cat")
  (correct! view (+ 2 (place view "maat")) "mat")
  (check-equal? (text-in view) "the cat sat\non mat and\n")
  (check-equal? (for/list ([i (in-range 3 8)]) (said view i 'bold)) '(#f #t #t #f #f))
  (check-equal? (for/list ([i (in-range 14 19)]) (and (said view i 'link) (said view i 'italic))) '(#f #t #t #t #f))
  (check-saved view "look.docx" 'bold 'italic 'link)
  (run! view 'undo)
  (check-equal? (text-in view) "the cat sat\non maat and\n" "one step of undo each"))

(test-case "a letter that is missing at the start or the end of a bold word is bold too, and a comment stays on the word"
  (define comments (string-append "<?xml version=\"1.0\"?><w:comments " wml-namespaces "><w:comment w:id=\"0\" w:author=\"Ann\"><w:p><w:r><w:t>Which?</w:t></w:r></w:p></w:comment></w:comments>"))
  (define view
    (open-file! (put! "ends.docx" (docx-bytes (p (r "the ") (r "at" "<w:b/>") (r " ") (r "th" "<w:b/>") (r " ") "<w:commentRangeStart w:id=\"0\"/>" (r "maat")
                                                 "<w:commentRangeEnd w:id=\"0\"/><w:r><w:commentReference w:id=\"0\"/></w:r>" (r " sat"))
                                              #:parts (list (cons "word/comments.xml" comments))))))
  (correct! view 5 "cat")
  (correct! view 9 "the")
  (correct! view 14 "mat")
  (check-equal? (text-in view) "the cat the mat sat\n")
  (check-equal? (list->string (for/list ([i (in-range 19)]) (if (said view i 'bold) #\b #\-))) "----bbb-bbb--------")
  (define its (for/list ([s (in-list (property-set->list (document-properties (document-record-value (record-of view)))))] #:when (pair? (third s))) (take s 2)))
  (check-equal? its '((12 15)))
  (check-saved view "ends.docx" 'bold 'comment))

(test-case "a correction is a tracked change when changes are tracked"
  (define view (opened "tracked.docx" (p (r "the mzt sat"))))
  (check-equal? (run! view 'wordprocessor-track-changes) 'done (format "~a" (messages)))
  (correct! view 5 "mat")
  (check-equal? (text-in view) "the mzat sat\n")
  (check-equal? (list (and (said view 5 'deleted) #t) (and (said view 6 'inserted) #t)) '(#t #t))
  (check-equal? (wrong view) '())
  (check-saved view "tracked.docx" 'deleted 'inserted))

(test-case "what is typed is in the language of the text beside it, here and in the file"
  (define view (opened "typed.docx" (p (r "das haus" (lang "de")))))
  (type! view " ist" 8)
  (type! view "\nhier the" 12)
  (check-equal? (wrong view) '("the"))
  (check-equal? (said view 14 'word-language) "de")
  (check-saved view "typed.docx" 'word-language))

(test-case "a long document is asked for a part at a time, and the places are right"
  (define view (opened "long.docx" (string-append* (for/list ([i (in-range 1500)]) (p (r "the cat sat on the mat and " (lang "en-GB")) (r (if (zero? (modulo i 100)) "caat" "mat")))))))
  (define all (misspellings-of (record-of view)))
  (check-equal? (length all) 15)
  (for ([m (in-list all)]) (check-equal? (substring (text-in view) (misspelled-from m) (misspelled-to m)) "caat")))

(test-case "nothing failed in the background"
  (check-equal? (for/list ([r (in-list (recent-reports 100))] #:unless (eq? (report-level r) 'slow)) (report-message r)) '()))
