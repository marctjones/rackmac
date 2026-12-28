#lang racket/base
;; Tracked changes of a changed text back into the document (revision-changes.rkt), through write.rkt as a save does it.
(require racket/list racket/string rackunit "../model.rkt" "../protection.rkt" "../text.rkt" "../write.rkt" "../xml.rkt" "build.rkt")

(define (p . inside) (string-append "<w:p>" (string-append* inside) "</w:p>"))
(define (r s [properties ""]) (string-append "<w:r><w:rPr>" properties "</w:rPr><w:t xml:space=\"preserve\">" s "</w:t></w:r>"))
(define (by kind who . inside) (string-append "<w:" kind " w:id=\"1\" w:author=\"" who "\" w:date=\"2026-01-01T00:00:00Z\">" (string-append* inside) "</w:" kind ">"))
(define (gone s) (string-append "<w:r><w:delText xml:space=\"preserve\">" s "</w:delText></w:r>"))
(define (opened . blocks) (open-docx (make-package (doc-xml (string-append* blocks)))))
(define me '("Me" "2026-02-02T00:00:00Z"))

;; The text with other states: (list from to key value) each, #f for none.
(define (with-states t . changes)
  (word-text (word-text-string t)
             (for/fold ([settings (word-text-settings t)]) ([c (in-list changes)])
               (define-values (from to key value) (apply values c))
               (append (if value (list c) '())
                       (append* (for/list ([s (in-list settings)])
                                  (if (and (eq? (third s) key) (< (first s) to) (> (second s) from))
                                      (filter (lambda (s) (< (first s) (second s))) (list (list (first s) from key (fourth s)) (list to (second s) key (fourth s))))
                                      (list s))))))))
(define (states t) (for/list ([s (in-list (word-text-settings t))] #:when (memq (third s) '(inserted deleted))) s))
(define (same-states? a b) (equal? (sort (states a) < #:key first) (sort (states b) < #:key first)))
(define (check-written d wanted)
  (define written (docx-with-text d wanted))
  (define t (docx->text written))
  (check-equal? (word-text-string t) (word-text-string wanted))
  (check-true (same-states? t wanted) (format "~s, and wanted: ~s" (states t) (states wanted)))
  written)
(define (kinds d n) (for/list ([k (in-list (para-kids (list-ref (filter para? (docx-body d)) n)))] #:when (or (rev? k) (wrap? k) (run? k))) (cond [(rev? k) (rev-kind k)] [(wrap? k) 'wrap] [else 'run])))

(test-case "letters are marked as deleted, and the run they were cut from keeps its look"
  (define d (opened (p (r "one two three" "<w:b/>")) (p (r "Below"))))
  (define written (check-written d (with-states (docx->text d) (list 4 7 'deleted me))))
  (check-equal? (kinds written 0) '(run del run))
  (define del (findf rev? (para-kids (first (docx-body written)))))
  (check-true (string-contains? (format "~s" (rev-kids del)) "w:delText"))
  (check-true (string-contains? (format "~s" (rev-kids del)) "w:b ")))

(test-case "a break is marked, and no longer"
  (define d (opened (p (r "one")) (p (r "two"))))
  (define marked (check-written d (with-states (docx->text d) (list 3 4 'deleted me))))
  (define again (check-written marked (with-states (docx->text marked) (list 3 4 'deleted #f))))
  (check-false (x-kid (or (para-ppr (first (docx-body again))) (x 'w:pPr '() '())) 'w:rPr)))

(test-case "a part of another's deletion is taken back, and the rest stays theirs"
  (define d (opened (p (r "a ") (by "del" "Ann" (gone "bcdef")) (r " g"))))
  (define written (check-written d (with-states (docx->text d) (list 3 5 'deleted #f))))
  (check-equal? (kinds written 0) '(run del run del run)))

(test-case "my deletion in what another put in is inside it, and in a link inside that"
  (define d (opened (p (by "ins" "Ann" (r "abcd")) "<w:hyperlink w:anchor=\"x\">" (r "link") "</w:hyperlink>") (p (r "Below"))))
  (define written (check-written d (with-states (docx->text d) (list 1 3 'deleted me) (list 4 8 'deleted me))))
  (check-equal? (last (kinds written 0)) 'wrap))

(test-case "words are typed in front of a deletion that begins as they do"
  (define d (opened (p (by "del" "Ann" (gone "abc")) (r " x"))))
  (define t (docx->text d))
  ;; "abd" goes in before "abc"
  (define wanted
    (word-text (string-append "abd" (word-text-string t))
               (cons (list 0 3 'inserted me) (for/list ([s (in-list (word-text-settings t))]) (list* (+ 3 (first s)) (+ 3 (second s)) (cddr s))))))
  (void (check-written d wanted)))

(test-case "what was moved is moved no more, and its marks go with the last of it"
  (define d
    (opened (p "<w:moveFromRangeStart w:id=\"5\" w:name=\"m\" w:author=\"Ann\"/>" (by "moveFrom" "Ann" (gone "here")) "<w:moveFromRangeEnd w:id=\"5\"/>" (r " and"))
            (p "<w:moveToRangeStart w:id=\"6\" w:name=\"m\" w:author=\"Ann\"/>" (by "moveTo" "Ann" (r "there")) "<w:moveToRangeEnd w:id=\"6\"/>")))
  (define t (docx->text d))
  (define-values (n m) (values 4 (string-length "here and\n")))
  (define written (check-written d (with-states t (list 0 n 'deleted #f) (list m (+ m 5) 'inserted #f))))
  (check-false (regexp-match? #rx"move" (format "~s" (docx-body written)))))

(test-case "tracking is turned on in a file without settings, and off again"
  (define d (opened (p (r "one"))))
  (define t (docx->text d))
  (define on (docx-with-text d (word-text (word-text-string t) (cons (list 0 4 'word-tracking #t) (word-text-settings t)))))
  (check-true (protection-track-revisions? (docx-protection (open-docx (docx->bytes on)))))
  (check-true (and (memf (lambda (s) (eq? (third s) 'word-tracking)) (word-text-settings (docx->text on))) #t))
  (check-false (protection-track-revisions? (docx-protection (docx-with-text on t)))))


;; ---- formatting ------------------------------------------------------------------------------------------

(define (said-at t place) (for/hash ([s (in-list (word-text-settings t))] #:when (<= (first s) place (sub1 (second s)))) (values (third s) (fourth s))))
(define (formatted-by who properties old)
  (string-append properties "<w:rPrChange w:id=\"4\" w:author=\"" who "\" w:date=\"2026-01-01T00:00:00Z\"><w:rPr>" old "</w:rPr></w:rPrChange>"))
(define (reformatted-by who properties old)
  (string-append "<w:pPr>" properties "<w:pPrChange w:id=\"4\" w:author=\"" who "\" w:date=\"2026-01-01T00:00:00Z\"><w:pPr>" old "</w:pPr></w:pPrChange></w:pPr>"))
(define ann '("Ann" "2026-01-01T00:00:00Z"))
(define (names e) (map x-name (filter x? (x-kids e))))
(define (rpr-of d n) (run-rpr (findf run? (para-kids (list-ref (filter para? (docx-body d)) n)))))
(define (ppr-of d n) (para-ppr (list-ref (filter para? (docx-body d)) n)))

(test-case "changed formatting is read with what was there before"
  (define d (opened (p (r "words" (formatted-by "Ann" "<w:b/>" "<w:i/>"))) (p (reformatted-by "Ann" "<w:jc w:val=\"center\"/>" "<w:spacing w:before=\"240\"/>") (r "Below"))))
  (define t (docx->text d))
  (check-equal? (hash-ref (said-at t 0) 'word-was) (append ann '(((bold . #f) (italic . #t)))))
  (check-equal? (hash-ref (said-at t 11) 'word-paragraph-was) (append ann '(((align . #f) (space-before . 16))))))

(test-case "accepted, the change is gone; rejected, the file's own old properties are there, also those that are not shown"
  (define d (opened (p (r "words" (formatted-by "Ann" "<w:lang w:val=\"nl-NL\"/>" "<w:rStyle w:val=\"Quiet\"/>")))
                    (p (reformatted-by "Ann" "<w:jc w:val=\"center\"/><w:rPr><w:b/></w:rPr>" "<w:keepNext/>") (r "Below"))))
  (define t (docx->text d))
  (define (without-changes . more) (apply with-states t (list 0 5 'word-was #f) (list 11 12 'word-paragraph-was #f) more))
  (define accepted (docx-with-text d (without-changes)))
  (check-equal? (names (rpr-of accepted 0)) '(w:lang))
  (check-equal? (names (ppr-of accepted 1)) '(w:jc w:rPr))
  (define rejected (docx-with-text d (without-changes (list 0 5 'word-restored #t) (list 11 12 'word-paragraph-restored #t) (list 11 12 'align #f))))
  (check-equal? (names (rpr-of rejected 0)) '(w:rStyle))
  (check-equal? (names (ppr-of rejected 1)) '(w:keepNext w:rPr)))

;; The order is that of the schema: a w:rPrChange and a w:pPrChange stand last, and hold one w:rPr or w:pPr without a break's properties.
(test-case "a change of letters and of a paragraph is written, with what was done untracked before it"
  (define d (opened (p (r "one two") ) (p "<w:pPr><w:rPr><w:i/></w:rPr></w:pPr>" (r "Below"))))
  (define t (docx->text d))
  (define written
    (docx-with-text d (with-states t (list 4 7 'bold #t) (list 4 7 'italic #t) (list 4 7 'word-was (append me '(((italic . #f)))))
                                   (list 13 14 'align 'center) (list 13 14 'word-paragraph-was (append me '(((align . #f))))))))
  (define its (last (filter run? (para-kids (first (docx-body written))))))
  (check-equal? (names (run-rpr its)) '(w:b w:bCs w:i w:iCs w:rPrChange))
  (check-equal? (names (x-kid (x-kid (run-rpr its) 'w:rPrChange) 'w:rPr)) '(w:b w:bCs))
  (check-equal? (names (ppr-of written 1)) '(w:jc w:rPr w:pPrChange))
  (check-equal? (names (x-kid (x-kid (ppr-of written 1) 'w:pPrChange) 'w:pPr)) '())
  ;; read again it says the same, and formatting it further leaves the first state in the change
  (define again (docx->text written))
  (check-equal? (hash-ref (said-at again 5) 'word-was) (append me '(((italic . #f)))))
  (define more (docx-with-text written (with-states again (list 4 7 'underline #t) (list 4 7 'word-was (append me '(((italic . #f) (underline . #f))))))))
  (define rpr (run-rpr (last (filter run? (para-kids (first (docx-body more)))))))
  (check-equal? (names rpr) '(w:b w:bCs w:i w:iCs w:u w:rPrChange))
  (check-equal? (names (x-kid (x-kid rpr 'w:rPrChange) 'w:rPr)) '(w:b w:bCs)))

(test-case "a row is marked as inserted or deleted, after its own properties"
  (define d (opened (p (r "Above")) "<w:tbl><w:tblPr/><w:tblGrid><w:gridCol w:w=\"3000\"/></w:tblGrid><w:tr><w:trPr><w:cantSplit/></w:trPr><w:tc>" (p (r "One")) "</w:tc></w:tr><w:tr><w:tc>" (p (r "Two")) "</w:tc></w:tr></w:tbl>" (p (r "Below"))))
  (define t (docx->text d))
  (check-equal? (word-text-string t) "Above\nOne\n\nTwo\n\n\nBelow\n")
  (define written (check-written d (with-states t (list 10 11 'deleted me) (list 15 16 'inserted me))))
  (define rows (filter row? (tbl-kids (findf tbl? (docx-body written)))))
  (check-equal? (for/list ([r rows]) (names (findf (lambda (k) (and (x? k) (eq? (x-name k) 'w:trPr))) (row-kids r)))) '((w:cantSplit w:del) (w:ins))))

(test-case "what gets back the file's old look has the language of that, or the one that was chosen since"
  (define d (opened (p (r "words" (formatted-by "Ann" "<w:lang w:val=\"nl-NL\"/>" "<w:lang w:val=\"fr-FR\"/>")))))
  (define t (docx->text d))
  (define (language . more) (x-attr (x-kid (rpr-of (docx-with-text d (apply with-states t (list 0 5 'word-was #f) (list 0 5 'word-restored #t) more)) 0) 'w:lang) 'w:val))
  (check-equal? (language) "fr-FR")
  (check-equal? (language (list 0 5 'word-language "de-DE")) "de-DE"))
