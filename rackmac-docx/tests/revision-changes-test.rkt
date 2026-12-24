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
