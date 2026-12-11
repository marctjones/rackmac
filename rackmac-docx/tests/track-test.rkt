#lang racket/base
;; Track mode (track.rkt; docs/RICH-DOCUMENTS-DESIGN.md §3.3; rd-view-edit, #448): typing, deleting,
;; Return and joining write revisions attributed to the person editing, a test per rule; every result
;; saves and reloads equal to the model, and accepting or rejecting it gives the text Word would.
(require racket/list racket/string rackunit
         "../xml.rkt" "../model.rkt" "../revisions.rkt" "../projection.rkt" "../ops.rkt" "../track.rkt" "build.rkt")

(define (doc body) (open-docx (docx-bytes body)))
(define (r text) (format "<w:r><w:t xml:space=\"preserve\">~a</w:t></w:r>" text))
(define (p id . inner) (format "<w:p w14:paraId=\"~a\">~a</w:p>" id (string-append* inner)))
(define (ins id author . inner)
  (format "<w:ins w:id=\"~a\" w:author=\"~a\" w:date=\"2026-10-01T00:00:00Z\">~a</w:ins>" id author (string-append* inner)))

(define me "Pat Lee")
(define (tracked body [who me]) (set-tracking (make-edit-state (doc body)) (tracking-handlers who)))
(define (op1 f st . args) (let-values ([(s c) (apply f st args)]) s))
(define (refused? thunk) (with-handlers ([exn:fail:docx-op? (lambda (e) #t)]) (thunk) #f))
(define (d-of st) (edit-state-docx st))
(define (pvs st) (projection-paragraphs (projection-blocks (docx-projection (d-of st)))))
(define (pv-of st id) (findf (lambda (v) (equal? (para-view-id v) id)) (pvs st)))
(define (text-of st id) (para-view-text (pv-of st id)))
(define (para-ref st id) (for/first ([q (in-list (all-paragraphs (docx-body (d-of st))))] #:when (equal? (para-id q) id)) q))
;; (status author text) for each span of a paragraph
(define (spans-of st id)
  (define pv (pv-of st id))
  (for/list ([s (in-list (para-view-spans pv))])
    (list (span-status s) (span-author s) (substring (para-view-text pv) (span-start s) (span-end s)))))
(define (accepted st) (string-join (map para-text (all-paragraphs (accept-all (docx-body (d-of st))))) "\n"))
(define (rejected st) (string-join (map para-text (all-paragraphs (reject-all (docx-body (d-of st))))) "\n"))
(define (saved-equal? st)
  (define again (open-docx (edit-state->bytes st)))
  (equal? (docx-body again) (docx-body (d-of st))))
(define (rev-count st kind)
  (let walk ([ks (append* (map para-kids (all-paragraphs (docx-body (d-of st)))))])
    (for/sum ([k (in-list ks)])
      (cond [(rev? k) (+ (if (eq? (rev-kind k) kind) 1 0) (walk (rev-kids k)))]
            [(wrap? k) (walk (wrap-kids k))]
            [else 0]))))

(test-case "rule 1: typing is an insertion by the author, and continuing to type extends it"
  (define st0 (tracked (p "A1" (r "The fee is due."))))
  (define s1 (op1 insert-text st0 '("A1" . 4) "late "))
  (check-equal? (text-of s1 "A1") "The late fee is due.")
  (check-equal? (spans-of s1 "A1") `((normal #f "The ") (ins ,me "late ") (normal #f "fee is due.")))
  (define s2 (for/fold ([s s1]) ([c (in-list '("v" "e" "r" "y" " "))] [i (in-naturals)])
               (op1 insert-text s (cons "A1" (+ 9 i)) c)))
  (check-equal? (text-of s2 "A1") "The late very fee is due.")
  (check-equal? (rev-count s2 'ins) 1 "one insertion holds all the typing")
  (define s3 (op1 insert-text s2 '("A1" . 6) "-"))
  (check-equal? (rev-count s3 'ins) 1 "typing inside one's own insertion stays in it")
  (check-equal? (text-of s3 "A1") "The la-te very fee is due.")
  (check-equal? (accepted s3) "The la-te very fee is due.")
  (check-equal? (rejected s3) "The fee is due.")
  (check-true (saved-equal? s3))
  (define pv (pv-of s1 "A1"))
  (check-equal? (span-date (cadr (para-view-spans pv))) (span-date (cadr (para-view-spans pv))) "dated")
  (check-regexp-match #px"^\\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\dZ$" (span-date (cadr (para-view-spans pv)))))

(test-case "rule 1: typing inside someone else's insertion is a separate insertion by the author (#524)"
  (define st0 (tracked (p "A1" (r "Pay ") (ins 5 "Sam" (r "all ")) (r "fees."))))
  (define s1 (op1 insert-text st0 '("A1" . 6) "X"))
  (check-equal? (spans-of s1 "A1") `((normal #f "Pay ") (ins "Sam" "al") (ins ,me "X") (ins "Sam" "l ") (normal #f "fees.")))
  (check-true (saved-equal? s1))
  (define s2 (op1 insert-text st0 '("A1" . 8) "Y"))
  (check-equal? (spans-of s2 "A1") `((normal #f "Pay ") (ins "Sam" "all ") (ins ,me "Y") (normal #f "fees."))
                "at the end of someone's insertion: beside it, not in it"))

(test-case "rules 2 and 3: deleting original text marks it deleted; deleting one's own insertion removes it"
  (define st0 (tracked (p "A1" (r "Pay the fee now."))))
  (define s1 (op1 delete-range st0 '(("A1" . 8) . ("A1" . 12))))
  (check-equal? (text-of s1 "A1") "Pay the fee now." "deleted text stays, struck through")
  (check-equal? (spans-of s1 "A1") `((normal #f "Pay the ") (del ,me "fee ") (normal #f "now.")))
  (check-equal? (accepted s1) "Pay the now.")
  (check-equal? (rejected s1) "Pay the fee now.")
  (check-true (saved-equal? s1))
  (check-regexp-match #rx"<w:delText" (x->string (block->x (para-ref s1 "A1"))) "w:t became w:delText")
  ;; Backspace twice to the left of a deletion by the same author: one deletion
  (define s2 (op1 delete-range (op1 delete-range s1 '(("A1" . 7) . ("A1" . 8))) '(("A1" . 6) . ("A1" . 7))))
  (check-equal? (spans-of s2 "A1") `((normal #f "Pay th") (del ,me "e fee ") (normal #f "now.")))
  (check-equal? (rev-count s2 'del) 1 "adjacent deletions by one author join")
  ;; one's own insertion, deleted, goes outright
  (define s3 (op1 insert-text st0 '("A1" . 4) "all "))
  (define s4 (op1 delete-range s3 '(("A1" . 5) . ("A1" . 7))))
  (check-equal? (text-of s4 "A1") "Pay a the fee now.")
  (check-equal? (spans-of s4 "A1") `((normal #f "Pay ") (ins ,me "a ") (normal #f "the fee now.")))
  (define s5 (op1 delete-range s4 '(("A1" . 4) . ("A1" . 6))))
  (check-equal? (text-of s5 "A1") "Pay the fee now.")
  (check-equal? (rev-count s5 'ins) 0 "an insertion deleted whole leaves no revision")
  ;; a range over both: the insertion goes, the original text is marked
  (define s6 (op1 delete-range s3 '(("A1" . 2) . ("A1" . 10))))
  (check-equal? (text-of s6 "A1") "Pay the fee now." "\"all \" is gone; \"y \" and \"th\" are struck")
  (check-equal? (spans-of s6 "A1") `((normal #f "Pa") (del ,me "y th") (normal #f "e fee now.")))
  (check-true (saved-equal? s6)))

(test-case "rule 4: deleting someone else's insertion nests the author's deletion inside it"
  (define st0 (tracked (p "A1" (r "Pay ") (ins 5 "Sam" (r "all ")) (r "fees."))))
  (define s1 (op1 delete-range st0 '(("A1" . 4) . ("A1" . 8))))
  (check-equal? (text-of s1 "A1") "Pay all fees.")
  (check-equal? (spans-of s1 "A1") `((normal #f "Pay ") (del ,me "all ") (normal #f "fees.")))
  (define their (findf rev? (para-kids (para-ref s1 "A1"))))
  (check-equal? (list (rev-kind their) (rev-author their)) '(ins "Sam"))
  (check-equal? (map (lambda (k) (and (rev? k) (list (rev-kind k) (rev-author k)))) (rev-kids their)) `((del ,me)))
  (check-equal? (accepted s1) "Pay fees.")
  (check-equal? (rejected s1) "Pay fees." "rejecting their insertion removes the text whatever was done to it")
  (define body (docx-body (d-of s1)))
  (define-values (mine-rejected n) (resolve-revisions body (lambda (kind attrs) (and (equal? (cdr (assq 'w:author attrs)) me) 'reject))))
  (check-equal? (para-text (car (all-paragraphs mine-rejected)) #:view 'all) "Pay all fees." "rejecting the deletion restores their insertion")
  (check-true (saved-equal? s1)))

(test-case "rule 7: deleted text cannot be edited"
  (define st0 (tracked (p "A1" (r "Pay the fee now."))))
  (define s1 (op1 delete-range st0 '(("A1" . 8) . ("A1" . 12))))
  (define s2 (op1 insert-text s1 '("A1" . 9) "X"))
  (check-equal? (text-of s2 "A1") "Pay the Xfee now." "typing inside a deletion goes to its nearer edge")
  (check-equal? (spans-of s2 "A1") `((normal #f "Pay the ") (ins ,me "X") (del ,me "fee ") (normal #f "now.")))
  (define-values (s3 ch) (delete-range s1 '(("A1" . 8) . ("A1" . 12))))
  (check-equal? (docx-body (d-of s3)) (docx-body (d-of s1)) "deleting deleted text changes nothing"))

(test-case "rule 5: Return is an inserted paragraph mark; Backspace over it joins the paragraphs again"
  (define st0 (tracked (p "A1" (r "First part. Second part."))))
  (define s1 (op1 split-paragraph st0 '("A1" . 12)))
  (define ps (all-paragraphs (docx-body (d-of s1))))
  (check-equal? (length ps) 2)
  (check-equal? (map (lambda (q) (para-text q #:view 'all)) ps) '("First part. " "Second part."))
  (check-equal? (para-mark-revision (car ps)) 'ins "the first half's mark is the new one")
  (check-equal? (para-view-mark (pv-of s1 "A1")) `(ins ,me ,(caddr (para-view-mark (pv-of s1 "A1")))))
  (check-true (saved-equal? s1))
  (check-equal? (rejected s1) "First part. Second part." "rejecting the mark joins them")
  (define second (para-id (cadr ps)))
  (define s2 (op1 delete-range s1 (cons '("A1" . 12) (cons second 0))))
  (check-equal? (map para-text (all-paragraphs (docx-body (d-of s2)))) '("First part. Second part.")
                "one's own paragraph mark, deleted, goes outright")
  (check-equal? (para-mark-revision (car (all-paragraphs (docx-body (d-of s2))))) #f))

(test-case "rule 5: deleting across an original paragraph mark records the deletion; the paragraphs stay apart"
  (define st0 (tracked (string-append (p "A1" (r "One.")) (p "B2" (r "Two.")) (p "C3" (r "Three.")))))
  (define s1 (op1 delete-range st0 '(("A1" . 2) . ("C3" . 2))))
  (check-equal? (map (lambda (q) (para-text q #:view 'all)) (all-paragraphs (docx-body (d-of s1)))) '("One." "Two." "Three.") "nothing is removed yet")
  (check-equal? (map para-mark-revision (all-paragraphs (docx-body (d-of s1)))) '(del del #f))
  (check-equal? (spans-of s1 "A1") `((normal #f "On") (del ,me "e.")))
  (check-equal? (spans-of s1 "B2") `((del ,me "Two.")))
  (check-equal? (accepted s1) "Onree.")
  (check-equal? (rejected s1) "One.\nTwo.\nThree.")
  (check-true (saved-equal? s1))
  (check-equal? (map para-mark-revision (all-paragraphs (docx-body (d-of (op1 join-paragraphs st0 "A1"))))) '(del #f #f)
                "join-paragraphs is a deleted mark too"))

(test-case "track mode: accept and reject still work, formatting is a tracked change (rule 6, format-test.rkt), undo restores"
  (define st0 (tracked (p "A1" (r "Pay ") (ins 5 "Sam" (r "all ")) (r "fees."))))
  (check-equal? (para-text (car (all-paragraphs (docx-body (d-of (op1 accept st0 'all)))))) "Pay all fees.")
  (check-true (regexp-match? #rx"rPrChange" (x->string (block->x (car (all-paragraphs (docx-body (d-of (op1 set-run-property st0 '(("A1" . 0) . ("A1" . 3)) 'w:b #t)))))))) "formatting is recorded as a change")
  (define s1 (op1 insert-text st0 '("A1" . 0) "Then "))
  (check-equal? (docx-body (d-of (op1 undo s1))) (docx-body (d-of st0)))
  (check-equal? (op1 undo s1) (op1 undo s1))
  (check-true (hash? (edit-state-track (op1 undo s1))) "undo keeps track mode on")
  ;; merge-last-undo: two typing steps undo as one
  (define s2 (merge-last-undo (op1 insert-text s1 '("A1" . 5) "X")))
  (check-equal? (docx-body (d-of (op1 undo s2))) (docx-body (d-of st0)))
  (check-equal? (length (edit-state-undo s2)) 1))

(test-case "the author is read at each operation"
  (define who (box "First Author"))
  (define st0 (tracked (p "A1" (r "abc")) (lambda () (unbox who))))
  (define s1 (op1 insert-text st0 '("A1" . 0) "x"))
  (set-box! who "Second Author")
  (define s2 (op1 insert-text s1 '("A1" . 4) "y"))
  (check-equal? (map cadr (spans-of s2 "A1")) '("First Author" #f "Second Author")))

(test-case "rule 8 over a whole session: typing, deleting, Return and formatting by two authors; accept gives the edited text, reject the original"
  (define st0 (tracked (string-append (p "A1" (r "The fee is ") (ins 5 "Sam" (r "due ")) (r "in thirty days."))
                                      (p "B2" (r "Notice in writing.")))))
  (define original (rejected st0))
  (define s1 (op1 insert-text st0 '("A1" . 4) "agreed "))                         ; rule 1
  (define s2 (op1 delete-range s1 (cons '("A1" . 18) '("A1" . 22))))             ; rules 2 and 4: "due " is Sam's
  (define s3 (op1 split-paragraph s2 '("B2" . 7)))                                ; rule 5
  (define s4 (op1 set-run-property s3 '(("B2" . 0) . ("B2" . 3)) 'w:b #t))        ; rule 6
  (check-true (saved-equal? s4) "saved and read again, equal to the model")
  (check-equal? (rejected s4) original "Reject All gives back the original, whoever made the change")
  (check-true (> (rev-count s4 'ins) 1))
  (check-true (> (rev-count s4 'del) 0))
  (check-true (string-contains? (accepted s4) "The agreed fee is in thirty days."))
  (check-false (string-contains? (accepted s4) "due "))
  (define mine-rejected (op1 reject s4 (cons 'author me)))
  (check-true (string-contains? (string-join (map para-text (all-paragraphs (docx-body (d-of mine-rejected)))) "\n") "due ")
              "rejecting only my changes restores Sam's insertion that my deletion covered"))
