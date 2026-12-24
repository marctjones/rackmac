#lang racket/base
;; Which words of a contract are defined terms, and where they are used.
(require rackunit racket/list "../terms.rkt")

(define (found s) (for/list ([t (in-list (defined-terms s))]) (list (defined-term-words t) (length (defined-term-definitions t)) (length (defined-term-uses t)))))

(test-case "said to mean something, or named in brackets"
  (define s
    (string-append "This agreement (the \u201CAgreement\u201D) is between Acme Ltd (\u201CSeller\u201D) and Bolt Ltd (together with its successors, the \"Buyer\").\n"
                   "\u201CFee\u201D means the sum in Schedule 1. \u201CTaxes\u201D and \u201CDuties\u201D have the meanings given by law.\n"
                   "The Buyer pays the Fee to the Seller. All Fees under this Agreement are due at once. The Buyer\u2019s Taxes are its own.\n"
                   "They call it a \u201CGreat Deal\u201D (as the \u201Cpress\u201D says).\n"))
  (check-equal? (found s) '(("Agreement" 1 1) ("Seller" 1 1) ("Buyer" 1 2) ("Fee" 1 2) ("Taxes" 1 1) ("Duties" 1 0)))
  (define fee (fourth (defined-terms s)))
  (check-equal? (let ([p (first (defined-term-definitions fee))]) (substring s (car p) (cdr p))) "Fee")
  (check-equal? (for/list ([p (in-list (defined-term-uses fee))]) (substring s (car p) (cdr p))) '("Fee" "Fees")))

(test-case "a term in a longer one, one that is defined twice, and parts of words"
  (define s
    (string-append "\u201CInformation\u201D means all data. \u201CConfidential Information\u201D means Information that is secret.\n"
                   "\u201CParty\u201D means either of them. Each party (a \u201CParty\u201D) keeps Confidential\u00A0Information. Partying Parties do not.\n"))
  (check-equal? (found s) '(("Information" 1 1) ("Confidential Information" 1 1) ("Party" 2 1))))

(test-case "a text without any, and brackets that go on for long"
  (check-equal? (defined-terms "") '())
  (check-equal? (found (string-append "(" (make-string 200 #\a) " \u201CThing\u201D)\n")) '())
  (check-equal? (found "He said \u201CHello\u201D.\n(\u201CSplit\n\u201D)\n") '()))
