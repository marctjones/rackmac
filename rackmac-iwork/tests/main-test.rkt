#lang racket/base
;; The package and its records, with files made here.
(require rackunit racket/list racket/string "../main.rkt" "build.rkt" (only-in "../../rackmac-docx/office-file.rkt" office-part-names))
(define (why thunk) (with-handlers ([exn:fail:user? exn-message]) (thunk) #f))
(define (piece kind b) (bytes-append (bytes kind) (subbytes (integer->integer-bytes (bytes-length b) 4 #f #f) 0 3) b))

(test-case "the packed parts"
  (check-equal? (unpack-part (piece 0 (bytes-append (bytes 11 (* 4 4)) #"Hello" (bytes (+ 1 (* 4 1)) 5 (* 4 0)) #"!"))) #"HelloHello!")
  (check-equal? (unpack-part (piece 0 (bytes 9 0 65 (+ 2 (* 4 7)) 1 0))) (make-bytes 9 65) "a copy that reads what it writes")
  (check-equal? (unpack-part (bytes-append (piece 0 (bytes 1 0 65)) (piece 1 #"BC"))) #"ABC")
  (for ([bad (list (piece 0 (bytes 9 0 65 (+ 2 (* 4 7)) 2 0))       ; from before the beginning
                   (piece 0 (bytes 200 0 65))                       ; shorter than it says
                   (piece 0 (bytes 1 (* 4 9) 65)) (piece 7 #"A") (bytes 0 9 0 0 1) (bytes 0 1))])
    (check-regexp-match #rx"damaged" (why (lambda () (unpack-part bad)))))
  (check-regexp-match #rx"too large" (why (lambda () (unpack-part (piece 0 (bytes 255 255 255 255 15 0 65)))))))

(test-case "messages without their definitions"
  (define m (read-message (message->bytes '((1 5 7) (2 "word" "two") (3 1.5) (4 ((1 3))) (9 #t)))))
  (check-equal? (list (number-in m 1) (numbers-in m 1) (string-in m 2) (strings-in m 2) (float-in m 3) (number-in (message-in m 4) 1) (true-in? m 9)) '(7 (5 7) "two" ("word" "two") 1.5 3 #t))
  (check-equal? (list (number-in m 8 'none) (string-in m 1 'none) (message-fields (message-in m 8))) '(none none ()))
  (check-equal? (message-fields (read-message (bytes 8 1 18 200 1))) '((1 . 1)) "it ends where the damage is"))

(test-case "which program a file is of, and what is not opened"
  (define numbers (numbers-file '(("A")) '()))
  (check-equal? (iwork-program (open-iwork numbers)) 'numbers)
  (check-false (why (lambda () (check-iwork numbers 'numbers))))
  (check-regexp-match #rx"is a file of Numbers, and its name says that it is one of Pages" (why (lambda () (check-iwork numbers 'pages))))
  (define (of . names) (iwork-bytes (for/list ([n names]) (cons n #"x"))))
  (check-regexp-match #rx"password" (why (lambda () (open-iwork (of "Index/Document.iwa" ".iwph")))))
  (check-regexp-match #rx"iWork '09" (why (lambda () (open-iwork (of "index.xml")))))
  (for ([b (list #"" #"words" (of "word/document.xml") (iwork-bytes (list (cons "Index/Document.iwa" #""))) (package '((5 5 ()))))]) (check-regexp-match #rx"cannot be opened" (why (lambda () (open-iwork b))))))

(test-case "objects of kinds that are not known stay, and pictures are found by their numbers"
  (define k (open-iwork (package '((1 1 ((1 ((1 7))))) (7 54321 ((3 "x")))) #:data '((4 "a.png" #"PNG")))))
  (check-equal? (list (object-type k 7) (string-in (named-in k (iwork-root k) 1) 3) (data-name k 4) (data-bytes k 4 100) (object-type k 99)) '(54321 "x" "Data/a.png" #"PNG" #f)))

(test-case "damage gives a file or a sentence"
  (random-seed 7)
  (for ([_ 400])
    (define b (numbers-file '(("A" 10)) (table 10 "T" 2 2 '()) #:damage (some-damage 4)))
    (check-true (with-handlers ([exn:fail:user? (lambda (_) #t)]) (iwork? (open-iwork b))))))
