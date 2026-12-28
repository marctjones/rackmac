#lang racket/base
;; CSV texts as sheets, the encodings of files, and what a sheet answers. The samples are made up.
(require rackunit "../main.rkt")

(define (texts s) (for/list ([r (in-range (sheet-rows s))]) (for/list ([c (in-range (sheet-columns s))]) (cell-text s r c))))

(test-case "fields, quotes and line breaks"
  (check-equal? (texts (csv->sheet "Name,Note\r\nTea,\"green, loose\"\nCup,\"say \"\"hi\"\"\"\n"))
                '(("Name" "Note") ("Tea" "green, loose") ("Cup" "say \"hi\"")))
  (check-equal? (cell-text (csv->sheet "\"two\nlines\",b") 0 0) "two\nlines")
  (check-equal? (texts (csv->sheet "a,b,c\n1")) '(("a" "b" "c") ("1" "" "")))
  (check-equal? (sheet-rows (csv->sheet "")) 0)
  (check-equal? (cell-text (csv->sheet "a,\"never closed\nb,c") 0 1) "never closed\nb,c"))

(test-case "the separator is guessed"
  (check-equal? (separator-of "a;b;c\n1,5;2,5;3\n") #\;)
  (check-equal? (separator-of "a\tb\n1\t2\n") #\tab)
  (check-equal? (separator-of "a,b\n1,2\n") #\,)
  ;; both divide every row in two
  (check-equal? (separator-of "Smith, Ann\t3\nJones, Bo\t4\n") #\tab)
  (check-equal? (separator-of "Tea;3,50\nBun;2,00\n") #\;))

(test-case "numbers are shown as written, and stand to the right"
  (define s (csv->sheet "code,price\n007,3.50\n"))
  (check-equal? (cell-text s 1 0) "007")
  (check-equal? (cell-text s 1 1) "3.50")
  (check-equal? (cell-align s (cell-at s 1 1)) 'end)
  (check-equal? (cell-align s (cell-at s 0 1)) 'start)
  (check-true (number-like? "-1,200.00"))
  (check-true (number-like? "$12"))
  (check-false (number-like? "12 Main Street")))

(test-case "a file goes back in the encoding it had"
  (for ([bytes (in-list (list #"caf\303\251,1\n" #"\357\273\277caf\303\251,1\n" #"caf\351,1\n" #"\377\376c\0a\0f\0\351\0" #"\376\377\0c\0a\0f\0\351"))])
    (define text (bytes->text bytes))
    (check-regexp-match #rx"^caf\u00E9" text)
    (check-equal? (text->bytes text bytes) bytes)))

(test-case "copy"
  (check-equal? (range-text (csv->sheet "a,b,c\nd,e,f\ng,h,i\n") 0 1 1 2) "b\tc\ne\tf"))

(test-case "find"
  (define s (csv->sheet "Tea,Cup\nCoffee,tea pot\n"))
  (check-equal? (search s "tea" #:from '(0 . -1)) '(0 . 0))
  (check-equal? (search s "tea" #:from '(0 . 0)) '(1 . 1))
  (check-false (search s "tea" #:from '(1 . 1)))
  (check-equal? (search s "tea" #:from '(0 . -1) #:case? #t) '(1 . 1))
  (check-equal? (search s "tea" #:from '(1 . 1) #:back? #t) '(0 . 0)))

(test-case "a sheet as a new file has what shows, in quotes where it needs them"
  (check-equal? (sheet->csv (csv->sheet "a;\"b, c\"\n\"say \"\"x\"\"\";007\n")) "a,\"b, c\"\r\n\"say \"\"x\"\"\",007\r\n"))
