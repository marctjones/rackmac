#lang racket/base
;; RTF files made to do harm: they open as what they say, or are refused with words for the person, and take no more room or time than their size asks for.
(require racket/list racket/string rackunit "../../rackmac-docx/main.rkt" "../main.rkt" "editing.rkt")
(define (opens what bytes #:in [seconds 5])
  (define done (make-channel))
  (define t (parameterize ([current-custodian (make-custodian)])
              (thread (lambda () (channel-put done (with-handlers ([exn:fail:user? exn-message] [exn:fail? (lambda (e) e)]) (rtf->word bytes)))))))
  (define result (sync/timeout seconds done))
  (unless result (kill-thread t))
  (check-true (or (bytes? result) (string? result)) (format "~a: ~a" what (if (exn? result) (exn-message result) result)))
  (if (or (bytes? result) (string? result)) result #""))
(define (rtf . inside) (string->bytes/latin-1 (string-append "{\\rtf1\\ansi " (string-append* inside) "}")))
(define (times n s) (string-append* (make-list n s)))
(define (shown bytes) (word-text-string (docx->text (open-docx bytes))))

(test-case "groups nested without end, closed or not, and closed too often"
  (opens "nested" (rtf (times 200000 "{") "x" (times 200000 "}")))
  (opens "not closed" (rtf (times 200000 "{\\b ")))
  (opens "closed too often" (rtf (times 200000 "}") "x"))
  (opens "nested tables" (rtf (times 3000 "\\trowd\\cellx100\\pard\\intbl\\itap9 a\\nestcell{\\*\\nesttableprops\\trowd\\cellx100\\nestrow}")))
  (opens "nested fields" (rtf (times 5000 "{\\field{\\*\\fldinst HYPERLINK \"a\"}{\\fldrslt ") "x" (times 5000 "}}")))
  (opens "notes in notes" (rtf (times 5000 "a{\\footnote ") (times 5000 "}")))
  (opens "deep levels" (rtf "\\pard\\intbl\\itap2000000000 a\\nestcell\\cell\\row"))
  (void))

(test-case "lengths and numbers that are not true"
  (check-true (string-contains? (shown (opens "bin past the end" (rtf "a{\\pict\\bin2000000000 abc}b"))) "a"))
  (opens "negative bin" (rtf "a{\\pict\\bin-5 abc}b"))
  (opens "numbers" (rtf (string-append* (for/list ([w '(fs li ri fi sb sa sl tx cellx trleft paperw margl uc u f cf ls ilvl s itap)] #:when #t [n '("99999999999999999999" "-99999999999999" "2147483647" "")]) (format "\\~a~a x" w n)))))
  (opens "a long word" (rtf "\\" (make-string 1000000 #\a) " x"))
  (opens "half a letter" (rtf "\\u-10179?\\'4 \\'zz \\u99999999?"))
  (void))

(test-case "very many of a thing"
  (opens "cells" (rtf "\\trowd" (string-append* (for/list ([i (in-range 1 20000)]) (format "\\cellx~a" i))) "\\pard\\intbl" (times 20000 " a\\cell") "\\row"))
  (opens "words of a row, for each of many rows" (rtf "\\trowd" (times 5000 "\\clvertalt") "\\cellx1000" (times 5000 "\\pard\\intbl a\\cell\\row")) #:in 10)
  (opens "words of a paragraph, for each of many" (rtf (times 3000 "\\tx100\\tx200") (times 5000 "a\\par ")) #:in 10)
  (opens "lists that name each other" (rtf "{\\*\\listtable{\\list\\listid1}}{\\*\\listoverridetable" (times 2000 "{\\listoverride\\listid1\\ls1}") "}\\ls1 a\\par"))
  (opens "styles that are based on each other" (rtf "{\\stylesheet{\\s1\\sbasedon2 a;}{\\s2\\sbasedon1 b;}}\\s1 a\\par"))
  (void))

(test-case "nothing is run, opened or fetched, and what could be stays only in the file"
  (define b (rtf "a{\\field{\\*\\fldinst DDEAUTO cmd \"/c calc\"}{\\fldrslt shown}}{\\field{\\*\\fldinst INCLUDEPICTURE \"http://127.0.0.1:9/x.png\"}{\\fldrslt }}"
                 "{\\object\\objautlink\\objupdate{\\*\\objclass Equation.3}{\\*\\objdata 0105000002000000}{\\result now}}{\\*\\template http://127.0.0.1:9/t.dotm}{\\field{\\*\\fldinst HYPERLINK \"javascript:alert(1)\"}{\\fldrslt go}}\\par"))
  (define word (opens "fields" b))
  (define alone (regexp-match* #rx"Target=\"[^\"]*\"[^>]*TargetMode=\"External\"" (format "~a" word)))
  (check-true (<= (length alone) 1) "only the link that a person can see")
  (check-true (string-contains? (shown word) "shown"))
  ;; a letter typed beside them changes nothing of them
  (define typed-in (edited b (typed 0 0 "x")))
  (check-true (string-contains? (bytes->string/latin-1 typed-in) "{\\*\\objdata 0105000002000000}"))
  (check-true (string-contains? (bytes->string/latin-1 typed-in) "DDEAUTO cmd \"/c calc\"")))

(test-case "what is no RTF"
  (for ([b (list #"" #"{" #"{\\rtf" #"hello" #"{\\rtf1" #"\0\0\0\0" #"{\\rtf1}")]) (opens b b))
  (check-true (string? (opens "words" #"hello")) "refused in words"))
