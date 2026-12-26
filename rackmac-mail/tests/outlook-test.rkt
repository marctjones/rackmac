#lang racket/base
;; Outlook's messages, made up here.
(require racket/list racket/string rackunit "../../rackmac-compound/main.rkt" "../main.rkt" "../rich-text.rkt" "build.rkt")

(define (le4 n) (integer->integer-bytes n 4 #f #f))
(define (unpacked s) (let ([bs (if (string? s) (string->bytes/latin-1 s) s)]) (bytes-append (le4 (+ 12 (bytes-length bs))) (le4 (bytes-length bs)) #"MELA" (le4 0) bs)))
(define usual (list '(#x001A "IPM.Note") '(#x0037 "The caf\u00E9 \U1F600") '(#x0C1A "Ann") '(#x0C1E "SMTP") '(#x0C1F "ann@example.com") '(#x0042 "Ann") '(#x0064 "SMTP") '(#x0065 "ann@example.com")
                    '(#x0039 (time . 1798145011))))
(define (names m) (map attachment-name (mail-attachments m)))

(test-case "who, when, the words, and what is attached"
  (define picture (make-bytes 9000 7))
  (define bs
    (message-file (append usual '((#x1000 "Plain words") (#x3FDE (number . 65001)) (#x1013 #"<p>caf\303\251</p>")))
                  (person-of 0 1 "Bo" "bo@example.com") (person-of 1 2 "cy@example.com" "cy@example.com") (person-of 2 1 "Di" "/O=ORG/CN=DI" #:type "EX")
                  (attached-file 0 "Report.pdf" #"%PDF-1" '(#x370E "application/pdf")) (attached-file 1 "logo.png" picture '(#x3712 "<1>"))
                  (attached-message 2 '((#x0037 "Inside") (#x1000 "deep words")) (attached-file 0 "deep.bin" picture))))
  (define m (read-mail bs))
  (check-equal? (map (lambda (n) (mail-header m n)) '("subject" "from" "to" "cc" "date" "bcc"))
                '("The caf\u00E9 \U1F600" "Ann <ann@example.com>" "Bo <bo@example.com>, Di" "cy@example.com" "24 Dec 2026 20:43:31 +0000" #f))
  (check-equal? (parse-mail-date (mail-header m "date")) 1798145011)
  (check-equal? (mail-bodies m) '((html . "<p>caf\u00E9</p>")))
  (check-equal? (names m) '("Report.pdf" "logo.png" "Inside.msg"))
  (check-equal? (map attachment-inline? (mail-attachments m)) '(#f #t #f))
  (check-equal? (map (lambda (a) (attachment-bytes bs a)) (take (mail-attachments m) 2)) (list #"%PDF-1" picture))
  ;; one inside is a file of its own, with what it has
  (define inside (attachment-bytes bs (third (mail-attachments m))))
  (define its (read-mail inside))
  (check-equal? (mail-header its "subject") "Inside")
  (check-equal? (mail-bodies its) '((plain . "deep words")))
  (check-equal? (attachment-bytes inside (first (mail-attachments its))) picture))

(test-case "text in an old character set, and headers as they came"
  (define m
    (read-mail (message-file (list '(#x3FFD (number . 1251)) '(#x0037 (ansi . #"\317\360\350\342\345\362")) '(#x0C1A "Sender") '(#x0C1E "EX") '(#x0C1F "/O=ORG/CN=X") '(#x1000 (ansi . #"\344\340"))
                                   '(#x007D "Received: by x\r\nFrom: =?utf-8?Q?S=C3=A9?= <s@example.com>\r\nReply-To: other@example.net\r\nDate: Thu, 24 Dec 2026 21:43:31 +0100\r\n")))))
  (check-equal? (mail-header m "subject") "\u041F\u0440\u0438\u0432\u0435\u0442")
  (check-equal? (mail-header m "from") "S\u00E9 <s@example.com>")
  (check-equal? (mail-header m "reply-to") "other@example.net")
  (check-equal? (parse-mail-date (mail-header m "date")) 1798145011)
  (check-equal? (mail-bodies m) '((plain . "\u0434\u0430"))))

(test-case "packed RTF: the example of [MS-OXRTFCP]"
  (define packed
    (bytes #x2d 0 0 0 #x2b 0 0 0 #x4c #x5a #x46 #x75 #xf1 #xc5 #xc7 #xa7 #x03 0 #x0a 0 #x72 #x63 #x70 #x67 #x31 #x32 #x35 #x42 #x32 #x0a #xf3 #x20 #x68 #x65 #x6c #x09 0 #x20 #x62 #x77 #x05 #xb0 #x6c
           #x64 #x7d #x0a #x80 #x0f #xa0))
  (check-equal? (unpack-rich-text packed) #"{\\rtf1\\ansi\\ansicpg1252\\pard hello world}\r\n")
  (check-false (unpack-rich-text #"short"))
  (check-false (unpack-rich-text (bytes-append (le4 100) (le4 4000000000) #"LZFu" (le4 0) #"abc")))
  (check-true (bytes? (unpack-rich-text (subbytes packed 0 30)))))

(test-case "HTML that was wrapped in RTF is taken out, and what is RTF alone gives its words"
  (define rtf
    (string-append "{\\rtf1\\ansi\\ansicpg1251\\fromhtml1 \\deff0{\\fonttbl{\\f0\\fswiss Arial;}{\\f1\\fcharset161 Greek;}}{\\colortbl;\\red0;}\r\n{\\*\\generator Someone;}"
                   "{\\*\\htmltag18 <html>}{\\*\\htmltag64 <p class=\"a\">}\\htmlrtf {\\b\\htmlrtf0 caf\\u233?\\'e4 {\\f1 \\'e1}\\htmlrtf }\\htmlrtf0 "
                   "{\\*\\htmltag84 &lt;}\\htmlrtf <\\htmlrtf0  1\\~2 \\{x\\}{\\*\\mhtmltag84 nothing}{\\*\\htmltag72 </p>}\\par\\u-10179?\\u-8704?{\\*\\htmltag27 </html>}}"))
  (check-equal? (rich-text->body (string->bytes/latin-1 rtf)) (cons 'html "<html><p class=\"a\">caf\u00E9\u0434 \u03B1&lt; 1\u00A02 {x}</p>\n\U1F600</html>"))
  (check-equal? (rich-text->body #"{\\rtf1\\ansi{\\fonttbl{\\f0 Arial;}}{\\pict\\bin3 a}b}One & \\b two\\b0\\par three}") '(plain . "One & two\nthree"))
  (define (body . properties) (mail-bodies (read-mail (message-file (append usual properties)))))
  (check-equal? (body (list #x1009 (unpacked "{\\rtf1\\ansi\\fromhtml1 {\\*\\htmltag64 <b>}x{\\*\\htmltag64 </b>}}")) '(#x1000 "x")) '((html . "<b>x</b>")))
  (check-equal? (body (list #x1009 (unpacked "{\\rtf1 rich}")) '(#x1000 "plain")) '((plain . "plain")))
  (check-equal? (body (list #x1009 (unpacked "{\\rtf1 rich}"))) '((plain . "rich")))
  (check-equal? (body) '()))

(test-case "what cannot be read says so"
  (check-regexp-match #rx"not a saved message" (read-mail (write-compound (list (cons "WordDocument" #"x")))))
  (define (first-missing kind) (first (mail-missing (read-mail (message-file (list (list #x001A kind)))))))
  (check-regexp-match #rx"encrypted" (first-missing "IPM.Note.SMIME"))
  (check-regexp-match #rx"signed" (first-missing "IPM.Note.SMIME.MultipartSigned"))
  (check-regexp-match #rx"not shown" (first (mail-missing (read-mail (message-file usual (cons "__attach_version1.0_#00000000" (list (cons "__properties_version1.0" (make-bytes 8))))))))))

(test-case "damaged messages give a message or a sentence, and always end"
  (random-seed 3)
  (define whole
    (message-file (append usual (list (list #x1009 (unpacked "{\\rtf1\\ansi\\fromhtml1 {\\*\\htmltag64 <b>}x\\u233?}")))) (person-of 0 1 "Bo" "bo@example.com") (attached-file 0 "a" #"a")
                  (attached-message 1 '((#x0037 "Inside")))))
  (for ([_ (in-range 1500)])
    (define bs (bytes-copy whole))
    (for ([_ (in-range (add1 (random 8)))]) (bytes-set! bs (random (bytes-length bs)) (random 256)))
    (define m (with-handlers ([exn:fail:user? exn-message]) (read-mail bs)))
    (when (mail? m) (for ([a (in-list (mail-attachments m))]) (with-handlers ([exn:fail:user? void]) (check-true (bytes? (attachment-bytes bs a))))))))
