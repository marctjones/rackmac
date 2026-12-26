#lang racket/base
;; Saved messages, written here as the standards say and as programs do. None is a real one.
(require net/base64 racket/list racket/string rackunit "../decode.rkt" "../main.rkt")

(define (lines . all) (string->bytes/utf-8 (string-append (string-join all "\r\n") "\r\n")))
(define top '("From: Ann <ann@example.com>" "To: Bo <bo@example.com>" "Subject: Hello" "Date: Thu, 24 Dec 2026 21:43:31 +0100" "MIME-Version: 1.0"))
(define (message . more) (apply lines (append top more)))
(define (b64 bs) (string-trim (bytes->string/latin-1 (base64-encode bs #"\r\n"))))
(define (content bs a) (decode-bytes bs (attachment-from a) (attachment-to a) (attachment-how a)))
(define (names m) (map attachment-name (mail-attachments m)))

(test-case "a plain message"
  (define m (read-mail (message "Content-Type: text/plain; charset=utf-8" "" "Good morning," "caf\u00E9")))
  (check-equal? (mail-header m "from") "Ann <ann@example.com>")
  (check-equal? (mail-header m "subject") "Hello")
  (check-equal? (mail-bodies m) '((plain . "Good morning,\r\ncaf\u00E9\r\n")))
  (check-equal? (list (mail-attachments m) (mail-missing m)) '(() ())))

(test-case "a message without any MIME, with bare line feeds, a line of a mail box before it and long headers"
  (define m (read-mail #"From ann@example.com Thu Dec 24\nFrom: Ann <ann@example.com>\nSubject: A long\n\tsubject\n  goes on\n\nWords\n"))
  (check-equal? (mail-header m "subject") "A long subject goes on")
  (check-equal? (mail-bodies m) '((plain . "Words\n"))))

(test-case "what is no message says so"
  (check-pred string? (read-mail #""))
  (check-pred string? (read-mail #"Just some words\nand more"))
  (check-pred string? (read-mail (bytes 0 1 2 255 10 10)))
  (check-pred string? (read-mail #"Name: Tea\nPrice: 3\n\n")))

(test-case "words in headers"
  (check-equal? (decode-words "=?utf-8?B?Q2Fmw6k=?= at =?ISO-8859-1?Q?caf=E9_two?=") "Caf\u00E9 at caf\u00E9 two")
  (check-equal? (decode-words "=?utf-8?B?Q2Fmww==?= =?utf-8?B?qQ==?=") "Caf\u00E9" "a letter cut in two")
  (check-equal? (decode-words "=?gb2312?B?xOO6ww==?=") "\u4F60\u597D")
  (check-equal? (decode-words "=?no-such-set?Q?abc?= =?utf-8?X?a?=") "abc =?utf-8?X?a?=")
  (define m (read-mail (lines "From: =?utf-8?Q?bank=40good.com=0D=0ABcc:_x?= <evil@example.com>" "" "x")))
  (check-equal? (mail-header m "from") "bank@good.com Bcc: x <evil@example.com>" "one line, with the real address")
  (define turned (read-mail (lines "Subject: abc\u202Efdp.exe" "" "x")))
  (check-equal? (mail-header turned "subject") "abcfdp.exe" "nothing turns the direction"))

(test-case "parameters: quoted, in pieces, and with a character set"
  (define (given s) (let-values ([(_ h) (parse-parameters s)]) h))
  (check-equal? (given "a/b; name=\"x; \\\"y\\\".pdf\"; Size=3") (hash "name" "x; \"y\".pdf" "size" "3"))
  (check-equal? (hash-ref (given "attachment; filename*=UTF-8''caf%C3%A9%20one.pdf; filename=\"cafe.pdf\"") "filename") "caf\u00E9 one.pdf")
  (check-equal? (hash-ref (given "a/b; name*0*=utf-8''%C3%A9; name*1=\"bc\"; name*2*=%20d") "name") "\u00E9bc d")
  (check-equal? (hash-ref (given "a/b; name=\"=?utf-8?B?w6kucGRm?=\"") "name") "\u00E9.pdf"))

(test-case "base64 and quoted-printable"
  (define (decoded s how) (decode-bytes s 0 (bytes-length s) how))
  (define all (apply bytes (range 256)))
  (check-equal? (decoded (base64-encode all #"\r\n") 'base64) all)
  (for ([n (in-range 8)]) (check-equal? (decoded (base64-encode (subbytes all 0 n) #"") 'base64) (subbytes all 0 n)))
  (check-equal? (decoded #"QQ==QUI=" 'base64) #"AAB")
  (check-equal? (decoded #"!!!" 'base64) #"")
  (check-equal? (decoded #"a=3Db =\r\nc=zz=\n=C3=A9=" 'quoted-printable) #"a=b c=zz\303\251"))

(test-case "the text as HTML is taken before the plain one, and what goes with it is attached"
  (define picture (b64 #"\211PNG"))
  (define bs
    (message "Content-Type: multipart/mixed; boundary=\"=_a\"" "" "Not for you to see" "--=_a" "Content-Type: multipart/alternative; boundary=\"=_ab\"" ""
             "--=_ab" "Content-Type: text/plain" "" "plain" "--=_ab" "Content-Type: multipart/related; boundary=r" ""
             "--r" "Content-Type: text/html; charset=utf-8" "Content-Transfer-Encoding: quoted-printable" "" "<p>caf=C3=A9</p>"
             "--r" "Content-Type: image/png; name=logo.png" "Content-ID: <1>" "Content-Transfer-Encoding: base64" "" picture "--r--" "--=_ab--"
             "--=_a" "Content-Type: application/pdf" "Content-Disposition: attachment; filename=\"Report.pdf\"" "Content-Transfer-Encoding: base64" "" (b64 #"%PDF-1") "--=_a--" "after"))
  (define m (read-mail bs))
  (check-equal? (mail-bodies m) '((html . "<p>caf\u00E9</p>")))
  (check-equal? (names m) '("logo.png" "Report.pdf"))
  (check-equal? (map attachment-inline? (mail-attachments m)) '(#t #f))
  (check-equal? (map (lambda (a) (content bs a)) (mail-attachments m)) '(#"\211PNG" #"%PDF-1")))

(test-case "a text that is attached is no part of the message, and a message in a message is attached"
  (define bs
    (message "Content-Type: multipart/mixed; boundary=b" "" "--b" "" "Read this" "--b" "Content-Type: text/plain; name=notes.txt" "" "my notes"
             "--b" "Content-Type: message/rfc822" "" "From: c@example.com" "Subject: Inside" "" "deep" "--b" "Content-Type: application/x" "" "z"))
  (define m (read-mail bs))
  (check-equal? (mail-bodies m) '((plain . "Read this")))
  (check-equal? (names m) '("notes.txt" "Inside.eml" #f))
  (check-equal? (mail-bodies (read-mail (content bs (second (mail-attachments m))))) '((plain . "deep")))
  (check-equal? (content bs (third (mail-attachments m))) #"z\r\n" "without its end it goes on to the end"))

(test-case "a signed message is read, and an encrypted one says so"
  (define signed (read-mail (message "Content-Type: multipart/signed; boundary=b" "" "--b" "" "words" "--b" "Content-Type: application/pgp-signature; name=signature.asc" "" "x" "--b--")))
  (check-equal? (list (mail-bodies signed) (names signed)) '(((plain . "words")) ("signature.asc")))
  (define hidden (read-mail (message "Content-Type: multipart/encrypted; boundary=b" "" "--b" "Content-Type: application/pgp-encrypted" "" "Version: 1" "--b" "Content-Type: application/octet-stream" "" "x" "--b--")))
  (check-regexp-match #rx"encrypted" (first (mail-missing hidden)))
  (check-regexp-match #rx"encrypted" (first (mail-missing (read-mail (message "Content-Type: application/pkcs7-mime; name=smime.p7m" "Content-Transfer-Encoding: base64" "" "AAAA"))))))

(test-case "character sets"
  (define (body charset . bs) (cdr (first (mail-bodies (read-mail (bytes-append (message (format "Content-Type: text/plain; charset=~a" charset) "") (apply bytes bs)))))))
  (check-equal? (body "windows-1252" #x80 #xE9) "\u20AC\u00E9")
  (check-equal? (body "iso-8859-1" #x93 #x94) "\u201C\u201D")
  (check-equal? (body "utf-8" #xE9 #x61) "\u00E9a" "what is not what it says")
  (check-equal? (body "iso-8859-2" #xB9) "\u0161")
  (check-equal? (body "shift_jis" #x82 #xA0) "\u3042")
  (check-equal? (body "../../etc" #x61) "a")
  (define m (read-mail (bytes-append (message "Content-Type: text/html" "") #"<meta http-equiv=x content=\"text/html; charset=koi8-r\">\301")))
  (check-regexp-match #rx"\u0430$" (cdr (first (mail-bodies m)))))

(test-case "lines broken for the way are put together"
  (define m (read-mail (message "Content-Type: text/plain; format=flowed" "" "one " "two" "> said " "> more" "-- " "Ann")))
  (check-equal? (cdr (first (mail-bodies m))) "one two\n> said more\n-- \nAnn\n\n"))

(test-case "dates"
  (check-equal? (parse-mail-date "Thu, 24 Dec 2026 21:43:31 +0100") 1798145011)
  (check-equal? (parse-mail-date "1 Jan 1970 00:00 GMT") 0)
  (check-equal? (parse-mail-date "Mon, 29 Feb 2016 12:00:00 -0800 (PST)") 1456776000)
  (for ([s '("" "yesterday" "99 Dec 2026 21:43" "24 Foo 2026 21:43")]) (check-false (parse-mail-date s) s)))

;; ---- messages made to do harm -------------------------------------------------------------------------

(test-case "parts inside parts without end, and very many parts, stop with a sentence"
  (define deep
    (apply lines (append top '("Content-Type: multipart/mixed; boundary=b0" "")
                         (append* (for/list ([i (in-range 200)]) (list (format "--b~a" i) (format "Content-Type: multipart/mixed; boundary=b~a" (add1 i)) ""))))))
  (check-regexp-match #rx"too deep" (first (mail-missing (read-mail deep))))
  (define same (apply lines (append top '("Content-Type: multipart/mixed; boundary=b" "") (append* (for/list ([_ (in-range 200)]) '("--b" "Content-Type: multipart/mixed; boundary=b" ""))))))
  (check-true (mail? (read-mail same)))
  (define many (read-mail (apply lines (append top '("Content-Type: multipart/mixed; boundary=b" "") (append* (for/list ([_ (in-range 5000)]) '("--b" "Content-Type: a/b" "" "x")))))))
  (check-regexp-match #rx"very many" (first (mail-missing many)))
  (check-true (<= (length (mail-attachments many)) 1000)))

(test-case "a very long text is cut and says so"
  (define m (read-mail (bytes-append (message "Content-Type: text/plain" "") (make-bytes 5000000 97))))
  (check-equal? (string-length (cdr (first (mail-bodies m)))) 4000000)
  (check-regexp-match #rx"very long" (first (mail-missing m)))
  ;; cut in the middle of a letter, before it is decoded, and shared between the parts
  (define long (read-mail (bytes-append (message "Content-Type: text/plain; charset=utf-8" "") #"a" (string->bytes/utf-8 (make-string 6000000 #\u00E9)))))
  (check-true (regexp-match? #px"^a\u00E9+$" (cdr (first (mail-bodies long)))))
  (define two (read-mail (apply bytes-append (message "Content-Type: multipart/mixed; boundary=b" "") (for/list ([_ 4]) (bytes-append #"--b\r\n\r\n" (make-bytes 6000000 97) #"\r\n")))))
  (check-true (<= (for/sum ([b (in-list (mail-bodies two))]) (string-length (cdr b))) 4000000)))

(test-case "nonsense is read as well as it can be"
  (for ([head '("Content-Type: multipart/mixed" "Content-Type: multipart/mixed; boundary=\"\"" "Content-Type: ;;;===" "Content-Type: multipart/alternative; boundary=b" "Content-Transfer-Encoding: base64"
                "Content-Type: multipart/related; boundary=b")])
    (check-true (mail? (read-mail (message head "" "words"))) head)
    (check-true (mail? (read-mail (message head))) head))
  (random-seed 1)
  (define whole (message "Content-Type: multipart/mixed; boundary=b" "" "--b" "Content-Type: text/html" "" "<p>x" "--b" "Content-Disposition: attachment; filename*0*=utf-8''%C3" "" "y" "--b--"))
  (for ([_ (in-range 500)])
    (define bs (bytes-copy whole))
    (for ([_ (in-range 5)]) (bytes-set! bs (random (bytes-length bs)) (random 256)))
    (define m (read-mail bs))
    (check-true (or (string? m) (mail? m)))
    (when (mail? m) (for ([a (in-list (mail-attachments m))]) (check-true (bytes? (content bs a)))))))
