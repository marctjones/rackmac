#lang racket/base
;; A saved message (.eml: RFC 5322 and MIME, RFC 2045 to 2049; Outlook's .msg is read in outlook.rkt): who, when, what about, the text, and what is attached. Read only.
;;
;; Every message is somebody else's, so it may be made to do harm. Nothing here opens, fetches or writes anything. The file is gone through from its
;; beginning to its end once for each level of parts inside parts, of which there are few, and an attachment is a place in the file until it is asked for.
(require racket/contract/base racket/list racket/string "../rackmac-compound/main.rkt" "decode.rkt" "message.rkt" "outlook.rkt")
(define place/c exact-nonnegative-integer?)
(define how/c (or/c 'base64 'quoted-printable 'none 'stream 'message))
(provide
 (contract-out
  ;; bodies: what is to be read, in order, each (cons 'plain string) or (cons 'html string). missing: sentences for the person about what is not here.
  [struct mail ([headers (listof (cons/c string? string?))] [bodies (listof (cons/c (or/c 'plain 'html) string?))] [attachments (listof attachment?)]
                [missing (listof string?)])]
  ;; name: as the message says it, which may be anything, or #f. type: such as "image/png". size: about how many bytes. inline?: a picture in the text.
  [struct attachment ([name (or/c #f string?)] [type string?] [size place/c] [inline? boolean?] [from place/c] [to place/c] [how how/c])]
  [attachment-bytes (-> bytes? attachment? bytes?)]     ; its content, from the bytes of the message. Raises exn:fail:user for a damaged one
  [read-mail (-> bytes? (or/c mail? string?))]                                ; a string says for the person why it cannot be read
  [mail-header (-> mail? string? (or/c #f string?))]                          ; by its name in small letters; decoded, in one line
  [mail-headers-named (-> mail? string? (listof string?))]
  ;; From when it was sent, as its header has it, to seconds as current-seconds gives them; #f for what is no date.
  [parse-mail-date (-> string? (or/c #f exact-integer?))]))

(define most-headers 1000000)      ; bytes, of one part
(define most-parts 1000)
(define deepest 20)

(define (mail-headers-named m name) (for/list ([h (in-list (mail-headers m))] #:when (string=? (car h) name)) (cdr h)))
(define (mail-header m name) (let ([all (mail-headers-named m name)]) (and (pair? all) (car all))))

;; ---- lines and headers ------------------------------------------------------------------------------

;; Where the line that begins at i ends: the place after its \n, or `to`.
(define (next-line bs i to) (cond [(>= i to) to] [(= (bytes-ref bs i) 10) (add1 i)] [else (next-line bs (add1 i) to)]))
(define (line-end bs from next)      ; without its break
  (let* ([e (if (and (> next from) (= (bytes-ref bs (sub1 next)) 10)) (sub1 next) next)]) (if (and (> e from) (= (bytes-ref bs (sub1 e)) 13)) (sub1 e) e)))

(define field #px#"^([!-9;-~]{1,200})[ \t]*:")
;; The headers from here, as (cons name bytes) with a header's lines in one, and where what follows them begins.
(define (headers-in bs from to)
  (define stop (min to (+ from most-headers)))
  (let loop ([i from] [found '()])
    (define next (next-line bs i stop))
    (define end (line-end bs i next))
    (define m (and (< i end) (regexp-match-positions field bs i end)))
    (cond
      [(>= i stop) (values (finish found) i)]
      [(= i end) (values (finish found) next)]
      [(and (pair? found) (memv (bytes-ref bs i) '(32 9))) (loop next (cons (cons (caar found) (cons (subbytes bs i end) (cdar found))) (cdr found)))]
      [m (loop next (cons (list (string-downcase (bytes->string/latin-1 (subbytes bs i (cdr (cadr m))))) (subbytes bs (cdr (car m)) end)) found))]
      ;; the line that mail boxes put before a message
      [(and (= i from) (regexp-match? #rx#"^>?From " bs i end)) (loop next found)]
      ;; the headers are over, though no empty line says so
      [else (values (finish found) i)])))
(define (finish found) (for/list ([f (in-list (reverse found))]) (cons (car f) (apply bytes-append (reverse (cdr f))))))

(define (raw headers name) (let ([h (assoc name headers)]) (and h (bytes->text (cdr h) #f))))
;; ---- parts ------------------------------------------------------------------------------------------

(define (read-mail bs) (if (compound-file? bs) (read-outlook bs) (read-internet-mail bs)))
(define (attachment-bytes bs a)
  (define-values (from to how) (values (attachment-from a) (attachment-to a) (attachment-how a)))
  (if (memq how '(stream message)) (outlook-attachment bs from how) (decode-bytes bs from to how)))

(define (read-internet-mail bs)
  (define n (bytes-length bs))
  (define start (if (regexp-match? #rx#"^\357\273\277" bs) 3 0))
  (define-values (headers _body) (headers-in bs start n))
  (cond
    [(not (for/or ([name (in-list '("from" "date" "subject" "to" "received" "message-id" "mime-version"))]) (assoc name headers)))
     "This is not a saved message, whatever its name says."]
    [else
     (define-values (items missing) (walk bs start n))
     (define-values (bodies attachments) (partition pair? items))
     (make-mail (for/list ([h (in-list headers)]) (cons (car h) (clean (decode-words (bytes->text (cdr h) #f))))) bodies attachments missing)]))

;; What the part from here to there has: bodies and attachments in order; and what is missing.
(define (walk bs from to)
  (define count 0)
  (define room most-text-bytes)
  (define missing '())
  (define (miss! words) (unless (member words missing) (set! missing (cons words missing))))

  ;; usual: the type of a part that says none. reads?: whether text in it is to be read, or is a file that goes with the message.
  (define (part from to depth usual reads?)
    (set! count (add1 count))
    (define-values (headers body) (headers-in bs from to))
    (define-values (said parameters) (parse-parameters (or (raw headers "content-type") usual)))
    (define type (if (regexp-match? #px"^[^\\s/]+/[^\\s/]+$" said) said "text/plain"))
    (define-values (disposition its-parameters) (parse-parameters (or (raw headers "content-disposition") "")))
    (define how
      (case (string-downcase (string-trim (or (raw headers "content-transfer-encoding") ""))) [("base64") 'base64] [("quoted-printable") 'quoted-printable] [else 'none]))
    (define name (let ([s (or (hash-ref its-parameters "filename" #f) (hash-ref parameters "name" #f))]) (and s (not (string=? (clean s) "")) (clean s))))
    (define (attached #:name [name name])
      (list (attachment name type (size-of body to how) (and (not (string=? disposition "attachment")) (raw headers "content-id") #t) body to how)))
    ;; Decoded no further than there is room for, of all the text in the message.
    (define (content)
      (define end (min to (+ body (case how [(base64) (quotient (* room 3) 2)] [(quoted-printable) (* 3 room)] [else room]))))
      (define its (decode-bytes bs body end how))
      (define kept (if (> (bytes-length its) room) (subbytes its 0 room) its))
      (define cut? (or (< end to) (not (eq? kept its))))
      (set! room (- room (bytes-length kept)))
      (when cut? (miss! too-long))
      (if cut? (whole-letters kept) kept))
    (define (text) (bytes->text (content) (hash-ref parameters "charset" #f)))
    (define boundary (hash-ref parameters "boundary" #f))
    (cond
      [(> count most-parts) (miss! "The message has very many parts. The last ones are not shown.") '()]
      [(regexp-match? #rx"^multipart/" type)
       (cond
         [(> depth deepest) (miss! "Parts of the message lie too deep inside each other and are not shown.") '()]
         [(or (not boundary) (string=? boundary "")) (list (cons 'plain (text)))]
         [else
          (when (string=? type "multipart/encrypted") (miss! "This message is encrypted. Rackmac cannot read it."))
          (define places (parts-between bs body to (string->bytes/utf-8 boundary) (- most-parts count)))
          (define inside-usual (if (string=? type "multipart/digest") "message/rfc822" "text/plain"))
          (define (inside place reads?) (part (car place) (cdr place) (add1 depth) inside-usual reads?))
          (cond
            [(null? places) '()]
            ;; the same message in several ways: as HTML if it is there, and else the last that can be read
            [(string=? type "multipart/alternative")
             (define ways (for/list ([p (in-list places)]) (inside p reads?)))
             (define (reads kinds) (findf (lambda (way) (for/or ([i (in-list way)]) (and (pair? i) (memq (car i) kinds)))) (reverse ways)))
             (define chosen (or (reads '(html)) (reads '(plain)) '()))
             (append (filter pair? chosen) (append* (for/list ([way (in-list ways)]) (filter attachment? way))))]
            ;; a page and what is shown in it
            [(string=? type "multipart/related") (append (inside (car places) reads?) (append* (for/list ([p (in-list (cdr places))]) (inside p #f))))]
            [else (append* (for/list ([p (in-list places)]) (inside p reads?)))])])]
      [(and reads? (not name) (not (string=? disposition "attachment")) (member type '("text/plain" "text/html" "message/delivery-status" "text/rfc822-headers")))
       (list (if (string=? type "text/html")
                 (cons 'html (html-text (content) (hash-ref parameters "charset" #f)))
                 (cons 'plain (if (string-ci=? (hash-ref parameters "format" "") "flowed") (unflow (text) (string-ci=? (hash-ref parameters "delsp" "") "yes")) (text)))))]
      [(string=? type "message/rfc822")
       (define-values (its _body) (headers-in bs body to))
       (define subject (let ([s (raw its "subject")]) (if s (clean (decode-words s)) "")))
       (attached #:name (or name (string-append (if (string=? subject "") "Message" subject) ".eml")))]
      [else
       (when (and (member type '("application/pkcs7-mime" "application/x-pkcs7-mime")) (= depth 0))
         (miss! "This message is encrypted, or signed in a way that Rackmac cannot read."))
       (attached)]))
  (define items (part from to 0 "text/plain" #t))
  (values items (reverse missing)))

;; About how many bytes: for a list, so nothing is decoded for it.
(define (size-of from to how)
  (define long (- to from))
  (if (eq? how 'base64) (quotient (* 3 long 76) (* 4 78)) long))

;; Where the parts are that this boundary divides, as (cons from to), at most so many. A last one without its end goes on to the end.
(define (parts-between bs from to boundary most)
  (define long (bytes-length boundary))
  (define (same? i) (for/and ([b (in-bytes boundary)] [c (in-bytes bs i (+ i long))]) (= b c)))
  ;; whether the line is the boundary: 'next, 'last or #f. After it only spaces may stand, or it is another one that begins the same.
  (define (divides i end)
    (define after (+ i 2 long))
    (and (<= after end) (= (bytes-ref bs i) 45) (= (bytes-ref bs (add1 i)) 45) (same? (+ i 2))
         (let ([last? (and (<= (+ after 2) end) (= (bytes-ref bs after) 45) (= (bytes-ref bs (add1 after)) 45))])
           (and (for/and ([c (in-bytes bs (if last? (+ after 2) after) end)]) (memv c '(32 9))) (if last? 'last 'next)))))
  (let loop ([i from] [start #f] [found '()] [n 0])
    (define next (next-line bs i to))
    (define end (line-end bs i next))
    (define what (and (< i to) (divides i end)))
    ;; the break before a boundary belongs to it
    (define (with-this) (if start (cons (cons start (max start (line-end bs start i))) found) found))
    (cond
      [(or (>= i to) (> n most)) (reverse (if (and start (> to start)) (cons (cons start to) found) found))]
      [(eq? what 'last) (reverse (with-this))]
      [what (loop next next (with-this) (add1 n))]
      [else (loop next start found n)])))

;; A page can say its character set itself.
(define (html-text page charset)
  (define m (and (not charset) (regexp-match #px#"(?i:<meta[^>]{0,200}charset=[\"']?([a-z0-9_:.-]{1,40}))" page 0 (min 4096 (bytes-length page)))))
  (bytes->text page (or charset (and m (bytes->string/latin-1 (cadr m))))))

;; Lines that were broken for the way only, each with a space at its end, in one again (RFC 3676).
(define (unflow s without-space?)
  (define out (open-output-string))
  (for/fold ([before #f]) ([line (in-list (regexp-split #rx"\r?\n" s))])
    (define quoted (string-length (car (regexp-match #rx"^>*" line))))
    (define words (let ([rest (substring line quoted)]) (if (string-prefix? rest " ") (substring rest 1) rest)))
    (define flows? (and (string-suffix? words " ") (not (string=? words "-- "))))
    (define goes-on? (and before (= before quoted) (not (string=? words "-- "))))
    (unless goes-on?
      (when before (newline out))
      (when (> quoted 0) (write-string (string-append (make-string quoted #\>) " ") out)))
    (write-string (if (and flows? without-space?) (substring words 0 (sub1 (string-length words))) words) out)
    (cond [flows? quoted]
          [else (newline out) #f]))
  (get-output-string out))

;; ---- the date ---------------------------------------------------------------------------------------

(define months '("jan" "feb" "mar" "apr" "may" "jun" "jul" "aug" "sep" "oct" "nov" "dec"))
(define zones (hash "ut" 0 "gmt" 0 "z" 0 "est" -300 "edt" -240 "cst" -360 "cdt" -300 "mst" -420 "mdt" -360 "pst" -480 "pdt" -420))
(define (parse-mail-date s)
  (define m (regexp-match #px"(\\d{1,2})[ -]+([A-Za-z]{3})[A-Za-z]*[ -]+(\\d{2,4})[ ,]+(\\d{1,2}):(\\d{2})(?::(\\d{2}))?\\s*([+-]\\d{4}|[A-Za-z]{1,5})?" (substring s 0 (min 200 (string-length s)))))
  (define month (and m (index-of months (string-downcase (list-ref m 2)))))
  (and month
       (let* ([number (lambda (i) (string->number (or (list-ref m i) "0")))]
              [day (number 1)] [hour (number 4)] [minute (number 5)] [second (min 59 (number 6))]
              [year (let ([y (number 3)]) (cond [(< y 50) (+ 2000 y)] [(< y 1000) (+ 1900 y)] [else y]))]
              [zone (or (list-ref m 7) "")]
              [ahead (cond [(regexp-match #px"^([+-])(\\d{2})(\\d{2})$" zone)
                            => (lambda (z) (* (if (string=? (cadr z) "-") -1 1) (+ (* 60 (string->number (caddr z))) (string->number (cadddr z)))))]
                           [else (hash-ref zones (string-downcase zone) 0)])])
         (and (<= 1 day 31) (< hour 24) (< minute 60)
              (+ (* 86400 (days-from-1970 year (add1 month) day)) (* 3600 hour) (* 60 (- minute ahead)) second)))))
;; Counted in years that begin in March, so that a leap day is the last of its year.
(define (days-from-1970 year month day)
  (define y (if (<= month 2) (sub1 year) year))
  (define of-year (+ (quotient (+ (* 153 (modulo (+ month 9) 12)) 2) 5) (sub1 day)))
  (+ (* 365 y) (quotient y 4) (- (quotient y 100)) (quotient y 400) of-year -719468))
