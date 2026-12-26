#lang racket/base
;; Outlook's messages ([MS-OXMSG]): a compound file in which each property of the message is a stream with its number for a name, or stands in a table of
;; small ones; the people it went to and what is attached are storages with properties of their own.
(require racket/contract/base racket/list racket/string "../rackmac-compound/main.rkt" "decode.rkt" "message.rkt" "rich-text.rkt")
(provide (contract-out
          [read-outlook (-> bytes? (or/c mail? string?))]
          [outlook-attachment (-> bytes? exact-nonnegative-integer? (or/c 'stream 'message) bytes?)]))      ; from and how of an attachment

(define most-people 2000)
(define longest-line 2000)          ; bytes, of a name, an address or a subject
(define most-inside 40000000)       ; bytes, of a message in a message
(define most-attachments 1000)
(define table-name "__properties_version1.0")

;; The properties of one storage. streams: name in small letters -> node. small: number -> eight bytes.
(struct properties (file streams small charset) #:authentic)
(define (properties-of c n skipped charset)
  (define streams (for/hash ([k (in-list (node-children n))]) (values (string-downcase (node-name k)) k)))
  (define table (let ([t (hash-ref streams table-name #f)]) (if (and t (eq? (node-kind t) 'stream)) (read-stream c t (min 100000 (node-size t))) #"")))
  (define small
    (for/hasheqv ([at (in-range skipped (- (bytes-length table) 15) 16)])
      (values (integer-bytes->integer table #f #f (+ at 2) (+ at 4)) (subbytes table (+ at 8) (+ at 16)))))
  (properties c streams small charset))
(define (stream-of p id type) (hash-ref (properties-streams p) (format "__substg1.0_~a~a" (hex id) type) #f))
(define (hex id) (let ([s (number->string id 16)]) (string-append (make-string (- 4 (string-length s)) #\0) s)))
(define (bytes-of p id [type "0102"] #:most [most most-text-bytes])
  (let ([n (stream-of p id type)]) (and n (eq? (node-kind n) 'stream) (read-stream (properties-file p) n (min most (node-size n))))))
(define (text-of p id #:most [most most-text-bytes])
  (define s (cond [(bytes-of p id "001f" #:most most) => utf-16] [(bytes-of p id "001e" #:most most) => (lambda (bs) (bytes->text bs (properties-charset p)))] [else #f]))
  (and s (let ([its (regexp-replace #rx"\0+$" s "")]) (and (not (string=? its "")) its))))
(define (utf-16 bs) (bytes->text bs "utf-16le"))
(define (line-of p id) (let ([s (text-of p id #:most longest-line)]) (and s (let ([its (clean s)]) (and (not (string=? its "")) its)))))
(define (number-of p id) (let ([v (hash-ref (properties-small p) id #f)]) (and v (integer-bytes->integer v #f #f 0 4))))

;; By the number that Windows has for one.
(define (charset-named n)
  (case n [(#f 0) #f] [(65001) "utf-8"] [(20127) "us-ascii"] [(20866) "koi8-r"] [(21866) "koi8-u"] [(50220 50221 50222) "iso-2022-jp"] [(51932) "euc-jp"] [(51949) "euc-kr"] [(936 54936) "gb18030"] [(950) "big5"]
    [else (if (<= 28591 n 28606) (format "iso-8859-~a" (- n 28590)) (format "cp~a" n))]))

(define (read-outlook bs)
  (define c (open-compound bs))
  (cond
    [(string? c) c]
    [(not (node-child (compound-root c) table-name)) "This is an old Office file and not a saved message, whatever its name says."]
    [else (read-message c)]))

(define (read-message c)
  (define root (compound-root c))
  (define top (let ([first-look (properties-of c root 32 #f)]) (properties-of c root 32 (charset-named (number-of first-look #x3FFD)))))
  (define storages (filter (lambda (n) (eq? (node-kind n) 'storage)) (sort (node-children root) string<? #:key (lambda (n) (string-downcase (node-name n))))))
  (define (named start most) (for/list ([n (in-list (filter (lambda (n) (string-prefix? (string-downcase (node-name n)) start)) storages))] [_ (in-range most)]) n))
  (define people (for/list ([n (in-list (named "__recip_version1.0_" most-people))]) (properties-of c n 8 (properties-charset top))))
  (define (went-to kind shown)
    (define its (for/list ([p (in-list people)] #:when (eqv? (number-of p #x0C15) kind)) (person (line-of p #x3001) (or (line-of p #x39FE) (address p #x3003 #x3002)))))
    (define s (if (null? its) (line-of top shown) (string-join its ", ")))
    (and s (not (string=? s "")) s))
  (define on-the-way (let ([s (text-of top #x007D #:most 400000)]) (if s (headers-of s) '())))      ; as it came, when it came from outside
  (define (came name) (let ([h (assoc name on-the-way)]) (and h (cdr h))))
  (define sender (person (line-of top #x0C1A) (or (line-of top #x5D01) (address top #x0C1F #x0C1E))))
  (define written-for (person (line-of top #x0042) (or (line-of top #x5D02) (address top #x0065 #x0064))))
  (define from (cond [(regexp-match? #rx"@" written-for) written-for] [(came "from")] [(string=? written-for "") sender] [else written-for]))
  (define headers
    (for/list ([h (in-list (list (cons "subject" (line-of top #x0037)) (cons "from" from) (cons "sender" (if (regexp-match? #rx"@" sender) sender (came "sender")))
                                 (cons "to" (went-to 1 #x0E04)) (cons "cc" (went-to 2 #x0E03)) (cons "bcc" (went-to 3 #x0E02)) (cons "reply-to" (came "reply-to"))
                                 (cons "date" (or (date-of top #x0039) (date-of top #x0E06) (came "date")))))]
               #:when (and (cdr h) (not (string=? (cdr h) ""))))
      h))
  (define missing '())
  (define (miss! words) (unless (member words missing) (set! missing (append missing (list words)))))
  (define kind (string-downcase (or (text-of top #x001A) "")))
  (cond [(string-prefix? kind "ipm.note.smime.multipartsigned") (miss! "This message is signed. Its words are in the attachment, which Rackmac cannot show yet.")]
        [(string-prefix? kind "ipm.note.smime") (miss! "This message is encrypted. Rackmac cannot read it.")]
        [(string-prefix? kind "ipm.note.rpmsg") (miss! "This message is protected by its sender's organization. Rackmac cannot read it.")])
  (when (cut? top) (miss! too-long))
  (define its-attachments (named "__attach_version1.0_" (add1 most-attachments)))
  (when (> (length its-attachments) most-attachments) (miss! "The message has very many attachments. The last ones are not shown."))
  (define attachments
    (filter values (for/list ([n (in-list its-attachments)] [_ (in-range most-attachments)]) (or (attached c n (properties-charset top)) (begin (miss! "Something in the message is not shown: it is a link to a file, or a drawing that only Outlook has.") #f)))))
  (make-mail headers (body-of top) attachments missing))

;; A name with its address. Somebody of the same company has none that means anything outside it.
(define (address p id kind-id)
  (define s (line-of p id))
  (and s (not (string-ci=? (or (line-of p kind-id) "SMTP") "EX")) (regexp-match? #rx"@" s) s))
(define (person name address)
  (cond [(and name address (not (string-ci=? name address))) (format "~a <~a>" name address)] [else (or address name "")]))
(define (headers-of s)
  (for/list ([m (in-list (regexp-match* #px"(?m:^([A-Za-z-]{1,40}):[ \t]*(.*(?:\r?\n[ \t].*)*))" (substring s 0 (min 200000 (string-length s))) #:match-select cdr))])
    (cons (string-downcase (car m)) (clean (decode-words (cadr m))))))

;; Counted in tenths of a millionth of a second since 1601; written as other messages have it.
(define month-names '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))
(define (date-of p id)
  (define v (hash-ref (properties-small p) id #f))
  (define seconds (and v (- (quotient (integer-bytes->integer v #f #f) 10000000) 11644473600)))
  (and seconds (< 0 seconds 32503680000)
       (let ([d (seconds->date seconds #f)] [two (lambda (n) (if (< n 10) (format "0~a" n) (number->string n)))])
         (format "~a ~a ~a ~a:~a:~a +0000" (date-day d) (list-ref month-names (sub1 (date-month d))) (date-year d) (two (date-hour d)) (two (date-minute d)) (two (date-second d))))))

;; As HTML if it is there, and else as what Outlook made of it.
(define (body-of p)
  (define internet (charset-named (number-of p #x3FDE)))
  (define rich (let ([bs (and (not (stream-of p #x1013 "0102")) (bytes-of p #x1009))]) (and bs (let ([its (unpack-rich-text bs)]) (and its (rich-text->body its))))))
  (define plain (text-of p #x1000))
  (define body
    (cond
      [(bytes-of p #x1013) => (lambda (bs) (cons 'html (bytes->text bs internet)))]
      [(text-of p #x1013) => (lambda (s) (cons 'html s))]
      [(and rich (eq? (car rich) 'html)) rich]
      [plain (cons 'plain plain)]
      [else rich]))
  (if body (list body) '()))
;; Whether only the beginning of its text was read.
(define (cut? p) (for*/or ([id '(#x1000 #x1013 #x1009)] [type '("001f" "001e" "0102")]) (let ([n (stream-of p id type)]) (and n (> (node-size n) most-text-bytes)))))

(define (attached c n charset)
  (define p (properties-of c n 8 charset))
  (define name (or (line-of p #x3707) (line-of p #x3704) (line-of p #x3001)))
  (define type (string-downcase (or (line-of p #x370E) "application/octet-stream")))
  (define inline? (and (or (line-of p #x3712) (eqv? (number-of p #x7FFE) 1)) #t))
  (define inside (stream-of p #x3701 "000d"))
  (define data (stream-of p #x3701 "0102"))
  (cond
    [(and data (eq? (node-kind data) 'stream)) (attachment name type (node-size data) inline? (node-id data) 0 'stream)]
    [(and inside (eq? (node-kind inside) 'storage) (node-child inside table-name))
     (define subject (or (line-of (properties-of c inside 24 charset) #x0037) name "Message"))
     (attachment (string-append (regexp-replace #rx"(?i:[.]msg)$" subject "") ".msg") "application/vnd.ms-outlook" (whole-size inside) #f (node-id inside) 0 'message)]
    [else #f]))
(define (whole-size n) (+ (node-size n) (for/sum ([k (in-list (node-children n))]) (whole-size k))))

(define (outlook-attachment bs from how)
  (define c (open-compound bs))
  (define n (and (compound? c) (node-with-id c from)))
  (unless n (raise-user-error "This attachment is damaged."))
  (cond [(eq? how 'stream) (read-stream c n)]
        [(> (whole-size n) most-inside) (raise-user-error "This message is too large to be taken out of the one that it is in.")]
        [else (write-message c n)]))
;; A message in a message as a file of its own: its table of properties begins with eight bytes more there, and the names of properties are in the outer one.
(define (write-message c n)
  (define (tree n top?)
    (for/list ([k (in-list (node-children n))])
      (cons (node-name k)
            (cond [(eq? (node-kind k) 'storage) (tree k #f)]
                  [(and top? (string-ci=? (node-name k) table-name))
                   (define table (read-stream c k))
                   (define start (min 24 (bytes-length table)))
                   (bytes-append (subbytes table 0 start) (make-bytes 8) (subbytes table start))]
                  [else (read-stream c k)]))))
  (define names (node-child (compound-root c) "__nameid_version1.0"))
  (write-compound (append (if (and names (not (node-child n "__nameid_version1.0"))) (list (cons (node-name names) (tree names #f))) '()) (tree n #t))))
