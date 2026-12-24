#lang racket/base
;; `(require rackmac/mail)` in a part, which takes no grant: a saved message as bytes, to a text with its properties (docs/MAIL.md). Nothing here reads or
;; writes a file, and nothing is fetched: of a page in a message Rally's reader for pasted HTML keeps the words, how they look and web links.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/text.rkt" html->styled-text styled-text-properties styled-text-string)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-properties make-document property-set->list string->rope [document? text?])
         (prefix-in m: "../rackmac-mail/main.rkt") "file-names.rkt")
(provide
 (contract-out
  ;; The message as a document, or in words for the person why it cannot be shown. All of its text has the property 'mail-file, the bytes, and the name of each
  ;; attachment the property 'mail-attachment.
  [read-mail-document (-> bytes? (or/c string? text?))]
  [empty-mail-document text?]
  [mail-document-file (-> text? bytes?)]                              ; the bytes it was made from
  [struct attachment ([place exact-nonnegative-integer?] [name string?] [size exact-nonnegative-integer?])]   ; place: which one it is, from 0
  [attachment-type any/c]
  [attachments-in (-> any/c (listof attachment?))]                    ; of a document, whatever it is
  [attachment-at (-> any/c exact-nonnegative-integer? (or/c #f attachment?))]     ; whose name is at this place, or right before it
  [attachment-range (-> any/c attachment? (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))]
  [attachment-content (-> any/c attachment? bytes?)]
  [size-in-words (-> exact-nonnegative-integer? string?)]
  [name-for-copy (-> string? exact-positive-integer? string?)]))      ; the second of report.pdf is report 2.pdf

;; ---- the text ---------------------------------------------------------------------------------------

(define largest 100000000)      ; bytes: mail services take far less
(define (read-mail-document bytes)
  (if (> (bytes-length bytes) largest)
      (format "This message has ~a. Rackmac shows messages of up to ~a." (size-in-words (bytes-length bytes)) (size-in-words largest))
      (read-whole bytes)))
(define (read-whole bytes)
  (define file (bytes->immutable-bytes bytes))
  (define read
    (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a message was not read: ~a" (exn-message e)) "This message cannot be shown. It is damaged.")])
      (m:read-mail file)))
  (if (string? read) read (compose read file)))

(define (compose m file)
  (define out (open-output-string))
  (define settings '())
  (define at 0)
  (define (put! s . properties)
    (define from at)
    (write-string s out)
    (set! at (+ at (string-length s)))
    (when (< from at) (for ([p (in-list properties)]) (set! settings (cons (list from at (car p) (cdr p)) settings)))))
  (define (line! label value) (when value (put! (string-append label ": ") '(bold . #t)) (put! value) (put! "\n")))
  (define (all name) (let ([them (m:mail-headers-named m name)]) (and (pair? them) (string-join them ", "))))

  (define subject (or (m:mail-header m "subject") ""))
  (put! (if (string=? subject "") "No subject" subject) '(heading . 1))
  (put! "\n")
  (define from (all "from"))
  (line! "From" from)
  ;; whoever sent it for somebody else, and where an answer would go, when that is not where it seems to come from
  (define sender (all "sender"))
  (line! "Sent by" (and sender (not (same-address? sender from)) sender))
  (line! "To" (all "to"))
  (line! "Copy to" (all "cc"))
  (line! "Blind copy to" (all "bcc"))
  (define answers (all "reply-to"))
  (line! "Answers go to" (and answers (not (same-address? answers from)) answers))
  (line! "Date" (let ([d (m:mail-header m "date")]) (and d (cond [(m:parse-mail-date d) => (lambda (s) (or (date-in-words s) d))] [else d]))))
  (define attachments (m:mail-attachments m))
  (unless (null? attachments)
    (put! (if (null? (cdr attachments)) "Attachment: " "Attachments: ") '(bold . #t))
    (for ([a (in-list attachments)] [i (in-naturals)])
      (unless (= i 0) (put! ", "))
      (define name (string->immutable-string (attachment-name-of a i)))
      (put! name '(underline . #t) (cons 'mail-attachment (vector-immutable i name (m:attachment-size a) (m:attachment-from a) (m:attachment-to a) (m:attachment-how a))))
      (put! (format " (~a)" (size-in-words (m:attachment-size a)))))
    (put! "\n"))
  (for ([words (in-list (m:mail-missing m))]) (put! words '(italic . #t)) (put! "\n"))
  (define bodies (filter values (map body-text (m:mail-bodies m))))
  (when (for/or ([b (in-list (m:mail-bodies m))]) (and (eq? (car b) 'html) (regexp-match? #rx"<[iI][mM][gG][^a-zA-Z]" (cdr b))))
    (put! "Pictures in the message are not shown, and none was fetched from the internet." '(italic . #t))
    (put! "\n"))
  (for ([b (in-list bodies)])
    (put! "\n")
    (define start at)
    (put! (car b))
    (for ([p (in-list (cdr b))])
      (set! settings (cons (list (+ start (first p)) (+ start (second p)) (third p) (let ([v (fourth p)]) (if (string? v) (string->immutable-string v) v))) settings)))
    (put! "\n"))
  (define text (get-output-string out))
  (make-document (string->rope text) (cons (list 0 (string-length text) 'mail-file file) (reverse settings))))

(define (address-in s) (let ([m (regexp-match #rx"([^<> ,]+@[^<> ,]+)>?[^@]*$" s)]) (if m (string-foldcase (cadr m)) s)))
(define (same-address? a b) (and b (string=? (address-in a) (address-in b))))

;; Where the person is, whatever the sender's clock said.
(define month-names '("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))
(define day-names '("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))
(define (date-in-words seconds)
  (with-handlers ([exn:fail? (lambda (_) #f)])      ; a year that the system has no date for
    (define d (seconds->date seconds))
    (define (two n) (if (< n 10) (format "0~a" n) n))
    (format "~a, ~a ~a ~a, ~a:~a" (list-ref day-names (date-week-day d)) (date-day d) (list-ref month-names (sub1 (date-month d))) (date-year d) (date-hour d) (two (date-minute d)))))

;; (cons string properties), or #f for an empty one.
(define (body-text body)
  (define-values (words properties)
    (cond
      [(eq? (car body) 'plain) (let ([s (plain (cdr body))]) (values s (web-links s)))]
      [(html->styled-text (cdr body))
       => (lambda (st) (values (styled-text-string st) (filter (lambda (p) (memq (third p) '(bold italic underline strike code link heading))) (styled-text-properties st))))]
      [else (values (string-append "This message is too long to show with its formatting.\n\n" (plain (words-of-page (cdr body)))) '())]))
  (and (regexp-match? #px"\\S" words) (cons words properties)))
(define (plain s)
  (define lines (regexp-replace* #rx"\r\n?" s "\n"))
  (string-trim (list->string (for/list ([c (in-string lines)] #:unless (and (char-iso-control? c) (not (memv c '(#\newline #\tab))))) c)) #rx"\n+"))

;; The words alone of a page that is past the limits of Rally's reader: gone through once, tag by tag.
(define (words-of-page page)
  (define out (open-output-string))
  (define pieces (regexp-split #rx"<" page))
  (write-string (car pieces) out)
  (for/fold ([inside #f]) ([piece (in-list (cdr pieces))])      ; inside: the name of what is left out until it ends
    (define tag (string-downcase (cadr (regexp-match #px"^(/?[a-zA-Z0-9]{0,20})" piece))))
    (define now (cond [inside (and (not (string=? tag (string-append "/" inside))) inside)] [(member tag '("script" "style" "head" "title" "iframe")) tag] [else #f]))
    (unless (or now inside)
      (when (member tag '("br" "/p" "/div" "/tr" "/li" "/h1" "/h2" "/h3" "/table")) (newline out))
      (when (member tag '("/td" "/th")) (write-string "\t" out)))
    (unless now (write-string (cond [(regexp-match #rx"^[^>]*>(.*)$" piece) => cadr] [else ""]) out))
    now)
  (for/fold ([s (get-output-string out)]) ([e (in-list '(("&nbsp;" . " ") ("&lt;" . "<") ("&gt;" . ">") ("&quot;" . "\"") ("&#39;" . "'") ("&amp;" . "&")))])
    (string-replace s (car e) (cdr e))))

(define most-links 2000)
(define (web-links s)
  (for/list ([m (in-list (regexp-match-positions* #px"(?i:https?://)[^\\s<>\"]*[^\\s<>\".,;:!?')\\]]" s))] [_ (in-range most-links)])
    (list (car m) (cdr m) 'link (substring s (car m) (cdr m)))))

(define (size-in-words n)
  (cond [(< n 1000) (if (= n 1) "1 byte" (format "~a bytes" n))]
        [(< n 1000000) (format "~a KB" (round (/ n 1000)))]
        [else (let ([tenths (round (/ n 100000))]) (format "~a.~a MB" (quotient tenths 10) (remainder tenths 10)))]))

(define (mail-document-file document)
  (or (for/first ([p (in-list (property-set->list (document-properties document)))] #:when (eq? (third p) 'mail-file)) (fourth p))
      (raise-user-error "This text is not a saved message.")))
(define empty-mail-document (read-mail-document #"Subject:\r\n\r\n"))

;; ---- attachments ------------------------------------------------------------------------------------

;; A name that a file can have in any folder. What the message says is somebody else's choice: it may have folders in it, or be made to look like another kind.
(define endings
  (hash "text/plain" ".txt" "text/html" ".html" "text/calendar" ".ics" "text/csv" ".csv" "image/png" ".png" "image/jpeg" ".jpg" "image/gif" ".gif" "application/pdf" ".pdf"
        "message/rfc822" ".eml"))
(define (attachment-name-of a i)
  (or (let ([name (m:attachment-name a)]) (and name (good-name name)))
      (format "Attachment ~a~a" (add1 i) (hash-ref endings (m:attachment-type a) ""))))

(struct attachment (place name size)
  #:transparent
  #:methods gen:presentable
  [(define (present-title a) (attachment-name a))
   (define (present-text a) (format "~a (~a)" (attachment-name a) (size-in-words (attachment-size a))))])
(define-presentation-type attachment
  #:contract attachment? #:noun "attachment" #:examples (list (attachment 0 "Report.pdf" 120000))
  #:candidates (lambda (ctx) (attachments-in (context-value ctx)))
  #:doc "A file that came with the saved message in front.")

;; (list from to vector), one for each; its name can be in the text only once.
(define (marked document)
  (if (text? document)
      (for/list ([p (in-list (property-set->list (document-properties document)))] #:when (eq? (third p) 'mail-attachment)) (list (first p) (second p) (fourth p)))
      '()))
(define (made v) (attachment (vector-ref v 0) (vector-ref v 1) (vector-ref v 2)))
(define (attachments-in document) (sort (map (lambda (p) (made (third p))) (marked document)) < #:key attachment-place))
(define (attachment-at document place)
  (for/first ([p (in-list (marked document))] #:when (<= (first p) place (second p))) (made (third p))))
(define (mark-of document a) (findf (lambda (p) (eqv? (vector-ref (third p) 0) (attachment-place a))) (marked document)))
(define (attachment-range document a) (let ([p (mark-of document a)]) (and p (cons (first p) (second p)))))
(define (attachment-content document a)
  (define p (mark-of document a))
  (unless p (raise-user-error "That attachment is not in this message."))
  (define v (third p))
  (m:attachment-bytes (mail-document-file document) (m:attachment (vector-ref v 1) "" (vector-ref v 2) #f (vector-ref v 3) (vector-ref v 4) (vector-ref v 5))))

(define (name-for-copy name n)
  (define m (regexp-match #rx"^(.+)([.][^.]*)$" name))
  (cond [(= n 1) name] [m (format "~a ~a~a" (cadr m) n (caddr m))] [else (format "~a ~a" name n)]))
