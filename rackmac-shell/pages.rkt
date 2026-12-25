#lang racket/base
;; `(require rackmac/pages)` in a part, which takes no grant: a web page or an RTF file as bytes, to a text with its properties (docs/PAGES.md). To read only.
;; Rally's readers for what is pasted do the reading, as they do for a saved message (mail.rkt). They run nothing, fetch nothing, and keep links to the
;; web, to mail and to telephones only. What is here is what a file has and the clipboard has not: its bytes, more of everything, and words for the person
;; about what does not show.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/text.rkt" html->styled-text rtf->styled-text styled-text-properties styled-text-string)
         (only-in "../rackmac-kernel/part/text.rkt" document-properties make-document property-set->list string->rope [document? text?])
         (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-mail/decode.rkt" bytes->text) "elsewhere.rkt" "page-words.rkt")
(provide
 (contract-out
  ;; The file as a document, or in words for the person why it cannot be shown. All of its text has the property 'page-file, the bytes.
  [read-web-page (-> bytes? (or/c string? text?))]
  [read-rtf (-> bytes? (or/c string? text?))]
  [empty-page text?]
  [empty-rtf text?]
  [page-file (-> text? bytes?)]))      ; the bytes it was made from

(define largest 100000000)      ; bytes: a document whose pictures are written out as text can have tens of millions

;; read: bytes -> a string that says why not, or the words, their properties and sentences about what does not show, which stand before them.
(define (reader name read)
  (kernels-own
   (lambda (bytes)
     (if (> (bytes-length bytes) largest)
         "This file is larger than 100 MB. Rackmac does not show one of this kind that is so large."
         (elsewhere name (lambda () (let ([file (bytes->immutable-bytes bytes)]) (compose (read file) file))))))))
(struct found (string properties missing))

(define (compose f file)
  (cond
    [(string? f) f]
    [else
     (define before (string-append* (map (lambda (s) (string-append s "\n")) (found-missing f))))
     (define n (string-length before))
     (define words (found-string f))
     ;; the last line has a break too, or a file without words would have no place for its bytes
     (define text (string-append before words (if (regexp-match? #rx"\n$" words) "" "\n")))
     (make-document (string->rope text)
                    (append (list (list 0 (string-length text) 'page-file file))
                            (if (= n 0) '() (list (list 0 n 'italic #t)))
                            (for/list ([p (in-list (found-properties f))])
                              (define v (fourth p))
                              (list (+ n (first p)) (+ n (second p)) (third p) (if (string? v) (string->immutable-string v) v)))))]))
(define (styled st missing) (found (styled-text-string st) (styled-text-properties st) missing))
(define (page-file document)
  (or (for/first ([p (in-list (property-set->list (document-properties document)))] #:when (eq? (third p) 'page-file)) (fourth p))
      (raise-user-error "This text is not from a web page or an RTF file.")))

(define most-characters 4000000)      ; as many as Rally's readers take, without the pictures; past them reading would hold up the window
(define less-formatting "This file is too long to show with all of its formatting.")
(define no-formatting "This file is too long to show with its formatting.")

;; Rally's readers give up tables and the look of paragraphs by themselves when there is more of those than they take, and do not say so. The result is then
;; the one of asking for none. many: matches what a file with too much has many of.
(define (gave-up? st read s many)
  (and (> (length (regexp-match-positions* many s)) 800) (equal? st (read s))))

;; ---- a web page -------------------------------------------------------------------------------------

(define read-web-page
  (reader 'read-web-page
          (lambda (bytes)
            (define kept (without-data bytes))
            ;; no character takes more than four bytes
            (define all (page-text (subbytes kept 0 (min (bytes-length kept) (* 4 most-characters)))))
            (define cut? (> (string-length all) most-characters))
            (define page (if cut? (substring all 0 most-characters) all))
            (define missing
              (append
               (if cut? '("This page is too long. Only its beginning is shown.") '())
               (if (regexp-match? #px"<(?i:img|picture|svg|video|iframe)[\\s/>]" page)
                  '("Pictures and other files in this page are not shown, and nothing was fetched from the internet.")
                   '())))
            (define f
              (cond [(html->styled-text page #:rich? #t) => (lambda (st) (styled st (if (gave-up? st html->styled-text page #rx"<[tT][dDhH]") (cons less-formatting missing) missing)))]
                    [else (found (string-trim (words-of-page page)) '() (cons no-formatting missing))]))
            (if (and (not (regexp-match? #px"\\S" (found-string f))) (regexp-match? #px"<(?i:script)[\\s>]" page))
                (found "" '() '("This page has no words of its own. A program in it makes what a browser shows, and Rackmac does not run it."))
                f))))

;; By the mark at its beginning, or else by what the page says near its beginning, where all that matters is plain ASCII.
(define (page-text bytes)
  (define (from n charset) (bytes->text (subbytes bytes n) charset))
  (cond [(regexp-match? #rx#"^\357\273\277" bytes) (from 3 "utf-8")]
        [(regexp-match? #rx#"^\377\376" bytes) (from 2 "utf-16le")]
        [(regexp-match? #rx#"^\376\377" bytes) (from 2 "utf-16be")]
        [else
         (define head (subbytes bytes 0 (min 4096 (bytes-length bytes))))
         (define m (or (regexp-match #px#"<(?i:meta)[^>]*(?i:charset)\\s*=\\s*[\"']?\\s*([A-Za-z0-9._:-]+)" head)
                       (regexp-match #px#"^\\s*<[?]xml[^>]*encoding\\s*=\\s*[\"']([A-Za-z0-9._:-]+)" head)))
         (define said (and m (bytes->string/latin-1 (cadr m))))
         ;; what could be read so far is not UTF-16, whatever it says
         (from 0 (and said (not (regexp-match? #rx"^(?i:utf-?16|ucs-?2)" said)) said))]))

;; Pictures can be written out in the page itself, and are most of it then. Something short after the word is left, since it can be the page's own words.
(define (without-data bytes) (regexp-replace* #px#"(?i:data):[a-zA-Z0-9+.;=/,%-]{1000}[a-zA-Z0-9+.;=/,%-]*" bytes #""))

;; ---- RTF --------------------------------------------------------------------------------------------

(define read-rtf
  (reader 'read-rtf
          (lambda (bytes)
            (cond
              [(not (regexp-match? #px#"^\\s*\\{\\\\rtf" bytes)) "This file is not RTF, whatever its name says."]
              [else
               (define-values (whole left-out) (readable-rtf bytes '()))
               (define missing
                 (for/list ([word (in-list '(#"pict" #"object" #"footnote"))] [name (in-list '("Pictures" "Objects from other programs" "Footnotes"))]
                            #:when (hash-ref left-out word #f))
                   (string-append name " in this document are not shown.")))
               (define cannot "Rackmac cannot show this document. It is too long, damaged, or in an older East Asian encoding.")
               (define (without words) (let-values ([(s _) (readable-rtf bytes words)]) (rtf->styled-text s #:rich? #t)))
               (define all (and whole (rtf->styled-text whole #:rich? #t)))
               (cond [(not whole) cannot]
                     [(and all (not (and (regexp-match? #px"\\\\(?:trowd|q[crj]|(?:sb|sa|li|ri|fi)-?[1-9])" whole) (gave-up? all rtf->styled-text whole #px"\\\\(?:par|cell)(?![a-z])"))))
                      (styled all missing)]
                     ;; the space round the paragraphs goes first, so that tables may stay
                     [(without spacing-words) => (lambda (st) (styled st (cons less-formatting missing)))]
                     [(without (append look-words spacing-words)) => (lambda (st) (styled st (cons no-formatting missing)))]
                     [else cannot])]))))

(define spacing-words '(#"li" #"lin" #"ri" #"rin" #"fi" #"sb" #"sa"))
(define look-words
  '(#"b" #"i" #"strike" #"striked" #"ul" #"uld" #"uldb" #"ulw" #"ulth" #"uldash" #"uldashd" #"uldashdd" #"ulwave" #"outlinelevel" #"field" #"qc" #"qr" #"qj"))
;; Groups with nothing to read in them, and those whose loss the person is told of.
(define left-out-groups '(#"pict" #"object" #"footnote" #"listpicture" #"themedata" #"datastore"))

;; The file as a string for Rally's reader, or #f when it is too long for one, and which groups were left out of it. A picture is written out in digits, or as bytes of any value after \bin,
;; so it goes before anything counts the characters. A byte over 127 is written as RTF has it, \'e9, for its meaning is in the font's or the
;; document's code page. without: control words that are dropped too.
(define (readable-rtf bs without)
  (define out (open-output-bytes))
  (define n (bytes-length bs))
  (define left-out (make-hash))
  (define dropped (for/hash ([w (in-list without)]) (values w #t)))
  ;; skipping: the depth of the group that is left out, or #f
  (let loop ([at 0] [depth 0] [skipping #f])
    (define next (let ([m (regexp-match-positions #rx#"[\\{}\200-\377]" bs at)]) (if m (caar m) n)))
    (define (put! from to) (unless skipping (write-bytes bs out from to)))
    (put! at next)
    (when (and (< next n) (<= (file-position out) most-characters))
      (define after (add1 next))
      (case (integer->char (bytes-ref bs next))
        [(#\{) (put! next after) (loop after (add1 depth) skipping)]
        [(#\})
         (define ends? (eqv? skipping depth))
         (unless (and skipping (not ends?)) (write-bytes #"}" out))
         (loop after (sub1 depth) (and (not ends?) skipping))]
        [(#\\)
         (define m (regexp-match-positions #px#"^([a-zA-Z]{1,32})(-?[0-9]{1,10})? ?" bs after))
         (cond
           [(not m) (let ([end (min n (add1 after))]) (put! next end) (loop end depth skipping))]
           [else
            (define end (cdar m))
            (define word (subbytes bs (car (cadr m)) (cdr (cadr m))))
            (cond
              [(equal? word #"bin")
               (define size (if (caddr m) (string->number (bytes->string/latin-1 (subbytes bs (car (caddr m)) (cdr (caddr m)))) 10) 0))
               (loop (min n (+ end (max 0 size))) depth skipping)]
              [(and (not skipping) (member word left-out-groups)) (hash-set! left-out word #t) (loop end depth depth)]
              [else (unless (hash-ref dropped word #f) (put! next end)) (loop end depth skipping)])])]
        [else
         (unless skipping (write-string (string-append "\\'" (number->string (bytes-ref bs next) 16)) out))
         (loop after depth skipping)])))
  (values (and (<= (file-position out) most-characters) (bytes->string/latin-1 (get-output-bytes out))) left-out))

(define empty-page (compose (found "" '() '()) #""))
(define empty-rtf (compose (found "" '() '()) #"{\\rtf1}"))
