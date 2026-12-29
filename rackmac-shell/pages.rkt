#lang racket/base
;; `(require rackmac/pages)` in a part, which takes no grant: a web page as bytes, to a text with its properties (docs/PAGES.md). To read only.
;; Rally's reader for what is pasted does the reading, as it does for a saved message (mail.rkt). It runs nothing, fetches nothing, and keeps links to the
;; web, to mail and to telephones only. What is here is what a file has and the clipboard has not: its bytes, more of everything, and words for the person
;; about what does not show.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/text.rkt" html->styled-text styled-text-properties styled-text-string)
         (only-in "../rackmac-kernel/part/text.rkt" document-properties make-document property-set->list string->rope [document? text?])
         (only-in "../rackmac-kernel/window.rkt" kernels-own) "elsewhere.rkt" "late.rkt" "page-words.rkt")
(require-late "../rackmac-mail/decode.rkt" bytes->text)
(provide
 (contract-out
  ;; The file as a document, or in words for the person why it cannot be shown. All of its text has the property 'page-file, the bytes.
  [read-web-page (-> bytes? (or/c string? text?))]
  [empty-page (-> text?)]
  [page-file (-> text? bytes?)]))      ; the bytes it was made from

;; Rally loads its reader of HTML when it is first used. That is here, and not in the background, where a module can be left half made (#923).
(void (html->styled-text ""))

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
      (raise-user-error "This text is not from a web page.")))

(define most-characters 4000000)      ; as many as Rally's reader takes, without the pictures; past them reading would hold up the window
(define less-formatting "This file is too long to show with all of its formatting.")
(define no-formatting "This file is too long to show with its formatting.")

;; Rally's reader gives up tables and the look of paragraphs by itself when there is more of those than it takes, and does not say so. The result is then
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

(define (empty-page) (compose (found "" '() '()) #""))
