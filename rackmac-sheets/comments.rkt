#lang racket/base
;; The comments of an Excel sheet: the notes that every version writes, and the threads of Excel 365, whose notes are only a stand-in for older programs.
(require racket/contract/base racket/list racket/string "sheet.rkt" "xlsx.rkt" (only-in "../rackmac-docx/office-file.rkt" first-named local-name named office-file? office-relations office-tree)
         (only-in "../rackmac-docx/xml.rkt" x-attr x-elements x-text))
(define index/c exact-nonnegative-integer?)
(provide
 (contract-out
  ;; row, column: the file's. author: "" when nobody is named. Those of a thread follow each other.
  [struct comment ([row index/c] [column index/c] [author string?] [text string?])]
  [read-comments (-> office-file? string? string? (listof comment?))]      ; of a sheet's part, given the workbook's too; from the top
  [comments-without (-> bytes? index/c index/c bytes?)]                    ; a part with comments of either kind, or the boxes that show them, without a cell's
  ;; Of a sheet as it shows, by the places that it shows: what is said at a cell, and the cells where something is said, from the top.
  [comments-at (-> sheet? index/c index/c (listof comment?))]
  [comment-places (-> sheet? (listof (cons/c index/c index/c)))]
  [comment-parts (-> office-file? string? (listof string?))]))             ; those three kinds, of a sheet's part

(struct comment (row column author text) #:transparent)
(define most-comments 10000)
(define (typed relations . types) (for/list ([r (in-hash-values relations)] #:when (member (car r) types)) (cdr r)))
(define (comment-parts f path) (typed (office-relations f path) "comments" "threadedComment" "vmlDrawing"))

(define (all-text e) (string-append* (for/list ([k (in-list (x-elements e))]) (case (local-name k) [("t") (x-text k)] [("r") (all-text k)] [else ""]))))
(define (read-comments f path book-path)
  (define relations (office-relations f path))
  (define (elements type list-name name)      ; list-name: #f when they stand in the root
    (for*/list ([part (in-list (typed relations type))] [root (in-value (office-tree f part))] #:when root
                [e (in-list (named (if list-name (first-named root list-name) root) name))])
      (cons root e)))
  (define people
    (for*/hash ([part (in-list (typed (office-relations f book-path) "person"))] [root (in-value (office-tree f part))] #:when root [e (in-list (named root "person"))])
      (values (x-attr e 'id "") (x-attr e 'displayName ""))))
  (define (made e author text)
    (define place (parse-place (x-attr e 'ref "")))
    (and place (comment (car place) (cdr place) (plain-characters author) (string-trim (plain-characters text)))))
  (define threads
    (filter values (for/list ([p (in-list (elements "threadedComment" #f "threadedComment"))])
                     (define e (cdr p))
                     (define words (first-named e "text"))
                     (made e (hash-ref people (x-attr e 'personId "") "") (if words (x-text words) "")))))
  (define threaded (for/hash ([c (in-list threads)]) (values (cons (comment-row c) (comment-column c)) #t)))
  (define notes
    (filter values (for/list ([p (in-list (elements "comments" "commentList" "comment"))])
                     (define e (cdr p))
                     (define authors (named (first-named (car p) "authors") "author"))
                     (define n (string->number (x-attr e 'authorId "")))
                     (define author (if (and (exact-nonnegative-integer? n) (< n (length authors))) (x-text (list-ref authors n)) ""))
                     (define text (let ([t (first-named e "text")]) (if t (all-text t) "")))
                     ;; Excel begins a note with its author's name
                     (made e author (if (and (not (string=? author "")) (string-prefix? text (string-append author ":"))) (substring text (add1 (string-length author))) text)))))
  (define all (append threads (filter (lambda (c) (not (hash-has-key? threaded (cons (comment-row c) (comment-column c))))) notes)))
  (define in-order (sort all (lambda (a b) (or (< (comment-row a) (comment-row b)) (and (= (comment-row a) (comment-row b)) (< (comment-column a) (comment-column b)))))))
  (if (> (length in-order) most-comments) (take in-order most-comments) in-order))

(define (comments-at s row column)
  (define-values (r c) (values (row-number s row) (column-number s column)))
  (filter (lambda (its) (and (= (comment-row its) r) (= (comment-column its) c))) (sheet-comments s)))
(define (comment-places s)
  (define (shows? hidden i) (not (for/or ([h (in-vector hidden)]) (= h i))))
  (remove-duplicates
   (for/list ([c (in-list (sheet-comments s))] #:when (and (shows? (sheet-hidden-rows s) (comment-row c)) (shows? (sheet-hidden-columns s) (comment-column c))))
     (cons (visible-index (sheet-hidden-rows s) (comment-row c)) (visible-index (sheet-hidden-columns s) (comment-column c))))))

(define (comments-without bs row column)
  (define (is-there? e) (let ([m (regexp-match #px#"\\bref=[\"']([^\"']*)[\"']" e)]) (and m (equal? (parse-place (bytes->string/utf-8 (cadr m) #\?)) (cons row column)))))
  (define (number-in e name) (let ([m (regexp-match (byte-pregexp (bytes-append #"<(?:[^:<> /]+:)?" name #">\\s*([0-9]+)\\s*<")) e)]) (and m (string->number (bytes->string/latin-1 (cadr m))))))
  (define without
    (regexp-replace* #px#"(?s:<((?:[^:<> /]+:)?(?:comment|threadedComment))(?=\\s)[^>]*>.*?</\\1>)" bs (lambda (all _name) (if (is-there? all) #"" all))))
  (regexp-replace* #px#"(?s:<((?:[^:<> /]+:)?shape)(?=\\s)[^>]*>.*?</\\1>)" without
                   (lambda (all _name) (if (and (eqv? (number-in all #"Row") row) (eqv? (number-in all #"Column") column)) #"" all))))
