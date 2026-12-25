#lang racket/base
;; What a person deletes from a workbook is not sent along in its file. A file has copies of its cells in many parts, and most of them no program needs: Excel
;; makes them again. Where a copy has to stay, copies-that-stay says so in words for the person.
;;
;; A file is the bytes that were read, and parts the bytes of those that are others now, by their names, with #f for one that is gone.
(require racket/contract/base racket/list racket/string "new-chart.rkt" "xlsx.rkt" (only-in "../rackmac-docx/office-file.rkt" office-part office-part-names office-relations part-key))
(define parts/c (hash/c string? (or/c #f bytes?)))
(provide
 (contract-out
  [put (-> parts/c string? (or/c #f bytes?) parts/c)]           ; a part has one place there, however its name is written
  [links-of (-> string? string?)]                               ; the name of a part's relationships
  [without-link (-> bytes? string? bytes?)]                     ; relationships but the one of this id
  [swept (-> bytes? parts/c parts/c parts/c)]                   ; without the parts that could be reached before a change and cannot after it
  ;; For saving. values-at: what the cells of a range hold now, or #f, as values-in has it.
  [without-leftovers (-> bytes? parts/c (-> string? (or/c #f list?)) parts/c)]
  [copies-that-stay (-> bytes? (or/c #f string?))]))

(define utf-8 string->bytes/utf-8)
(define (put parts name bytes)
  (hash-set parts (or (for/first ([n (in-hash-keys parts)] #:when (string=? (part-key n) (part-key name))) n) name) bytes))
(define (links-of name) (let ([m (regexp-match #rx"^(.*/)?([^/]*)$" name)]) (string-append (or (cadr m) "") "_rels/" (caddr m) ".rels")))
(define (without-link bs id)
  (regexp-replace (byte-pregexp (bytes-append #"(?s:<(?:[^:<> /]+:)?Relationship\\s[^>]*?\\bId=[\"']" (utf-8 (regexp-quote id)) #"[\"'][^>]*?(?:/>|>\\s*</[^>]*>))")) bs #""))
(define (file-of file parts) (book-file-file (open-book file parts)))

(define (swept file before after)
  (define (reached parts)
    (define its (file-of file parts))
    (let next ([left '("")] [seen (hash)])
      (cond [(null? left) seen]
            [else (define more (for/list ([r (in-hash-values (office-relations its (car left)))] #:unless (hash-has-key? seen (part-key (cdr r)))) (cdr r)))
                  (next (append more (cdr left)) (for/fold ([seen seen]) ([m (in-list more)]) (hash-set seen (part-key m) m)))])))
  (define now (reached after))
  (define gone (append* (for/list ([(key name) (in-hash (reached before))] #:unless (hash-has-key? now key)) (list name (links-of name)))))
  (define types (office-part (file-of file after) "[Content_Types].xml" max-large))
  (define types-now
    (for/fold ([bs types]) ([name (in-list gone)])
      (regexp-replace (byte-pregexp (bytes-append #"(?s:<(?:[^:<> /]+:)?Override\\s[^>]*?\\bPartName=[\"']/?(?i:" (utf-8 (regexp-quote (string-trim name "/" #:right? #f))) #")[\"'][^>]*?(?:/>|>\\s*</[^>]*>))")) bs #"")))
  (for/fold ([all (if (null? gone) after (put after "[Content_Types].xml" types-now))]) ([name (in-list gone)]) (put all name #f)))

;; ---- before saving ----------------------------------------------------------------------------------

(define (without-leftovers file parts values-at)
  (for/fold ([parts parts]) ([clean (in-list (list without-unused-texts without-old-values without-old-names without-old-parts))])
    (if (eq? clean without-old-values) (clean file parts values-at) (clean file parts))))

(define (sheet-paths book) (filter values (map tab-path (book-file-tabs book))))
(define (part-in book name) (office-part (book-file-file book) name max-large))
;; The part of a type that the workbook names, or #f.
(define (path-of book type) (for/first ([r (in-hash-values (book-file-relations book))] #:when (string=? (car r) type)) (cdr r)))

;; The cells name their texts by their places in one list. One that no cell has any more is emptied, and its place stays, for the ones after it.
(define text-rx #px#"<(?:[^:<> /]+:)?c\\s[^>]*?\\bt=[\"']s[\"'][^>]*>\\s*(?:<(?:[^:<> /]+:)?f(?:\\s[^>]*)?(?:(?<=/)>|>[^<]*</[^>]*>)\\s*)?<(?:[^:<> /]+:)?v(?:\\s[^>]*)?>\\s*([0-9]+)")
(define (without-unused-texts file parts)
  (define-values (before now) (values (open-book file) (open-book file parts)))
  (define list-path (path-of before "sharedStrings"))
  (define texts (and list-path (part-in now list-path)))
  (define (used book paths)
    (for*/hasheqv ([path (in-list paths)] [bs (in-value (part-in book path))] #:when bs [n (in-list (regexp-match* text-rx bs #:match-select cadr))])
      (values (string->number (bytes->string/latin-1 n)) #t)))
  (define (without all these) (for/fold ([all all]) ([n (in-hash-keys these)]) (hash-remove all n)))
  (define changed (for/hash ([name (in-hash-keys parts)]) (values (part-key name) #t)))
  (define (changed? path) (hash-has-key? changed (part-key path)))
  (define gone (if texts (without (used before (filter changed? (sheet-paths before))) (used now (filter changed? (sheet-paths now)))) (hasheqv)))
  (define unused (if (hash-empty? gone) gone (without gone (used now (filter (lambda (p) (not (changed? p))) (sheet-paths now))))))
  (cond
    [(hash-empty? unused) parts]
    [else
     (define n -1)
     (put parts list-path
          (regexp-replace* #px#"(?s:<((?:[^:<> /]+:)?)si(?:\\s[^>]*)?(?:(?<=/)>|>.*?</\\1si>))" texts
                           (lambda (all prefix)
                             (set! n (add1 n))
                             (if (hash-ref unused n #f) (bytes-append #"<" prefix #"si><" prefix #"t/></" prefix #"si>") all))))]))

;; The values that charts keep are those of the cells now, and those of other workbooks go with the last formula that used them.
(define (without-old-values file parts values-at)
  (define-values (before now) (values (open-book file) (open-book file parts)))
  (define with-charts
    (for/fold ([parts parts]) ([name (in-list (office-part-names (book-file-file now)))] #:when (regexp-match? #rx"/charts/chart[^/]*[.]xml$" (part-key name)))
      (define old (part-in now name))
      (define its (and old (chart-with-values old values-at)))
      (if (or (not its) (equal? old its)) parts (put parts name its))))
  (define book-bytes (part-in now (book-file-path now)))
  (define (uses? book n)      ; formulas name the so many-th as [n]
    (define rx (byte-regexp (utf-8 (format "\\[~a\\]" n))))
    (define file (book-file-file book))
    (for/or ([name (in-list (office-part-names file))] #:when (regexp-match? #rx"/(?:workbook|worksheets/[^/]*|charts/[^/]*|tables/[^/]*)[.]xml$" (string-append "/" (part-key name))))
      (regexp-match? rx (or (office-part file name max-large) #""))))
  (for/fold ([parts with-charts]) ([id (in-list (regexp-match* #px#"<(?:[^:<> /]+:)?externalReference\\s[^>]*?:id=[\"']([^\"']*)[\"']" book-bytes #:match-select cadr))] [n (in-naturals 1)])
    (define link (hash-ref (book-file-relations now) (bytes->string/utf-8 id #\?) #f))
    (define bs (and link (part-in now (cdr link))))
    (if (and bs (uses? before n) (not (uses? now n)))
        (put parts (cdr link) (regexp-replace #px#"(?s:<((?:[^:<> /]+:)?)sheetDataSet(?:\\s[^>]*)?(?:(?<=/)>|>.*?</\\1sheetDataSet>))" bs #""))
        parts)))

;; What a file says of itself has the names of its sheets, which Excel writes again.
(define (without-old-names file parts)
  (define-values (before now) (values (open-book file) (open-book file parts)))
  (define path (for/first ([r (in-hash-values (office-relations (book-file-file now) ""))] #:when (string=? (car r) "extended-properties")) (cdr r)))
  (define bs (and path (part-in now path)))
  (if (and bs (not (equal? (map tab-name (book-file-tabs before)) (map tab-name (book-file-tabs now)))))
      (put parts path (regexp-replace* #px#"(?s:<((?:[^:<> /]+:)?(?:HeadingPairs|TitlesOfParts))(?:\\s[^>]*)?>.*?</\\1>)" bs #""))
      parts))

;; A picture of how the first sheet looked, and the log of changes of a shared workbook.
(define (without-old-parts file parts)
  (define now (open-book file parts))
  (define (without parts owner types)
    (define links (links-of owner))
    (define ids (for/list ([(id r) (in-hash (office-relations (book-file-file now) owner))] #:when (member (car r) types)) id))
    (if (null? ids) parts (put parts links (for/fold ([bs (part-in now links)]) ([id (in-list ids)]) (without-link bs id)))))
  (define after (without (without parts "" '("thumbnail")) (book-file-path now) '("revisionHeaders" "usernames")))
  (if (eq? after parts) parts (swept file parts after)))

(define (copies-that-stay file)
  (define names (map part-key (office-part-names (book-file-file (open-book file)))))
  (define (any? rx) (ormap (lambda (n) (regexp-match? rx n)) names))
  (define its
    (append (if (any? #rx"/pivotcache/") '("a pivot table") '())
            (if (any? #rx"/model/") '("a data model") '())))
  (and (pair? its) (format "This file has ~a, which keeps a copy of its rows from before your changes until it is refreshed in Excel." (string-join its " and "))))
