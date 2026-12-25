#lang racket/base
;; A second sheet like one that a workbook has, in the bytes of its parts: with its own charts, comments and Excel tables, whose formulas are about the copy.
(require racket/contract/base racket/list racket/string "leftovers.rkt" "moved-parts.rkt" (only-in "new-comment.rkt" guid) "part-xml.rkt" (only-in "calculate.rkt" table-name table-sheet) (only-in "sheet-xml.rkt" escaped) "xlsx.rkt"
         (only-in "../rackmac-docx/office-file.rkt" office-part office-part-names office-relations part-key))
(define parts/c (hash/c string? (or/c #f bytes?)))
(provide
 (contract-out
  ;; The parts with a copy, named new, after the so many-th sheet; or in words why there can be none.
  [parts-with-copy (-> bytes? parts/c exact-nonnegative-integer? string? (or/c string? parts/c))]))

(define most 200000000)      ; bytes of a part, as it is written into a file that was read already
(define utf-8 string->bytes/utf-8)
(define (text b) (bytes->string/utf-8 b #\?))

;; What a sheet has of its own, and what both may use. All else is Excel's to copy, but a pivot table, whose cells stay as values.
(define own '("drawing" "comments" "vmlDrawing" "threadedComment" "table"))
(define shared '("hyperlink" "printerSettings" "image"))
(define left-out '("pivotTable"))

(define (parts-with-copy file parts n new)
  (define b (open-book file parts))
  (define f (book-file-file b))
  (define (part name) (office-part f name most))
  (define its (list-ref (book-file-tabs b) n))
  (define old (tab-name its))
  (define relations (office-relations f (tab-path its)))
  (define types (part "[Content_Types].xml"))
  (cond
    [(not (and (tab-path its) (part (tab-path its)) (eq? (tab-kind its) 'sheet))) "This sheet can only be copied in Excel."]
    [(for/or ([r (in-hash-values relations)]) (not (member (car r) (append own shared left-out)))) "This sheet has buttons or other things that can only be copied in Excel."]
    [else
     (define taken (make-hash (map (lambda (name) (cons (part-key name) #t)) (office-part-names f))))
     (define (free name)
       (define-values (stem end) (let ([m (regexp-match #px"^(.*?)[0-9]*([.][^./]*)$" name)]) (values (cadr m) (caddr m))))
       (define its (for/first ([k (in-naturals 1)] #:unless (hash-ref taken (part-key (format "~a~a~a" stem k end)) #f)) (format "~a~a~a" stem k end)))
       (hash-set! taken (part-key its) #t)
       its)
     ;; the tables get names of their own, which the formulas of the copy use
     (define table-names (map (lambda (t) (string-downcase (table-name t))) (read-tables b)))
     (define renamed
       (for/fold ([all '()] [names table-names] #:result all) ([t (in-list (read-tables b))] #:when (= (table-sheet t) n))
         (define name (for/first ([k (in-naturals 2)] #:unless (member (format "~a_~a" (string-downcase (table-name t)) k) names)) (format "~a_~a" (table-name t) k)))
         (values (cons (cons (table-name t) name) all) (cons (string-downcase name) names))))
     (define table-id (box (apply max 0 (for*/list ([name (in-list (office-part-names f))] #:when (regexp-match? #rx"/tables/" name) [m (in-value (regexp-match #px#"<(?:[^:<> /]+:)?table\\s[^>]*?\\sid=[\"']([0-9]+)[\"']" (or (part name) #"")))] #:when m)
                                          (string->number (text (cadr m)))))))
     (define threads (append* (for/list ([r (in-hash-values relations)] #:when (string=? (car r) "threadedComment")) (regexp-match* #px#"\\sid=[\"']([{][^\"']*[}])[\"']" (or (part (cdr r)) #"") #:match-select cadr))))
     (define ids (for/hash ([id (in-list threads)]) (values id (utf-8 (guid (string-append new (text id)))))))

     (define (changed name type bs)
       (define about-copy (if (regexp-match? #rx"[.]xml$" (part-key name)) (sheet-renamed bs old new) bs))
       (define with-tables (for/fold ([bs about-copy]) ([t (in-list renamed)]) (table-renamed bs (car t) (cdr t))))
       (case type
         [("table")
          (set-box! table-id (add1 (unbox table-id)))
          (define tag-rx #px#"<(?:[^:<> /]+:)?table\\s[^>]*>")
          (regexp-replace tag-rx with-tables
                          (lambda (tag)
                            (define with-id (regexp-replace #px#"(\\sid=)[\"'][0-9]+[\"']" tag (lambda (_all before) (bytes-append before #"\"" (utf-8 (number->string (unbox table-id))) #"\""))))
                            (regexp-replace* #px#"(\\s(?:name|displayName)=)(?:\"([^\"]*)\"|'([^']*)')" with-id
                                             (lambda (all before a b) (let ([now (assoc (text (or a b)) renamed string-ci=?)]) (if now (bytes-append before #"\"" (utf-8 (cdr now)) #"\"") all))))))]
         [("comments" "threadedComment") (for/fold ([bs with-tables]) ([(id now) (in-hash ids)]) (regexp-replace* (regexp-quote id) bs now))]
         [else with-tables]))

     ;; name's part again under another name, with all that it alone leads to; -> the parts
     (define copies (make-hash))
     (define (copied! all name type)
       (define bs (part name))
       (cond
         [(or (not bs) (hash-ref copies (part-key name) #f)) all]
         [else
          (define to (free name))
          (hash-set! copies (part-key name) to)
          (define with-it (put all to (changed name type bs)))
          (define links (part (links-of name)))
          (define with-types (put with-it "[Content_Types].xml" (or (typed-like (hash-ref with-it "[Content_Types].xml" types) name to) types)))
          (define-values (done now)
            (for/fold ([all with-types] [links links]) ([(id r) (in-hash (if links (office-relations f name) (hash)))] #:unless (member (car r) shared))
              (define next (copied! all (cdr r) (car r)))
              (define target (hash-ref copies (part-key (cdr r)) #f))
              (values next (if target (link-changed links id target) links))))
          (if now (put done (links-of to) now) done)]))
     (define path (tab-path its))
     (define with-sheet
       (let* ([to (free path)] [links (part (links-of path))])
         (hash-set! copies (part-key path) to)
         (define-values (all now)
           (for/fold ([all (put parts "[Content_Types].xml" (or (typed-like types path to) types))] [links links]) ([(id r) (in-hash relations)] #:unless (member (car r) shared))
             (cond
               [(member (car r) left-out) (values all (without-link links id))]
               [else
                (define next (copied! all (cdr r) (car r)))
                (define target (hash-ref copies (part-key (cdr r)) #f))
                (values next (if target (link-changed links id target) links))])))
         (define bs
           ;; what may be there once only: which sheet is selected, and the name that macros use
           (regexp-replace #px#"(<(?:[^:<> /]+:)?sheetPr[^>]*?)\\scodeName=(?:\"[^\"]*\"|'[^']*')"
                           (regexp-replace* #px#"\\stabSelected=(?:\"[^\"]*\"|'[^']*')" (changed path "worksheet" (part path)) #"") #"\\1"))
         (define with-it (put all to bs))
         (if now (put with-it (links-of to) now) with-it)))
     (define to (hash-ref copies (part-key path)))

     ;; the workbook's list, where names that are one sheet's alone count the sheets
     (define book-path (book-file-path b))
     (define book-bytes (part book-path))
     (define elements (regexp-match* sheet-tag book-bytes))
     (define number (add1 (apply max 0 (for/list ([e (in-list elements)]) (let ([m (regexp-match #px#"\\ssheetId=[\"']([0-9]+)[\"']" e)]) (if m (string->number (text (cadr m))) 0))))))
     (define-values (links id) (one-more-link (part (links-of book-path)) (type-like (part (links-of book-path)) "worksheet") to))
     (define element
       (let* ([e (list-ref elements n)]
              [e (regexp-replace #px#"(\\sname=)(?:\"[^\"]*\"|'[^']*')" e (lambda (_all before) (bytes-append before #"\"" (utf-8 (escaped new)) #"\"")))]
              [e (regexp-replace #px#"(\\ssheetId=)(?:\"[^\"]*\"|'[^']*')" e (lambda (_all before) (bytes-append before #"\"" (utf-8 (number->string number)) #"\"")))])
         (regexp-replace #px#"(\\s[^\\s:=]+:id=)(?:\"[^\"]*\"|'[^']*')" e (lambda (_all before) (bytes-append before #"\"" id #"\"")))))
     (define with-element (with-tab book-bytes n (lambda (e) (bytes-append e element))))
     (define (later number) (let ([k (string->number (text number))]) (utf-8 (number->string (if (> k n) (add1 k) k)))))
     (define counted (regexp-replace* #px#"(\\s(?:localSheetId|activeTab|firstSheet)=[\"'])([0-9]+)" with-element (lambda (_all before number) (bytes-append before (later number)))))
     (define named
       (regexp-replace* (byte-pregexp (bytes-append #"(?s:<((?:[^:<> /]+:)?definedName)\\s[^>]*?\\blocalSheetId=[\"']" (utf-8 (number->string n)) #"[\"'][^>]*>.*?</\\1>)")) counted
                        (lambda (all _tag)
                          (bytes-append all (sheet-renamed (regexp-replace #px#"(\\slocalSheetId=[\"'])[0-9]+" all (lambda (_all before) (bytes-append before (utf-8 (number->string (add1 n)))))) old new)))))
     (put (put with-sheet book-path named) (links-of book-path) links)]))

;; A table's name in formulas, but not in the words that they hold.
(define (table-renamed bs old new)
  (define rx (pregexp (string-append "\"[^\"]*\"|'[^']*'|(?<![\\w.\\\\])(?i:" (regexp-quote old) ")(?![\\w.!(])")))
  (formulas-changed bs (lambda (f) (regexp-replace* rx f (lambda (all) (if (string-ci=? all old) new all))))))
