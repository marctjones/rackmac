#lang racket/base
;; A sheet's part of a workbook as bytes that can be changed in places: what is before its rows, each row, and what is after them. What is not changed
;; stays as it is written, byte for byte. Rows and columns count from 0.
(require racket/contract/base racket/list racket/string "references.rkt" "scan.rkt" "sheet.rkt" "formula.rkt")
(define index/c exact-nonnegative-integer?)
(provide
 (contract-out
  ;; prefix: what stands before the names of its elements, such as "x:". rows: in order.
  [struct sheet-xml ([head bytes?] [rows (vectorof row-xml? #:flat? #t)] [tail bytes?] [prefix bytes?])]
  [struct row-xml ([number index/c] [bytes bytes?])]          ; the whole element, which says its number
  [bytes->sheet-xml (-> bytes? sheet-xml?)]
  [sheet-xml->bytes (-> sheet-xml? bytes?)]
  [struct cell-xml ([column index/c] [bytes bytes?])]
  ;; Another row from one, or from none, by a procedure of its cells in order. number: where it stands now.
  [row-with (-> sheet-xml? (or/c #f row-xml?) index/c (-> (listof cell-xml?) (listof cell-xml?)) row-xml?)]
  [row-cells (-> row-xml? (listof cell-xml?))]
  [cell-xml-style (-> cell-xml? index/c)]
  [row-without-height (-> row-xml? (or/c #f row-xml?))]       ; #f when a person has set the height
  [attribute-of (-> bytes? bytes? (or/c #f string?))]          ; of the element that these bytes begin with
  [row-with-hidden (-> sheet-xml? (or/c #f row-xml?) index/c boolean? row-xml?)]      ; the row of this number, or one that is not there yet, hidden or not
  [row-empty? (-> row-xml? boolean?)]                         ; it says nothing but its number
  [cell->xml (-> bytes? index/c cell? (or/c #f cell-xml?))]   ; with the prefix, for a row; #f for one with nothing to say
  [cell-xml-in-row (-> cell-xml? index/c index/c cell-xml?)]  ; the same at another place
  [cell-xml-with-formula (-> cell-xml? (-> string? string?) (-> string? string?) cell-xml?)]      ; its formula's text and the range that it fills, changed
  [cell-xml-unshared (-> cell-xml? string? cell-xml?)]        ; with a formula's text of its own
  [cell-xml-without-value (-> cell-xml? cell-xml?)]
  [cell-xml-with-value (-> bytes? cell-xml? (or/c real? string? symbol?) cell-xml?)]      ; with the prefix; another result of its formula, which stays as it is written
  [cell-xml-shares (-> cell-xml? (values (or/c #f bytes?) boolean?))]                     ; the number of the shared formula that it has, and whether it holds its text
  [cell-xml-with-style (-> cell-xml? index/c cell-xml?)]
  [has-formula? (-> (or/c row-xml? cell-xml?) boolean?)]
  [escaped (-> string? string?)] [unescaped (-> string? string?)]))

(struct sheet-xml (head rows tail prefix))
(struct row-xml (number bytes) #:authentic)
(struct cell-xml (column bytes) #:authentic)

(define (refuse) (raise-user-error "This sheet cannot be changed here: its rows are not in the order that Excel writes them."))
(define (start-of bs i) (let back ([i i]) (if (= (bytes-ref bs i) 60) i (back (sub1 i)))))      ; the < before a place in a tag

(define (bytes->sheet-xml bs)
  (define-values (head-end tail-start prefix empty?) (values #f #f #"" #f))
  (define-values (rows number start says?) (values '() -1 0 #f))
  (scan-xml bs
            (lambda (name from to)
              (case name
                [(#"sheetData")
                 (define open (start-of bs from))
                 (set! prefix (cadr (regexp-match #rx#"^<([^:> /]*:)?" bs open)))
                 (set! prefix (or prefix #""))
                 (set! empty? (= (bytes-ref bs to) 47))
                 (set! head-end (if empty? open (add1 to)))]
                [(#"row")
                 (define r (attribute bs from to #"r"))
                 (define n (and r (read-number r)))
                 (define now (if (and (exact-integer? n) (positive? n)) (sub1 n) (add1 number)))
                 (unless (> now number) (refuse))
                 (set! number now)
                 (set! says? (and r #t))
                 (set! start (start-of bs from))]))
            (lambda (name after)
              (case name
                [(#"sheetData") (set! tail-start (if empty? after (start-of bs (sub1 after))))]
                [(#"row") (define its (subbytes bs start after))
                          (set! rows (cons (row-xml number (if says? its (with-attribute its #"r" (number->bytes (add1 number))))) rows))]))
            #f)
  (unless (and head-end tail-start) (refuse))
  (define tag (bytes-append prefix #"sheetData>"))
  (sheet-xml (if empty? (bytes-append (subbytes bs 0 head-end) #"<" tag) (subbytes bs 0 head-end))
             (list->vector (reverse rows))
             (if empty? (bytes-append #"</" tag (subbytes bs tail-start)) (subbytes bs tail-start))
             prefix))
(define (sheet-xml->bytes s)
  (define out (open-output-bytes))
  (write-bytes (sheet-xml-head s) out)
  (for ([r (in-vector (sheet-xml-rows s))]) (write-bytes (row-xml-bytes r) out))
  (write-bytes (sheet-xml-tail s) out)
  (get-output-bytes out #t))
(define (number->bytes n) (string->bytes/latin-1 (number->string n)))

;; The first tag of bs with this attribute, in place of the one it had.
(define patterns (make-hash))      ; one for each name, as it is asked of every cell
(define (with-attribute bs name value)
  (define end (cdar (regexp-match-positions #rx#"^<[^>]*>" bs)))
  (define tag (subbytes bs 0 end))
  (define its (bytes-append name #"=\"" value #"\""))
  (define has (hash-ref! patterns name (lambda () (byte-pregexp (bytes-append #"([[:space:]])" name #"=(?:\"[^\"]*\"|'[^']*')")))))
  (bytes-append (if (regexp-match? has tag)
                    (regexp-replace has tag (lambda (_all space) (bytes-append space its)))
                    (regexp-replace #rx#"^<[^ \t\r\n/>]+" tag (lambda (all) (bytes-append all #" " its))))
                (subbytes bs end)))
(define (without-attribute tag name) (regexp-replace (byte-pregexp (bytes-append #"[[:space:]]+" name #"=(?:\"[^\"]*\"|'[^']*')")) tag #""))

;; ---- a row ------------------------------------------------------------------------------------------

;; Its first tag, its cells, and what comes after them.
(define (row-parts r)
  (define bs (row-xml-bytes r))
  (define tag-end (cdar (regexp-match-positions #rx#"^<[^>]*>" bs)))
  (define empty? (= (bytes-ref bs (- tag-end 2)) 47))
  (define-values (start column cells last-end) (values 0 -1 '() tag-end))
  (scan-xml bs
            (lambda (name from to)
              (when (equal? name #"c")
                (define place (let ([r (attribute bs from to #"r")]) (and r (regexp-match #px"^[$]?([A-Za-z]{1,3})[$]?[0-9]+$" r))))
                (define now (if place (letters->column (cadr place)) (add1 column)))
                (unless (> now column) (refuse))
                (set! column now)
                (set! start (start-of bs from))))
            (lambda (name after)
              (when (equal? name #"c")
                (set! cells (cons (cell-xml column (subbytes bs start after)) cells))
                (set! last-end after)))
            #f)
  (values (if empty? (bytes-append (subbytes bs 0 (- tag-end 2)) #">") (subbytes bs 0 tag-end))
          (reverse cells)
          (if empty? #f (subbytes bs last-end))))
(define (row-cells r) (let-values ([(_tag cells _rest) (row-parts r)]) cells))
(define (row-empty? r)
  (define-values (tag cells rest) (row-parts r))
  (and (null? cells) (regexp-match? #px#"^<[^ >]+(?:\\s+(?:r|spans)=\"[^\"]*\")*\\s*>$" tag) (or (not rest) (regexp-match? #px#"^\\s*</[^>]*>$" rest))))

(define (cell-xml-style c)
  (define m (regexp-match #px#"^<[^>]*\\ss=[\"']([0-9]+)[\"']" (cell-xml-bytes c)))
  (if m (string->number (bytes->string/latin-1 (cadr m))) 0))

(define (row-with s r number change)
  (define name (bytes-append (sheet-xml-prefix s) #"row"))
  (define-values (tag cells rest) (if r (row-parts r) (values (bytes-append #"<" name #">") '() #f)))
  (define moved? (not (and r (= (row-xml-number r) number))))
  (define now (change cells))
  (row-xml number
           (apply bytes-append (with-attribute (without-attribute tag #"spans") #"r" (number->bytes (add1 number)))
                  (append (for/list ([c (in-list now)]) (cell-xml-bytes (if moved? (cell-xml-in-row c number (cell-xml-column c)) (says-place c number))))
                          (list (or rest (bytes-append #"</" name #">")))))))
(define (row-without-height r)
  (define-values (number bytes) (values (row-xml-number r) (row-xml-bytes r)))
  (define tag (car (regexp-match #rx#"^<[^>]*>" bytes)))
  (and (not (regexp-match? #px#"\\scustomHeight=[\"'](?:1|true)[\"']" tag))
       (row-xml number (bytes-append (without-attribute (without-attribute tag #"ht") #"customHeight") (subbytes bytes (bytes-length tag))))))
(define (row-with-hidden s r number hidden?)
  (define bytes (if r (row-xml-bytes r) (bytes-append #"<" (sheet-xml-prefix s) #"row r=\"" (number->bytes (add1 number)) #"\"/>")))
  (define end (cdar (regexp-match-positions #rx#"^<[^>]*>" bytes)))
  (define tag (subbytes bytes 0 end))
  (define shown (without-attribute (regexp-replace #px#"\\sht=[\"']0(?:[.]0*)?[\"']" tag #"") #"hidden"))      ; one without a height does not show either
  (row-xml number (bytes-append (if hidden? (with-attribute shown #"hidden" #"1") shown) (subbytes bytes end))))
(define (says-place c row) (if (regexp-match? #px#"^<[^>]*\\sr=" (cell-xml-bytes c)) c (cell-xml-in-row c row (cell-xml-column c))))
(define (cell-xml-in-row c row column)
  (cell-xml column (with-attribute (cell-xml-bytes c) #"r" (string->bytes/latin-1 (string-append (column->letters column) (number->string (add1 row)))))))

;; ---- a cell -----------------------------------------------------------------------------------------

(define (has-formula? x) (regexp-match? #px#"<(?:[^:<> ]+:)?f[ />\r\n\t]" (if (row-xml? x) (row-xml-bytes x) (cell-xml-bytes x))))

(define formula-element #px#"<((?:[^:<> /]+:)?)f((?:\\s[^>]*?)?)(?:/>|>([^<]*)</[^>]*>)")
(define (cell-xml-with-formula c text range)
  (cell-xml (cell-xml-column c)
            (regexp-replace formula-element (cell-xml-bytes c)
                            (lambda (_all prefix attributes its)
                              (define now (regexp-replace #px#"(\\sref=\")([^\"]*)\"" attributes
                                                          (lambda (_all before r) (bytes-append before (string->bytes/utf-8 (range (bytes->string/utf-8 r #\?))) #"\""))))
                              (bytes-append #"<" prefix #"f" now
                                            (if its (bytes-append #">" (string->bytes/utf-8 (escaped (text (unescaped (bytes->string/utf-8 its #\?))))) #"</" prefix #"f>") #"/>"))))))
(define (cell-xml-unshared c text)
  (cell-xml (cell-xml-column c)
            (regexp-replace formula-element (cell-xml-bytes c) (lambda (_all prefix _attributes _its) (bytes-append #"<" prefix #"f>" (string->bytes/utf-8 (escaped text)) #"</" prefix #"f>")))))
(define (cell-xml-without-value c)
  (cell-xml (cell-xml-column c) (regexp-replace #px#"<(?:[^:<> /]+:)?v(?:\\s[^>]*)?(?:/>|>[^<]*</[^>]*>)" (cell-xml-bytes c) #"")))

(define (cell-xml-with-style c style) (cell-xml (cell-xml-column c) (with-attribute (cell-xml-bytes c) #"s" (number->bytes style))))

(define (cell-xml-shares c)
  (define m (regexp-match formula-element (cell-xml-bytes c)))
  (define its (and m (regexp-match? #px#"\\st=[\"']shared[\"']" (caddr m)) (regexp-match #px#"\\ssi=[\"']([0-9]+)[\"']" (caddr m))))
  (values (and its (cadr its)) (and its (cadddr m) (not (equal? (cadddr m) #"")))))
(define (cell-xml-with-value prefix c v)
  (define-values (type value) (type-and-value (bytes->string/latin-1 prefix) v #t))
  (define bs (cell-xml-bytes c))
  (define tag (without-attribute (car (regexp-match #rx#"^<[^>]*>" bs)) #"t"))
  (define name (cadr (regexp-match #px#"^<([^\\s/>]+)" tag)))
  (define formula (car (regexp-match formula-element bs)))
  (cell-xml (cell-xml-column c)
            (bytes-append (regexp-replace #px#"\\s*/?>$" tag (lambda (_) (bytes-append (string->bytes/latin-1 type) #">"))) formula (string->bytes/utf-8 value) #"</" name #">")))

;; What a cell's t attribute says, with the space before it, and the element of its value.
(define (type-and-value p v formula?)
  (define (e name inside) (string-append "<" p name ">" inside "</" p name ">"))
  (values
   (cond [(symbol? v) (case v [(TRUE FALSE) " t=\"b\""] [(?) ""] [else " t=\"e\""])]
         [(string? v) (if formula? " t=\"str\"" " t=\"inlineStr\"")]
         [else ""])
   (cond [(or (not v) (eq? v '?)) ""]
         [(real? v) (e "v" (number->xml v))]
         [(symbol? v) (e "v" (case v [(TRUE) "1"] [(FALSE) "0"] [else (escaped (symbol->string v))]))]
         [formula? (e "v" (escaped (coded v)))]
         [else (string-append "<" p "is><" p "t xml:space=\"preserve\">" (escaped (coded v)) "</" p "t></" p "is>")])))

(define (cell->xml prefix row c)
  (define-values (v f) (values (cell-value c) (cell-formula c)))
  (define p (bytes->string/latin-1 prefix))
  (define-values (type value) (type-and-value p v (and f #t)))
  (define style (cell-style c))
  (and (or v f (positive? style))
       (cell-xml (cell-column c)
                 (string->bytes/utf-8
                  (string-append "<" p "c r=\"" (column->letters (cell-column c)) (number->string (add1 row)) "\"" (if (zero? style) "" (format " s=\"~a\"" style)) type
                                 (if (or f (not (string=? value ""))) (string-append ">" (if f (string-append "<" p "f>" (escaped (formula->string f)) "</" p "f>") "") value "</" p "c>") "/>"))))))
(define (number->xml v)
  (cond [(exact-integer? v) (number->string v)]
        [else (define f (exact->inexact v))
              (if (and (= f (round f)) (< (abs f) 1e15)) (number->string (inexact->exact f)) (number->string f))]))

;; What XML cannot have is written as _x0001_, and so a text that looks like that is written with the _ in the same way.
(define (coded s)
  (regexp-replace* #px"[\u0001-\u0008\u000B\u000C\r\u000E-\u001F\uFFFE\uFFFF]" (regexp-replace* #px"_(?=x[0-9A-Fa-f]{4}_)" s "_x005F_")
                   (lambda (c) (string-append "_x" (string-upcase (substring (number->string (+ #x10000 (char->integer (string-ref c 0))) 16) 1)) "_"))))
(define (escaped s) (string-replace (string-replace (string-replace (string-replace s "&" "&amp;") "<" "&lt;") ">" "&gt;") "\"" "&quot;"))
(define (unescaped s) (let ([b (string->bytes/utf-8 s)]) (text-between b 0 (bytes-length b) #f)))
(define (attribute-of e name)
  (define m (regexp-match (byte-pregexp (bytes-append #"^[^>]*?\\s" name #"=(?:\"([^\"]*)\"|'([^']*)')")) e))
  (and m (string->immutable-string (unescaped (bytes->string/utf-8 (or (cadr m) (caddr m)) #\?)))))
