#lang racket/base
;; .doc files, of Word 97 to 2003 ([MS-DOC]) as .docx: what Rackmac shows and changes is one format, and this makes it from the other.
;;
;; The text of an old file lies in pieces, in the order that a table says. What it looks like is said by places in the file, on pages of 512 bytes, for
;; runs of letters and for paragraphs. A paragraph ends with a break, and a cell and a row of a table with a sign of their own; fields and
;; notes are signs in the text too.
;;
;; Every number is somebody else's. Each page is read once, whatever points at it, and a place outside the file raises exn:fail:user.
(require racket/contract/base racket/list racket/string "../rackmac-compound/main.rkt" "../rackmac-compound/numbers.rkt" "doc-drawings.rkt" "doc-parts.rkt" "settings.rkt" "write-docx.rkt")
(provide (contract-out
          [doc->docx (-> bytes? (or/c bytes? string?))]))      ; a string says for the person why not

(define most-letters 4000000)
(define most-notes 10000)

(define (doc->docx bs)
  (with-handlers ([exn:fail:user? exn-message])
    (cond
      [(regexp-match? #rx#"^PK\3\4" bs) bs]                     ; one of today's with an old name
      [(regexp-match? #rx#"^{\\\\rtf" bs) "This is an RTF file with the name of a .doc file. Give it a name that ends in .rtf, and it opens."]
      [(regexp-match? #px#"^\\s*(?i:<(?:!doctype|html|[?]xml))" bs) "This is a web page with the name of a .doc file. Give it a name that ends in .html, and it opens."]
      [(not (compound-file? bs)) "This is not a .doc file, or it is from a program older than Word 97."]
      [else (let ([c (open-compound bs)]) (if (string? c) c (convert c)))])))

(define (convert c)
  (define document-node (node-at c '("WordDocument")))
  (cond
    [(or (node-at c '("EncryptedPackage")) (node-at c '("EncryptionInfo"))) "This document needs a password. Rackmac cannot open it."]
    [(not document-node) "This is not a .doc file, though it may be another Office file."]
    [else
     (define main (read-stream c document-node))
     (when (< (bytes-length main) 1024) (raise-user-error "This file is damaged."))
     (define flags (u16 main 10))
     (define table-node (node-at c (list (if (bitwise-bit-set? flags 9) "1Table" "0Table"))))
     (cond
       [(or (not (= (u16 main 0) #xA5EC)) (< (u16 main 2) #xC1)) "This document is from a Word before Word 97. Rackmac cannot read it."]
       [(bitwise-bit-set? flags 8) "This document needs a password. Rackmac cannot open it."]
       [(not table-node) (raise-user-error "This file is damaged.")]
       [else
        (define data (node-at c '("Data")))
        (write-document (read-parts main (read-stream c table-node) (if data (read-stream c data) #"")))])]))

;; ---- the text ---------------------------------------------------------------------------------------

(define (read-parts main table data)
  (define f (file main table data))
  (define pieces (read-pieces f))
  (define letters (read-runs f 12 read-letter-page))
  (define paragraphs (read-runs f 13 read-paragraph-page))
  (define names (list->vector (read-names f 51 #t)))      ; whose changes are tracked
  (define counts (for/list ([at '(76 80 84 88 92 96 100 104)]) (u32 main at)))
  (define all (apply max 0 (map piece-to pieces)))
  (when (> all most-letters) (raise-user-error "This document is too long to be shown here."))
  (define (from-start n) (min all (apply + (take counts n))))
  (define (blocks n) (text-blocks f pieces letters paragraphs names (from-start n) (from-start (add1 n))))
  (define (notes which ref texts size)
    (define begins (list->vector (map car (read-places f texts 0))))
    (define base (from-start which))
    (define end (from-start (add1 which)))
    (for/fold ([left pieces] [found '()] #:result (reverse found)) ([at (in-list (read-places f ref size))] [k (in-range most-notes)])
      (define (place i) (min end (+ base (if (< i (vector-length begins)) (vector-ref begins i) (- end base)))))
      ;; their texts follow one another, so no piece is looked at again for the next
      (define here (dropf left (lambda (p) (<= (piece-to p) (place k)))))
      (values here (cons (cons (car at) (text-blocks f here letters paragraphs names (place k) (place (add1 k)))) found))))
  (define (comments)
    (define authors (list->vector (read-authors f)))
    (define ranges (read-comment-ranges f))
    (define dates (read-comment-dates f))
    (for/list ([n (in-list (notes 4 4 5 30))] [said (in-list (read-places f 4 30))] [i (in-naturals)])
      (define at (cdr said))
      (define who (u16 table (+ at 20)))
      (define range (hash-ref ranges (u32 table (+ at 26)) #f))
      (comment (car n) (and range (car range)) (and range (cdr range)) (if (< who (vector-length authors)) (vector-ref authors who) "Unknown")
               (utf-16->string table (+ at 2) (+ at 2 (* 2 (min 9 (u16 table at))))) (and (< i (vector-length dates)) (vector-ref dates i)) (cdr n))))
  ;; Headers and footers: the lines above notes first, then six of each section. One that says nothing is as that of the section before.
  (define (sections)
    (define places (list->vector (map car (read-places f 11 0))))
    (define base (from-start 2))
    (define last-one (from-start 3))
    (define-values (all _pieces)
      (for/fold ([all '()] [left pieces]) ([its (in-list (read-sections f (from-start 1)))] [n (in-naturals 1)])
        (define-values (stories rest-pieces)
          (for/fold ([stories '()] [left left]) ([kind (in-list '((w:headerReference . "even") (w:headerReference . "default") (w:footerReference . "even") (w:footerReference . "default")
                                                                  (w:headerReference . "first") (w:footerReference . "first")))]
                                                 [i (in-naturals (* 6 n))]
                                                 #:when (< (add1 i) (vector-length places)))
            (define from (min last-one (+ base (vector-ref places i))))
            (define to (min last-one (+ base (vector-ref places (add1 i)))))
            (define here (dropf left (lambda (p) (<= (piece-to p) from))))
            ;; each ends with a break more than it has
            (values (if (< (add1 from) to) (cons (story (car kind) (cdr kind) (text-blocks f here letters paragraphs names from (sub1 to))) stories) stories) here)))
        (values (cons (section (car its) (cdr its) (reverse stories)) all) rest-pieces)))
    (reverse all))
  ;; The words in shapes, by the number of the shape: those of the text (which 6) or of headers (which 7). part: of the table.
  (define (boxes which part all)
    (define base (from-start which))
    (define end (from-start (add1 which)))
    (define said (take-up-to (read-places f part 22) most-notes))
    (for/fold ([all all] [left pieces] #:result all) ([s (in-list said)] [next (in-list (if (null? said) '() (cdr said)))])
      (define-values (from to) (values (min end (+ base (car s))) (min end (+ base (car next)))))
      (define here (dropf left (lambda (p) (<= (piece-to p) from))))
      (values (if (< (add1 from) to) (hash-set all (u32 table (+ (cdr s) 14)) (text-blocks f here letters paragraphs names from (sub1 to))) all) here)))
  (define foot (notes 1 2 3 2))
  (define end-notes (notes 5 46 47 2))
  (define (inline r) (let ([place (hash-ref (run-looks r) 'drawing #f)]) (and place (read-inline f place (run-looks r)))))
  (document-parts (blocks 0) (read-styles f) (read-usual-font f) (read-lists f) (read-overrides f) (read-names f 15 #f)
                  (map cdr foot) (map cdr end-notes) (map car foot) (map car end-notes) (comments) (sections) (read-even-pages? f) (read-floating f (from-start 2)) (boxes 6 56 (boxes 7 58 (hasheqv))) inline))

;; Each paragraph from one place in the text to another, as (paragraph runs settings style end), end the letter that ends it.
(define (text-blocks f pieces letters paragraphs names from to)
  (define done '())
  (define runs '())
  (define (end! code at at-place mark-looks)
    (define its (paragraph-at paragraphs at-place))
    (define own (read-paragraph-settings (cdr its)))
    (define settings (cond [(hash-ref own 'elsewhere #f) => (lambda (place) (let ([more (from-data f place)]) (for/fold ([h own]) ([(k v) (in-hash (read-paragraph-settings more))]) (hash-set h k v))))] [else own]))
    (define columns (and (hash-ref settings 'row-end #f)
                         (or (table-columns (cdr its)) (cond [(hash-ref own 'elsewhere #f) => (lambda (place) (table-columns (from-data f place)))] [else #f]))))
    (set! done (cons (paragraph (reverse runs) settings (car its) code at mark-looks columns) done))
    (set! runs '()))
  (for ([p (in-list pieces)] #:break (>= (piece-from p) to) #:when (> (piece-to p) from))
    (define step (if (piece-wide? p) 2 1))
    (define (place at) (+ (piece-place p) (* step (- at (piece-from p)))))
    (define last-one (min to (piece-to p)))
    (let loop ([at (max from (piece-from p))])
      (when (< at last-one)
        (define-values (looks end) (looks-at letters (place at)))
        (define its-end (min last-one (max (add1 at) (+ at (quotient (- end (place at)) step)))))
        (define s (piece-text f p at its-end))
        (define its (let ([h (read-letter-settings looks)]) (with-names (if (piece-changes p) (for/fold ([h h]) ([(k v) (in-hash (read-letter-settings (piece-changes p)))]) (hash-set h k v)) h) names)))
        ;; cut where a paragraph ends
        (for/fold ([start 0] #:result (when (< start (string-length s)) (set! runs (cons (run (substring s start) its (+ at start)) runs))))
                  ([ch (in-string s)] [i (in-naturals)] #:when (or (memv ch '(#\return #\u7)) (and (eqv? ch #\page) (paragraph-ends-at? paragraphs (place (+ at i)) (place (+ at i 1))))))
          (when (< start i) (set! runs (cons (run (substring s start i) its (+ at start)) runs)))
          (end! ch (+ at i) (place (+ at i)) its)
          (add1 i))
        (loop its-end))))
  (unless (null? runs) (end! #\return #f #f (hasheq)))
  (reverse done))
(define (paragraph-ends-at? paragraphs from to) (let-values ([(r _next) (find-run paragraphs from)]) (and r (= (vector-ref r 1) to))))
(define (with-names h names)
  (define (named h key) (if (hash-ref h key #f) (hash-set h key (let ([i (hash-ref h key)]) (if (< i (vector-length names)) (vector-ref names i) "Unknown"))) h))
  (named (named h 'inserted-by) 'deleted-by))
