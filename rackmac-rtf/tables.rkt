#lang racket/base
;; What stands before the text of an RTF file, with more in it: fonts, colours, people, styles and lists that a changed document has and the file has not (docs/RTF.md).
;; Everything that is there stays as it is. What is new goes to the end of its table, or in a new table before the text.
(require racket/contract/base racket/list racket/string "lex.rkt" "looks.rkt" "raw.rkt" "read.rkt")
(provide
 (contract-out
  [struct tables ([file rtf?] [fonts hash?] [colors hash?] [authors hash?] [more hash?] [words hash?])]
  [tables-of (-> rtf? tables?)]
  ;; The number of what is asked for, which is put in its table where it is new.
  [font-number! (-> tables? string? exact-integer?)]
  [color-number! (-> tables? string? exact-integer?)]           ; "RRGGBB"
  [author-number! (-> tables? string? exact-integer?)]
  [add-to! (-> tables? symbol? bytes? void?)]                  ; to stylesheet, listtable or listoverridetable
  [set-word! (-> tables? symbol? (or/c #f #t exact-integer?) void?)]      ; of the whole file. #f: without it. #t: without a number
  [prelude (-> tables? bytes?)]))                              ; all of the file before its text

;; fonts, colors, authors: name -> number, with the new ones. more: table -> what is new in it, the last first. words: name -> #f, #t or its number, those that change.
(struct tables (file fonts colors authors more words))
(define (tables-of r)
  (define fonts (make-hash))
  (for* ([f (in-list (sort (hash-values (rtf-fonts r)) < #:key font-number))] [name (in-value (family-of r (font-name f)))]
         ;; letters are written as Unicode, so any font will do but one of signs
         #:unless (or (eq? (font-page f) 'symbol) (hash-ref fonts name #f)))
    (hash-set! fonts name (font-number f)))
  ;; those of signs have their place too, for their letters have codes of their own
  (for ([f (in-hash-values (rtf-fonts r))]) (hash-ref! fonts (family-of r (font-name f)) (font-number f)))
  (define colors (make-hash))
  (for ([c (in-vector (rtf-colors r))] [i (in-naturals)] #:when c) (hash-ref! colors c i))
  (define authors (make-hash))
  (for ([a (in-vector (rtf-authors r))] [i (in-naturals)]) (hash-ref! authors a i))
  (tables r fonts colors authors (make-hasheq) (make-hasheq)))

(define (add-to! t name b) (hash-update! (tables-more t) name (lambda (all) (cons b all)) '()))
(define (new-ones t name) (length (hash-ref (tables-more t) name '())))
(define (font-number! t name)
  (hash-ref! (tables-fonts t) name
             (lambda ()
               (define n (add1 (for/fold ([m (highest t #px#"\\\\a?(?:db|hi|lo)?f([0-9]{1,5})(?![0-9])" 32000)]) ([v (in-hash-values (tables-fonts t))]) (max m v))))
               (add-to! t 'fonttbl (bytes-append #"{" (word 'f n) #"\\fnil\\fcharset0 " (letters->bytes (string-replace name ";" "")) #";}"))
               n)))
;; The highest number that the file has behind these words. Some files name fonts and colours that are in no table, and these must not become new ones. Numbers over `most` are none.
(define (highest t words most)
  (define bs (rtf-bytes (tables-file t)))
  (let loop ([at 0] [m 0])
    (define found (regexp-match-positions words bs at))
    (cond [found (define n (string->number (bytes->string/latin-1 (subbytes bs (car (second found)) (cdr (second found))))))
                 (loop (cdr (first found)) (if (<= n most) (max m n) m))]
          [else m])))
(define (color-number! t color)
  (hash-ref! (tables-colors t) color
             (lambda ()
               (define there (max 1 (vector-length (rtf-colors (tables-file t)))))
               (when (zero? (new-ones t 'colortbl))
                 (for ([_i (in-range there (add1 (highest t #px#"\\\\[a-z]*(?:cf|cb|highlight|pat|patraw|ulc)([0-9]{1,5})(?![0-9])" 4000)))]) (add-to! t 'colortbl #";")))
               (define n (+ there (new-ones t 'colortbl)))
               (define (part i) (string->number (substring color i (+ i 2)) 16))
               (add-to! t 'colortbl (bytes-append (word 'red (part 0)) (word 'green (part 2)) (word 'blue (part 4)) #";"))
               n)))
(define (author-number! t name)
  (hash-ref! (tables-authors t) name
             (lambda ()
               (define n (+ (max 1 (vector-length (rtf-authors (tables-file t)))) (new-ones t 'revtbl)))
               (add-to! t 'revtbl (bytes-append #"{" (letters->bytes (string-replace name ";" ",")) #";}"))
               n)))
(define (set-word! t name v) (hash-set! (tables-words t) name v))

(define (prelude t)
  (define r (tables-file t))
  (define bs (rtf-bytes r))
  (define places (rtf-places r))
  (define end (rtf-prelude-end r))
  ;; a color table with nothing in it has not even the one that a program chooses
  (define (whole name all)
    (case name
      [(fonttbl) (list #"{\\fonttbl" all #"}")]
      [(colortbl) (list #"{\\colortbl;" all #"}")]
      [(stylesheet) (list #"{\\stylesheet{\\snext0 Normal;}" all #"}")]
      [(revtbl) (list #"{\\*\\revtbl{Unknown;}" all #"}")]
      [(listtable) (list #"{\\*\\listtable" all #"}")]
      [else (list #"{\\*\\listoverridetable" all #"}")]))
  (define-values (in-tables new-tables)
    (for*/fold ([in '()] [new '()]) ([name (in-list '(fonttbl colortbl stylesheet listtable listoverridetable revtbl))] [its (in-value (hash-ref (tables-more t) name #f))] #:when its)
      (define all (apply bytes-append (reverse its)))
      (define at (hash-ref places name #f))
      (cond [(and at (<= at end))
             ;; a colour that nothing ends would be one with the next
             (define open? (and (eq? name 'colortbl) (regexp-match? #px#"\\\\(red|green|blue)[^;]*$" bs (max 0 (- at 100)) at)))
             (define first-one? (or (and (eq? name 'colortbl) (zero? (vector-length (rtf-colors r)))) (and (eq? name 'revtbl) (zero? (vector-length (rtf-authors r))))))
             (values (cons (list at at (cond [first-one? (bytes-append (if (eq? name 'colortbl) #";" #"{Unknown;}") all)] [open? (bytes-append #";" all)] [else all])) in) new)]
            [else (values in (cons (apply bytes-append (whole name all)) new))])))
  (define at-words (word-places bs end))
  (define-values (words-there words-new)
    (for/fold ([there '()] [new '()]) ([(name v) (in-hash (tables-words t))])
      (define said (cond [(not v) #""] [(eq? v #t) (word name)] [else (word name v)]))
      (cond [(hash-ref at-words name #f) => (lambda (p) (values (cons (list (car p) (cdr p) (ended said)) there) new))]
            [else (values there (cons said new))])))
  (define changes (sort (append in-tables words-there) < #:key first))
  (define out (open-output-bytes))
  (define from (for/fold ([from 0]) ([c (in-list changes)]) (write-bytes bs out from (first c)) (write-bytes (third c) out) (second c)))
  (write-bytes bs out from end)
  (define new (apply bytes-append (append (reverse new-tables) (sort words-new bytes<?))))
  (unless (zero? (bytes-length new)) (write-bytes (ended new) out))
  (get-output-bytes out))

;; name -> (from . to), of the words before the text that are in no group
(define (word-places bs end)
  (define l (make-lexer bs 0 end))
  (let loop ([depth 0] [all (hasheq)])
    (case (next! l)
      [(end) all]
      [(open) (loop (add1 depth) all)]
      [(close) (loop (sub1 depth) all)]
      [(word) (loop depth (if (= depth 1) (hash-set all (lexer-word l) (cons (lexer-from l) (lexer-to l))) all))]
      [else (loop depth all)])))
