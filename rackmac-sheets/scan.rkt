#lang racket/base
;; XML read once from front to back, without a tree: a sheet can have millions of tags (docs/SHEETS.md, section 5). For parts of a workbook
;; only: names are taken without their prefix, and what a tag is in is the reader's to know. UTF-8, which every office program writes.
(require racket/contract/base racket/unsafe/ops)
(provide
 (contract-out
  ;; open!: (name from to) for a start tag, with where its attributes stand; close!: (name after) for an end tag, also of an empty element, and the place after it; text!: (from to
  ;; raw?), the bytes between two tags, raw in a CDATA section. Either of the last two may be #f. What any of them gives is not used.
  [scan-xml (-> bytes? (-> bytes? exact-nonnegative-integer? exact-nonnegative-integer? any) (or/c #f (-> bytes? exact-nonnegative-integer? any))
                (or/c #f (-> exact-nonnegative-integer? exact-nonnegative-integer? boolean? any)) void?)]
  ;; The value of an attribute in from ... to, or #f.
  [attribute (-> bytes? exact-nonnegative-integer? exact-nonnegative-integer? bytes? (or/c #f string?))]
  [read-number (-> string? (or/c #f real?))]       ; of digits alone: what else Racket reads as a number could take for ever
  [text-between (-> bytes? exact-nonnegative-integer? exact-nonnegative-integer? boolean? string?)]))

(define-syntax-rule (at bs i) (unsafe-bytes-ref bs i))
(define-syntax-rule (is? b c) (unsafe-fx= b (char->integer c)))
(define-syntax-rule (space? b) (unsafe-fx<= b 32))
(define (refuse) (raise-user-error "This file cannot be opened: it is damaged."))

;; The first place from i on of a byte, or n.
(define (find bs i n b) (let to ([i i]) (if (or (unsafe-fx>= i n) (unsafe-fx= (at bs i) b)) i (to (unsafe-fx+ i 1)))))
;; Where the words that end something stand, or an error.
(define (end-of bs i words) (let ([m (regexp-match-positions words bs i)]) (if m (cdar m) (refuse))))

(define (scan-xml bs open! close! text!)
  (define n (bytes-length bs))
  ;; the > that ends a tag: one in an attribute's value is allowed
  (define (tag-end i)
    (let to ([i i] [quote #f])
      (when (unsafe-fx>= i n) (refuse))
      (define b (at bs i))
      (cond [quote (to (unsafe-fx+ i 1) (if (unsafe-fx= b quote) #f quote))]
            [(is? b #\>) i]
            [(or (is? b #\") (is? b #\')) (to (unsafe-fx+ i 1) b)]
            [else (to (unsafe-fx+ i 1) #f)])))
  (define (name-end i end) (let to ([i i]) (if (or (unsafe-fx>= i end) (space? (at bs i)) (is? (at bs i) #\/)) i (to (unsafe-fx+ i 1)))))
  (define (name from to) (let ([colon (find bs from to 58)]) (subbytes bs (if (unsafe-fx< colon to) (unsafe-fx+ colon 1) from) to)))
  (let next ([i 0])
    (define open (find bs i n 60))
    (when (and text! (unsafe-fx< i open)) (text! i open #f))
    (when (unsafe-fx< open n)
      (define i (unsafe-fx+ open 1))
      (when (unsafe-fx>= i n) (refuse))
      (define b (at bs i))
      (cond
        [(is? b #\?) (next (end-of bs i #rx#"[?]>"))]
        [(is? b #\!)
         (cond [(regexp-match? #rx#"^!--" bs i) (next (end-of bs (+ i 3) #rx#"-->"))]
               [(regexp-match? #rx#"^!\\[CDATA\\[" bs i)
                (define end (end-of bs (+ i 8) #rx#"\\]\\]>"))
                (when text! (text! (+ i 8) (- end 3) #t))
                (next end)]
               [else (refuse)])]              ; a DOCTYPE, which no office program writes: what it declares can grow without end
        [(is? b #\/)
         (define end (tag-end i))
         (when close! (close! (name (unsafe-fx+ i 1) (name-end (unsafe-fx+ i 1) end)) (unsafe-fx+ end 1)))
         (next (unsafe-fx+ end 1))]
        [else
         (define end (tag-end i))
         (define after-name (name-end i end))
         (define its (name i after-name))
         (define empty? (is? (at bs (unsafe-fx- end 1)) #\/))
         (open! its after-name (if empty? (unsafe-fx- end 1) end))
         (when (and empty? close!) (close! its (unsafe-fx+ end 1)))
         (next (unsafe-fx+ end 1))]))))

(define (attribute bs from to name)
  (define size (bytes-length name))
  (let next ([i from])
    (define start (let to-name ([i i]) (if (and (unsafe-fx< i to) (space? (at bs i))) (to-name (unsafe-fx+ i 1)) i)))
    (define equals (find bs start to 61))
    (define open
      (let to-quote ([i (unsafe-fx+ equals 1)])
        (cond [(unsafe-fx>= i to) #f] [(or (is? (at bs i) #\") (is? (at bs i) #\')) i] [else (to-quote (unsafe-fx+ i 1))])))
    (and open
         (let ([close (find bs (unsafe-fx+ open 1) to (at bs open))])
           (if (and (unsafe-fx>= (unsafe-fx- equals start) size)
                    (let same? ([k 0]) (or (unsafe-fx= k size) (and (unsafe-fx= (at bs (unsafe-fx+ start k)) (bytes-ref name k)) (same? (unsafe-fx+ k 1)))))
                    (let blank? ([k (unsafe-fx+ start size)]) (or (unsafe-fx= k equals) (and (space? (at bs k)) (blank? (unsafe-fx+ k 1))))))
               (text-between bs (unsafe-fx+ open 1) close #f)
               (next (unsafe-fx+ close 1)))))))

(define (text-between bs from to raw?)
  (define s (let ([s (bytes->string/utf-8 bs #\uFFFD from to)]) (if (= (find bs from to 13) to) s (regexp-replace* #rx"\r\n?" s "\n"))))      ; XML's rule for ends of lines
  (if (or raw? (= (find bs from to 38) to)) s (regexp-replace* #px"&(#[0-9]{1,8}|#x[0-9a-fA-F]{1,8}|[a-z]{2,4});" s entity)))
(define (entity all name)
  (case name
    [("amp") "&"] [("lt") "<"] [("gt") ">"] [("quot") "\""] [("apos") "'"]
    [else
     (define code (and (char=? (string-ref name 0) #\#)
                       (if (char=? (string-ref name 1) #\x) (string->number (substring name 2) 16) (string->number (substring name 1)))))
     (cond [(not code) all]
           [(and (<= code #x10FFFF) (not (<= #xD800 code #xDFFF))) (string (integer->char code))]
           [else "\uFFFD"])]))
(define (read-number s)
  (and (< 0 (string-length s) 40) (regexp-match? #px"^[-+]?(?:[0-9]+[.]?[0-9]*|[.][0-9]+)(?:[eE][-+]?[0-9]{1,3})?$" s) (string->number s)))
