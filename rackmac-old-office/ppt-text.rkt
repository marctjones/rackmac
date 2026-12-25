#lang racket/base
;; The words of .ppt files as flowing text ([MS-PPT] 2.9), with the looks that rackmac-pptx/text.rkt describes. A look is said by a master for each kind of
;; text and each of five levels, and then by the text itself, for so many letters.
(require racket/list racket/string "../rackmac-compound/numbers.rkt" "../rackmac-flow/main.rkt" "../rackmac-docx/signs.rkt" "../rackmac-docx/symbols.rkt" (only-in "../rackmac-pptx/text.rkt" numbered))
(provide read-levels usual-levels text-blocks (struct-out words) color-of)

;; text: its paragraphs end with a return. style, ruler: bytes or #f. numbers: of each paragraph run, (cons kind first) or #f. links: (list from to address).
;; fields: place -> what stands there.
(struct words (text style ruler numbers links fields))

;; A colour of a text, or of a shape: red, green, blue, and which of the scheme's it is instead. scheme: a vector of eight.
(define (color-of r g b which scheme)
  (cond [(< which 8) (vector-ref scheme which)]
        [(= which 254) (hex r g b)]
        [else #f]))
(define (hex . parts) (apply string-append "#" (for/list ([n (in-list parts)]) (let ([s (number->string n 16)]) (if (< n 16) (string-append "0" s) s)))))

;; What a paragraph is said to be, from i on: a hash, and where it ends. The mask says which of these are there, always in this order.
(define (read-paragraph bs i scheme fonts)
  (define mask (u32 bs i))
  (define at (+ i 4))
  (define h (hasheq))
  (define (on? . bits) (ormap (lambda (b) (bitwise-bit-set? mask b)) bits))
  (define (take! n) (begin0 at (set! at (+ at n))))
  (define (say! key v) (set! h (hash-set h key v)))
  (when (on? 0 1 2 3)
    (define flags (u16 bs (take! 2)))
    (when (on? 0) (say! 'bullet? (bitwise-bit-set? flags 0)))
    (when (on? 1) (say! 'bullet-font? (bitwise-bit-set? flags 1)))
    (when (on? 2) (say! 'bullet-color? (bitwise-bit-set? flags 2)))
    (when (on? 3) (say! 'bullet-size? (bitwise-bit-set? flags 3))))
  (when (on? 7) (say! 'bullet (u16 bs (take! 2))))
  (when (on? 4) (say! 'bullet-font (font-at fonts (u16 bs (take! 2)))))
  (when (on? 6) (say! 'bullet-size (s16 bs (take! 2))))
  (when (on? 5) (let ([c (color-here bs (take! 4) scheme)]) (when c (say! 'bullet-color c))))
  (when (on? 11) (say! 'align (case (u16 bs (take! 2)) [(1) 'center] [(2) 'right] [(3 4 5 6) 'justify] [else 'left])))
  (when (on? 12) (say! 'line (spacing (s16 bs (take! 2)))))
  (when (on? 13) (say! 'before (spacing (s16 bs (take! 2)))))
  (when (on? 14) (say! 'after (spacing (s16 bs (take! 2)))))
  (when (on? 8) (say! 'margin (/ (s16 bs (take! 2)) 8.0)))
  (when (on? 10) (say! 'first (/ (s16 bs (take! 2)) 8.0)))
  (when (on? 15) (take! 2))
  (when (on? 20) (take! (+ 2 (* 4 (u16 bs at)))))
  (when (on? 16) (take! 2))
  (when (on? 17 18 19) (take! 2))
  (when (on? 21) (say! 'rtl? (= 1 (u16 bs (take! 2)))))
  (values h at))
(define (spacing n) (if (< n 0) (cons 'points (min 1000.0 (/ n -8.0))) (cons 'part (min 20.0 (/ n 100.0)))))
(define (color-here bs at scheme) (let ([n (u32 bs at)]) (color-of (bitwise-and n 255) (bitwise-and (quotient n 256) 255) (bitwise-and (quotient n 65536) 255) (quotient n 16777216) scheme)))
(define (font-at fonts n) (hash-ref fonts n #f))

(define (read-letters bs i scheme fonts)
  (define mask (u32 bs i))
  (define at (+ i 4))
  (define h (hasheq))
  (define (on? b) (bitwise-bit-set? mask b))
  (define (take! n) (begin0 at (set! at (+ at n))))
  (define (say! key v) (set! h (hash-set h key v)))
  (unless (zero? (bitwise-and mask #xFFFF))
    (define flags (u16 bs (take! 2)))
    (for ([key '(bold italic underline)] [b '(0 1 2)]) (when (on? b) (say! key (bitwise-bit-set? flags b)))))
  (when (on? 16) (let ([f (font-at fonts (u16 bs (take! 2)))]) (when f (say! 'font f))))
  (when (on? 21) (take! 2))
  (when (on? 22) (take! 2))
  (when (on? 23) (let ([f (font-at fonts (u16 bs (take! 2)))]) (when f (say! 'signs f))))
  (when (on? 17) (say! 'size (exact->inexact (max 1 (min 4000 (u16 bs (take! 2)))))))
  (when (on? 18) (let ([c (color-here bs (take! 4) scheme)]) (when c (say! 'color c))))
  (when (on? 19) (say! 'script (let ([n (s16 bs (take! 2))]) (cond [(> n 0) 'up] [(< n 0) 'down] [else #f]))))
  (values h at))

;; Five levels, each (cons paragraph letters), laid over those of another kind of text. numbered?: whether each says its own number.
(define usual-levels (for/list ([_ 5]) (cons (hasheq 'align 'left 'margin 0.0 'first 0.0 'line '(part . 1.0) 'before '(points . 0.0) 'after '(points . 0.0)) (hasheq 'size 18.0 'color "#000000"))))
(define (over h more) (for/fold ([h h]) ([(k v) (in-hash more)]) (hash-set h k v)))
(define (read-levels bs under numbered? scheme fonts)
  (define all (list->vector under))
  (let loop ([i 2] [n 0])
    (when (< n (min 5 (u16 bs 0)))
      (define which (if numbered? (u16 bs i) n))
      (define-values (p after) (read-paragraph bs (if numbered? (+ i 2) i) scheme fonts))
      (define-values (c end) (read-letters bs after scheme fonts))
      ;; a level is like the one above it but for what it says; in a kind that takes after another, like the same level there
      (when (< which 5) (let ([its (vector-ref all (if numbered? which (max 0 (sub1 which))))]) (vector-set! all which (cons (over (car its) p) (over (cdr its) c)))))
      (loop end (add1 n))))
  (vector->list all))

;; Runs of a text: (vector from to level says) for paragraphs, (vector from to says) for letters.
(define (read-style bs long scheme fonts)
  (define-values (paragraphs i)
    (let loop ([i 0] [from 0] [out '()])
      (cond [(or (> from long) (> (+ i 10) (bytes-length bs))) (values (reverse out) i)]
            [else
             (define count (max 1 (u32 bs i)))
             (define-values (h next) (read-paragraph bs (+ i 6) scheme fonts))
             (loop next (+ from count) (cons (vector from (+ from count) (min 4 (u16 bs (+ i 4))) h) out))])))
  (define letters
    (let loop ([i i] [from 0] [out '()])
      (cond [(or (> from long) (> (+ i 8) (bytes-length bs))) (reverse out)]
            [else
             (define count (max 1 (u32 bs i)))
             (define-values (h next) (read-letters bs (+ i 4) scheme fonts))
             (loop next (+ from count) (cons (vector from (+ from count) h) out))])))
  (values paragraphs letters))

;; Margins and first lines of levels that the shape itself has: level -> says.
(define (read-ruler bs)
  (define mask (u32 bs 0))
  (define at 4)
  (define (take!) (begin0 (s16 bs at) (set! at (+ at 2))))
  (when (bitwise-bit-set? mask 1) (take!))
  (when (bitwise-bit-set? mask 0) (take!))
  (when (bitwise-bit-set? mask 2) (set! at (+ at 2 (* 4 (u16 bs at)))))
  (for/hasheqv ([k 5])
    (define h (if (bitwise-bit-set? mask (+ 3 k)) (hasheq 'margin (/ (take!) 8.0)) (hasheq)))
    (values k (if (bitwise-bit-set? mask (+ 8 k)) (hash-set h 'first (/ (take!) 8.0)) h))))

(define-syntax-rule (or-nothing nothing e) (with-handlers ([exn:fail? (lambda (_) nothing)]) e))      ; what a damaged look says is as if it were not there

(define schemes      ; of numbers
  (hasheqv 0 "alphaLcPeriod" 1 "alphaUcPeriod" 2 "arabicParenR" 3 "arabicPeriod" 4 "romanLcParenBoth" 5 "romanLcParenR" 6 "romanLcPeriod" 7 "romanUcPeriod" 8 "alphaLcParenBoth"
           9 "alphaLcParenR" 10 "alphaUcParenBoth" 11 "alphaUcParenR" 12 "arabicParenBoth" 13 "arabicPlain" 14 "romanUcParenBoth" 15 "romanUcParenR"))

;; levels: of this kind of text.
(define (text-blocks w levels scheme fonts)
  (define s (words-text w))
  (define long (string-length s))
  (define-values (p-runs c-runs) (or-nothing (values '() '()) (if (words-style w) (read-style (words-style w) long scheme fonts) (values '() '()))))
  (define ruler (or-nothing (hasheqv) (if (words-ruler w) (read-ruler (words-ruler w)) (hasheqv))))
  (define ids 0)
  (define (next!) (set! ids (add1 ids)) ids)
  (define counts (make-vector 5 #f))
  (define-values (blocks _p _c _n)
    (for/fold ([blocks '()] [p-runs p-runs] [c-runs c-runs] [numbers (words-numbers w)])
              ([line (in-list (lines-of s))])
      (define-values (from to) (values (car line) (cdr line)))
      ;; runs that end before this paragraph are done with; a number belongs to a run of paragraphs
      (define-values (p-now n-now)
        (let loop ([p p-runs] [n numbers]) (if (and (pair? p) (<= (vector-ref (car p) 1) from)) (loop (cdr p) (if (pair? n) (cdr n) n)) (values p n))))
      (define c-now (dropf c-runs (lambda (r) (<= (vector-ref r 1) from))))
      (define said (and (pair? p-now) (car p-now)))
      (define level (if said (vector-ref said 2) 0))
      (define its (list-ref levels level))
      (define look (over (over (car its) (hash-ref ruler level (hasheq))) (if said (vector-ref said 3) (hasheq))))
      (define (marks says at)
        (define h (over (cdr its) says))
        (define link (for/or ([l (in-list (words-links w))]) (and (<= (first l) at) (< at (second l)) (third l))))
        (for/fold ([m (hasheq 'size (hash-ref h 'size) 'color (if link (vector-ref scheme 6) (hash-ref h 'color)))])
                  ([(k v) (in-hash (hasheq 'bold (hash-ref h 'bold #f) 'italic (hash-ref h 'italic #f) 'underline (or (and link #t) (hash-ref h 'underline #f)) 'font (hash-ref h 'font #f)
                                           'script (hash-ref h 'script #f) 'link link))])
          (if v (hash-set m k v) m)))
      (define cuts (sort (remove-duplicates (append (list from to) (filter (lambda (n) (< from n to)) (append (map (lambda (r) (vector-ref r 0)) (takef c-now (lambda (r) (< (vector-ref r 0) to))))
                                                                                                               (append-map (lambda (l) (list (first l) (second l))) (words-links w)))))) <))
      (define content
        (normalize-inlines
         (append*
          (for/fold ([out '()] [left c-now] #:result (reverse out)) ([a (in-list cuts)] [b (in-list (cdr cuts))])
            ;; the runs go on with the letters
            (define now (dropf left (lambda (r) (<= (vector-ref r 1) a))))
            (define r (and (pair? now) (<= (vector-ref (car now) 0) a) (car now)))
            (define m (marks (if r (vector-ref r 2) (hasheq)) a))
            ;; a letter that is a place in a font of signs, as the sign itself
            (define (shown ch)
              (define h (over (cdr its) (if r (vector-ref r 2) (hasheq))))
              (cond [(font-sign (hash-ref h 'font #f) ch)]
                    [(place-in-font? ch) (or (font-sign (hash-ref h 'signs #f) ch) (font-sign "Symbol" ch) ch)]
                    [else ch]))
            (define piece (string-append* (for/list ([ch (in-string s a b)] [i (in-naturals a)]) (hash-ref (words-fields w) i (lambda () (string (shown ch)))))))
            (define parts (for/list ([t (in-list (regexp-split #rx"\v" piece))]) (list->string (for/list ([c (in-string t)] #:unless (and (char<? c #\space) (not (char=? c #\tab)))) c))))
            (values (cons (filter values (add-between (for/list ([t (in-list parts)]) (and (not (string=? t "")) (run t m))) (atom 'break #f "\n" m))) out) now)))))
      (define empty? (null? content))
      (define first-look (if empty? (marks (if (pair? c-now) (vector-ref (car c-now) 2) (hasheq)) from) (inline-marks (car content))))
      (define numbering (and (pair? n-now) (car n-now)))
      (define bulleted? (and (not empty?) (hash-ref look 'bullet? #f)))
      (define-values (sign font)
        (cond
          [(not bulleted?) (values #f #f)]
          [numbering
           (define before (vector-ref counts level))
           (define n (if (and before (equal? (car before) numbering)) (add1 (cdr before)) (cdr numbering)))
           (vector-set! counts level (cons numbering n))
           (values (numbered (hash-ref schemes (car numbering) "arabicPeriod") n) (hash-ref first-look 'font #f))]
          [else
           (define n (hash-ref look 'bullet #x2022))
           (plain-bullet (if (or (< n 32) (<= #xD800 n #xDFFF)) "\u2022" (string (integer->char n))) (and (hash-ref look 'bullet-font? #t) (hash-ref look 'bullet-font #f)))]))
      (unless empty? (for ([i (in-range (if numbering (add1 level) level) 5)]) (vector-set! counts i #f)))
      (define margin (max 0.0 (hash-ref look 'margin)))
      (define size (hash-ref look 'bullet-size 100))
      (define block
        (para (next!)
              (hasheq 'align (hash-ref look 'align) 'margin margin 'indent (- (max 0.0 (hash-ref look 'first)) margin) 'line (hash-ref look 'line) 'before (hash-ref look 'before) 'after (hash-ref look 'after)
                      'level level 'rtl? (hash-ref look 'rtl? #f) 'size (hash-ref first-look 'size)
                      'bullet (and sign (vector sign font (or (and (hash-ref look 'bullet-color? #t) (hash-ref look 'bullet-color #f)) (hash-ref first-look 'color))
                                                (if (hash-ref look 'bullet-size? #t) (if (< size 0) (max 0.25 (min 4.0 (/ (- size) (hash-ref first-look 'size)))) (max 0.25 (min 4.0 (/ size 100.0)))) 1.0))))
              'body content))
      (values (cons block blocks) p-now c-now n-now)))
  (reverse blocks))
(define (lines-of s)
  (define long (string-length s))
  (let loop ([from 0] [i 0])
    (cond [(= i long) (list (cons from i))]
          [(char=? (string-ref s i) #\return) (cons (cons from i) (loop (add1 i) (add1 i)))]
          [else (loop from (add1 i))])))
