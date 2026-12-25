#lang racket/base
;; What a .doc file says of letters, paragraphs and tables ([MS-DOC] 2.6): a run of single settings (Prl), each with a number that also says how
;; long what follows it is.
(require racket/list "../rackmac-compound/numbers.rkt")
(provide read-letter-settings read-paragraph-settings read-section-settings table-columns each-setting (struct-out column) dttm)

;; f: is given the number of each setting and where what it says stands in bs.
(define (each-setting bs from to f)
  (let loop ([i from])
    (when (<= (+ i 3) to)
      (define id (u16 bs i))
      (define at (+ i 2))
      (define long
        (case (quotient id 8192)
          [(0 1) 1] [(2 4 5) 2] [(3) 4] [(7) 3]
          [else (cond [(= id #xD608) (if (<= (+ at 2) to) (+ 1 (u16 bs at)) 1)]
                      [(and (= id #xC615) (= (bytes-ref bs at) 255)) (- to at)]          ; tabs that are too many for one byte: nothing here needs what follows
                      [else (add1 (bytes-ref bs at))])]))
      (when (<= (+ at long) to) (f id at long) (loop (+ at long))))))

;; For a switch: #t, #f, 'as-style or 'against-style.
(define (switch b) (case b [(0) #f] [(1) #t] [(128) 'as-style] [(129) 'against-style] [else #t]))
(define (gathered bs from to pick)
  (define h (hasheq))
  (when bs (each-setting bs from to (lambda (id at long) (let ([kv (pick id at long)]) (when kv (set! h (hash-set h (car kv) (cdr kv))))))))
  h)

(define palette '#("000000" "0000FF" "00FFFF" "00FF00" "FF00FF" "FF0000" "FFFF00" "FFFFFF" "000080" "008080" "008000" "800080" "800000" "808000" "808080" "C0C0C0"))
(define pens '#("black" "blue" "cyan" "green" "magenta" "red" "yellow" "white" "darkBlue" "darkCyan" "darkGreen" "darkMagenta" "darkRed" "darkYellow" "darkGray" "lightGray"))
(define (hex2 n) (let ([s (number->string n 16)]) (if (< n 16) (string-append "0" s) s)))
;; A mark that no style has: 1, or 129 for what the style does not say.
(define (on? n) (and (memv n '(1 129)) #t))
(define (read-letter-settings bs [from 0] [to (if bs (bytes-length bs) 0)])
  (gathered bs from to
    (lambda (id at _long)
      (define (byte) (bytes-ref bs at))
      (case id
        [(#x0835) (cons 'bold (switch (byte)))] [(#x0836) (cons 'italic (switch (byte)))] [(#x0837) (cons 'strike (switch (byte)))] [(#x2A53) (cons 'strike (switch (byte)))]
        [(#x083A) (cons 'small-caps (switch (byte)))] [(#x083B) (cons 'caps (switch (byte)))] [(#x083C) (cons 'hidden (switch (byte)))]
        [(#x2A3E) (cons 'underline (byte))] [(#x2A48) (cons 'position (byte))]
        [(#x4A43) (cons 'size (u16 bs at))] [(#x4A4F) (cons 'font (u16 bs at))] [(#x4A30) (cons 'style (u16 bs at))]
        [(#x2A42) (cons 'color (and (<= 1 (byte) 16) (vector-ref palette (sub1 (byte)))))]
        [(#x6870) (cons 'color (and (not (= (bytes-ref bs (+ at 3)) 255)) (string-append (hex2 (byte)) (hex2 (bytes-ref bs (+ at 1))) (hex2 (bytes-ref bs (+ at 2))))))]
        [(#x2A0C) (cons 'highlight (and (<= 1 (byte) 16) (vector-ref pens (sub1 (byte)))))]
        ;; behind the letters: a colour of its own, unless it says that it is none
        [(#xCA71) (cons 'behind (and (= (byte) 10) (not (= (bytes-ref bs (+ at 8)) 255)) (string-append (hex2 (bytes-ref bs (+ at 5))) (hex2 (bytes-ref bs (+ at 6))) (hex2 (bytes-ref bs (+ at 7))))))]
        [(#x0855) (cons 'special (on? (byte)))] [(#x6A03) (cons 'drawing (u32 bs at))] [(#x0806) (cons 'form? (on? (byte)))] [(#x6A09) (cons 'symbol (u16 bs (+ at 2)))]
        [(#x0800) (cons 'deleted (on? (byte)))] [(#x0801) (cons 'inserted (on? (byte)))]
        [(#x4804) (cons 'inserted-by (u16 bs at))] [(#x6805) (cons 'inserted-at (u32 bs at))] [(#x4863) (cons 'deleted-by (u16 bs at))] [(#x6864) (cons 'deleted-at (u32 bs at))]
        [else #f]))))

(define (read-paragraph-settings bs [from 0] [to (if bs (bytes-length bs) 0)])
  (gathered bs from to
    (lambda (id at long)
      (define (byte) (bytes-ref bs at))
      (case id
        [(#x2403 #x2461) (cons 'align (case (byte) [(1) "center"] [(2) "right"] [(3 4 5 7 8 9) "both"] [else "left"]))]
        [(#x260A) (cons 'level (byte))] [(#x460B) (cons 'list (s16 bs at))]
        [(#x840F #x845E) (cons 'left (s16 bs at))] [(#x8411 #x8460) (cons 'first (s16 bs at))] [(#x840E #x845D) (cons 'right (s16 bs at))]
        [(#xA413) (cons 'before (u16 bs at))] [(#xA414) (cons 'after (u16 bs at))]
        [(#x6412) (cons 'line (cons (s16 bs at) (= 1 (u16 bs (+ at 2)))))]
        [(#x2416) (cons 'in-table (= 1 (byte)))] [(#x2417) (cons 'row-end (= 1 (byte)))] [(#x6649) (cons 'depth (u32 bs at))]
        [(#x244B) (cons 'inner-cell-end (= 1 (byte)))] [(#x244C) (cons 'inner-row-end (= 1 (byte)))]
        [(#x2407) (cons 'new-page (= 1 (byte)))] [(#x2640) (cons 'outline (byte))]
        [(#x6645 #x6646) (cons 'elsewhere (u32 bs at))]
        [(#xC60D #xC615) (cons 'tabs (read-tabs bs (add1 at) (+ at long) (if (= id #xC60D) 1 2)))]
        [else #f]))))
;; Tab stops: (list place kind leader), kind "clear" for one that the style has and this has not. taken: how many numbers it has for each of these.
(define (read-tabs bs at end taken)
  (define gone (if (< at end) (bytes-ref bs at) 0))
  (define next (+ at 1 (* 2 taken gone)))
  (define count (if (< next end) (bytes-ref bs next) 0))
  (cond [(> (+ next 1 (* 3 count)) end) '()]
        [else
         (append (for/list ([i (in-range gone)]) (list (s16 bs (+ at 1 (* 2 i))) "clear" #f))
                 (for/list ([i (in-range count)])
                   (define how (bytes-ref bs (+ next 1 (* 2 count) i)))
                   (list (s16 bs (+ next 1 (* 2 i))) (case (bitwise-and how 7) [(1) "center"] [(2) "right"] [(3) "decimal"] [(4) "bar"] [else "left"])
                         (case (bitwise-bit-field how 3 6) [(1) "dot"] [(2) "hyphen"] [(3) "underscore"] [(4) "heavy"] [(5) "middleDot"] [else #f]))))]))

;; All lengths in twips.
(define (read-section-settings bs)
  (gathered bs 0 (bytes-length bs)
    (lambda (id at _long)
      (define (on?) (= 1 (bytes-ref bs at)))
      (define (long) (u16 bs at))
      (case id
        [(#x3009) (cons 'begins (case (bytes-ref bs at) [(0) "continuous"] [(1) "nextColumn"] [(3) "evenPage"] [(4) "oddPage"] [else "nextPage"]))]
        [(#x300A) (cons 'first-page? (on?))] [(#x301D) (cons 'landscape? (= 2 (bytes-ref bs at)))]
        [(#xB01F) (cons 'width (long))] [(#xB020) (cons 'height (long))] [(#xB021) (cons 'left (long))] [(#xB022) (cons 'right (long))]
        [(#x9023) (cons 'top (s16 bs at))] [(#x9024) (cons 'bottom (s16 bs at))] [(#xB017) (cons 'header (long))] [(#xB018) (cons 'footer (long))] [(#xB025) (cons 'gutter (long))]
        [(#x500B) (cons 'columns (add1 (long)))] [(#x900C) (cons 'between (long))]
        [(#x3011) (cons 'again? (on?))] [(#x501C) (cons 'first-number (long))]
        [else #f]))))

;; from, to: where a cell stands across the page, in twentieths of a point. across, down: 'first and 'more of cells that are one.
(struct column (from to across down) #:transparent)
(define (table-columns bs)
  (define found #f)
  (when bs
    (each-setting bs 0 (bytes-length bs)
      (lambda (id at long)
        (when (and (= id #xD608) (>= long 5))
          (define n (bytes-ref bs (+ at 2)))
          (define edges (+ at 3))
          (define cells (+ edges (* 2 (add1 n))))
          (when (<= cells (+ at long))
            (set! found
                  (for/list ([i (in-range n)])
                    (define c (+ cells (* 20 i)))
                    (define flags (if (<= (+ c 2) (+ at long)) (u16 bs c) 0))
                    (column (s16 bs (+ edges (* 2 i))) (s16 bs (+ edges (* 2 (add1 i))))
                            (case (bitwise-and flags 3) [(0) #f] [(1) 'first] [else 'more])
                            (case (bitwise-and (quotient flags 32) 3) [(0) #f] [(1) 'more] [else 'first])))))))))
  found)

;; When a change was made, as Word writes it now; #f for none.
(define (dttm n)
  (define (bits from size) (bitwise-bit-field n from (+ from size)))
  (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
  (and n (<= 1 (bits 16 4) 12) (<= 1 (bits 11 5) 31) (< (bits 6 5) 24) (< (bits 0 6) 60)
       (format "~a-~a-~aT~a:~a:00Z" (+ 1900 (bits 20 9)) (two (bits 16 4)) (two (bits 11 5)) (two (bits 6 5)) (two (bits 0 6)))))
