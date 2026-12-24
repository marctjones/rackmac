#lang racket/base
;; The text of an Outlook message as RTF: packed as [MS-OXRTFCP] says, and most often HTML that was wrapped in RTF, which [MS-OXRTFEX] says how to take out.
;; Of RTF that was never HTML only the words are given.
(require racket/contract/base racket/list "../rackmac-compound/main.rkt" "decode.rkt")
(provide (contract-out
          [unpack-rich-text (-> bytes? (or/c #f bytes?))]                                     ; #f for what is damaged, or past the limit
          [rich-text->body (-> bytes? (cons/c (or/c 'plain 'html) string?))]))

;; ---- packing ----------------------------------------------------------------------------------------

(define most 20000000)      ; bytes unpacked
(define at-first
  (bytes-append #"{\\rtf1\\ansi\\mac\\deff0\\deftab720{\\fonttbl;}{\\f0\\fnil \\froman \\fswiss \\fmodern \\fscript \\fdecor MS Sans SerifSymbolArialTimes New RomanCourier{\\colortbl\\red0\\green0\\blue0\r\n"
                #"\\par \\pard\\plain\\f0\\fs20\\b\\i\\u\\tab\\tx"))
(define (unpack-rich-text bs)
  (define n (bytes-length bs))
  (define (number i) (integer-bytes->integer bs #f #f i (+ i 4)))
  (and (>= n 16)
       (let ([long (number 4)])
         (case (number 8)
           [(#x414C454D) (subbytes bs 16 (min n (+ 16 long)))]
           [(#x75465A4C) (and (<= long most) (unpack bs 16 (min n (+ 4 (number 0))) long))]
           [else #f]))))
;; Each piece is a byte, or a place in the last 4096 bytes and a length.
(define (unpack bs from to long)
  (define window (make-bytes 4096 32))
  (bytes-copy! window 0 at-first)
  (define out (make-bytes long))
  (define at 0)
  (define w (bytes-length at-first))
  (define (put! b)
    (bytes-set! window w b)
    (set! w (bitwise-and (add1 w) 4095))
    (when (< at long) (bytes-set! out at b) (set! at (add1 at))))
  (let next ([i from] [flags 0] [left 0])
    (cond
      [(or (>= i to) (>= at long)) (void)]
      [(= left 0) (next (add1 i) (bytes-ref bs i) 8)]
      [(even? flags) (put! (bytes-ref bs i)) (next (add1 i) (quotient flags 2) (sub1 left))]
      [(< (add1 i) to)
       (define both (+ (* 256 (bytes-ref bs i)) (bytes-ref bs (add1 i))))
       (define place (quotient both 16))
       (unless (= place w)      ; the end
         (for ([k (in-range (+ 2 (bitwise-and both 15)))]) (put! (bytes-ref window (bitwise-and (+ place k) 4095))))
         (next (+ i 2) (quotient flags 2) (sub1 left)))]))
  (subbytes out 0 at))

;; ---- the words --------------------------------------------------------------------------------------

;; into: 'text, 'tag (a piece of the HTML as it was), 'fonts or 'nowhere. hidden?: this stands for a tag beside it. skip: how many characters stand for one \u.
(struct state (into hidden? skip charset font) #:transparent)
(define left-out '("colortbl" "stylesheet" "info" "pict" "header" "footer" "headerl" "headerr" "headerf" "footerl" "footerr" "footerf" "listtable" "object" "fldinst"))
(define signs
  (hash "lquote" "\u2018" "rquote" "\u2019" "ldblquote" "\u201C" "rdblquote" "\u201D" "bullet" "\u2022" "endash" "\u2013" "emdash" "\u2014" "tab" "\t" "par" "\n" "line" "\n" "row" "\n" "cell" "\t"
        "emspace" "\u2003" "enspace" "\u2002"))
(define charsets
  (hash 128 "cp932" 129 "cp949" 134 "gb18030" 136 "big5" 161 "cp1253" 162 "cp1254" 163 "cp1258" 177 "cp1255" 178 "cp1256" 186 "cp1257" 204 "cp1251" 222 "cp874" 238 "cp1250"))
(define control #px#"^\\\\([a-zA-Z]{1,32})(-?[0-9]{1,9})? ?")

(define (rich-text->body bs)
  (define html? (regexp-match? #rx#"\\\\fromhtml1" bs 0 (min 4096 (bytes-length bs))))
  (define n (bytes-length bs))
  (define out (open-output-string))
  (define usual "cp1252")
  (define fonts (make-hasheqv))
  (define held (open-output-bytes))      ; bytes in the character set of now
  (define held-charset usual)
  (define high #f)                        ; the first half of a pair
  (define (flush!)
    (define its (get-output-bytes held #t))
    (unless (equal? its #"") (write! (bytes->text its held-charset))))
  (define (write! s) (write-string s out))
  (define (shows? s) (and (memq (state-into s) '(text tag)) (not (state-hidden? s))))
  (define (put-byte! s b)
    (when (shows? s)
      (unless (eq? held-charset (state-charset s)) (flush!) (set! held-charset (state-charset s)))
      (if (and html? (eq? (state-into s) 'text) (memv b '(38 60 62)))
          (write-bytes (case b [(38) #"&amp;"] [(60) #"&lt;"] [else #"&gt;"]) held)
          (write-byte b held))))
  (define (put! s words) (when (shows? s) (flush!) (write! words)))
  (define (put-code! s code)
    (define c (if (< code 0) (+ 65536 code) code))
    (cond
      [(<= #xD800 c #xDBFF) (set! high c)]
      [(<= #xDC00 c #xDFFF) (when high (put! s (string (integer->char (+ #x10000 (* 1024 (- high #xD800)) (- c #xDC00)))))) (set! high #f)]
      [(<= c #x10FFFF) (put! s (string (integer->char c)))]))
  ;; pass: how many characters are still to be left out after a \u. star?: a group that can be left out begins here.
  (let loop ([i 0] [s (state 'text #f 1 usual #f)] [outer '()] [pass 0] [star? #f])
    (define (go next [s s] #:pass [pass 0] #:star [star? #f]) (loop next s outer pass star?))
    (when (< i n)
      (define b (bytes-ref bs i))
      (case b
        [(123) (loop (add1 i) s (cons s outer) 0 #f)]
        [(125) (when (pair? outer) (loop (add1 i) (car outer) (cdr outer) 0 #f))]
        [(13 10) (go (add1 i) #:pass pass)]
        [(92)
         (define next (if (< (add1 i) n) (bytes-ref bs (add1 i)) 0))
         (cond
           [(regexp-match control bs i (min n (+ i 50)))
            => (lambda (m)
                 (define word (bytes->string/latin-1 (cadr m)))
                 (define number (and (caddr m) (string->number (bytes->string/latin-1 (caddr m)))))
                 (define after (+ i (bytes-length (car m))))
                 (define (into where) (go after (struct-copy state s [into where])))
                 (cond
                   [(eq? (state-into s) 'nowhere) (if (string=? word "bin") (go (+ after (max 0 (or number 0)))) (go after))]
                   [(string=? word "htmltag") (into 'tag)]
                   [(string=? word "fonttbl") (into 'fonts)]
                   [(or star? (member word left-out)) (into 'nowhere)]
                   [(string=? word "bin") (go (+ after (max 0 (or number 0))))]
                   [(string=? word "htmlrtf") (go after (struct-copy state s [hidden? (not (eqv? number 0))]))]
                   [(string=? word "ansicpg") (go after (struct-copy state s [charset (if number (format "cp~a" number) usual)]))]
                   [(string=? word "f") (go after (struct-copy state s [font number] [charset (if (eq? (state-into s) 'text) (hash-ref fonts number (state-charset s)) (state-charset s))]))]
                   [(string=? word "fcharset")
                    (when (and (eq? (state-into s) 'fonts) (state-font s) (hash-ref charsets number #f)) (hash-set! fonts (state-font s) (hash-ref charsets number)))
                    (go after)]
                   [(string=? word "uc") (go after (struct-copy state s [skip (max 0 (min 10 (or number 1)))]))]
                   [(string=? word "u") (put-code! s (or number 63)) (go after #:pass (state-skip s))]
                   [(hash-ref signs word #f) => (lambda (sign) (put! s sign) (go after))]
                   [else (go after)]))]
           [(= next 42) (go (+ i 2) #:star #t)]                             ; *
           [(= next 39)                                                      ; '
            (define code (and (<= (+ i 4) n) (string->number (bytes->string/latin-1 (subbytes bs (+ i 2) (+ i 4))) 16)))
            (when (and (= pass 0) (byte? code)) (put-byte! s code))
            (go (+ i 4) #:pass (max 0 (sub1 pass)))]
           [else
            (when (= pass 0)
              (case next [(92 123 125) (put-byte! s next)] [(126) (put! s "\u00A0")] [(95) (put! s "\u2011")] [(10 13) (put! s "\n")] [else (void)]))
            (go (+ i 2) #:pass (max 0 (sub1 pass)))])]
        [else (when (= pass 0) (put-byte! s b)) (go (add1 i) #:pass (max 0 (sub1 pass)))])))
  (flush!)
  (cons (if html? 'html 'plain) (get-output-string out)))
