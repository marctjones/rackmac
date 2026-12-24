#lang racket/base
;; The formulas of old Excel files as text ([MS-XLS] 2.5.198). A formula is kept as a program for a stack: what it works on first, then what is done with it.
;; Brackets are a step of their own, so the text is what the steps say, one after another, and nothing is worked out here.
(require racket/list racket/string "../rackmac-compound/numbers.rkt" "../rackmac-sheets/formula.rkt")
(provide formula-text (struct-out book-names) errors)

;; sheets: number of a reference -> what stands before the !, or #f. names: of the file, by their order. others: (reference . number) -> the name of a function or range elsewhere.
(struct book-names (sheets names others))
(define errors (hasheqv 0 "#NULL!" 7 "#DIV/0!" 15 "#VALUE!" 23 "#REF!" 29 "#NAME?" 36 "#NUM!" 42 "#N/A"))

;; Those whose number of arguments is always the same are said without it.
(define functions
  (hasheqv
   0 '("COUNT") 1 '("IF") 2 '("ISNA" . 1) 3 '("ISERROR" . 1) 4 '("SUM") 5 '("AVERAGE") 6 '("MIN") 7 '("MAX") 8 '("ROW") 9 '("COLUMN") 10 '("NA" . 0) 11 '("NPV") 12 '("STDEV")
   13 '("DOLLAR") 14 '("FIXED") 15 '("SIN" . 1) 16 '("COS" . 1) 17 '("TAN" . 1) 18 '("ATAN" . 1) 19 '("PI" . 0) 20 '("SQRT" . 1) 21 '("EXP" . 1) 22 '("LN" . 1) 23 '("LOG10" . 1)
   24 '("ABS" . 1) 25 '("INT" . 1) 26 '("SIGN" . 1) 27 '("ROUND" . 2) 28 '("LOOKUP") 29 '("INDEX") 30 '("REPT" . 2) 31 '("MID" . 3) 32 '("LEN" . 1) 33 '("VALUE" . 1)
   34 '("TRUE" . 0) 35 '("FALSE" . 0) 36 '("AND") 37 '("OR") 38 '("NOT" . 1) 39 '("MOD" . 2) 40 '("DCOUNT" . 3) 41 '("DSUM" . 3) 42 '("DAVERAGE" . 3) 43 '("DMIN" . 3)
   44 '("DMAX" . 3) 45 '("DSTDEV" . 3) 46 '("VAR") 47 '("DVAR" . 3) 48 '("TEXT" . 2) 49 '("LINEST") 50 '("TREND") 51 '("LOGEST") 52 '("GROWTH") 56 '("PV") 57 '("FV") 58 '("NPER")
   59 '("PMT") 60 '("RATE") 61 '("MIRR" . 3) 62 '("IRR") 63 '("RAND" . 0) 64 '("MATCH") 65 '("DATE" . 3) 66 '("TIME" . 3) 67 '("DAY" . 1) 68 '("MONTH" . 1) 69 '("YEAR" . 1)
   70 '("WEEKDAY") 71 '("HOUR" . 1) 72 '("MINUTE" . 1) 73 '("SECOND" . 1) 74 '("NOW" . 0) 75 '("AREAS" . 1) 76 '("ROWS" . 1) 77 '("COLUMNS" . 1) 78 '("OFFSET") 82 '("SEARCH")
   83 '("TRANSPOSE" . 1) 86 '("TYPE" . 1) 97 '("ATAN2" . 2) 98 '("ASIN" . 1) 99 '("ACOS" . 1) 100 '("CHOOSE") 101 '("HLOOKUP") 102 '("VLOOKUP") 105 '("ISREF" . 1) 109 '("LOG")
   111 '("CHAR" . 1) 112 '("LOWER" . 1) 113 '("UPPER" . 1) 114 '("PROPER" . 1) 115 '("LEFT") 116 '("RIGHT") 117 '("EXACT" . 2) 118 '("TRIM" . 1) 119 '("REPLACE" . 4)
   120 '("SUBSTITUTE") 121 '("CODE" . 1) 124 '("FIND") 125 '("CELL") 126 '("ISERR" . 1) 127 '("ISTEXT" . 1) 128 '("ISNUMBER" . 1) 129 '("ISBLANK" . 1) 130 '("T" . 1) 131 '("N" . 1)
   140 '("DATEVALUE" . 1) 141 '("TIMEVALUE" . 1) 142 '("SLN" . 3) 143 '("SYD" . 4) 144 '("DDB") 148 '("INDIRECT") 162 '("CLEAN" . 1) 163 '("MDETERM" . 1) 164 '("MINVERSE" . 1)
   165 '("MMULT" . 2) 167 '("IPMT") 168 '("PPMT") 169 '("COUNTA") 183 '("PRODUCT") 184 '("FACT" . 1) 189 '("DPRODUCT" . 3) 190 '("ISNONTEXT" . 1) 193 '("STDEVP") 194 '("VARP")
   195 '("DSTDEVP" . 3) 196 '("DVARP" . 3) 197 '("TRUNC") 198 '("ISLOGICAL" . 1) 199 '("DCOUNTA" . 3) 204 '("USDOLLAR") 205 '("FINDB") 206 '("SEARCHB") 207 '("REPLACEB" . 4)
   208 '("LEFTB") 209 '("RIGHTB") 210 '("MIDB" . 3) 211 '("LENB" . 1) 212 '("ROUNDUP" . 2) 213 '("ROUNDDOWN" . 2) 214 '("ASC" . 1) 215 '("DBCS" . 1) 216 '("RANK") 219 '("ADDRESS")
   220 '("DAYS360") 221 '("TODAY" . 0) 222 '("VDB") 227 '("MEDIAN") 228 '("SUMPRODUCT") 229 '("SINH" . 1) 230 '("COSH" . 1) 231 '("TANH" . 1) 232 '("ASINH" . 1) 233 '("ACOSH" . 1)
   234 '("ATANH" . 1) 235 '("DGET" . 3) 244 '("INFO" . 1) 247 '("DB") 252 '("FREQUENCY" . 2) 261 '("ERROR.TYPE" . 1) 269 '("AVEDEV") 270 '("BETADIST") 271 '("GAMMALN" . 1)
   272 '("BETAINV") 273 '("BINOMDIST" . 4) 274 '("CHIDIST" . 2) 275 '("CHIINV" . 2) 276 '("COMBIN" . 2) 277 '("CONFIDENCE" . 3) 278 '("CRITBINOM" . 3) 279 '("EVEN" . 1)
   280 '("EXPONDIST" . 3) 281 '("FDIST" . 3) 282 '("FINV" . 3) 283 '("FISHER" . 1) 284 '("FISHERINV" . 1) 285 '("FLOOR" . 2) 286 '("GAMMADIST" . 4) 287 '("GAMMAINV" . 3)
   288 '("CEILING" . 2) 289 '("HYPGEOMDIST" . 4) 290 '("LOGNORMDIST" . 3) 291 '("LOGINV" . 3) 292 '("NEGBINOMDIST" . 3) 293 '("NORMDIST" . 4) 294 '("NORMSDIST" . 1) 295 '("NORMINV" . 3)
   296 '("NORMSINV" . 1) 297 '("STANDARDIZE" . 3) 298 '("ODD" . 1) 299 '("PERMUT" . 2) 300 '("POISSON" . 3) 301 '("TDIST" . 3) 302 '("WEIBULL" . 4) 303 '("SUMXMY2" . 2)
   304 '("SUMX2MY2" . 2) 305 '("SUMX2PY2" . 2) 306 '("CHITEST" . 2) 307 '("CORREL" . 2) 308 '("COVAR" . 2) 309 '("FORECAST" . 3) 310 '("FTEST" . 2) 311 '("INTERCEPT" . 2)
   312 '("PEARSON" . 2) 313 '("RSQ" . 2) 314 '("STEYX" . 2) 315 '("SLOPE" . 2) 316 '("TTEST" . 4) 317 '("PROB") 318 '("DEVSQ") 319 '("GEOMEAN") 320 '("HARMEAN") 321 '("SUMSQ")
   322 '("KURT") 323 '("SKEW") 324 '("ZTEST") 325 '("LARGE" . 2) 326 '("SMALL" . 2) 327 '("QUARTILE" . 2) 328 '("PERCENTILE" . 2) 329 '("PERCENTRANK") 330 '("MODE")
   331 '("TRIMMEAN" . 2) 332 '("TINV" . 2) 336 '("CONCATENATE") 337 '("POWER" . 2) 342 '("RADIANS" . 1) 343 '("DEGREES" . 1) 344 '("SUBTOTAL") 345 '("SUMIF") 346 '("COUNTIF" . 2)
   347 '("COUNTBLANK" . 1) 350 '("ISPMT" . 4) 351 '("DATEDIF" . 3) 352 '("DATESTRING" . 1) 353 '("NUMBERSTRING" . 2) 354 '("ROMAN") 358 '("GETPIVOTDATA") 359 '("HYPERLINK")
   360 '("PHONETIC" . 1) 361 '("AVERAGEA") 362 '("MAXA") 363 '("MINA") 364 '("STDEVPA") 365 '("VARPA") 366 '("STDEVA") 367 '("VARA")))

(define between (hasheqv 3 "+" 4 "-" 5 "*" 6 "/" 7 "^" 8 "&" 9 "<" 10 "<=" 11 "=" 12 ">=" 13 ">" 14 "<>" 15 " " 16 "," 17 ":"))
(define longest 100000)

;; steps: the program. extra: what stands after it, where arrays have their values. row, column: of the cell, for a formula that several share. #f for one that
;; has something that cannot be said here.
(define (formula-text steps extra names row column)
  (let/ec return
    (define (give-up) (return #f))
    (with-handlers ([exn:fail? (lambda (_) #f)])      ; steps that end too soon
      (define end (bytes-length steps))
      (define more 0)          ; how far the extra is used
      (define (u8 i) (if (< i end) (bytes-ref steps i) (give-up)))
      (define (sheet-of n) (or (hash-ref (book-names-sheets names) n #f) (give-up)))
      (define (corner r c shared?)
        (define column-moves? (bitwise-bit-set? c 14))
        (define row-moves? (bitwise-bit-set? c 15))
        (define its-column (bitwise-and c 255))
        (values (if (and shared? row-moves?) (modulo (+ row r) 65536) r) (if (and shared? column-moves?) (modulo (+ column its-column) 256) its-column) (not row-moves?) (not column-moves?)))
      (define (row-text r fixed?) (string-append (if fixed? "$" "") (number->string (add1 r))))
      (define (column-text c fixed?) (string-append (if fixed? "$" "") (column->letters c)))
      (define (cell-at i shared?) (let-values ([(r c rf? cf?) (corner (u16 steps i) (u16 steps (+ i 2)) shared?)]) (string-append (column-text c cf?) (row-text r rf?))))
      (define (area-at i shared?)
        (define-values (r1 c1 rf1? cf1?) (corner (u16 steps i) (u16 steps (+ i 4)) shared?))
        (define-values (r2 c2 rf2? cf2?) (corner (u16 steps (+ i 2)) (u16 steps (+ i 6)) shared?))
        (cond [(and (= r1 0) (= r2 65535)) (string-append (column-text c1 cf1?) ":" (column-text c2 cf2?))]
              [(and (= c1 0) (= c2 255)) (string-append (row-text r1 rf1?) ":" (row-text r2 rf2?))]
              [else (string-append (column-text c1 cf1?) (row-text r1 rf1?) ":" (column-text c2 cf2?) (row-text r2 rf2?))]))
      (define (array!)
        (define across (add1 (bytes-ref extra more)))
        (define down (add1 (u16 extra (+ more 1))))
        (when (> (* across down) 10000) (give-up))
        (set! more (+ more 3))
        (define (value!)
          (define at (add1 more))
          (case (bytes-ref extra more)
            [(1) (set! more (+ more 9)) (number-text (floating-point-bytes->real extra #f at (+ at 8)))]
            [(2) (define-values (s next) (text-at extra (+ at 2) (u16 extra at))) (set! more next) (quoted s)]
            [(4) (set! more (+ more 9)) (if (zero? (bytes-ref extra at)) "FALSE" "TRUE")]
            [(16) (set! more (+ more 9)) (hash-ref errors (bytes-ref extra at) give-up)]
            [else (set! more (+ more 9)) "0"]))
        (string-append "{" (string-join (for/list ([_ (in-range down)]) (string-join (for/list ([_ (in-range across)]) (value!)) ",")) ";") "}"))
      (define (call name arguments) (string-append name "(" (string-join arguments ",") ")"))
      (let loop ([i 0] [stack '()])
        (define (go long s [left stack]) (when (> (string-length s) longest) (give-up)) (loop (+ i 1 long) (cons s left)))
        (define (some n) (if (< (length stack) n) (give-up) (reverse (take stack n))))
        (cond
          [(= i end) (if (= 1 (length stack)) (string->immutable-string (car stack)) #f)]
          [else
           (define code (u8 i))
           (define at (add1 i))
           (define kind (cond [(< code 32) code] [(bitwise-bit-set? code 6) (bitwise-and (bitwise-ior code 32) 63)] [else code]))
           (cond
             [(hash-ref between kind #f) => (lambda (sign) (let ([two (some 2)]) (go 0 (string-append (first two) sign (second two)) (drop stack 2))))]
             [else
              (case kind
                [(18) (go 0 (string-append "+" (car (some 1))) (cdr stack))]
                [(19) (go 0 (string-append "-" (car (some 1))) (cdr stack))]
                [(20) (go 0 (string-append (car (some 1)) "%") (cdr stack))]
                [(21) (go 0 (string-append "(" (car (some 1)) ")") (cdr stack))]
                [(22) (go 0 "")]
                [(23) (define-values (s next) (text-at steps (+ at 1) (u8 at))) (go (- next at) (quoted s))]
                [(25)
                 (define flags (u8 at))
                 (define n (u16 steps (add1 at)))
                 (cond [(bitwise-bit-set? flags 2) (loop (+ at 3 (* 2 (add1 n))) stack)]       ; where each choice begins
                       [(bitwise-bit-set? flags 4) (go 3 (call "SUM" (some 1)) (cdr stack))]
                       [else (loop (+ at 3) stack)])]
                [(28) (go 1 (hash-ref errors (u8 at) give-up))]
                [(29) (go 1 (if (zero? (u8 at)) "FALSE" "TRUE"))]
                [(30) (go 2 (number->string (u16 steps at)))]
                [(31) (void (u32 steps at) (u32 steps (+ at 4))) (go 8 (number-text (floating-point-bytes->real steps #f at (+ at 8))))]
                [(32) (go 7 (array!))]
                [(33)
                 (define f (hash-ref functions (u16 steps at) give-up))
                 (define n (if (null? (cdr f)) (give-up) (cdr f)))
                 (go 2 (call (car f) (some n)) (drop stack n))]
                [(34)
                 (define n (bitwise-and (u8 at) 127))
                 (define which (bitwise-and (u16 steps (add1 at)) 32767))
                 (define given (some n))
                 (if (= which 255)
                     (if (zero? n) (give-up) (go 3 (call (car given) (cdr given)) (drop stack n)))      ; of an add-in or a macro: its name comes first
                     (go 3 (call (car (hash-ref functions which give-up)) given) (drop stack n)))]
                [(35) (go 4 (name-at names (u32 steps at) give-up))]
                [(36) (go 4 (cell-at at #f))] [(37) (go 8 (area-at at #f))] [(44) (go 4 (cell-at at #t))] [(45) (go 8 (area-at at #t))]
                ;; what a part of it was, worked out before: its steps come after
                [(38) (set! more (+ more 2 (* 8 (u16 extra more)))) (loop (+ at 6) stack)] [(39 40) (loop (+ at 6) stack)] [(41) (loop (+ at 2) stack)]
                [(42) (go 4 "#REF!")] [(43) (go 8 "#REF!")]
                [(57)
                 (define its (u16 steps at))
                 (define n (u32 steps (+ at 2)))
                 (go 6 (or (hash-ref (book-names-others names) (cons its n) #f) (name-at names n give-up)))]
                [(58) (go 6 (string-append (sheet-of (u16 steps at)) (cell-at (+ at 2) #f)))] [(59) (go 10 (string-append (sheet-of (u16 steps at)) (area-at (+ at 2) #f)))]
                [(60) (go 6 (string-append (sheet-of (u16 steps at)) "#REF!"))] [(61) (go 10 (string-append (sheet-of (u16 steps at)) "#REF!"))]
                [else (give-up)])])])))))

(define (name-at names n give-up)
  (define all (book-names-names names))
  (if (<= 1 n (vector-length all)) (vector-ref all (sub1 n)) (give-up)))
(define (quoted s) (string-append "\"" (string-replace s "\"" "\"\"") "\""))
(define (number-text n)
  (cond [(not (rational? n)) "#NUM!"]
        [(and (integer? n) (< (abs n) 1e15)) (number->string (inexact->exact n))]
        [else (string-upcase (number->string n))]))
;; Text of so many characters whose first byte says how they are kept; and where it ends.
(define (text-at bs i count)
  (unless (< i (bytes-length bs)) (raise-user-error "This file is damaged."))
  (define wide? (odd? (bytes-ref bs i)))
  (define next (+ i 1 (* count (if wide? 2 1))))
  (when (> next (bytes-length bs)) (raise-user-error "This file is damaged."))
  (values (if wide? (utf-16->string bs (add1 i) next) (bytes->string/latin-1 bs #f (add1 i) next)) next))
(provide text-at)
