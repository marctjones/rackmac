#lang racket/base
;; The password of a restriction (protection.rkt). The file has only a hash of it, made as in ECMA-376 part 4, 2.15.1.28, and as Word makes it: the
;; password becomes a number of 32 bits, as in Word 97, and what is hashed many times over is that number, written out.
(require racket/contract/base racket/list file/sha1 net/base64 "sha512.rkt" "xml.rkt")
(provide (contract-out
          ;; element: w:documentProtection or w:writeProtection. 'unknown when its hash is of a kind that is not known here.
          [password-of? (-> x? string? (or/c #t #f 'unknown))]))

(define most-rounds 5000000)

(define (password-of? e password)
  (define (either . names) (ormap (lambda (n) (x-attr e n)) names))
  (define hash-bytes (hash-named (either 'w:cryptAlgorithmSid 'w:algorithmName)))
  (define-values (wanted salt) (values (decoded (either 'w:hash 'w:hashValue)) (decoded (or (either 'w:salt 'w:saltValue) ""))))
  (define rounds (string->number (or (either 'w:cryptSpinCount 'w:spinCount) "0") 10))
  (cond
    [(not (and hash-bytes wanted salt (exact-nonnegative-integer? rounds) (<= rounds most-rounds))) 'unknown]
    [else (define (gives? words) (equal? wanted (many-times hash-bytes words salt rounds)))
          ;; with the newer names of the attributes some programs hash the password itself
          (or (gives? (as-word-97 password)) (and (x-attr e 'w:hashValue) (gives? password)) #f)]))

(define (hash-named name)
  (case name
    [("4" "SHA-1") sha1-bytes] [("12" "SHA-256") sha256-bytes] [("13" "SHA-384") sha384-bytes] [("14" "SHA-512") sha512-bytes] [else #f]))
(define (decoded s) (and s (base64-decode (string->bytes/utf-8 s))))
(define (many-times hash-bytes words salt rounds)
  (for/fold ([h (hash-bytes (bytes-append salt (utf-16 words)))]) ([i (in-range rounds)])
    (hash-bytes (bytes-append h (integer->integer-bytes i 4 #f #f)))))
(define (utf-16 s)
  (define c (bytes-open-converter "platform-UTF-8" "platform-UTF-16"))
  (define-values (b _n _state) (bytes-convert c (string->bytes/utf-8 s)))
  (bytes-close-converter c)
  (if (system-big-endian?) (apply bytes (append* (for/list ([i (in-range 0 (bytes-length b) 2)]) (list (bytes-ref b (add1 i)) (bytes-ref b i))))) b))

;; ---- the number of Word 97, in hexadecimal digits with its lowest byte first -------------------------------

(define first-words '#(#xE1F0 #x1D0F #xCC9C #x84C0 #x110C #x0E10 #xF1CE #x313E #x1872 #xE139 #xD40F #x84F9 #x280C #xA96A #x4EC3))
;; What each of the lowest seven bits of a letter changes; the last letter has the last row.
(define of-letters
  '#(#(#xAEFC #x4DD9 #x9BB2 #x2745 #x4E8A #x9D14 #x2A09) #(#x7B61 #xF6C2 #xFDA5 #xEB6B #xC6F7 #x9DCF #x2BBF) #(#x4563 #x8AC6 #x05AD #x0B5A #x16B4 #x2D68 #x5AD0)
     #(#x0375 #x06EA #x0DD4 #x1BA8 #x3750 #x6EA0 #xDD40) #(#xD849 #xA0B3 #x5147 #xA28E #x553D #xAA7A #x44D5) #(#x6F45 #xDE8A #xAD35 #x4A4B #x9496 #x390D #x721A)
     #(#xEB23 #xC667 #x9CEF #x29FF #x53FE #xA7FC #x5FD9) #(#x47D3 #x8FA6 #x0F6D #x1EDA #x3DB4 #x7B68 #xF6D0) #(#xB861 #x60E3 #xC1C6 #x93AD #x377B #x6EF6 #xDDEC)
     #(#x45A0 #x8B40 #x06A1 #x0D42 #x1A84 #x3508 #x6A10) #(#xAA51 #x4483 #x8906 #x022D #x045A #x08B4 #x1168) #(#x76B4 #xED68 #xCAF1 #x85C3 #x1BA7 #x374E #x6E9C)
     #(#x3730 #x6E60 #xDCC0 #xA9A1 #x4363 #x86C6 #x1DAD) #(#x3331 #x6662 #xCCC4 #x89A9 #x0373 #x06E6 #x0DCC) #(#x1021 #x2042 #x4084 #x8108 #x1231 #x2462 #x48C4)))
(define (as-word-97 password)
  (define wide (utf-16 password))
  (define letters
    (for/list ([i (in-range 0 (min 30 (bytes-length wide)) 2)]) (if (zero? (bytes-ref wide i)) (bytes-ref wide (add1 i)) (bytes-ref wide i))))
  (define n (length letters))
  (cond
    [(zero? n) "00000000"]
    [else
     (define high
       (for*/fold ([h (vector-ref first-words (sub1 n))]) ([(b i) (in-indexed letters)] [bit (in-range 7)] #:when (bitwise-bit-set? b bit))
         (bitwise-xor h (vector-ref (vector-ref of-letters (+ (- 15 n) i)) bit))))
     (define (turned v) (bitwise-ior (bitwise-and #x7FFF (arithmetic-shift v 1)) (if (bitwise-bit-set? v 14) 1 0)))
     (define low (bitwise-xor #xCE4B n (turned (for/fold ([v 0]) ([b (in-list (reverse letters))]) (bitwise-xor (turned v) b)))))
     (string-upcase (bytes->hex-string (bytes-append (integer->integer-bytes low 2 #f #f) (integer->integer-bytes high 2 #f #f))))]))
