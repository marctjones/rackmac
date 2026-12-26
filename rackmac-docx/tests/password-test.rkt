#lang racket/base
;; The passwords of restrictions. Some of the hashes are those that the tests of PHPWord have; the others a program in Python made in the same way. None is of a file that
;; is known to be from Word.
(require file/sha1 rackunit "../password.rkt" "../sha512.rkt" "../xml.rkt")

(test-case "SHA-512 and SHA-384, as FIPS 180-4 has them for abc, and at the edges of a block"
  (define (hex b) (bytes->hex-string b))
  (check-equal? (hex (sha512-bytes #"abc")) "ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f")
  (check-equal? (hex (sha384-bytes #"abc")) "cb00753f45a35e8bb5a03d699ac65007272c32ab0eded1631a8b605a43ff5bed8086072ba1e7cc2358baeca134c825a7")
  (define (counted n) (apply bytes (for/list ([i (in-range n)]) (modulo (* i 7) 256))))
  (check-equal? (subbytes (sha512-bytes (counted 111)) 0 8) (hex-string->bytes "d2026b9857418e96"))
  (check-equal? (subbytes (sha512-bytes (counted 112)) 0 8) (hex-string->bytes "4dc754b8985c03b8")))

(define (restriction sid hash rounds #:salt [salt "AAECAwQFBgcICQoLDA0ODw=="])
  (x 'w:documentProtection `((w:edit . "readOnly") (w:enforcement . "1") (w:cryptAlgorithmSid . ,sid) (w:cryptSpinCount . ,rounds) (w:hash . ,hash) (w:salt . ,salt)) '()))
(test-case "the right password, and no other"
  (define long (restriction "14" "X8ZvFDyTQz9achyGLVzQAntHsi3NLxDOC5WP98TUj3Eub6BZSEru32DigEw6NCGZyRN+xNCG7d7UXzdqBtq3iA==" "1000"))
  (check-true (password-of? (restriction "4" "YJVWcmW1A4bGPNxvRrod54O4Yv4=" "1000") "secret"))
  (check-true (password-of? (restriction "12" "HkFpA2/m8WM8UxSoWofFKDfGC4MjOD74mUtIAHs9xKk=" "50") "a"))
  (check-true (password-of? long "Gr\u00FC\u00DFe 2026, long password"))
  (check-false (password-of? long "Gr\u00FC\u00DFe 2025, long password"))
  (check-false (password-of? long "")))
(test-case "the hashes in the tests of PHPWord"
  (define (theirs hash rounds) (restriction "4" hash rounds #:salt "uq81pJRRGFIY5U+E9gt8tA=="))
  (check-true (password-of? (theirs "QiDOcpia1YzSVJPiKPwWebl9p/0=" "10000") "test"))
  (check-false (password-of? (theirs "QiDOcpia1YzSVJPiKPwWebl9p/0=" "10000") "Test"))
  (check-true (password-of? (theirs "rDV9sgdDsztoCQlvRCb1lF2wxNg=" "1") "test\u0000")))
(test-case "a hash that is not known here is said to be so, and so is one with too many rounds"
  (check-equal? (password-of? (restriction "3" "YJVWcmW1A4bGPNxvRrod54O4Yv4=" "1000") "secret") 'unknown)
  (check-equal? (password-of? (restriction "4" "YJVWcmW1A4bGPNxvRrod54O4Yv4=" "4000000000") "secret") 'unknown)
  (check-equal? (password-of? (x 'w:documentProtection '((w:edit . "readOnly")) '()) "secret") 'unknown))
