#lang racket/base
;; The signs before list items that stand in a font of signs, as characters that every computer can show.
(require racket/contract/base racket/string)
(provide (contract-out [plain-bullet (-> string? (or/c #f string?) (values string? (or/c #f string?)))]))      ; a sign and its font -> the sign to show, and in which font

;; Bullets are often characters of a font of signs, which another computer may not have. The usual ones have a character of their own.
(define signs
  (hash "\u00A7" "\u25AA" "\u00FC" "\u2713" "\u00D8" "\u27A2" "q" "\u2751" "v" "\u2756" "n" "\u25A0" "l" "\u25CF" "u" "\u25C6" "\u00A8" "\u25FB" "o" "\u25A1"
        "\u00B7" "\u2022" "\u00E0" "\u2192" "\u00F0" "\u21E8" "\u00FB" "\u2717" "\u00E8" "\u2794" "w" "\u25C6" "\u00A1" "\u25CB" "\u00A2" "\u25CB"
        "\u00FD" "\u2612" "\u00FE" "\u2611"))
;; The other two have other signs in the same places.
(define more-signs
  (hash "Wingdings 2" (hash "\u0096" "\u2022" "\u0097" "\u25CF" "\u0098" "\u25CF" "\u00A0" "\u25AA" "\u00A1" "\u25FE" "\u00A2" "\u25A0" "\u00A3" "\u25A1" "P" "\u2713")
        "Wingdings 3" (hash "}" "\u25B8" "u" "\u25B6" "\u0084" "\u25B8")
        "Symbol" (hash "-" "\u2013" "\u00B7" "\u2022" "\u00DE" "\u21D2" "\u00AE" "\u2192")))
;; Zapf's signs, which Unicode has in the same order but for those that it had already.
(define dingbats (hash #\l "\u25CF" #\m "\u274D" #\n "\u25A0" #\s "\u25B2" #\t "\u25BC" #\u "\u25C6" #\w "\u25D7" #\H "\u2605" #\% "\u260E" #\* "\u261B" #\+ "\u261E" #\u00D5 "\u2192" #\u00D6 "\u2194" #\u00D7 "\u2195"))
(define (dingbat c)
  (define n (char->integer c))
  (cond [(hash-ref dingbats c #f)] [(<= #x21 n #x7E) (string (integer->char (+ n #x26E0)))]
        [(or (<= #xA1 n #xA7) (<= #xB6 n #xEF) (<= #xF1 n #xFE)) (string (integer->char (+ n #x26C0)))] [else "\u2022"]))
(define (plain-bullet s font)
  (define low (list->string (for/list ([c (in-string s)]) (define n (char->integer c)) (if (<= #xF000 n #xF0FF) (integer->char (- n #xF000)) c))))
  (cond [(and font (regexp-match? #rx"^(Wingdings|Symbol|Webdings)" font)) (values (hash-ref (hash-ref more-signs font signs) low "\u2022") #f)]
        [(and font (positive? (string-length low)) (regexp-match? #rx"^(Monotype Sorts|Zapf ?Dingbats|ITC Zapf Dingbats)" font)) (values (dingbat (string-ref low 0)) #f)]
        [else (values (string-replace low "\u0000" "") font)]))
