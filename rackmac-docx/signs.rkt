#lang racket/base
;; The signs before list items that stand in a font of signs, as characters that every computer can show.
(require racket/contract/base racket/string "symbols.rkt")
(provide (contract-out [plain-bullet (-> string? (or/c #f string?) (values string? (or/c #f string?)))]))      ; a sign and its font -> the sign to show, and in which font

;; Of Wingdings 3 there are only the usual ones; symbols.rkt has the other fonts.
(define wingdings-3 (hash #\} "\u25B8" #\u "\u25B6" #\u0084 "\u25B8"))
;; Zapf's signs, which Unicode has in the same order but for those that it had already.
(define dingbats (hash #\l "\u25CF" #\m "\u274D" #\n "\u25A0" #\s "\u25B2" #\t "\u25BC" #\u "\u25C6" #\w "\u25D7" #\H "\u2605" #\% "\u260E" #\* "\u261B" #\+ "\u261E" #\u00D5 "\u2192" #\u00D6 "\u2194" #\u00D7 "\u2195"))
(define (dingbat c)
  (define n (char->integer c))
  (cond [(hash-ref dingbats c #f)] [(<= #x21 n #x7E) (string (integer->char (+ n #x26E0)))]
        [(or (<= #xA1 n #xA7) (<= #xB6 n #xEF) (<= #xF1 n #xFE)) (string (integer->char (+ n #x26C0)))] [else "\u2022"]))
(define (plain-bullet s font)
  (define low (list->string (for/list ([c (in-string s)]) (if (place-in-font? c) (integer->char (- (char->integer c) #xF000)) c))))
  (define first-one (and font (positive? (string-length low)) (string-ref low 0)))
  (cond [(not first-one) (values (string-replace low "\u0000" "") font)]
        [(regexp-match? #rx"^(Wingdings|Symbol|Webdings)" font)
         (values (cond [(font-sign font first-one) => string] [(regexp-match? #rx"^Wingdings 3" font) (hash-ref wingdings-3 first-one "\u2022")] [else "\u2022"]) #f)]
        [(regexp-match? #rx"^(Monotype Sorts|Zapf ?Dingbats|ITC Zapf Dingbats)" font) (values (dingbat first-one) #f)]
        [else (values (string-replace low "\u0000" "") font)]))
