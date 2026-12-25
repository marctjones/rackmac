#lang racket/base
;; The text of a shape as a flowing document (rackmac-flow), each paragraph and piece with its look worked out. PowerPoint says a look in many
;; places, one over the other: the presentation, the master, the layout's shape, the slide's shape, the paragraph and the piece.
;;
;; A paragraph's attrs: 'align ('left 'center 'right 'justify), 'margin and 'indent (of the first line, from the margin) in points, 'line, 'before and
;; 'after, each (cons 'points n) or (cons 'part n) of a line's height, 'bullet (vector text font colour part-of-the-text's-size) or #f, 'size of the
;; text it would have, 'rtl?. A piece's marks: 'size 'font 'color 'bold 'italic 'underline 'strike 'script ('up or 'down) 'highlight 'link.
(require racket/contract/base racket/list racket/string "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "../rackmac-flow/main.rkt" "../rackmac-docx/drawing-colors.rkt" (only-in "body.rkt" body-pieces))
(provide
 (contract-out
  ;; What the text of a place looks like, level by level. Laid over it are list styles (an lstStyle, or a master's titleStyle), the nearest last.
  [struct looks ([levels (listof (cons/c hash? hash?))])]
  [plain-looks looks?]
  [looks-over (-> looks? (or/c #f x?) palette? looks?)]
  ;; The same for all levels: a colour, bold or a font that a shape's style or a table's gives.
  [looks-with (-> looks? hash? looks?)]
  ;; The blocks of a txBody. next!: gives a number for a block. links: id -> (cons type target). slide-number: for a field, or #f.
  [body-blocks (-> (or/c #f x?) looks? palette? (-> exact-nonnegative-integer?) hash? (or/c #f exact-integer?) (listof block?))]
  ;; How the letters of a txBody look, paragraph by paragraph, by their places in body-words. margin, indent: in points. bullet: #f, 'bullet or 'number. stretches:
  ;; (list from to marks) of the text in it; end: the marks of what is typed at its end.
  [struct paragraph-look ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [align symbol?] [bullet (or/c #f 'bullet 'number)] [level (integer-in 0 8)]
                          [margin real?] [indent real?] [stretches (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? hash?))] [end hash?])]
  [body-looks (-> (or/c #f x?) looks? palette? hash? (listof paragraph-look?))]         ; hash: what the part refers to, for links
  [font-named (-> (or/c #f string?) theme? (or/c #f string?))]
  ;; For other readers of slides: number n in one of PowerPoint's ways, such as "arabicPeriod"; and a bullet as this computer can show it, with its font.
  [numbered (-> string? exact-integer? string?)]
  [plain-bullet (-> string? (or/c #f string?) (values string? (or/c #f string?)))]))

;; levels: nine pairs of what paragraphs and what pieces look like, each a hash.
(struct looks (levels))
(define plain-looks
  (looks (for/list ([_ (in-range 9)])
           (cons (hasheq 'align 'left 'margin 0.0 'indent 0.0 'line '(part . 1.0) 'before '(points . 0.0) 'after '(points . 0.0))
                 (hasheq 'size 18.0 'font "+mn-lt" 'color "#000000")))))

(define (looks-over l styles p)
  (if styles
      (let ([every (first-named styles "defPPr")])
        (looks (for/list ([its (in-list (looks-levels l))] [i (in-naturals 1)])
                 (define e (first-named styles (format "lvl~apPr" i)))
                 (over (over its every p) e p))))
      l))
(define (over its e p)
  (if e (cons (paragraph-over (car its) e p) (piece-over (cdr its) (first-named e "defRPr") p)) its))
(define (looks-with l marks)
  (looks (for/list ([its (in-list (looks-levels l))]) (cons (car its) (for/fold ([m (cdr its)]) ([(k v) (in-hash marks)]) (hash-set m k v))))))

(define (font-named face t)
  (cond [(not face) #f]
        [(regexp-match? #rx"^[+]mj" face) (theme-major t)]
        [(regexp-match? #rx"^[+]mn" face) (theme-minor t)]
        [(string=? face "") #f]
        [else face]))

;; ---- a paragraph's look -----------------------------------------------------------------------------

(define (set-some h . all) (let on ([h h] [all all]) (if (null? all) h (on (if (cadr all) (hash-set h (car all) (cadr all)) h) (cddr all)))))
(define (spacing e name)
  (define s (first-named e name))
  (define points (number-in (first-named s "spcPts") 'val))
  (define part (part-value (first-named s "spcPct")))
  (cond [points (cons 'points (max 0.0 (min 1000.0 (/ points 100.0))))] [part (cons 'part (max 0.0 (min 20.0 part)))] [else #f]))
(define (part-value e)
  (define s (and e (x-attr e 'val)))
  (define percent (and s (regexp-match #px"^([0-9.]{1,12})%$" s)))
  (cond [percent (let ([n (string->number (cadr percent) 10)]) (and n (/ n 100.0)))]
        [else (let ([n (number-in e 'val)]) (and n (/ n 100000.0)))]))

(define (paragraph-over h e p)
  (define bulleted
    (for/fold ([h h]) ([k (in-list (x-elements e))])
      (case (local-name k)
        [("buNone") (hash-set h 'bullet-text #f)]
        [("buChar") (hash-set h 'bullet-text (x-attr k 'char "\u2022"))]
        [("buAutoNum") (hash-set h 'bullet-text (cons (x-attr k 'type "arabicPeriod") (let ([n (number-in k 'startAt)]) (if (exact-positive-integer? n) n 1))))]
        [("buBlip") (hash-set h 'bullet-text "\u2022")]
        [("buFont") (hash-set h 'bullet-font (font-named (x-attr k 'typeface) (palette-theme p)))]
        [("buFontTx") (hash-set h 'bullet-font #f)]
        [("buClr") (hash-set h 'bullet-color (color-in k p))]
        [("buClrTx") (hash-set h 'bullet-color #f)]
        [("buSzPct") (hash-set h 'bullet-size (let ([v (part-value k)]) (and v (max 0.25 (min 4.0 v)))))]
        [("buSzTx") (hash-set h 'bullet-size #f)]
        [else h])))
  (define rtl (x-attr e 'rtl))
  (define h* (if rtl (hash-set bulleted 'rtl? (true? rtl)) bulleted))
  (set-some h* 'align (case (x-attr e 'algn) [("l") 'left] [("ctr") 'center] [("r") 'right] [("just" "justLow" "dist" "thaiDist") 'justify] [else #f])
            'margin (emu e 'marL) 'indent (emu e 'indent) 'line (spacing e "lnSpc") 'before (spacing e "spcBef") 'after (spacing e "spcAft")))

;; ---- a piece's look ---------------------------------------------------------------------------------

(define (piece-over h e p)
  (cond
    [(not e) h]
    [else
     (define (said name) (let ([v (x-attr e name)]) (and v (if (true? v) 'yes 'no))))
     (define size (number-in e 'sz))
     (define fill (fill-in e p))
     (define raised (number-in e 'baseline))
     (define face (let ([f (first-named e "latin")]) (and f (x-attr f 'typeface))))
     (set-some h 'size (and size (max 1.0 (min 4000.0 (/ size 100.0)))) 'bold (said 'b) 'italic (said 'i)
                 'underline (let ([u (x-attr e 'u)]) (and u (if (string=? u "none") 'no 'yes)))
                 'strike (let ([s (x-attr e 'strike)]) (and s (if (string=? s "noStrike") 'no 'yes)))
                 'caps (let ([c (x-attr e 'cap)]) (and c (if (string=? c "none") 'no (string->symbol c))))
                 'script (and raised (cond [(positive? raised) 'up] [(negative? raised) 'down] [else 'no]))
                 'font (and face (not (string=? face "")) face)
                 'color (cond [(string? fill) fill] [(pair? fill) (first-color fill)] [else #f])
                 'highlight (color-in (first-named e "highlight") p))]))
;; Text is drawn in one colour: of a gradient, the one it begins with.
(define (first-color fill) (case (car fill) [(linear) (cdar (third fill))] [(radial) (cdar (second fill))] [else #f]))

(define (marks-of h p target)
  (define (on? key) (memq (hash-ref h key 'no) '(yes)))
  (define color (if target (or (color-in link-color p) (hash-ref h 'color)) (hash-ref h 'color)))
  (for/fold ([m (hasheq 'size (hash-ref h 'size) 'color color)])
            ([(k v) (in-hash (hasheq 'bold (and (on? 'bold) #t) 'italic (and (on? 'italic) #t) 'underline (and (or target (on? 'underline)) #t)
                                     'strike (and (on? 'strike) #t) 'font (font-named (hash-ref h 'font #f) (palette-theme p))
                                     'script (let ([s (hash-ref h 'script 'no)]) (and (not (eq? s 'no)) s)) 'highlight (hash-ref h 'highlight #f)
                                     'link target))])
    (if v (hash-set m k v) m)))
(define link-color (x 'solidFill '() (list (x 'schemeClr '((val . "hlink")) '()))))

;; ---- the text ---------------------------------------------------------------------------------------

(define (body-blocks body l p next! links slide-number)
  (define counts (make-vector 9 #f))      ; for each level: (cons how number) of the last numbered paragraph
  (for/list ([e (in-list (named body "p"))])
    (define said (first-named e "pPr"))
    (define level (level-of said))
    (define its (list-ref (looks-levels l) level))
    (define look (if said (paragraph-over (car its) said p) (car its)))
    (define content (normalize-inlines (append-map (lambda (k) (pieces k (cdr its) p links slide-number)) (x-elements e))))
    (define end (piece-over (cdr its) (first-named e "endParaRPr") p))
    (define empty? (null? content))
    (define first-look (if empty? (hasheq 'size (hash-ref end 'size) 'color (hash-ref end 'color)) (inline-marks (car content))))
    (define kind (hash-ref look 'bullet-text #f))
    (define shown
      (cond
        [(or empty? (not kind)) #f]
        [(pair? kind)
         (define before (vector-ref counts level))
         (define n (if (and before (equal? (car before) kind)) (add1 (cdr before)) (cdr kind)))
         (vector-set! counts level (cons kind n))
         (numbered (car kind) n)]
        [else kind]))
    (unless empty?
      ;; numbers go on after deeper paragraphs, and begin again after one of this level or above without a number
      (for ([i (in-range (if (pair? kind) (add1 level) level) 9)]) (vector-set! counts i #f)))
    (para (next!)
          (hasheq 'align (hash-ref look 'align) 'margin (max 0.0 (hash-ref look 'margin)) 'indent (hash-ref look 'indent) 'line (hash-ref look 'line)
                  'before (hash-ref look 'before) 'after (hash-ref look 'after) 'level level 'rtl? (hash-ref look 'rtl? #f)
                  'size (hash-ref first-look 'size)
                  'bullet (and shown
                               (let-values ([(text font) (plain-bullet shown (hash-ref look 'bullet-font #f))])
                                 (vector text (or font (and (pair? kind) (hash-ref first-look 'font #f))) (or (hash-ref look 'bullet-color #f) (hash-ref first-look 'color))
                                         (or (hash-ref look 'bullet-size #f) 1.0)))))
          'body content)))

(struct paragraph-look (from to align bullet level margin indent stretches end) #:transparent)
(define (body-looks body l p links)
  (define (marked properties h)
    (define target (link-target properties links))
    (define marks (marks-of h p #f))
    (if target (hash-set marks 'link target) marks))
  (for/fold ([all '()] [start 0] #:result (reverse all)) ([its (in-list (body-pieces body))])
    (define said (first-named (car its) "pPr"))
    (define level (level-of said))
    (define base (list-ref (looks-levels l) level))
    (define look (if said (paragraph-over (car base) said p) (car base)))
    (define-values (stretches end)
      (for/fold ([found '()] [at start]) ([k (in-list (cdr its))])
        (define to (+ at (second k)))
        (values (if (and (memq (third k) '(text field)) (< at to)) (cons (list at to (let ([its (first-named (first k) "rPr")]) (marked its (piece-over (cdr base) its p)))) found) found) to)))
    (define kind (hash-ref look 'bullet-text #f))
    (values (cons (paragraph-look start end (hash-ref look 'align) (cond [(not kind) #f] [(pair? kind) 'number] [else 'bullet]) level
                                  (hash-ref look 'margin) (hash-ref look 'indent) (reverse stretches)
                                  (marks-of (piece-over (cdr base) (first-named (car its) "endParaRPr") p) p #f))
                  all)
            (add1 end))))
(define (level-of said) (let ([n (number-in said 'lvl)]) (if (and (exact-nonnegative-integer? n) (< n 9)) n 0)))

(define (link-target properties links)
  (define click (first-named properties "hlinkClick"))
  (define r (and click (hash-ref links (x-attr click 'r:id "") #f)))
  (and r (string=? (car r) "hyperlink") (cdr r)))
(define (pieces e base p links slide-number)
  (define (own-text) (plain (string-append* (map x-text (named e "t")))))
  (define properties (first-named e "rPr"))
  (define h (piece-over base properties p))
  (define target (link-target properties links))
  (define (text s)
    (define shown (case (hash-ref h 'caps 'no) [(all small) (string-upcase s)] [else s]))
    ;; a line break may also stand in the text itself
    (define marks (marks-of h p target))
    (add-between (for/list ([line (in-list (regexp-split #rx"[\n\r\v\u2028\u2029]" shown))]) (run line marks)) (atom 'break #f "\n" marks)))
  (case (local-name e)
    [("r") (text (own-text))]
    [("br") (list (atom 'break #f "\n" (marks-of h p #f)))]
    [("fld") (text (if (and slide-number (equal? (x-attr e 'type) "slidenum")) (number->string slide-number) (own-text)))]
    ;; an equation, as the letters in it
    [("m" "oMath" "oMathPara") (list (run (plain (x-text e)) (marks-of h p #f)))]
    [else '()]))
(define (plain s) (if (for/or ([c (in-string s)]) (char=? c #\nul)) (string-replace s "\u0000" "") s))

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
        [else (values (plain low) font)]))

(define (numbered type n)
  (define base
    (cond [(regexp-match? #rx"^alphaLc" type) (letters n #\a)] [(regexp-match? #rx"^alphaUc" type) (letters n #\A)]
          [(regexp-match? #rx"^romanLc" type) (string-downcase (roman n))] [(regexp-match? #rx"^romanUc" type) (roman n)]
          [else (number->string n)]))
  (cond [(regexp-match? #rx"ParenBoth$" type) (string-append "(" base ")")] [(regexp-match? #rx"ParenR$" type) (string-append base ")")]
        [(regexp-match? #rx"Plain$" type) base] [else (string-append base ".")]))
;; a to z, then aa, bb
(define (letters n first) (make-string (min 20 (add1 (quotient (sub1 n) 26))) (integer->char (+ (char->integer first) (remainder (sub1 n) 26)))))
(define (roman n)
  (if (> n 3999)
      (number->string n)
      (let on ([n n] [parts '((1000 . "M") (900 . "CM") (500 . "D") (400 . "CD") (100 . "C") (90 . "XC") (50 . "L") (40 . "XL") (10 . "X") (9 . "IX") (5 . "V") (4 . "IV") (1 . "I"))])
        (cond [(zero? n) ""] [(>= n (caar parts)) (string-append (cdar parts) (on (- n (caar parts)) parts))] [else (on n (cdr parts))]))))
