#lang racket/base
;; What words in effect say of letters and of paragraphs, each with one name for each thing and its value, in Word's own units.
(require racket/contract/base racket/list racket/string "read.rkt" "words.rkt")
(define look/c (and/c hash? immutable?))
(provide
 (contract-out
  ;; font size bold italic caps small-caps strike hidden color fill underline position language inserted deleted
  [letters-look (-> rtf? entries? look/c)]
  ;; align left right first before after line contextual shading borders tabs outline page-before keep-next keep-lines
  [paragraph-look (-> rtf? entries? look/c)]
  [usual-letters (-> rtf? look/c)]
  [usual-paragraph look/c]
  [style-looks (-> rtf? (or/c #f exact-integer?) (values look/c look/c))]      ; of a paragraph style: of the paragraph and of its letters
  [color-at (-> rtf? (or/c #f exact-integer?) (or/c #f string?))]
  [family-of (-> rtf? string? string?)]        ; a font's name for people, where the file has it as Apple's programs write it
  [stamp->date (-> (or/c #f exact-integer?) string?)]
  [date->stamp (-> string? exact-integer?)]
  [languages (hash/c exact-integer? string?)]))

(define (color-at r n) (let ([all (rtf-colors r)]) (and n (< -1 n (vector-length all)) (vector-ref all n))))

;; TextEdit and other programs on a Mac name one font of a family, such as Helvetica-BoldOblique, and say its boldness beside it.
(define (family-of r name)
  (cond
    [(and (rtf-apple? r) (regexp-match #px"^([A-Za-z0-9 ]+?)(?:PS)?(?:MT)?(?:-([A-Za-z]+))?$" name))
     => (lambda (m)
          (define base (second m))
          (cond [(or (third m) (not (string=? base name))) (string-trim (regexp-replace* #px"([a-z])([A-Z])" base "\\1 \\2"))]
                [(regexp-match? #px"^(Helvetica|Arial|Times|Courier)[A-Z]" name) (regexp-replace* #px"([a-z])([A-Z])" base "\\1 \\2")]
                [else name]))]
    [else name]))

(define (usual-letters r)
  (define f (hash-ref (rtf-fonts r) (hash-ref (rtf-words r) 'deff 0) #f))
  (hasheq 'font (if (and f (not (string=? (font-name f) ""))) (family-of r (font-name f)) "Times New Roman") 'size 24 'bold #f 'italic #f 'caps #f 'small-caps #f 'strike #f 'hidden #f
          'color #f 'fill #f 'underline #f 'position #f 'language #f 'inserted #f 'deleted #f))

(define (letters-look r entries)
  (define (its name) (number-of entries name))
  (define (on? name) (switched-on? entries name))
  (define (which . names) (for/first ([e (in-list entries)] #:when (memq (entry-name e) names)) e))
  (define usual (usual-letters r))
  (define f (hash-ref (rtf-fonts r) (its 'f) #f))
  (define line (for/first ([e (in-list entries)] #:when (eq? (same-look (entry-name e)) 'ul)) e))
  (define place (which 'super 'sub 'nosupersub 'up 'dn))
  (define (change on by at)
    (and (on? on)
         (let ([n (or (its by) 0)]) (list (if (< -1 n (vector-length (rtf-authors r))) (vector-ref (rtf-authors r) n) "Unknown") (stamp->date (its at))))))
  (hasheq 'font (if (and f (not (string=? (font-name f) ""))) (family-of r (font-name f)) (hash-ref usual 'font))
          'size (max 1 (min 3276 (or (its 'fs) 24)))
          'bold (on? 'b) 'italic (on? 'i) 'caps (on? 'caps) 'small-caps (on? 'scaps)
          'strike (or (on? 'strike) (on? 'striked)) 'hidden (on? 'v)
          'color (color-at r (its 'cf))
          'fill (or (and (its 'highlight) (positive? (its 'highlight)) (color-at r (its 'highlight))) (color-at r (its 'chcbpat)) (color-at r (its 'cb)))
          'underline (and line (not (eq? (entry-name line) 'ulnone)) (not (eqv? (entry-number line) 0)))
          'position (and place (case (entry-name place) [(super) (and (not (eqv? (entry-number place) 0)) "superscript")] [(sub) (and (not (eqv? (entry-number place) 0)) "subscript")] [else #f]))
          'language (cond [(on? 'noproof) "zxx"] [else (hash-ref languages (its 'lang) #f)])
          'inserted (change 'revised 'revauth 'revdttm)
          'deleted (change 'deleted 'revauthdel 'revdttmdel)))

(define usual-paragraph
  (hasheq 'align "left" 'left 0 'right 0 'first 0 'before 0 'after 0 'line '(240 "auto") 'contextual #f 'shading #f 'borders '() 'tabs '() 'outline #f 'page-before #f 'keep-next #f 'keep-lines #f))
(define (within v) (max -31680 (min 31680 v)))
(define (paragraph-look r entries)
  (define (its name) (number-of entries name))
  (define (length . names) (within (or (ormap its names) 0)))
  (define align (for/first ([e (in-list entries)] #:when (eq? (same-look (entry-name e)) 'q)) (entry-name e)))
  (define line (its 'sl))
  (define auto 280)                    ; the space that a program chooses, as Word does
  (hasheq 'align (case align [(qc) "center"] [(qr) "right"] [(qj qd qk qt) "both"] [else "left"])
          'left (length 'li 'lin) 'right (length 'ri 'rin) 'first (length 'fi)
          'before (if (switched-on? entries 'sbauto) auto (max 0 (length 'sb))) 'after (if (switched-on? entries 'saauto) auto (max 0 (length 'sa)))
          'line (cond [(or (not line) (zero? line)) '(240 "auto")] [(eqv? (its 'slmult) 1) (list (min 31680 (abs line)) "auto")] [(negative? line) (list (min 31680 (- line)) "exact")] [else (list (min 31680 line) "atLeast")])
          'contextual (switched-on? entries 'contextualspace)
          'shading (color-at r (its 'cbpat))
          'borders (borders-of r entries)
          'tabs (tabs-of entries)
          'outline (let ([n (its 'outlinelevel)]) (and n (<= 0 n 8) n))
          'page-before (switched-on? entries 'pagebb) 'keep-next (switched-on? entries 'keepn) 'keep-lines (switched-on? entries 'keep)))

;; (list side style eighths-of-a-point "RRGGBB"-or-#f points-to-the-text) each, in the order that Word has them
(define (borders-of r entries)
  (define-values (all sides)
    (for/fold ([all (hasheq)] [sides '()]) ([e (in-list (reverse entries))])
      (define w (entry-name e))
      (define (say key v) (for/fold ([all all]) ([s (in-list sides)]) (hash-update all s (lambda (h) (hash-set h key v)) (hasheq))))
      (cond
        [(border-of w) (values all (case w [(brdrt) '(top)] [(brdrl) '(left)] [(brdrb) '(bottom)] [(brdrr) '(right)] [(brdrbtw) '(between)] [(box) '(top left bottom right)] [else '()]))]
        [(null? sides) (values all sides)]
        [(eq? w 'brdrw) (values (say 'width (or (entry-number e) 0)) sides)]
        [(eq? w 'brdrcf) (values (say 'color (color-at r (entry-number e))) sides)]
        [(eq? w 'brsp) (values (say 'space (or (entry-number e) 0)) sides)]
        [(memq w '(brdrnone brdrnil brdrtbl)) (values (say 'style #f) sides)]
        [(border-word? w) (values (say 'style (case w [(brdrdb) "double"] [(brdrdot) "dotted"] [(brdrdash brdrdashsm) "dashed"] [(brdrth) "thick"] [else "single"])) sides)]
        [else (values all sides)])))
  (for*/list ([side (in-list '(top left bottom right between))] [h (in-value (hash-ref all side #f))] #:when (and h (hash-ref h 'style #f)))
    (list side (hash-ref h 'style) (max 2 (min 96 (round (* 8 (/ (hash-ref h 'width 15) 20))))) (hash-ref h 'color #f) (max 0 (min 31 (round (/ (hash-ref h 'space 0) 20)))))))

;; (list twips kind leader-or-#f) each, in order
(define (tabs-of entries)
  (define-values (all _kind _leader)
    (for/fold ([all '()] [kind "left"] [leader #f]) ([e (in-list (reverse entries))])
      (case (entry-name e)
        [(tqr) (values all "right" leader)] [(tqc) (values all "center" leader)] [(tqdec) (values all "decimal" leader)]
        [(tldot tlmdot) (values all kind "dot")] [(tlhyph) (values all kind "hyphen")] [(tlul tlth tleq) (values all kind "underscore")]
        [(tx) (values (cons (list (within (or (entry-number e) 0)) kind leader) all) "left" #f)]
        [(tb) (values (cons (list (within (or (entry-number e) 0)) "bar" #f) all) "left" #f)]
        [else (values all kind leader)])))
  (sort (remove-duplicates all = #:key car) < #:key car))

(define (style-looks r n)
  (define s (hash-ref (rtf-styles r) (cons 'paragraph (or n 0)) #f))
  (if s (values (paragraph-look r (style-paragraph s)) (letters-look r (style-letters s))) (values usual-paragraph (usual-letters r))))

;; ---- days -------------------------------------------------------------------------------------------

;; A number with the minute, hour, day, month and year in its bits. The time is where the person was, as Word has it.
(define (stamp->date n)
  (define (part from bits) (bitwise-bit-field (bitwise-and (or n 0) #xFFFFFFFF) from (+ from bits)))
  (define (two n) (string-append (if (< n 10) "0" "") (number->string n)))
  (define-values (minute hour day month year) (values (part 0 6) (part 6 5) (part 11 5) (part 16 4) (part 20 9)))
  (if (and (<= 1 day 31) (<= 1 month 12) (< hour 24) (< minute 60)) (format "~a-~a-~aT~a:~a:00Z" (+ 1900 year) (two month) (two day) (two hour) (two minute)) "1900-01-01T00:00:00Z"))
(define (date->stamp s)
  (define m (regexp-match #px"^([0-9]{4})-([0-9]{2})-([0-9]{2})(?:T([0-9]{2}):([0-9]{2}))?" s))
  (define (its i) (or (and m (list-ref m i) (string->number (list-ref m i))) 0))
  (define n (+ (its 5) (* 64 (its 4)) (* 2048 (its 3)) (* 65536 (its 2)) (* 1048576 (max 0 (- (its 1) 1900)))))
  (if (>= n (expt 2 31)) (- n (expt 2 32)) n))

(define languages
  (hasheqv 1024 "zxx" 1025 "ar-SA" 1026 "bg-BG" 1027 "ca-ES" 1028 "zh-TW" 1029 "cs-CZ" 1030 "da-DK" 1031 "de-DE" 1032 "el-GR" 1033 "en-US" 1034 "es-ES" 1035 "fi-FI" 1036 "fr-FR" 1037 "he-IL"
           1038 "hu-HU" 1039 "is-IS" 1040 "it-IT" 1041 "ja-JP" 1042 "ko-KR" 1043 "nl-NL" 1044 "nb-NO" 1045 "pl-PL" 1046 "pt-BR" 1048 "ro-RO" 1049 "ru-RU" 1050 "hr-HR" 1051 "sk-SK" 1053 "sv-SE"
           1054 "th-TH" 1055 "tr-TR" 1057 "id-ID" 1058 "uk-UA" 1060 "sl-SI" 1061 "et-EE" 1062 "lv-LV" 1063 "lt-LT" 1066 "vi-VN" 1069 "eu-ES" 1078 "af-ZA" 1081 "hi-IN" 1110 "gl-ES" 2052 "zh-CN"
           2055 "de-CH" 2057 "en-GB" 2058 "es-MX" 2060 "fr-BE" 2064 "it-CH" 2067 "nl-BE" 2068 "nn-NO" 2070 "pt-PT" 3079 "de-AT" 3081 "en-AU" 3082 "es-ES" 3084 "fr-CA" 4105 "en-CA" 4108 "fr-CH"
           5129 "en-NZ" 6153 "en-IE" 7177 "en-ZA" 11274 "es-AR"))
