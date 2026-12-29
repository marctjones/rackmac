#lang racket/base
;; Where the words of a Markdown deck's slide are in the note (docs/SLIDES.md, "Changing a slide"), so that a person can type on the slide and the note changes.
;;
;; A slide's words are lines: a paragraph, an item, a title, a table's cell, each line of code and each side of a line break. A line knows for each of its letters which
;; letters of the note it is made of, and which marks stand round it, such as the stars of bold words.
(require racket/contract/base racket/list racket/string
         (prefix-in md: "../rackmac-markdown/main.rkt") "main.rkt")
(provide
 (contract-out
  ;; from, to: in the note. path: the marks round it, the outermost first.
  [struct letter ([char char?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [path (listof mark?)])]
  ;; what stands round some words. from..inner-from opens it and inner-to..to closes it. fixed?: whether its words cannot be other than they are, as those of a bare address.
  [struct mark ([kind symbol?] [from exact-nonnegative-integer?] [inner-from exact-nonnegative-integer?] [inner-to exact-nonnegative-integer?] [to exact-nonnegative-integer?] [picture? boolean?])]
  ;; id: of the block that the line is of, as the slide has it. kind: 'title 'heading 'text 'item 'code 'cell or 'comment. from, to: all of it in the note. outer: where the block
  ;; begins, with an item's mark. last: where the block ends, with whatever else is in it.
  [struct line ([id any/c] [kind symbol?] [letters vector?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?]
                           [outer exact-nonnegative-integer?] [last exact-nonnegative-integer?] [loose? boolean?] [region any/c])]
  ;; A picture on a slide. text: where its words are, those in the brackets. alone?: whether nothing else is in its paragraph.
  [struct photo ([id any/c] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [text-from exact-nonnegative-integer?] [text-to exact-nonnegative-integer?] [dest string?]
                            [alone? boolean?] [outer exact-nonnegative-integer?] [last exact-nonnegative-integer?])]
  [slide-lines (-> md-deck? md-chunk? (listof line?))]
  [slide-photos (-> md-deck? md-chunk? (listof photo?))]
  [line-words (-> line? string?)]
  [one-line? (-> line? boolean?)]))                       ; whether Return can make no second one of it

(struct letter (char from to path) #:transparent)
(struct mark (kind from inner-from inner-to to picture?))      ; compared by eq?
(struct line (id kind letters from to outer last loose? region) #:transparent)
(struct photo (id from to text-from text-to dest alone? outer last) #:transparent)
(define (line-words l) (let ([ls (line-letters l)]) (build-string (vector-length ls) (lambda (i) (letter-char (vector-ref ls i))))))
(define (one-line? l) (and (memq (line-kind l) '(title heading cell)) #t))

;; ---- letters ----------------------------------------------------------------------------------------

;; What a block with words is made of: letters, 'break for the end of a line, and pictures as md:image. place: from the block's own text to the note.
;; segments: of the block, since the start of a later line may have more before it, as in a quotation.
(define (pieces-of inlines segments place text)
  (define (after at)            ; where the next line of the block begins, after a line's end
    (define next (for/first ([s (in-list segments)] #:when (>= (md:segment-source-start s) at)) (md:segment-source-start s)))
    (or next at))
  ;; a letter for each of these, from..to being as many letters in the block's text
  (define (plain s from path)
    (for/list ([c (in-string s)] [i (in-naturals from)]) (letter c (place i) (add1 (place i)) path)))
  (define (one-of s from to path)       ; several letters of the note are one or more of the slide's: the first of these has them
    (for/list ([c (in-string s)] [i (in-naturals)]) (letter c (if (zero? i) (place from) (last-place to)) (last-place to) path)))
  (define (last-place to) (add1 (place (sub1 to))))
  (define (words t path)
    (define value (md:text-value t))
    (define end (md:inline-end t))
    (let on ([at (md:inline-start t)] [i 0] [tokens (md:inline-tokens t)])
      (cond
        [(null? tokens) (if (= (- (string-length value) i) (- end at)) (plain (substring value i) at path) (one-of (substring value i) at end path))]
        [else
         (define k (car tokens))
         (define before (- (md:token-start k) at))
         (define start (+ i before))
         (define-values (its next)
           (case (md:token-role k)
             [(escape) (values (list (letter (string-ref value start) (place (md:token-start k)) (last-place (add1 (md:token-end k))) path)) (add1 (md:token-end k)))]
             [(entity)
              (define left (- end (md:token-end k)))
              ;; most are one letter; what is over when all the rest is plain says how many
              (define many (if (null? (cdr tokens)) (- (string-length value) start left) 1))
              (values (one-of (substring value start (+ start many)) (md:token-start k) (md:token-end k) path) (md:token-end k))]
             [else (values '() (md:token-end k))]))
         (append (plain (substring value i start) at path) its (on next (+ start (length its)) (cdr tokens)))])))
  (define (around x kind children path)
    (define-values (from to) (values (md:inline-start x) (md:inline-end x)))
    (define-values (first-in last-in) (if (null? children) (values from to) (values (md:inline-start (first children)) (md:inline-end (last children)))))
    (define m (mark kind (place from) (place first-in) (last-place last-in) (last-place to) (has-picture? children)))
    (walk children (append path (list m))))
  (define (walk is path)
    (append*
     (for/list ([x (in-list is)])
       (define-values (from to) (values (md:inline-start x) (md:inline-end x)))
       (cond
         [(md:text? x) (words x path)]
         [(md:soft-break? x) (list (letter #\space (place from) (place (after to)) path))]
         [(md:hard-break? x) (list (letter #\newline (place from) (place (after to)) path))]
         [(md:emph? x) (around x 'emph (md:emph-children x) path)]
         [(md:strong? x) (around x 'strong (md:strong-children x) path)]
         [(md:strike? x) (around x 'strike (md:strike-children x) path)]
         [(md:link? x)
          (cond [(null? (md:link-children x)) (one-of (md:link-dest x) from to path)]
                [else (around x (if (memq (md:link-kind x) '(autolink literal)) 'address 'link) (md:link-children x) path)])]
         [(md:code-span? x)
          (define-values (open close) (let ([ts (md:inline-tokens x)]) (values (md:token-end (first ts)) (md:token-start (last ts)))))
          (define value (md:code-span-value x))
          (define pad (if (= (- close open) (+ 2 (string-length value))) 1 0))
          (define m (mark 'code (place from) (place (+ open pad)) (last-place (- close pad)) (last-place to) #f))
          (if (= (- close open pad pad) (string-length value)) (plain value (+ open pad) (append path (list m))) (one-of value from to path))]
         [(md:image? x) (list x)]
         [(md:raw-html? x) '()]
         [else (define s (substring text from to)) (plain s from path)]))))
  (walk inlines '()))
(define (has-picture? is)
  (for/or ([x (in-list is)])
    (cond [(md:image? x) #t] [(md:emph? x) (has-picture? (md:emph-children x))] [(md:strong? x) (has-picture? (md:strong-children x))]
          [(md:strike? x) (has-picture? (md:strike-children x))] [(md:link? x) (has-picture? (md:link-children x))] [else #f])))

(define (blank? c) (memv c '(#\space #\tab)))
;; The spaces after the words of a block, which Markdown does not show, and which are there while a person types the next word.
(define (spaces-after text at) (let on ([i at]) (if (and (< i (string-length text)) (blank? (string-ref text i))) (on (add1 i)) i)))

;; ---- the lines of a slide ---------------------------------------------------------------------------

(define (block-segments b) (cond [(md:paragraph? b) (md:paragraph-segments b)] [(md:heading? b) (md:heading-segments b)] [else (md:table-cell-segments b)]))
;; The block with the words of one that the slide has: an item's is its first paragraph. #f for an item without words, and for a picture.
(define (words-block b)
  (cond [(md:list-item? b) (let ([kids (md:list-item-children b)]) (and (pair? kids) (or (md:paragraph? (car kids)) (md:heading? (car kids))) (car kids)))]
        [(md:leaf-block? b) b]
        [else #f]))
(define (item-content text b place)      ; where the words of an item go that has none
  (define ends (map md:token-end (filter (lambda (k) (memq (md:token-role k) '(bullet ordered-marker task-marker))) (md:block-tokens b))))
  (define at (add1 (place (sub1 (apply max (md:list-item-marker-end b) ends)))))
  (if (and (< at (string-length text)) (char=? (string-ref text at) #\space)) (add1 at) at))

(define (slide-lines t c)
  (define text (md-deck-text t))
  (define blocks (md-chunk-blocks t c))
  (define title-id
    (for/first ([b (in-list blocks)] #:when (and (eq? (third b) 'main) (not (background? (second b))))) (and (md:heading? (second b)) (first b))))
  ;; whether an empty line stands between an item and the one before it
  (define (apart-from-before? outer)
    (and (for/or ([its (in-list blocks)]) (and (md:list-item? (second its)) (< ((fourth its) (md:block-start (second its))) outer)))
         (let on ([i (sub1 outer)] [ends 0])
           (cond [(or (< i 0) (not (memv (string-ref text i) '(#\space #\tab #\> #\return #\newline)))) (>= ends 2)]
                 [else (on (sub1 i) (if (char=? (string-ref text i) #\newline) (add1 ends) ends))]))))
  (define of-blocks
    (append*
     (for/list ([its (in-list blocks)])
       (define-values (id b region place) (apply values its))
       (define its-block (words-block b))
       (define outer (place (md:block-start b)))
       (define last-at (let ([end (md:block-end b)]) (if (> end (md:block-start b)) (add1 (place (sub1 end))) (place end))))
       (define kind (cond [(md:list-item? b) 'item] [(md:heading? b) (if (eqv? id title-id) 'title 'heading)] [(md:code-block? b) 'code] [(md:table-cell? b) 'cell] [else 'text]))
       (define loose? (and (md:list-item? b) (or (regexp-match? #px"^[^\n]*\r?\n[ \t>]*\r?\n[ \t>]*(?:[-+*]|[0-9]+[.)])[ \t]" text outer) (apart-from-before? outer))))
       (define (made letters from to) (line id kind (list->vector letters) from to outer last-at (and loose? #t) region))
       (cond
         [(md:code-block? b)
          (for/list ([l (in-list (md:code-block-lines b))])
            (define-values (from to) (values (place (first l)) (if (> (second l) (first l)) (add1 (place (sub1 (second l)))) (place (first l)))))
            (define words (string-trim (substring text from to) "\r" #:left? #f))
            (made (append* (for/list ([ch (in-string words)] [i (in-naturals from)])
                             (if (char=? ch #\tab) (cons (letter #\space i (add1 i) '()) (for/list ([_ (in-range 3)]) (letter #\space (add1 i) (add1 i) '()))) (list (letter ch i (add1 i) '())))))
                  from (+ from (string-length words))))]
         [(lone-picture? b) '()]
         [(not its-block) (if (md:list-item? b) (let ([at (item-content text b place)]) (list (made '() at (spaces-after text at)))) '())]
         [else
          (define pieces (filter letter? (pieces-of (md:block-inlines its-block) (block-segments its-block) place text)))
          (define segments (block-segments its-block))
          (define from (if (null? segments) (place (md:block-start its-block)) (place (md:segment-source-start (first segments)))))
          (define end
            (cond [(null? segments) (spaces-after text (max from (if (md:heading? b) last-at from)))]
                  [else (define s (last segments)) (define n (md:segment-source-length s)) (if (zero? n) (place (md:segment-source-start s)) (add1 (place (+ (md:segment-source-start s) n -1))))]))
          (define to (if (or (md:table-cell? b) (regexp-match? #px"^[ \t]*#+[ \t]*(?:\r?\n|$)" (substring text end (min (string-length text) (+ end 40))))) end (spaces-after text end)))
          (define spaces (for/list ([i (in-range end to)]) (letter #\space i (add1 i) '())))
          ;; a line break makes two lines of one block
          (let on ([ls (append pieces (if (null? pieces) '() spaces))] [from from])
            (define-values (its rest) (splitf-at ls (lambda (l) (not (char=? (letter-char l) #\newline)))))
            (cond [(null? rest) (list (made its from to))]
                  [else (cons (made its from (letter-from (car rest))) (on (cdr rest) (letter-to (car rest))))]))]))))
  (append of-blocks (if (eq? (md-deck-mode t) 'marp) (comment-lines text c) '())))

;; Marp's notes are comments, whose words are as they stand there.
(define (comment-lines text c)
  (append*
   (for/list ([m (in-list (regexp-match-positions* #px"<!--(.*?)-->" text (md-chunk-start c) (md-chunk-end c) #:match-select values))] [n (in-naturals)]
              #:unless (comment-directives (substring text (car (second m)) (cdr (second m)))))
     (define-values (from to) (values (car (second m)) (cdr (second m))))
     (define words (substring text from to))
     (define start (+ from (- (string-length words) (string-length (string-trim words #:right? #f)))))
     (define end (max start (- to (- (string-length words) (string-length (string-trim words #:left? #f))))))
     (let on ([at start])
       (define break (for/first ([i (in-range at end)] #:when (char=? (string-ref text i) #\newline)) i))
       (define to (or break end))
       (define its-end (if (and break (> to at) (char=? (string-ref text (sub1 to)) #\return)) (sub1 to) to))
       (define its (line (list 'comment n) 'comment (for/vector ([ch (in-string (substring text at its-end))] [i (in-naturals at)]) (letter ch i (add1 i) '())) at its-end (caar m) (cdar m) #f 'notes))
       (if break (cons its (on (add1 break))) (list its))))))

;; ---- its pictures -----------------------------------------------------------------------------------

(define (lone-picture? b)
  (and (md:paragraph? b)
       (let ([is (filter (lambda (x) (not (md:soft-break? x))) (md:block-inlines b))]) (and (= (length is) 1) (md:image? (car is))))))
(define (background? b) (and (lone-picture? b) (regexp-match? #px"(^|\\s)bg(\\s|$)" (picture-words (findf md:image? (md:block-inlines b))))))
(define (picture-words i) (string-append* (for/list ([c (in-list (md:image-children i))]) (if (md:text? c) (md:text-value c) ""))))
(define (slide-photos t c)
  (append*
   (for/list ([its (in-list (md-chunk-blocks t c))])
     (define-values (id b _region place) (apply values its))
     (define words (words-block b))
     (define outer (place (md:block-start b)))
     (define last-at (if (> (md:block-end b) (md:block-start b)) (add1 (place (sub1 (md:block-end b)))) outer))
     (for/list ([i (in-list (if words (pictures-in (md:block-inlines words)) '()))])
       (define (at n) (add1 (place (sub1 n))))
       (define-values (open close) (let ([ts (md:inline-tokens i)]) (values (findf (lambda (k) (eq? (md:token-role k) 'link-open)) ts) (findf (lambda (k) (eq? (md:token-role k) 'link-close)) ts))))
       (photo id (place (md:inline-start i)) (at (md:inline-end i)) (at (md:token-end open)) (place (md:token-start close)) (md:image-dest i) (lone-picture? b) outer last-at)))))
(define (pictures-in is)
  (append* (for/list ([x (in-list is)])
             (cond [(md:image? x) (list x)] [(md:emph? x) (pictures-in (md:emph-children x))] [(md:strong? x) (pictures-in (md:strong-children x))]
                   [(md:strike? x) (pictures-in (md:strike-children x))] [(md:link? x) (pictures-in (md:link-children x))] [else '()]))))
