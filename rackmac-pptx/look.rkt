#lang racket/base
;; How words on a slide look, as a person changes it: bold and the like, the size and the colour of letters, and on which side paragraphs stand, their bullets and
;; their level in a list. A look is one's own or comes from the layout, the master or a table's style, so what is there now is asked of the reader.
(require racket/contract/base racket/list racket/match "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "body.rkt" "change.rkt" "main.rkt")
(define range/c (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))
(provide
 (contract-out
  ;; slide, shape or cell, the words there, which of them, what to do. With nothing between the two places it is the word there. With #f for both it is all
  ;; the words, whatever they are.
  [with-slide-look (-> presentation? string? (listof exact-nonnegative-integer?) (or/c #f string?) range/c look-change/c presentation?)]
  ;; The same words made a link to an address, or no longer one with #f. Where nothing is selected and the caret is in a link, it is that link.
  [with-slide-link (-> presentation? string? (listof exact-nonnegative-integer?) string? range/c (or/c #f string?) presentation?)]
  ;; A txBody whose words say themselves how they look, and no longer have it from a layout or a master. For paste.rkt.
  [body-with-own-looks (-> x? (listof paragraph-look?) x?)]
  [look-change/c flat-contract?]
  [text-sizes (listof real?)]
  [next-size (-> real? real?)] [size-before (-> real? real?)]))

;; The first three are taken back where all of the words have them, and so are bullets. A size is in points.
(define look-change/c
  (flat-named-contract 'look-change/c
                       (lambda (v)
                         (match v
                           [(or 'bold 'italic 'underline 'larger 'smaller) #t]
                           [(cons 'size (? (lambda (n) (and (real? n) (<= 1 n 4000))))) #t]
                           [(cons 'color (? string? (regexp #px"^#[0-9a-fA-F]{6}$"))) #t]
                           [(cons 'align (or 'left 'center 'right)) #t]
                           [(cons 'list (or 'bullet 'number)) #t]
                           [(cons 'level (or 1 -1)) #t]
                           [_ #f]))))
(define text-sizes '(8 9 10 10.5 11 12 14 16 18 20 24 28 32 36 40 44 48 54 60 66 72 80 88 96))

(define (with-slide-look p slide place said range change)
  (void (place-of p slide))
  (define looks (or (presentation-looks p slide place) (raise-user-error moved-on)))
  (define end (if (null? looks) 0 (paragraph-look-to (last looks))))
  (define relook
    (match change
      [(cons (or 'align 'list 'level) _) (paragraphs-changed looks (or range (cons 0 end)) change)]
      [_ (letters-changed looks (if (and said range) (chosen-letters said range) (cons 0 end)) change)]))
  (in-turn p (slide-tree-changed slide (lambda (_root tree)
                                         (tree-with-element tree place
                                                            (lambda (e)
                                                              (define body (first-named e "txBody"))
                                                              (cond [(and said (not (string=? (body-words body) said))) (raise-user-error moved-on)]
                                                                    [(not body) e]
                                                                    [else (struct-copy x e [kids (swap (x-kids e) body (relook body))])])))))))

;; ---- links ------------------------------------------------------------------------------------------

(define (with-slide-link p slide place said range address)
  (void (place-of p slide))
  (define looks (or (presentation-looks p slide place) (raise-user-error moved-on)))
  (define its (or (link-around looks range) (if range (chosen-letters said range) (cons 0 (string-length said)))))
  ;; an empty line has nothing that could lead anywhere
  (define (within n) (min n (string-length said)))
  (unless (regexp-match? #px"[^\n\v]" said (within (car its)) (within (cdr its))) (raise-user-error "Type the words that are to be a link first."))
  (define (relinked id)
    (define (linked look _at)
      (define kept (filter (lambda (k) (not ((kid-named? '("hlinkClick")) k))) (x-kids look)))
      (define-values (before after) (splitf-at kept (lambda (k) (not ((kid-named? '("hlinkMouseOver" "rtl" "extLst")) k)))))
      (cond [(string=? (local-name look) "endParaRPr") look]
            [else (struct-copy x look [kids (append before (if id (list (x (sibling-name look "hlinkClick") (list (cons 'r:id id)) '())) '()) after)])]))
    (slide-tree-changed slide (lambda (_root tree)
                                (tree-with-element tree place
                                                   (lambda (e)
                                                     (define body (first-named e "txBody"))
                                                     (and body (string=? (body-words body) said)
                                                          (struct-copy x e [kids (swap (x-kids e) body (body-with-looks body (car its) (cdr its) #:letters linked))])))))))
  (in-turn-within p slide
                  (lambda (f)
                    (cond
                      [address
                       (define layout (or (relationship-of-type f slide "slideLayout") (raise-user-error moved-on)))
                       (define-values (relations id) (with-relationship f slide (string-append (type-base layout) "hyperlink") address #:outside? #t))
                       (hash-set ((relinked id) f) (relations-name slide) relations)]
                      [else ((relinked #f) f)]))))
;; All of the link that the caret is in, or #f.
(define (link-around looks range)
  (define at (and range (= (car range) (cdr range)) (car range)))
  (define links (if at (filter (lambda (s) (hash-ref (third s) 'link #f)) (append-map paragraph-look-stretches looks)) '()))
  (define here (findf (lambda (s) (<= (first s) at (second s))) links))
  (and here
       (for/fold ([its (cons (first here) (second here))]) ([s (in-list (append links (reverse links)))] #:when (equal? (hash-ref (third s) 'link) (hash-ref (third here) 'link)))
         (cond [(= (first s) (cdr its)) (cons (car its) (second s))] [(= (second s) (car its)) (cons (first s) (cdr its))] [else its]))))

;; ---- letters ----------------------------------------------------------------------------------------

;; -> (cons from to); nowhere in an empty shape, whose next letters it is about then.
(define (chosen-letters words range)
  (define (letter? i) (and (<= 0 i) (< i (string-length words)) (let ([c (string-ref words i)]) (or (char-alphabetic? c) (char-numeric? c)))))
  (match range
    [(cons a b) #:when (> b (string-length words)) (raise-user-error moved-on)]
    [(cons a b) #:when (< a b) range]
    [(cons a _)
     (cond [(string=? words "") range]
           [(and (letter? a) (letter? (sub1 a)))
            (cons (let back ([i a]) (if (letter? (sub1 i)) (back (sub1 i)) i)) (let on ([i a]) (if (letter? i) (on (add1 i)) i)))]
           [else (raise-user-error "Select the words first.")])]))

(define ((letters-changed looks range change) body)
  (match-define (cons from to) range)
  (define stretches (append-map paragraph-look-stretches looks))
  ;; what is there now, or in empty paragraphs what comes there
  (define chosen
    (let ([its (for/list ([s (in-list stretches)] #:when (and (< (first s) to) (> (second s) from))) (third s))])
      (if (pair? its) its (for/list ([l (in-list looks)] #:when (<= from (paragraph-look-from l) to)) (paragraph-look-end l)))))
  (define (marks-at at) (marks-in looks stretches at))
  (define (toggled key) (not (andmap (lambda (m) (hash-ref m key #f)) chosen)))
  (define (yes key) (if (toggled key) "1" "0"))
  (define relook
    (match change
      ['bold (let ([v (yes 'bold)]) (lambda (look _at) (x-set-attr look 'b v)))]
      ['italic (let ([v (yes 'italic)]) (lambda (look _at) (x-set-attr look 'i v)))]
      ['underline (let ([v (if (toggled 'underline) "sng" "none")]) (lambda (look _at) (x-set-attr look 'u v)))]
      ['larger (lambda (look at) (sized look (next-size (hash-ref (marks-at at) 'size 18.0))))]
      ['smaller (lambda (look at) (sized look (size-before (hash-ref (marks-at at) 'size 18.0))))]
      [(cons 'size n) (lambda (look _at) (sized look n))]
      [(cons 'color c) (lambda (look _at) (colored look (substring c 1)))]))
  (body-with-looks body from to #:letters relook))

(define (marks-in looks stretches at)
  (or (for/first ([s (in-list stretches)] #:when (and (<= (first s) at) (< at (second s)))) (third s))
      (for/first ([l (in-list looks)] #:when (<= (paragraph-look-from l) at (paragraph-look-to l))) (paragraph-look-end l))
      (hasheq)))

(define (body-with-own-looks body looks)
  (define stretches (append-map paragraph-look-stretches looks))
  (define (own look at)
    (define marks (marks-in looks stretches at))
    (define (also look key yes) (if (or (x-attr look key) (not yes)) look (x-set-attr look key yes)))
    (define marked (also (also (also look 'sz (let ([n (hash-ref marks 'size #f)]) (and n (x-attr (sized look n) 'sz)))) 'b (and (hash-ref marks 'bold #f) "1")) 'i (and (hash-ref marks 'italic #f) "1")))
    (define color (hash-ref marks 'color #f))
    (define in-color (if (and (string? color) (= (string-length color) 7) (not (ormap (kid-named? fills) (x-kids marked)))) (colored marked (substring color 1)) marked))
    (define font (hash-ref marks 'font #f))
    (cond
      [(and font (not (first-named in-color "latin")))
       (define-values (before after) (splitf-at (x-kids in-color) (lambda (k) (not ((kid-named? '("ea" "cs" "sym" "hlinkClick" "hlinkMouseOver" "rtl" "extLst")) k)))))
       (struct-copy x in-color [kids (append before (list (x (sibling-name look "latin") (list (cons 'typeface font)) '())) after)])]
      [else in-color]))
  (define end (if (null? looks) 0 (paragraph-look-to (last looks))))
  (define (own-paragraph said i)
    (define now (list-ref looks i))
    (define aligned (if (x-attr said 'algn) said (x-set-attr said 'algn (case (paragraph-look-align now) [(center) "ctr"] [(right) "r"] [(justify) "just"] [else "l"]))))
    (cond [(ormap (kid-named? '("buNone" "buChar" "buAutoNum" "buBlip")) (x-kids said)) aligned]
          [(paragraph-look-bullet now)
           (define placed (x-set-attr (x-set-attr aligned 'marL (in-units (paragraph-look-margin now))) 'indent (in-units (paragraph-look-indent now))))
           (listed placed now (paragraph-look-bullet now))]
          [else (listed aligned now #f)]))
  (body-with-looks (body-with-looks body 0 end #:letters own) 0 end #:paragraph own-paragraph))

(define (sized look n) (x-set-attr look 'sz (number->string (inexact->exact (round (* 100 n))))))
(define most-size 4000)
(define (next-size now) (or (findf (lambda (n) (> n now)) text-sizes) (min most-size (* 10 (add1 (floor (/ now 10)))))))
(define (size-before now)
  (define top (last text-sizes))
  (cond [(> now (+ top 4)) (max top (* 10 (sub1 (ceiling (/ now 10)))))]
        [else (or (findf (lambda (n) (< n now)) (reverse text-sizes)) (max 1 (sub1 now)))]))

(define fills '("noFill" "solidFill" "gradFill" "blipFill" "pattFill" "grpFill"))
(define (colored look hex)
  (define (drawing name) (sibling-name look name))
  (define-values (line others) (partition (kid-named? '("ln")) (filter (lambda (k) (not ((kid-named? fills) k))) (x-kids look))))
  (struct-copy x look [kids (append line (list (x (drawing "solidFill") '() (list (x (drawing "srgbClr") (list (cons 'val (string-upcase hex))) '())))) others)]))
(define ((kid-named? names) k) (and (x? k) (member (local-name k) names) #t))
(define (sibling-name e name) (string->symbol (regexp-replace #rx"[^:]*$" (symbol->string (x-name e)) name)))

;; ---- paragraphs -------------------------------------------------------------------------------------

(define ((paragraphs-changed looks range change) body)
  (match-define (cons from to) range)
  ;; as body-with-looks goes by it: not one that the selection only reaches the beginning of
  (define (touched? l)
    (define-values (start end) (values (paragraph-look-from l) (paragraph-look-to l)))
    (and (<= from end) (or (< start to) (and (= start to) (or (= from to) (= start end))))))
  (define touched (filter touched? looks))
  (define kind (match change [(cons 'list k) (and (not (andmap (lambda (l) (eq? (paragraph-look-bullet l) k)) touched)) k)] [_ #f]))
  (body-with-looks body from to
                   #:paragraph (lambda (said i)
                                 (define now (list-ref looks i))
                                 (match change
                                   [(cons 'align side) (x-set-attr said 'algn (case side [(left) "l"] [(center) "ctr"] [else "r"]))]
                                   [(cons 'list _) (listed said now kind)]
                                   [(cons 'level by) (leveled said now by)]))))

(define-values (level-step hanging) (values 36 27))       ; points: a level further in, and from a bullet to its text
(define (in-units points) (number->string (inexact->exact (round (* 12700 points)))))

;; kind: 'bullet, 'number, or #f for an ordinary paragraph.
(define (listed said now kind)
  (define level (paragraph-look-level now))
  (define hangs? (and (negative? (paragraph-look-indent now)) (>= (paragraph-look-margin now) (- (paragraph-look-indent now)))))
  (define set-in
    (cond [(not kind) (x-set-attr (x-set-attr said 'marL (in-units (* level level-step))) 'indent "0")]
          [hangs? said]
          [else (x-set-attr (x-set-attr said 'marL (in-units (+ hanging (* level level-step)))) 'indent (in-units (- hanging)))]))
  (define (drawing name . attrs) (x (sibling-name said name) attrs '()))
  (define new
    (case kind
      [(bullet) (list (drawing "buFont" '(typeface . "Arial")) (drawing "buChar" '(char . "\u2022")))]
      [(number) (list (drawing "buFont" '(typeface . "+mj-lt")) (drawing "buAutoNum" '(type . "arabicPeriod")))]
      [else (list (drawing "buNone"))]))
  (define kept (filter (lambda (k) (not ((kid-named? '("buFontTx" "buFont" "buNone" "buAutoNum" "buChar" "buBlip")) k))) (x-kids set-in)))
  ;; these come between how large the bullet is and the tab stops
  (define-values (before after) (splitf-at kept (lambda (k) (not ((kid-named? '("tabLst" "defRPr" "extLst")) k)))))
  (struct-copy x set-in [kids (append before new after)]))

;; Its margin comes with the level, unless the paragraph has one of its own, which then goes along.
(define (leveled said now by)
  (define level (max 0 (min 8 (+ (paragraph-look-level now) by))))
  (cond
    [(= level (paragraph-look-level now)) said]
    [else
     (define at (if (zero? level) (x-remove-attr said 'lvl) (x-set-attr said 'lvl (number->string level))))
     (if (x-attr said 'marL) (x-set-attr at 'marL (in-units (max 0 (- (paragraph-look-indent now)) (+ (paragraph-look-margin now) (* by level-step))))) at)]))
