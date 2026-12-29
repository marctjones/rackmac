#lang racket/base
;; The words of a shape on an OpenDocument slide as a person changes them: one string, with a newline between two paragraphs and at a line break, and what goes back into the
;; file's own elements. Only the paragraphs that differ are touched, and in them every span that is left keeps its style, as rackmac-pptx/body.rkt does it for a .pptx file.
;;
;; A holder is the element that has the paragraphs and lists in it: a draw:text-box, a drawn shape or a table's cell.
(require racket/contract/base racket/list racket/string "../rackmac-docx/xml.rkt" (only-in "../rackmac-pptx/body.rkt" edits plain))
(provide
 (contract-out
  [holder-lines (-> x? (listof string?))]                ; the words of each of its paragraphs
  [holder-words (-> x? string?)]
  ;; With other words. exn:fail:user where they cannot be put in. above: as rackmac-pptx/body.rkt has it.
  [holder-with-words (->* (x? string?) (#:above (or/c #f exact-nonnegative-integer?)) x?)]
  ;; With other styles from one letter to another. letters: given the name of a span's style, or #f, and the place of its first letter, gives the new one's name; paragraph: the same of each
  ;; paragraph that the range touches, with its number.
  [holder-with-styles (->* (x? exact-nonnegative-integer? exact-nonnegative-integer?)
                           (#:letters (or/c #f (-> (or/c #f string?) exact-nonnegative-integer? string?)) #:paragraph (or/c #f (-> (or/c #f string?) exact-nonnegative-integer? string?))) x?)]))

;; ---- a paragraph ------------------------------------------------------------------------------------

;; What is in a paragraph, read: strings with every space, tab and line break that shows as a letter of its own, spans and links with the same in them, and any other element as it is.
(define (inside? k) (and (memq (x-name k) '(text:span text:a)) #t))
(define silent '(office:annotation office:annotation-end text:note text:bookmark text:bookmark-start text:bookmark-end text:soft-page-break text:ruby))
(define (decoded kids)
  (define space? #t)                    ; whether a space that comes now is one too many
  (let all ([kids kids])
    (joined
     (for/list ([k (in-list kids)] #:when (or (string? k) (x? k)))
       (cond
         [(string? k)
          (define t (regexp-replace* #px"[ \t\r\n\f\v]+" k " "))
          (define shown (if (and space? (string-prefix? t " ")) (substring t 1) t))
          (unless (string=? t "") (set! space? (string-suffix? t " ")))
          shown]
         [else
          (case (x-name k)
            [(text:span text:a) (struct-copy x k [kids (all (x-kids k))])]
            [(text:s) (set! space? #f) (make-string (max 1 (min 1000 (or (string->number (x-attr k 'text:c "1") 10) 1))) #\space)]
            [(text:tab) (set! space? #f) "\t"]
            [(text:line-break) (set! space? #t) "\n"]
            [else (unless (string=? (piece-words k) "") (set! space? #f)) k])])))))
(define (joined pieces)                 ; strings beside each other as one, and no empty ones
  (cond
    [(null? pieces) '()]
    [(string? (car pieces))
     (define-values (strings more) (splitf-at pieces string?))
     (define s (string-append* strings))
     (if (string=? s "") (joined more) (cons s (joined more)))]
    [else (cons (car pieces) (joined (cdr pieces)))]))
;; A field shows its words, and is one thing.
(define (piece-words k) (cond [(string? k) k] [(inside? k) (string-append* (map piece-words (x-kids k)))] [(memq (x-name k) silent) ""] [else (x-text k)]))
(define (pieces-words ks) (string-append* (map piece-words ks)))

(define (same-around? a b) (and (x? a) (x? b) (inside? a) (eq? (x-name a) (x-name b)) (equal? (x-attrs a) (x-attrs b))))
;; Back as the file has it: a space beside another, or at either end, has an element of its own, since it would not count otherwise.
(define (encoded pieces)
  (define (letters s)
    (define n (string-length s))
    (define (letter? i) (and (< -1 i n) (not (memv (string-ref s i) '(#\space #\tab #\newline)))))
    (let on ([i 0] [from 0] [out '()])
      (define (kept) (if (< from i) (cons (substring s from i) out) out))
      (cond
        [(= i n) (reverse (kept))]
        [else
         (case (string-ref s i)
           [(#\tab) (on (add1 i) (add1 i) (cons (x 'text:tab '() '()) (kept)))]
           [(#\newline) (on (add1 i) (add1 i) (cons (x 'text:line-break '() '()) (kept)))]
           [(#\space)
            (define end (let run ([j i]) (if (and (< j n) (char=? (string-ref s j) #\space)) (run (add1 j)) j)))
            (cond [(and (= end (add1 i)) (letter? (sub1 i)) (letter? end)) (on end from out)]
                  [else (on end end (cons (x 'text:s (if (= end (add1 i)) '() (list (cons 'text:c (number->string (- end i))))) '()) (kept)))])]
           [else (on (add1 i) from out)])])))
  (append* (for/list ([p (in-list (tidy pieces))]) (cond [(string? p) (letters p)] [(inside? p) (list (struct-copy x p [kids (encoded (x-kids p))]))] [else (list p)]))))
;; Spans beside each other that say the same, as one, and none that is empty.
(define (tidy pieces)
  (define all (filter (lambda (p) (not (and (x? p) (inside? p) (string=? (piece-words p) "") (not (loud? p))))) (joined pieces)))
  (joined
   (let on ([ps all])
     (cond [(or (null? ps) (null? (cdr ps))) ps]
           [(same-around? (first ps) (second ps)) (on (cons (struct-copy x (first ps) [kids (append (x-kids (first ps)) (x-kids (second ps)))]) (cddr ps)))]
           [else (cons (car ps) (on (cdr ps)))]))))
(define (loud? p) (for/or ([k (in-list (x-kids p))]) (and (x? k) (or (not (inside? k)) (loud? k)))))      ; whether there is an element in it that is no span, such as a bookmark

(define field "What LibreOffice fills in itself, such as a date or the slide's number, can be taken out and not changed.")
;; -> what is before that letter and what comes from it on.
(define (cut pieces at)
  (let on ([ps pieces] [at at] [before '()])
    (cond
      [(null? ps) (values (reverse before) '())]
      [else
       (define p (car ps))
       (define long (string-length (piece-words p)))
       (cond [(>= at long) (on (cdr ps) (- at long) (cons p before))]
             [(zero? at) (values (reverse before) ps)]
             [(string? p) (values (reverse (cons (substring p 0 at) before)) (cons (substring p at) (cdr ps)))]
             [(inside? p)
              (define-values (a b) (cut (x-kids p) at))
              (values (reverse (cons (struct-copy x p [kids a]) before)) (cons (struct-copy x p [kids b]) (cdr ps)))]
             [else (raise-user-error field)])])))

;; The spans that the first letter of these, or the last one, is in: the outermost first, each empty. #f where there is no letter.
(define (around pieces order)
  (for/or ([p (in-list (order pieces))])
    (cond [(string? p) '()]
          [(not (inside? p)) (and (not (string=? (piece-words p) "")) '())]
          [(around (x-kids p) order) => (lambda (its) (with-span p its))]
          [else #f])))
(define (with-span p its) (if (eq? (x-name p) 'text:span) (cons (struct-copy x p [kids '()]) its) its))      ; new words are no part of a link
;; Those of an empty paragraph, in which LibreOffice leaves the spans for the words to come.
(define (left-around pieces) (let ([p (findf (lambda (p) (and (x? p) (inside? p))) pieces)]) (if p (with-span p (left-around (x-kids p))) '())))
(define (wrapped spans pieces) (if (null? spans) pieces (list (struct-copy x (car spans) [kids (wrapped (cdr spans) pieces)]))))

;; ---- all of them ------------------------------------------------------------------------------------

(define (paragraph? k) (and (x? k) (memq (x-name k) '(text:p text:h)) #t))
(define (item? k) (and (x? k) (memq (x-name k) '(text:list-item text:list-header)) #t))
;; The holder with each paragraph others: change is given its number and the element, and gives a list. Where one of a list becomes several, each has an item of its own, and what else
;; was in the item stays with the last. An item or a list that has nothing left goes.
(define (with-paragraphs e change)
  (define n -1)
  (define (blocks ks)
    (append-map (lambda (k)
                  (cond [(paragraph? k) (set! n (add1 n)) (change n k)]
                        [(and (x? k) (eq? (x-name k) 'text:list))
                         (define items (append-map (lambda (i) (if (item? i) (item i) (list i))) (x-kids k)))
                         (if (ormap item? items) (list (struct-copy x k [kids items])) '())]
                        [else (list k)]))
                ks))
  (define (item i)
    (define-values (done now)
      (for/fold ([done '()] [now '()]) ([k (in-list (x-kids i))])
        (define its (blocks (list k)))
        (if (and (paragraph? k) (pair? its))
            (for/fold ([done done] [now (cons (car its) now)]) ([p (in-list (cdr its))]) (values (cons (reverse now) done) (list p)))
            (values done (append (reverse its) now)))))
    (define groups (filter (lambda (g) (ormap x? g)) (reverse (cons (reverse now) done))))
    (for/list ([g (in-list groups)] [i-th (in-naturals)])
      (struct-copy x i [attrs (if (zero? i-th) (x-attrs i) (filter (lambda (a) (not (memq (car a) '(text:start-value xml:id)))) (x-attrs i)))] [kids g])))
  (struct-copy x e [kids (blocks (x-kids e))]))
(define (paragraphs-of e)
  (define found '())
  (void (with-paragraphs e (lambda (_n p) (set! found (cons p found)) (list p))))
  (reverse found))

(define (holder-lines e) (for/list ([p (in-list (paragraphs-of e))]) (pieces-words (decoded (x-kids p)))))
(define (holder-words e) (string-join (holder-lines e) "\n"))

(define (holder-with-words e wanted #:above [above #f])
  (for/fold ([e e]) ([d (in-list (edits (holder-words e) (plain wanted) above))]) (spliced e (first d) (second d) (third d))))
(define (with-pieces p pieces) (struct-copy x p [kids (encoded pieces)]))
(define (spliced e from to words)
  (define its (if (null? (paragraphs-of e)) (with-first-paragraph e) e))
  (define all (list->vector (map (lambda (p) (decoded (x-kids p))) (paragraphs-of its))))
  (define last-one (sub1 (vector-length all)))
  (define (find at)
    (let on ([i 0] [at at])
      (define long (string-length (pieces-words (vector-ref all i))))
      (if (or (<= at long) (= i last-one)) (values i at) (on (add1 i) (- at long 1)))))
  (define-values (first-i a) (find from))
  (define-values (last-i b) (find to))
  (define-values (before gone) (cut (vector-ref all first-i) a))
  (define-values (_gone after) (cut (vector-ref all last-i) b))
  (define spans (or (and (< from to) (around gone values)) (around before reverse) (around after values) (left-around (append before gone after))))
  (define (typed s) (if (string=? s "") '() (wrapped spans (list s))))
  (define (finished p pieces)
    (define made (with-pieces p pieces))
    ;; the spans stay for the words that come
    (if (and (null? (x-kids made)) (pair? spans)) (struct-copy x p [kids (wrapped spans '())]) made))
  (define new (let ([its (string-split words "\n" #:trim? #f)]) (if (null? its) '("") its)))
  (define last-p (list-ref (paragraphs-of its) last-i))
  (with-paragraphs its
    (lambda (n p)
      (cond
        [(= n first-i)
         (define (copy) (x-remove-attr p 'xml:id))
         (cond
           [(null? (cdr new))
            ;; a paragraph whose start went with the one before it keeps its own style
            (list (finished (if (and (< first-i last-i) (string=? words "") (string=? (pieces-words before) "")) last-p p) (append before (typed (car new)) after)))]
           [else
            (append (list (finished p (append before (typed (first new)))))
                    (for/list ([s (in-list (drop-right (rest new) 1))]) (finished (copy) (typed s)))
                    (list (finished (if (< first-i last-i) last-p (copy)) (append (typed (last new)) after))))])]
        [(< first-i n (add1 last-i)) '()]
        [else (list p)]))))
;; The outline of a drawn shape comes after its words.
(define (with-first-paragraph e)
  (define-values (before after) (splitf-at (x-kids e) (lambda (k) (not (and (x? k) (eq? (x-name k) 'draw:enhanced-geometry))))))
  (struct-copy x e [kids (append before (list (x 'text:p '() '())) after)]))

(define (holder-with-styles e from to #:letters [letters #f] #:paragraph [paragraph #f])
  (define start 0)                      ; of the paragraph
  (define (styled p name) (x-set-attr p 'text:style-name name))
  (with-paragraphs e
    (lambda (n p)
      (define pieces (decoded (x-kids p)))
      (define long (string-length (pieces-words pieces)))
      (define-values (a b) (values (max 0 (- from start)) (min long (- to start))))
      (define at (+ start a))
      (define touched? (and (<= from (+ start long)) (>= to start)))
      (set! start (+ start long 1))
      (define worded
        (cond
          [(and letters (< a b))
           (define-values (before more) (cut pieces a))
           (define-values (its after) (cut more (- b a)))
           (with-pieces p (append before (restyled its at letters) after))]
          [else p]))
      (list (if (and paragraph touched?) (styled worded (paragraph (x-attr p 'text:style-name) n)) worded)))))
;; Each piece with a span of its own, instead of the one that it was in.
(define (restyled pieces at letters)
  (define (new name at inside) (x 'text:span (list (cons 'text:style-name (letters name at))) inside))
  (define-values (made _at)
    (for/fold ([made '()] [at at] #:result (values (append* (reverse made)) at)) ([p (in-list pieces)])
      (define to (+ at (string-length (piece-words p))))
      (values
       (cons (cond
               [(or (string? p) (and (not (inside? p)) (< at to))) (list (new #f at (list p)))]
               [(not (inside? p)) (list p)]
               [(eq? (x-name p) 'text:a) (list (struct-copy x p [kids (restyled (x-kids p) at letters)]))]
               [else
                (define name (x-attr p 'text:style-name))
                (define-values (its _to)
                  (for/fold ([its '()] [at at] #:result (values (reverse its) at)) ([k (in-list (x-kids p))])
                    (define to (+ at (string-length (piece-words k))))
                    (values (cons (cond [(or (string? k) (and (not (inside? k)) (< at to))) (new name at (list k))]
                                        [(not (inside? k)) k]
                                        ;; a span in a span says something over the outer one, which stays round it
                                        [else (struct-copy x p [kids (restyled (list k) at letters)])])
                                  its)
                            to)))
                its])
             made)
       to)))
  made)
