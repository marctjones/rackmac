#lang racket/base
;; The words of a shape as a person changes them: one string, with a newline between two paragraphs and at a line break, and what goes back into the
;; shape's XML. Only what differs is touched, so every other paragraph and piece keeps its look and whatever else the file says of it.
;;
;; These are the letters that are in the file. text.rkt has what is shown, which may be capitals or a slide's own number instead.
(require racket/contract/base racket/list racket/string "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt")
(provide
 (contract-out
  [body-words (-> (or/c #f x?) string?)]                 ; of a txBody
  ;; The txBody with these words. It raises exn:fail:user where they cannot be put in. New lines look like the line above them, but those that end where `above` says
  ;; in the new words were made at the start of the line there, and look like that one.
  [body-with-words (->* (x? string?) (#:above (or/c #f exact-nonnegative-integer?)) x?)]
  ;; What turns the first words into the second, the last of it first: each (list from to words), what is to be there instead. above: as before. For other formats too.
  [edits (-> string? string? (or/c #f exact-nonnegative-integer?) (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))]
  [plain (-> string? string?)]                           ; without what an XML file cannot hold
  ;; Its paragraphs, each with the pieces of text in it and how many letters each has: 'other for one that is no text.
  [body-pieces (-> (or/c #f x?) (listof (cons/c x? (listof (list/c x? exact-nonnegative-integer? (or/c 'text 'break 'field 'other))))))]
  ;; The txBody with another look from one letter to another. letters: is given the rPr of each piece there, empty where it has none, and the place of its
  ;; first letter; also the endParaRPr of a paragraph that is in the range as a whole. paragraph: the pPr of each paragraph that the range touches, and
  ;; the paragraph's number. Each gives the new one.
  [body-with-looks (->* (x? exact-nonnegative-integer? exact-nonnegative-integer?)
                        (#:letters (or/c #f (-> x? exact-nonnegative-integer? x?)) #:paragraph (or/c #f (-> x? exact-nonnegative-integer? x?))) x?)]
  [new-body (-> symbol? (-> string? symbol?) x?)]        ; an empty one: its element's name, and what gives the names of drawing elements
  [drawing-names (-> x? (-> string? symbol?))]           ; by the prefix that a part's root gives them
  ;; Where everything is that a person can change on a slide: element -> its place, the steps down from the spTree. Shapes, pictures, lines, tables, charts
  ;; and groups, what is in a group too, and the cells of a table; but nothing that stands there twice, for older programs.
  [element-places (-> (or/c #f x?) (hash/c x? (listof exact-nonnegative-integer?)))]
  ;; The spTree with that element changed; #f when nothing is there, or change gives #f.
  [tree-with-element (-> x? (listof exact-nonnegative-integer?) (-> x? (or/c #f x?)) (or/c #f x?))]))

;; ---- paragraphs -------------------------------------------------------------------------------------

;; said, end: the pPr and the endParaRPr, or #f. pieces: what is between them.
(struct lines (element said pieces end))
(define (lines-of e)
  (define kids (x-elements e))
  (define (one name) (findf (lambda (k) (string=? (local-name k) name)) kids))
  (lines e (one "pPr") (filter (lambda (k) (not (member (local-name k) '("pPr" "endParaRPr")))) kids) (one "endParaRPr")))
(define (lines->x l pieces) (struct-copy x (lines-element l) [kids (filter values `(,(lines-said l) ,@pieces ,(lines-end l)))]))

;; An equation, and whatever else is no text, is one sign that can be taken out and not changed.
(define other "\uFFFC")
(define (piece-words k)
  (case (local-name k)
    [("r" "fld") (string-append* (map x-text (named k "t")))]
    [("br") "\n"]
    [("m" "oMath" "oMathPara" "AlternateContent") other]
    [else ""]))
(define (pieces-words ks) (string-append* (map piece-words ks)))

(define (body-words body) (string-join (for/list ([e (in-list (named body "p"))]) (pieces-words (lines-pieces (lines-of e)))) "\n"))

;; ---- a change ---------------------------------------------------------------------------------------

(define (body-with-words body wanted #:above [above #f])
  (for/fold ([body body]) ([e (in-list (edits (body-words body) (plain wanted) above))]) (spliced body (first e) (second e) (third e))))

;; What an XML file cannot hold, and the sign for what is no text, unless it was there.
(define (plain s) (regexp-replace* #px"[\u0001-\u0008\u000B\u000C\u000E-\u001F\uFFFE\uFFFF]" (regexp-replace* #rx"\r\n?" (string-replace s "\u0000" "") "\n") ""))

;; What was done to the words, the last of it first: each (list from to words), what is to be there instead. A line that is still there stays, with its
;; paragraph. New lines come after the one above them, as with Return at its end, and so look like it; those before the first, or above the line that begins
;; at `above`, look like the one below them.
(define (edits old new above)
  (define (lines-in s) (if (string=? s "") (vector "") (list->vector (string-split s "\n" #:trim? #f))))
  (define-values (as bs) (values (lines-in old) (lines-in new)))
  (define (starts-of lines) (let ([at 0]) (for/vector ([l (in-vector lines)]) (begin0 at (set! at (+ at (string-length l) 1))))))
  (define-values (starts new-starts) (values (starts-of as) (starts-of bs)))
  (define (start i) (vector-ref starts i))
  (define (end i) (+ (start i) (string-length (vector-ref as i))))
  ;; the lines from i to i2 are to be those from j to j2
  (define (between i i2 j j2)
    (define lines (for/list ([b (in-vector bs j j2)]) b))
    (cond
      [(and (= i i2) (= j j2)) '()]
      [(= i i2) (list (if (or (zero? i) (and above (< i (vector-length as)) (= above (vector-ref new-starts j2)))) (list (start i) (start i) (string-append (string-join lines "\n") "\n")) (list (end (sub1 i)) (end (sub1 i)) (string-append "\n" (string-join lines "\n")))))]
      [(= j j2) (list (if (< i2 (vector-length as)) (list (start i) (start i2) "") (list (end (sub1 i)) (end (sub1 i2)) "")))]
      [(= (- i2 i) (- j2 j)) (for/list ([k (in-range i i2)] [l (in-list lines)]) (within (start k) (end k) l))]
      [else (list (within (start i) (end (sub1 i2)) (string-join lines "\n")))]))
  (define (within from to words)
    (define-values (a b its) (difference (substring old from to) words))
    (list (+ from a) (+ from b) its))
  (define-values (found _i _j)
    (for/fold ([found '()] [i 0] [j 0]) ([same (in-list (append (same-lines as bs) (list (cons (vector-length as) (vector-length bs)))))])
      (values (append (reverse (between i (car same) j (cdr same))) found) (add1 (car same)) (add1 (cdr same)))))
  (for/list ([e (in-list found)] #:unless (and (= (first e) (second e)) (string=? (third e) ""))) (list (first e) (second e) (string-replace (third e) other ""))))

;; The lines that are in both, in their order: each (cons its-place-in-as its-place-in-bs).
(define most-compared 1000000)
(define (same-lines as bs)
  (define-values (n m) (values (vector-length as) (vector-length bs)))
  (define (same? i j) (string=? (vector-ref as i) (vector-ref bs j)))
  (define head (let on ([i 0]) (if (and (< i n) (< i m) (same? i i)) (on (add1 i)) i)))
  (define tail (let on ([i 0]) (if (and (< i (- (min n m) head)) (same? (- n i 1) (- m i 1))) (on (add1 i)) i)))
  (define-values (high wide) (values (- n head tail) (- m head tail)))
  (define middle
    (if (or (zero? high) (zero? wide) (> (* high wide) most-compared))
        '()
        ;; most: how many lines are in both from there on
        (let ([most (make-vector (* (add1 high) (add1 wide)) 0)])
          (define (place i j) (+ (* i (add1 wide)) j))
          (define (at i j) (vector-ref most (place i j)))
          (define (equal-there? i j) (same? (+ head i) (+ head j)))
          (for* ([i (in-range (sub1 high) -1 -1)] [j (in-range (sub1 wide) -1 -1)])
            (vector-set! most (place i j) (if (equal-there? i j) (add1 (at (add1 i) (add1 j))) (max (at (add1 i) j) (at i (add1 j))))))
          (let on ([i 0] [j 0])
            (cond [(or (= i high) (= j wide)) '()]
                  [(equal-there? i j) (cons (cons (+ head i) (+ head j)) (on (add1 i) (add1 j)))]
                  [(>= (at (add1 i) j) (at i (add1 j))) (on (add1 i) j)]
                  [else (on i (add1 j))])))))
  (append (for/list ([i (in-range head)]) (cons i i)) middle (for/list ([i (in-range tail 0 -1)]) (cons (- n i) (- m i)))))

;; -> from, to, and what is to be there instead: the one stretch in which the two differ.
(define (difference old new)
  (define-values (n m) (values (string-length old) (string-length new)))
  (define same (let on ([i 0]) (if (and (< i n) (< i m) (char=? (string-ref old i) (string-ref new i))) (on (add1 i)) i)))
  (define after (let on ([i 0]) (if (and (< i (- (min n m) same)) (char=? (string-ref old (- n i 1)) (string-ref new (- m i 1)))) (on (add1 i)) i)))
  (values same (- n after) (substring new same (- m after))))

(define (spliced body from to words)
  (define all (map lines-of (named body "p")))
  (define paragraphs (if (null? all) (list (lines (x (drawing-name body "p") '() '()) #f '() #f)) all))
  ;; the paragraph that a place is in, by its number, and the place in it
  (define (find-place at)
    (let on ([ls paragraphs] [i 0] [at at])
      (define long (string-length (pieces-words (lines-pieces (car ls)))))
      (if (or (<= at long) (null? (cdr ls))) (values i at) (on (cdr ls) (add1 i) (- at long 1)))))
  (define-values (first-i a) (find-place from))
  (define-values (last-i b) (find-place to))
  (define-values (first-l last-l) (values (list-ref paragraphs first-i) (list-ref paragraphs last-i)))
  (define-values (before cut) (split-pieces (lines-pieces first-l) a))
  (define-values (_cut after) (split-pieces (lines-pieces last-l) b))
  (define look (look-for-new (if (< from to) cut '()) before after (lines-end first-l)))
  (define (typed s) (if (string=? s "") '() (list (x (drawing-name body "r") '() (append (if look (list look) '()) (list (x (drawing-name body "t") '() (list s))))))))
  ;; a new line without words keeps the look for those that come
  (define (lined l pieces)
    (define end (and (null? pieces) (not (lines-end l)) look))
    (lines->x (if end (struct-copy lines l [end (as-end body end)]) l) pieces))
  (define new (string-split words "\n" #:trim? #f))
  (define new-lines (if (null? new) '("") new))
  (define made
    (cond
      [(null? (cdr new-lines))
       ;; a paragraph whose start went with the one before it keeps its own look
       (define base (if (and (< first-i last-i) (null? before) (string=? words "")) last-l first-l))
       (list (lined base (append before (typed (car new-lines)) after)))]
      [else
       (append (list (lined first-l (append before (typed (first new-lines)))))
               (for/list ([s (in-list (drop-right (rest new-lines) 1))]) (lined first-l (typed s)))
               (list (lined last-l (append (typed (last new-lines)) after))))]))
  (define-values (head tail) (split-at (map lines-element paragraphs) first-i))
  (define its (append head made (drop tail (add1 (- last-i first-i)))))
  (struct-copy x body [kids (append (filter (lambda (k) (not (and (x? k) (string=? (local-name k) "p")))) (x-kids body)) its)]))

;; ---- looks ------------------------------------------------------------------------------------------

(define (body-pieces body)
  (for/list ([e (in-list (named body "p"))])
    (cons e (for/list ([k (in-list (lines-pieces (lines-of e)))])
              (list k (string-length (piece-words k)) (case (local-name k) [("r") 'text] [("br") 'break] [("fld") 'field] [else 'other]))))))

(define (body-with-looks body from to #:letters [letters #f] #:paragraph [paragraph #f])
  (define (named-so name) (drawing-name body name))
  ;; its child of that name changed, or a new one, at the beginning
  (define (with-first e name change)
    (define old (first-named e name))
    (struct-copy x e [kids (cons (change (or old (x (named-so name) '() '()))) (remq old (x-kids e)))]))
  (define (relooked k at) (if (member (local-name k) '("r" "fld" "br")) (with-first k "rPr" (lambda (look) (letters look at))) k))
  ;; one piece that begins there, as one, two or three
  (define (cut k at)
    (define s (piece-words k))
    (define end (+ at (string-length s)))
    (cond
      [(if (= at end) (not (and (<= from at) (<= end to) (< from to))) (or (<= end from) (>= at to))) (list k)]
      [(and (<= from at) (<= end to)) (list (relooked k at))]
      [(string=? (local-name k) "r")
       (define-values (a b) (values (max from at) (min to end)))
       (define (part i j change) (if (< i j) (list (change (with-text k (substring s (- i at) (- j at))))) '()))
       (append (part at a values) (part a b (lambda (r) (relooked r a))) (part b end values))]
      ;; a field is one thing
      [else (list (relooked k at))]))
  (define-values (made _at _i)
    (for/fold ([made '()] [start 0] [i 0]) ([e (in-list (named body "p"))])
      (define l (lines-of e))
      (define end (+ start (string-length (pieces-words (lines-pieces l)))))
      (define touched? (and (<= from end) (if (< from to) (< start (if (= start end) (add1 to) to)) (<= start to))))
      (define whole? (and (<= from start) (<= end to)))
      (define its
        (if letters
            (for/fold ([ks '()] [at start] #:result (reverse ks)) ([k (in-list (lines-pieces l))]) (values (append (reverse (cut k at)) ks) (+ at (string-length (piece-words k)))))
            (lines-pieces l)))
      (define last-look
        (if (and letters whole? (or (lines-end l) (= start end))) (letters (or (lines-end l) (x (named-so "endParaRPr") '() '())) start) (lines-end l)))
      (define said (if (and paragraph touched?) (paragraph (or (lines-said l) (x (named-so "pPr") '() '())) i) (lines-said l)))
      (values (cons (struct-copy x e [kids (filter values `(,said ,@its ,last-look))]) made) (add1 end) (add1 i))))
  (define left (reverse made))
  (struct-copy x body [kids (let on ([ks (x-kids body)] [left left])
                              (cond [(null? ks) '()]
                                    [(and (x? (car ks)) (string=? (local-name (car ks)) "p")) (cons (car left) (on (cdr ks) (cdr left)))]
                                    [else (cons (car ks) (on (cdr ks) left))]))]))

;; The pieces before a place and those after it. A piece of text that it is in becomes two.
(define (split-pieces ks at)
  (let on ([ks ks] [at at] [before '()])
    (cond
      [(null? ks) (values (reverse before) '())]
      [else
       (define k (car ks))
       (define s (piece-words k))
       (define long (string-length s))
       (cond
         [(>= at long) (on (cdr ks) (- at long) (cons k before))]
         [(zero? at) (values (reverse before) ks)]
         [(string=? (local-name k) "r") (values (reverse (cons (with-text k (substring s 0 at)) before)) (cons (with-text k (substring s at)) (cdr ks)))]
         [else (raise-user-error "What PowerPoint fills in itself, such as a date or the slide's number, can be taken out and not changed.")])])))
(define (with-text r s)
  (define t (first-named r "t"))
  (struct-copy x r [kids (append (filter (lambda (k) (not (and (x? k) (string=? (local-name k) "t")))) (x-kids r)) (list (struct-copy x t [kids (list s)])))]))

;; The rPr for new letters: that of the first letters they replace, or else of those before them, after them, or of the paragraph's end.
(define (look-for-new cut before after end)
  (define (of ks) (for/or ([k (in-list ks)]) (and (member (local-name k) '("r" "fld" "br")) (first-named k "rPr"))))
  (or (of cut) (of (reverse before)) (of after)
      (and end (struct-copy x end [name (string->symbol (regexp-replace #rx"endParaRPr$" (symbol->string (x-name end)) "rPr"))]))))

;; The look of a piece for a paragraph's end. A link is of the words that have it.
(define (as-end body look)
  (struct-copy x look [name (drawing-name body "endParaRPr")] [kids (filter (lambda (k) (not (and (x? k) (regexp-match? #rx"^hlink" (local-name k))))) (x-kids look))]))

;; ---- names and places -------------------------------------------------------------------------------

;; A name beside those that are in a body already.
(define (drawing-name body name)
  (define near (or (first-named body "p") (first-named body "bodyPr")))
  (if near (string->symbol (string-append (cadr (regexp-match #rx"^(.*:)?[^:]*$" (symbol->string (x-name near)))) name)) (string->symbol (string-append "a:" name))))
(define (drawing-names root)
  (define prefix
    (or (for/or ([a (in-list (x-attrs root))])
          (define m (and (regexp-match? #rx"/drawingml/(2006/)?main$" (cdr a)) (regexp-match #rx"^xmlns:(.*)$" (symbol->string (car a)))))
          (and m (cadr m)))
        "a"))
  (lambda (name) (string->symbol (string-append prefix ":" name))))
(define (new-body name drawing) (x name '() (list (x (drawing "bodyPr") '() '()) (x (drawing "lstStyle") '() '()) (x (drawing "p") '() '()))))

(define placed '("sp" "pic" "cxnSp" "graphicFrame" "grpSp" "tc"))
(define with-more-inside '("grpSp" "graphicFrame" "graphic" "graphicData" "tbl" "tr"))
(define (element-places tree)
  (define found (make-hasheq))
  (let walk ([e tree] [place '()])
    (when e
      (for ([k (in-list (x-elements e))] [i (in-naturals)])
        (when (member (local-name k) placed) (hash-set! found k (reverse (cons i place))))
        (when (member (local-name k) with-more-inside) (walk k (cons i place))))))
  found)
(define (tree-with-element tree place change)
  (let down ([e tree] [place place])
    (cond
      [(null? place) (and (member (local-name e) placed) (change e))]
      [else
       (define kids (x-elements e))
       (define old (and (< (car place) (length kids)) (list-ref kids (car place))))
       (define new (and old (down old (cdr place))))
       (and new (struct-copy x e [kids (map (lambda (k) (if (eq? k old) new k)) (x-kids e))]))])))
