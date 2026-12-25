#lang rackmac/part
;; What the commands do to a list: boxes, levels, numbers and new items. As in edits.rkt; a text in place of changes says why it cannot be done.
(require racket/list racket/string "parser.rkt" "edits.rkt")
(provide toggle-checkbox new-item indent-item outdent-item item-at)

;; ------------------------------------------------------------------------------------------------ boxes

(define (box-of item) (cadr (node-facts item)))
;; Where the box of an item stands, as the place of the character in it.
(define (box-place s item)
  (define m (regexp-match-positions #px"^[ \t]*(?:[-+*]|[0-9]+[.)])[ \t]+(?:\\[@(?:start:)?(?:[0-9]+|[A-Za-z])\\][ \t]*)?\\[([ Xx-])\\]" s (node-begin item)))
  (and m (car (cadr m))))
(define (items-under n)                ; the items of the lists right under n
  (append* (for/list ([c (in-list (node-children n))])
             (case (node-type c) [(plain-list) (node-children c)] [(section) (items-under c)] [else '()]))))
(define (lists-in n)                   ; the outermost lists anywhere in n, but not under other headings
  (append* (for/list ([c (in-list (node-children n))])
             (case (node-type c) [(plain-list) (list c)] [(headline) '()] [else (lists-in c)]))))

;; Ticks the box of the item at `place` or unticks it, and brings the boxes and counts above it up to date. Emacs also makes the counts
;; anew that stand in the item itself and in the text around the list; those stay as they are here.
(define (toggle-checkbox d place)
  (define s (org-text-text d))
  (define tree (org-text-tree d))
  (define line (line-start s (min place (string-length s))))
  ;; From the outside in: the heading or file, then the items around the place.
  (define path (path-to tree place))
  (define holder (if (null? path) tree (last path)))
  (define (items-to n)
    (append* (for/list ([c (in-list (node-children n))] #:when (and (at-place? c line) (not (eq? (node-type c) 'headline))))
               (if (eq? (node-type c) 'item) (cons c (items-to c)) (items-to c)))))
  (define items (items-to holder))
  (define mine (and (pair? items) (last items)))
  (define (boxed? i) (and (box-place s i) #t))
  (cond
    [(not (and mine (boxed? mine))) #f]
    [(ormap boxed? (items-under mine)) "The boxes under this one decide it."]
    [else
     (define now (if (eq? (box-of mine) 'on) 'off 'on))
     ;; new: item -> its box from now on, from the inside out.
     (define new
       (for/fold ([new (hasheq mine now)]) ([i (in-list (cdr (reverse items)))] #:when (boxed? i))
         (define states (for/list ([c (in-list (items-under i))] #:when (boxed? c)) (hash-ref new c (box-of c))))
         (hash-set new i (cond [(null? states) (box-of i)] [(andmap (lambda (x) (eq? x 'on)) states) 'on] [(andmap (lambda (x) (eq? x 'off)) states) 'off] [else 'trans]))))
     (define boxes
       (for/list ([(i state) (in-hash new)] #:unless (eq? state (box-of i)))
         (define p (box-place s i))
         (list p (add1 p) (case state [(on) "X"] [(off) " "] [else "-"]))))
     (define (counts under cookies)
       (define all (filter boxed? under))
       (define done (count (lambda (i) (eq? (hash-ref new i (box-of i)) 'on)) all))
       (define total (length all))
       (for*/list ([c (in-list cookies)]
                   [text (in-value (if (regexp-match? #rx"%" (car (node-facts c)))
                                       (format "[~a%]" (if (zero? total) 0 (quotient (* 100 done) total)))
                                       (format "[~a/~a]" done total)))]
                   #:unless (string=? text (car (node-facts c))))
         (list (node-begin c) (+ (node-begin c) (string-length (car (node-facts c)))) text)))
     (define in-items
       (append* (for/list ([i (in-list items)] #:unless (eq? i mine))
                  (define stop (line-end s (node-begin i) (string-length s)))
                  (counts (items-under i) (filter (lambda (c) (< (node-begin c) stop)) (nodes-of i 'statistics-cookie))))))
     (define in-title
       (if (eq? (node-type holder) 'headline)
           (let ([stop (line-end s (node-begin holder) (string-length s))])
             (counts (append* (map node-children (lists-in holder)))
                     (filter (lambda (c) (< (node-begin c) stop)) (append* (for/list ([c (in-list (node-children holder))] #:unless (memq (node-type c) '(section headline))) (nodes-of c 'statistics-cookie))))))
           '()))
     (sort (append boxes in-items in-title) < #:key car)]))

;; ------------------------------------------------------------------------------------------------ items

;; The lists and items around `place`, the outermost first: (list list item list item ...).
(define (lists-to d place)
  (let look ([n (or (heading-at d place) (org-text-tree d))])
    (append* (for/list ([c (in-list (node-children n))] #:when (and (at-place? c place) (not (eq? (node-type c) 'headline))))
               (if (memq (node-type c) '(plain-list item)) (cons c (look c)) (look c))))))
(define (item-at d place) (item-in (org-text-text d) (lists-to d place) place))
(define (item-in s around place)
  (define all (filter (lambda (n) (eq? (node-type n) 'item)) around))
  (and (pair? all) (<= place (text-end s (last all))) (last all)))
(define (list-in around item) (for/last ([l (in-list around)] #:when (and (eq? (node-type l) 'plain-list) (memq item (node-children l)))) l))
(define (text-end s n) (let back ([i (node-end n)]) (if (and (> i (node-begin n)) (memv (string-ref s (sub1 i)) '(#\space #\tab #\newline #\return))) (back (sub1 i)) i)))

;; How far a line is indented, with tabs to every eighth place as Emacs counts them.
(define (indentation s i)
  (let loop ([i i] [w 0])
    (cond [(>= i (string-length s)) w]
          [(char=? (string-ref s i) #\space) (loop (add1 i) (add1 w))]
          [(char=? (string-ref s i) #\tab) (loop (add1 i) (* 8 (add1 (quotient w 8))))]
          [else w])))
;; -> changes that move the lines that begin in [from, to) by `by` places. Empty lines and those at the very start of a line stay.
(define (shifted s from to by)
  (if (zero? by)
      '()
      (let loop ([i from] [changes '()])
        (cond
          [(>= i to) (reverse changes)]
          [else
           (define e (line-end s i (string-length s)))
           (define text (blank-from s i))
           (define was (indentation s i))
           (define blank? (or (= text e) (char=? (string-ref s text) #\return)))
           (loop (add1 e) (if (or blank? (and (= was 0) (not (= i from)))) changes (cons (list i text (make-string (max 0 (+ was by)) #\space)) changes)))]))))

(define bullet-rx #px"^[ \t]*([-+*]|([0-9]+)([.)]))([ \t]+|$)(?:\\[@(?:start:)?([0-9]+)\\])?")
(define (bullet-of s item)             ; -> (list begin end number-or-#f mark start-or-#f width)
  (define line (line-start s (node-begin item)))
  (define m (regexp-match-positions bullet-rx s line (line-end s line (string-length s))))
  (and m (let ([b (second m)] [n (third m)])
           (list (car b) (cdr b) (and n (string->number (substring s (car n) (cdr n)))) (if n (substring s (car (fourth m)) (cdr (fourth m))) (substring s (car b) (cdr b)))
                 (let ([g (sixth m)]) (and g (string->number (substring s (car g) (cdr g)))))
                 (+ (- (cdr b) (car b)) (max 1 (- (cdr (fifth m)) (car (fifth m)))))))))

;; items: each as (list item number-or-#f mark by): its bullet from now on, and how far it is moved. -> changes. What is under an item
;; stays below its words when the bullet gets wider.
(define (with-bullets s items)
  (append*
   (for/list ([i (in-list items)])
     (define-values (item number mark by) (apply values i))
     (define b (bullet-of s item))
     (define new (if number (format "~a~a" number mark) mark))
     (define wider (- (string-length new) (- (second b) (first b))))
     (define line (line-start s (node-begin item)))
     (define next (min (node-end item) (add1 (line-end s line (string-length s)))))
     (append (shifted s line (add1 line) by)
             (if (string=? new (substring s (first b) (second b))) '() (list (list (first b) (second b) new)))
             (shifted s next (node-end item) (+ by wider))))))
;; The numbers of these items, from `first-number`. gap: after which item one is left out for something new, or #f.
(define (numbered s items first-number)
  (for/fold ([all '()] [n first-number] #:result (reverse all)) ([i (in-list items)])
    (define b (bullet-of s i))
    (define its (or (and (third b) (fifth b)) n))
    (values (cons (list i (and (third b) its) (fourth b) 0) all) (add1 its))))
(define (first-number s items) (or (and (pair? items) (let ([b (bullet-of s (first items))]) (or (and (third b) (fifth b)) (third b)))) 1))

;; An item below the one at `place` and all under it. It has a box when that has one.
(define (new-item d place)
  (define s (org-text-text d))
  (define around (lists-to d place))
  (define item (item-in s around place))
  (define b (and item (bullet-of s item)))
  (and b
       (let* ([list-of-it (list-in around item)]
              [after (cdr (memq item (node-children list-of-it)))]
              [end (text-end s item)]
              [gap (if (and (pair? after) (> (node-blank item) 0)) 2 1)]
              [newline (if (regexp-match? #rx"\r\n" s (node-begin item) (min (string-length s) (+ 2 (line-end s (node-begin item) (string-length s))))) "\r\n" "\n")]
              [line (line-start s (node-begin item))]
              [numbers (numbered s (node-children list-of-it) (first-number s (node-children list-of-it)))]
              [mine (assq item numbers)]
              [new (string-append (string-append* (make-list gap newline)) (substring s line (first b)) (if (second mine) (format "~a~a" (add1 (second mine)) (third mine)) (third mine)) " " (if (box-place s item) "[ ] " ""))])
         (moved (cons (list end end new)
                      (if (second mine) (with-bullets s (numbered s after (+ 2 (second mine)))) '()))
                (+ end (string-length new))))))

;; The item at `place`, with all under it, goes under the one before it. Emacs also gives the whole list one kind of bullet and one
;; indentation; here only the lines that move are changed, and the numbers after them.
(define (indent-item d place)
  (define s (org-text-text d))
  (define around (lists-to d place))
  (define item (item-in s around place))
  (define its-list (and item (list-in around item)))
  (cond
    [(not (and item (bullet-of s item))) #f]
    [(eq? item (first (node-children its-list))) "The first item of a list cannot go under another."]
    [else
     (define items (node-children its-list))
     (define-values (before after) (splitf-at items (lambda (i) (not (eq? i item)))))
     (define parent (last before))
     (define line (line-start s (node-begin item)))
     (define inner (filter (lambda (c) (eq? (node-type c) 'plain-list)) (node-children parent)))
     (define siblings (if (null? inner) '() (node-children (last inner))))
     (define target (if (null? siblings) (+ (indentation s (line-start s (node-begin parent))) (sixth (bullet-of s parent))) (indentation s (line-start s (node-begin (first siblings))))))
     (define by (- target (indentation s line)))
     (define like (if (null? siblings) (bullet-of s item) (bullet-of s (last siblings))))
     (define number (and (third like) (or (fifth (bullet-of s item)) (if (null? siblings) 1 (add1 (second (last (numbered s siblings (first-number s siblings)))))))))
     (define rest-of-them (numbered s (append before (cdr after)) (first-number s items)))
     (define changes (append (with-bullets s (list (list item number (fourth like) by))) (with-bullets s (drop rest-of-them (length before)))))
     (moved changes (max line (+ place by)))]))

;; The item at `place` goes after the one that it is under. The items after it are under it from now on.
(define (outdent-item d place)
  (define s (org-text-text d))
  (define around (lists-to d place))
  (define item (item-in s around place))
  (define inner (and item (memq item (reverse around))))          ; item, its list, the item that is in, and that one's list
  (cond
    [(not (and item (bullet-of s item))) #f]
    [(< (length inner) 4) "This item is not under another."]
    [else
     (define-values (its-list parent outer) (values (second inner) (third inner) (fourth inner)))
     (define line (line-start s (node-begin item)))
     (define by (- (indentation s (line-start s (node-begin parent))) (indentation s line)))
     (define like (bullet-of s parent))
     (define numbers (numbered s (node-children outer) (first-number s (node-children outer))))
     (define mine (assq parent numbers))
     (define number (and (second mine) (add1 (second mine))))
     (define following (cdr (memq item (node-children its-list))))
     (define after (cdr (memq parent (node-children outer))))
     (define changes
       (append (with-bullets s (list (list item number (fourth like) by)))
               (with-bullets s (numbered s following 1))
               (if number (with-bullets s (numbered s after (add1 number))) '())))
     (moved changes (max line (+ place by)))]))
