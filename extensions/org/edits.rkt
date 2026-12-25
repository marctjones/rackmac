#lang rackmac/part
;; Four commands on an Org text. Each gives the changes to make, as a list of (list from to new) in the order of the text
;; and with places in the text as it was, or #f when it does not apply. A change covers no more than it has to.
(require racket/list racket/string "parser.rkt")
(provide set-state next-state move-heading-down toggle-checkbox set-cell apply-changes headings-of nodes-of)

(define (apply-changes s changes)
  (define-values (parts at)
    (for/fold ([parts '()] [at 0]) ([c (in-list changes)])
      (values (list* (caddr c) (substring s at (car c)) parts) (cadr c))))
  (apply string-append (reverse (cons (substring s at) parts))))

(define (nodes-of n type)
  (append (if (eq? (node-type n) type) (list n) '()) (append* (for/list ([c (in-list (node-children n))]) (nodes-of c type)))))
(define (headings-of d) (nodes-of (org-text-tree d) 'headline))
(define (at-place? n place) (and (<= (node-begin n) place) (< place (node-end n))))
(define (blank-from s i) (if (and (< i (string-length s)) (memv (string-ref s i) '(#\space #\tab))) (blank-from s (add1 i)) i))
;; The headings around `place`, the outermost first.
(define (path-to tree place) (append* (for/list ([h (in-list (node-children tree))] #:when (and (eq? (node-type h) 'headline) (at-place? h place))) (cons h (path-to h place)))))

;; ------------------------------------------------------------------------------------------------ states

;; The heading around `place` gets the state `word`, or none for #f.
(define (set-state d place word)
  (define path (path-to (org-text-tree d) place))
  (and (pair? path)
       (let* ([s (org-text-text d)] [h (last path)] [stars (+ (node-begin h) (car (node-facts h)))] [old (cadr (node-facts h))] [i (blank-from s stars)])
         (cond [(equal? old word) '()]
               [(and old word) (list (list i (+ i (string-length old)) word))]
               [word (list (list i i (string-append (if (= i stars) " " "") word (if (= i (line-end s i (string-length s))) "" " "))))]
               [else (list (list i (blank-from s (+ i (string-length old))) ""))]))))
(define (next-state d place)
  (define path (path-to (org-text-tree d) place))
  (define sequences (map append* (settings-states (org-text-settings d))))
  (and (pair? path)
       (let* ([old (cadr (node-facts (last path)))]
              [rest (if old (cdr (ormap (lambda (words) (member old words)) sequences)) (car sequences))])     ; each goes round by itself
         (set-state d place (and (pair? rest) (car rest))))))

;; ------------------------------------------------------------------------------------------------ headings

;; The heading around `place`, with all under it, goes after the next one of its level.
(define (move-heading-down d place)
  (define s (org-text-text d))
  (define tree (org-text-tree d))
  (define path (path-to tree place))
  (define h (and (pair? path) (last path)))
  (define parent (cond [(not h) #f] [(null? (cdr path)) tree] [else (list-ref path (- (length path) 2))]))
  (define after (and h (memq h (node-children parent))))
  (define next (and after (pair? (cdr after)) (cadr after)))
  (and next (= (car (node-facts next)) (car (node-facts h)))
       (let* ([mine (substring s (node-begin h) (node-end h))]
              [end (node-end next)]
              [closed? (char=? (string-ref s (sub1 end)) #\newline)])
         (if closed?
             (list (list (node-begin h) (node-end h) "") (list end end mine))
             ;; The last line of the file has no newline: it takes the one of the heading that goes behind it.
             (let ([newline (if (string-suffix? mine "\r\n") "\r\n" "\n")])
               (list (list (node-begin h) (node-end h) "") (list end end (string-append newline (substring mine 0 (- (string-length mine) (string-length newline)))))))))))

;; ------------------------------------------------------------------------------------------------ checkboxes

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

;; Ticks the box of the item at `place` or unticks it, and brings the boxes and counts above it up to date.
(define (toggle-checkbox d place)
  (define s (org-text-text d))
  (define tree (org-text-tree d))
  (define line (let back ([i (min place (string-length s))]) (if (and (> i 0) (not (char=? (string-ref s (sub1 i)) #\newline))) (back (sub1 i)) i)))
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
    [(not (and mine (= (node-begin mine) line) (boxed? mine))) #f]
    [(ormap boxed? (items-under mine)) #f]            ; its box follows from those under it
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

;; ------------------------------------------------------------------------------------------------ cells

;; The cell at `place` says `new`. It keeps its width when the text fits; otherwise the columns of that table are set again.
(define (set-cell d place new)
  (define s (org-text-text d))
  (define table (for/first ([t (in-list (nodes-of (org-text-tree d) 'table))] #:when (and (at-place? t place) (eq? (car (node-facts t)) 'org))) t))
  (define cell (and table (for/first ([c (in-list (nodes-of table 'table-cell))] #:when (at-place? c place)) c)))
  (define text (string-replace (regexp-replace* #px"\\s+" (string-trim new) " ") "|" "\\vert{}"))
  (cond
    [(not cell) #f]
    [(string=? text (substring s (node-inside cell) (node-inside-end cell))) '()]
    [else
     (define bar? (char=? (string-ref s (sub1 (node-end cell))) #\|))
     (define end (if bar? (sub1 (node-end cell)) (node-end cell)))
     (define room (- end (node-begin cell)))
     (if (<= (+ 2 (string-length text)) room)
         (let ([left (max 1 (min (- (node-inside cell) (node-begin cell)) (- room 1 (string-length text))))])
           ;; What stood at the right side of its cell stays there.
           (define right? (and (> left 1) (= 1 (- end (node-inside-end cell)))))
           (define before (if right? (- room 1 (string-length text)) left))
           (list (list (node-begin cell) end (string-append (make-string before #\space) text (make-string (- room before (string-length text)) #\space)))))
         (list (list (node-inside table) (node-inside-end table) (aligned s table cell text))))]))
(define (aligned s table cell text)
  (define rows (node-children table))
  (define (texts r) (for/list ([c (in-list (node-children r))]) (if (eq? c cell) text (substring s (node-inside c) (node-inside-end c)))))
  (define all (for/list ([r (in-list rows)]) (and (eq? (car (node-facts r)) 'standard) (texts r))))
  (define columns (apply max 1 (map length (filter values all))))
  (define widths (for/list ([k (in-range columns)]) (for/fold ([w 1]) ([r (in-list all)] #:when (and r (< k (length r)))) (max w (string-length (list-ref r k))))))
  (apply string-append
         (for/list ([r (in-list rows)] [t (in-list all)])
           (define old (substring s (node-begin r) (node-end r)))
           (define indent (car (regexp-match #px"^[ \t]*" old)))
           (define ending (car (regexp-match #px"\r?\n?$" old)))
           (string-append
            indent
            (if t
                (string-append* "|" (for/list ([w (in-list widths)] [k (in-naturals)])
                                      (define x (if (< k (length t)) (list-ref t k) ""))
                                      (define pad (make-string (- w (string-length x)) #\space))
                                      (if (regexp-match? #px"^[-+]?[0-9.,]+%?$" x) (string-append " " pad x " |") (string-append " " x pad " |"))))
                (string-append "|" (string-join (for/list ([w (in-list widths)]) (make-string (+ w 2) #\-)) "+") "|"))
            ending))))
