#lang racket/base
;; Two .docx documents in memory compared as a person sees them. One is the document that was changed, the other was read from the file in another format that was just written
;; of it: a mistake in the writing must not reach a person's file (docs/OPEN-DOCUMENT.md, section 5, and docs/RTF.md).
(require racket/contract/base racket/list racket/string "model.rkt" "package.rkt" "text.rkt" "xml.rkt")
(provide
 (contract-out
  [as-read (->* (pkg?) (#:time (-> string? string?)) hash?)]           ; time: the same string for two times that count as one
  [check-same-text (-> (-> string? any) hash? hash? any)]             ; cannot, which says why; what was wanted, and what the file gives
  [blank? (-> hash? boolean?)]
  [story-package (-> pkg? (or/c #f string?) pkg?)]))
(define (with-attribute attributes name value) (if (assq name attributes) (map (lambda (a) (if (eq? (car a) name) (cons name value) a)) attributes) (append attributes (list (cons name value)))))
(define (whole-time s) (regexp-replace #rx"Z$" (or s "") ""))        ; as Word writes it: the time where the person is, though it says Greenwich

(define compared '(ends column-span row-span word-break heading word-outline align space-before space-after inserted deleted bold italic underline strike link word-font word-size word-color word-highlight
                   word-caps word-position word-hidden word-tabs))
(define (blank? read) (string=? (string-trim (hash-ref read 'words)) ""))
;; The document with a header or footer in the place of its text, and what that refers to among what the text does, under names of their own.
(define (story-package p path)
  (define (renamed id) (string-append "story-" id))
  (define (own e)
    (if (x? e)
        (struct-copy x e [attrs (map (lambda (a) (if (memq (car a) '(r:id r:embed r:link)) (cons (car a) (renamed (cdr a))) a)) (x-attrs e))] [kids (map own (x-kids e))])
        e))
  (define (with-root p name change) (let ([xd (package-xdoc p name)]) (package-set p name (struct-copy xdoc xd [root (change (xdoc-root xd))]))))
  (define-values (kids relations)
    (cond [path (define its (package-xdoc p (rels-name path)))
                (values (map own (x-kids (xdoc-root (package-xdoc p path))))
                        (for/list ([r (in-list (if its (x-elements (xdoc-root its)) '()))]) (struct-copy x r [attrs (with-attribute (x-attrs r) 'Id (renamed (x-attr r 'Id "")))])))]
          [else (values (list (x 'w:p '() '())) '())]))
  (with-root (with-root p "word/document.xml" (lambda (root) (struct-copy x root [kids (list (x 'w:body '() kids))])))
             (rels-name "word/document.xml") (lambda (root) (struct-copy x root [kids (append (x-kids root) relations)]))))
;; Of a picture its words and its bytes, for the name of its part is another in each document. #f for one that is only named.
(define (picture-as-read detail) (and (list? detail) (= (length detail) 5) (list (or (fourth detail) "") (fifth detail))))
(define (check-same-text cannot wanted got)
  ;; A field whose words were changed is no field any longer, so what one of the two has as a field counts for neither.
  (define in-one (let ([a (hash-ref wanted 'in-fields)] [b (hash-ref got 'in-fields)]) (filter (lambda (i) (not (and (hash-ref a i #f) (hash-ref b i #f)))) (append (hash-keys a) (hash-keys b)))))
  (define but (sort in-one <))
  (define (without-fields key its) (if (and (pair? but) (memq key of-letters)) (runs-without its but) its))
  (define wrong
    (cond [(not (string=? (hash-ref wanted 'words) (hash-ref got 'words))) 'words]
          [(not (same-pages? (hash-ref wanted 'pages) (hash-ref got 'pages))) 'pages]
          [(not (same-sizes? (hash-ref wanted 'sizes) (hash-ref got 'sizes))) 'sizes]
          [else (for/or ([key (in-list (list* 'levels 'comments 'labels 'notes compared))])
                  (define-values (a b) (values (without-fields key (hash-ref wanted key)) (without-fields key (hash-ref got key))))
                  (and (not (equal? a b)) (not (and (eq? key 'labels) (not (and a b)))) (list key (difference a b))))]))
  (when wrong
    (log-warning "rackmac: a text would not come out as it is here: ~a" wrong)
    (cannot (cond [(eq? wrong 'words) "the words would not come out as they are here"]
                  [(and (pair? wrong) (eq? (car wrong) 'labels)) "the numbers of a list would not come out as they are here"]
                  [else "it would not come out as it is here"]))))
;; One at the end of a paragraph may have become one before the next.
(define (same-pages? wanted got)
  (and (= (length wanted) (length got))
       (for/and ([w (in-list wanted)] [g (in-list got)]) (or (= (car w) (car g)) (and (cdr w) (= (add1 (car w)) (car g)))))))
;; Pixels, of which the file keeps fewer digits. A side of less than one is as none.
(define (same-sizes? wanted got)
  (define (near? a b) (if (and a b) (< (abs (- a b)) 1/20) (<= (or a b 0) 1)))
  (and (= (length wanted) (length got))
       (for/and ([w (in-list wanted)] [g (in-list got)]) (and (= (car w) (car g)) (andmap near? (cdr w) (cdr g))))))
(define (difference a b)
  (if (hash? a)
      (for/first ([k (in-list (sort (remove-duplicates (append (hash-keys a) (hash-keys b))) <))] #:unless (equal? (hash-ref a k #f) (hash-ref b k #f))) (list k (hash-ref a k #f) (hash-ref b k #f)))
      (let loop ([a a] [b b])
        (cond [(and (pair? a) (pair? b) (equal? (car a) (car b))) (loop (cdr a) (cdr b))]
              [else (list (and (pair? a) (car a)) (and (pair? b) (car b)))]))))

;; Runs, (list from to value) in order, without the letters at these places, which are in order too.
(define (runs-without runs places)
  (let loop ([runs runs] [places places])
    (cond
      [(or (null? runs) (null? places)) runs]
      [else
       (define-values (from to value at) (values (first (first runs)) (second (first runs)) (third (first runs)) (first places)))
       (cond [(< at from) (loop runs (rest places))]
             [(>= at to) (cons (first runs) (loop (rest runs) places))]
             [else (define after (loop (if (< (add1 at) to) (cons (list (add1 at) to value) (rest runs)) (rest runs)) (rest places)))
                   (if (< from at) (cons (list from at value) after) after)])])))

(define of-letters '(bold italic underline strike word-font word-size word-color word-highlight word-caps word-position word-hidden link))
;; What is compared: the words without page breaks, and by their places in these what is said of them.
(define (as-read package #:time [time whole-time])
  (define (plain-time s) (time (whole-time s)))
  (define t (docx->text (open-docx package)))
  (define s (word-text-string t))
  (define place (make-vector (add1 (string-length s)) 0))
  (for/fold ([n 0] #:result (vector-set! place (string-length s) n)) ([c (in-string s)] [i (in-naturals)]) (vector-set! place i n) (if (char=? c #\page) n (add1 n)))
  (define (at i) (vector-ref place i))
  (define by-key (for/fold ([h (hasheq)]) ([r (in-list (reverse (word-text-settings t)))] #:when (symbol? (third r))) (hash-update h (third r) (lambda (l) (cons r l)) '())))
  (define (settings-of key) (hash-ref by-key key '()))
  ;; Where it is said, as runs: as long as they can be, so that the same said in other pieces is the same.
  (define (runs-of key)
    (define letters? (and (memq key of-letters) #t))
    ;; what a break or an object says of its own letters is not kept
    (define (counts? c) (not (or (char=? c #\page) (and letters? (or (char=? c #\newline) (char=? c #\uFFFC))))))
    (for*/fold ([runs '()] #:result (reverse runs))
               ([r (in-list (sort (settings-of key) < #:key first))] #:unless (memv (fourth r) '(left auto #f)))
      (define v (let ([v (fourth r)]) (case key [(inserted deleted) (list (first v) (plain-time (second v)))] [(link) (if (string? v) v "")] [(word-size) (exact->inexact v)] [else v])))
      (define end (second r))
      (let loop ([i (first r)] [runs runs])
        (define from (for/first ([i (in-range i end)] #:when (counts? (string-ref s i))) i))
        (cond
          [(not from) runs]
          [else
           (define to (or (for/first ([i (in-range from end)] #:unless (counts? (string-ref s i))) i) end))
           (loop to (if (and (pair? runs) (= (second (car runs)) (at from)) (equal? (third (car runs)) v))
                        (cons (list (first (car runs)) (at to) v) (cdr runs))
                        (cons (list (at from) (at to) v) runs)))]))))
  ;; the same for the ends of paragraphs and for breaks, by their places
  (define (at-ends key) (for*/hasheqv ([r (in-list (settings-of key))] [i (in-range (first r) (second r))] #:when (char=? (string-ref s i) #\newline)) (values (at i) (fourth r))))
  (define levels (at-ends 'list-level))
  (define deleted (at-ends 'deleted))
  (define line-breaks (at-ends 'word-break))
  (define words (string-replace s "\f" ""))
  (define (ends? i) (and (char=? (string-ref words i) #\newline) (not (hash-ref line-breaks i #f))))
  ;; in a paragraph that a deleted end makes one with another
  (define (joined? i)
    (define before (for/first ([j (in-range (sub1 i) -1 -1)] #:when (ends? j)) j))
    (define end (for/first ([j (in-range i (string-length words))] #:when (ends? j)) j))
    (or (and before (hash-ref deleted before #f)) (and end (hash-ref deleted end #f))))
  (for/fold ([all (hash 'words words
                        'in-fields (for*/hasheqv ([r (in-list (settings-of 'word-field))] [i (in-range (first r) (second r))]) (values (at i) #t))
                        ;; the numbers and bullets that lists show. Until a deletion over the ends of items is answered, the two formats count them in their own ways
                        'labels (and (not (for/or ([i (in-hash-keys levels)]) (joined? i)))
                                     (for/list ([r (in-list (sort (settings-of 'word-number) < #:key first))]) (list (at (first r)) (third (fourth r)))))
                        'notes (for/list ([r (in-list (sort (settings-of 'word-object) < #:key first))] #:when (memq (first (fourth r)) '(footnote endnote image)))
                                 (define v (fourth r))
                                 (list (at (first r)) (if (eq? (first v) 'image) (list 'image (picture-as-read (third v))) v)))
                        ;; how wide and high each picture is
                        'sizes (for*/list ([r (in-list (sort (settings-of 'word-object) < #:key first))] [v (in-value (fourth r))]
                                           #:when (and (eq? (first v) 'image) (list? (third v)) (= (length (third v)) 5)))
                                 (cons (at (first r)) (take (rest (third v)) 2)))
                        ;; where each page break is, and whether it is the last thing in its paragraph
                        'pages (for/list ([c (in-string s)] [i (in-naturals)] #:when (char=? c #\page)) (cons (at i) (char=? (string-ref s (add1 i)) #\newline)))
                        ;; paragraphs that a deleted end makes one of have one place in the lists
                        'levels (for/hasheqv ([(i v) (in-hash levels)] #:unless (joined? i)) (values i v))
                        'comments (sort (for/list ([r (in-list (word-text-settings t))] #:when (and (pair? (third r)) (eq? (car (third r)) 'comment)))
                                          (define v (fourth r))
                                          (format "~s" (list (at (first r)) (at (second r)) (first v) (plain-time (second v)) (third v) (and (fourth v) #t) (and (fifth v) #t))))
                                        string<?))])
            ([key (in-list compared)])
    (hash-set all key (runs-of key))))
