#lang racket/base
;; What an editor does to the text of a Docling document, for the tests: letters with what is said of each. It does as rackmac-parts/wordprocessor/typing.rkt does.
(require racket/list "../main.rkt")
(provide open-text as-text place type erase mark-up say line-end line-start)

;; A text is a list of (cons letter what-is-said), said as an immutable hash.
(define (open-text bytes)
  (define t (docling->text bytes))
  (define said (make-vector (string-length (car t)) (hash)))
  (for* ([s (in-list (cdr t))] [i (in-range (first s) (second s))]) (vector-set! said i (hash-set (vector-ref said i) (third s) (fourth s))))
  (for/list ([c (in-string (car t))] [h (in-vector said)]) (cons c h)))
(define (as-text text)
  (values (list->string (map car text))
          (for*/list ([(p i) (in-indexed text)] [(k v) (in-hash (cdr p))]) (list i (add1 i) k v))))
(define (place text words [n 0]) (car (list-ref (regexp-match-positions* (regexp-quote words) (list->string (map car text))) n)))

(define (newline-at? text i) (char=? (car (list-ref text i)) #\newline))
(define (line? p) (and (char=? (car p) #\newline) (not (hash-ref (cdr p) 'word-break #f))))
(define (line-end text at) (+ at (index-where (list-tail text at) line?)))
(define (line-start text at) (let loop ([i at]) (if (or (= i 0) (line? (list-ref text (sub1 i)))) i (loop (sub1 i)))))

(define own '(docling-cell word-paragraph word-break word-object word-field ends column-span row-span fill column-widths word-table word-columns word-row))
(define letters '(bold italic underline strike word-font word-position link))
(define (type text at words)
  (define end (line-end text at))
  (define of-break (cdr (list-ref text end)))
  (define beside (cdr (list-ref text (if (> at (line-start text at)) (sub1 at) at))))
  (define look (for/hash ([k (in-list letters)] #:when (hash-ref beside k #f)) (values k (hash-ref beside k))))
  (define copied (for/hash ([(k v) (in-hash of-break)] #:unless (memq k own)) (values k v)))
  (define new-break
    (if (hash-ref of-break 'word-one-piece #f)
        (let ([h (hash-set copied 'word-break 'line)]) (if (hash-ref of-break 'ends #f) (hash-set h 'ends 'cell-paragraph) h))
        (hash-set copied 'word-paragraph 'new)))
  (define-values (before after) (split-at text at))
  (append before (for/list ([c (in-string words)]) (if (char=? c #\newline) (cons c new-break) (cons c look))) after))
(define (erase text from to) (append (take text from) (drop text to)))
(define (mark-up text from to key value)
  (for/list ([p (in-list text)] [i (in-naturals)]) (if (and (<= from i) (< i to)) (cons (car p) (if value (hash-set (cdr p) key value) (hash-remove (cdr p) key))) p)))
;; Says something else of a paragraph. pairs: key and value, #f to say nothing.
(define (say text at pairs)
  (define end (line-end text at))
  (for/list ([p (in-list text)] [i (in-naturals)])
    (if (= i end) (cons (car p) (for/fold ([h (cdr p)]) ([q (in-list pairs)]) (if (cdr q) (hash-set h (car q) (cdr q)) (hash-remove h (car q))))) p)))
