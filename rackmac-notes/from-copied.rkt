#lang racket/base
;; What another program copied, with its formatting, as Markdown (rackmac #613). Rally reads the HTML or RTF of the clipboard into a rich text; this says it in Markdown.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/text.rkt" empty-property-set property-set-paste rich-text string->rope styled-text-properties styled-text-string styled-text? text-list-marker) "paragraphs.rkt")
(provide
 (contract-out
  ;; Of a styled text that was read with #:rich? #t. Also gives whether it is words for the middle of a line, and not paragraphs of their own.
  [copied->markdown (-> styled-text? (values string? boolean?))]
  ;; Paragraphs of Markdown with the empty lines that they need where they take the place of from..to in the text.
  [with-room (-> string? string? exact-nonnegative-integer? exact-nonnegative-integer? string?)]))

(define (address a) (and a (regexp-match? #px"^(?i:https?://|mailto:)" a) a))

(define (copied->markdown st)
  (define text (let ([s (styled-text-string st)]) (if (regexp-match? #rx"\n$" s) s (string-append s "\n"))))
  (define end (string-length text))
  (define said (make-vector end (hasheq)))
  (for* ([s (in-list (styled-text-properties st))] [i (in-range (first s) (second s))]) (vector-set! said i (hash-set (vector-ref said i) (third s) (fourth s))))
  (define (at i key) (hash-ref (vector-ref said i) key #f))
  (define document (rich-text (string->rope text) (property-set-paste empty-property-set 0 (styled-text-properties st))))

  (define (letters from to)
    (let next ([i from])
      (cond
        [(= i to) '()]
        [else
         (define link (address (at i 'link)))
         (define (made what) (letter what (at i 'bold) (at i 'italic) (at i 'strike) link))
         (define c (string-ref text i))
         (cond
           [(and (at i 'code) (not (char-whitespace? c)))
            (define on (or (for/first ([k (in-range i to)] #:unless (and (at k 'code) (equal? (at k 'link) (at i 'link)))) k) to))
            (define code-end (let back ([k on]) (if (char-whitespace? (string-ref text (sub1 k))) (back (sub1 k)) k)))
            (cons (made (code-span (substring text i code-end))) (next code-end))]
           [else (cons (made (if (char-whitespace? c) #\space c)) (next (add1 i)))])])))
  (define (paragraph from to)          ; to: where its break is
    (define level (at to 'list-level))
    (define heading (and (< from to) (at from 'heading)))
    (define label (and level (text-list-marker document to)))
    (define more? (and level (eq? (at to 'list-marker) 'none)))
    (define words (for/list ([i (in-range from to)] #:unless (char-whitespace? (string-ref text i))) i))
    (define code? (and (pair? words) (not level) (not heading) (not (at to 'ends)) (andmap (lambda (i) (at i 'code)) words)))
    (define known
      (list (cons 'heading heading)
            (cons 'item (and label (not heading) (list level (memq (or (at to 'list-marker) 'bullet) '(bullet)) label)))
            (cons 'label (and heading label (not (eq? (or (at to 'list-marker) 'bullet) 'bullet)) label))
            (cons 'goes-on (and more? level))
            (cons 'align (at to 'align)) (cons 'ends (at to 'ends)) (cons 'column-span (at to 'column-span)) (cons 'row-span (at to 'row-span))))
    (par (letters from to) (and code? (substring text from to)) (for/hasheq ([p (in-list known)] #:when (cdr p)) (values (car p) (cdr p)))))
  (define pars
    (let next ([from 0] [i 0])
      (cond [(= i end) '()]
            [(char=? (string-ref text i) #\newline) (cons (paragraph from i) (next (add1 i) (add1 i)))]
            [else (next from (add1 i))])))
  (define (empty? p) (and (null? (par-letters p)) (hash-empty? (par-look p))))
  (define shown (dropf-right (dropf pars empty?) empty?))
  (define in-line? (and (= (length shown) 1) (hash-empty? (hash-remove (par-look (first shown)) 'align))))
  (define all
    (cond [in-line? (list (struct-copy par (first shown) [code #f]))]
          ;; an empty line between two of code is one of the code
          [else (let next ([pars shown] [in-code? #f])
                  (cond [(null? pars) '()]
                        [(and in-code? (empty? (first pars)) (let ([others (dropf pars empty?)]) (and (pair? others) (par-code (first others))))) (cons (par '() "" (hasheq)) (next (rest pars) #t))]
                        [else (cons (first pars) (next (rest pars) (and (par-code (first pars)) #t)))]))]))
  (define made (paragraphs->note all void))
  (values (string-trim made "\n" #:left? #f) in-line?))

;; Paragraphs stand on lines of their own, with an empty one before and after them.
(define (with-room markdown text from to)
  (define-values (before after) (values (substring text 0 (min from (string-length text))) (substring text (min to (string-length text)))))
  (define room-before (cond [(regexp-match? #px"(?:^|\n\r?\n)$" before) ""] [(regexp-match? #rx"\n$" before) "\n"] [else "\n\n"]))
  (define room-after (cond [(regexp-match? #px"^\r?\n(?:\r?\n|$)" after) ""] [(string=? after "") "\n"] [(regexp-match? #px"^\r?\n" after) "\n"] [else "\n\n"]))
  (define all (string-append room-before markdown room-after))
  (if (regexp-match? #rx"\r\n" text) (string-replace all "\n" "\r\n") all))
