#lang racket/base
;; About how high a header or footer of a .docx document is, by its letters, pictures and tables, for the room that it takes of the page (word-pages.rkt). Rally lays headers out itself and
;; does not say how high they are (rally #629), and the page has to be known before.
(require racket/contract/base racket/list (only-in "../rally/rally/draw.rkt" font text-size)
         (only-in "../rackmac-docx/main.rkt" word-text? word-text-settings word-text-string))
(provide (contract-out [edge-height (-> word-text? (>/c 0) (>=/c 0))]))      ; in pixels, on so wide a page

;; A paragraph as it is read: how high it is with its space, and what it ends in a table.
(define (edge-height t width)
  (define words (word-text-string t))
  (define said (make-hasheqv))
  (for* ([s (in-list (word-text-settings t))] #:when (memq (third s) keys) [i (in-range (first s) (second s))]) (hash-update! said i (lambda (h) (hash-set h (third s) (fourth s))) (hasheq)))
  (define (at i key [default #f]) (hash-ref (hash-ref said i (hasheq)) key default))
  (define (letters i) (font #:family (at i 'word-font "Times New Roman") #:size (max 1 (* 4/3 (at i 'word-size 10))) #:weight (if (at i 'bold) 'bold 'normal)))
  ;; from..to: a paragraph's characters, `to` being its break
  (define (height from to width)
    (define-values (_w break-high) (text-size "Xg" (letters to)))
    (define-values (wide high)
      (for/fold ([wide 0] [high (if (= from to) break-high 0)]) ([run (in-list (runs from to))])
        (define object (at (car run) 'word-object))
        (define-values (w h)
          (if (and object (list? (third object)) (>= (length (third object)) 5))
              (let* ([w (or (second (third object)) 1)] [h (or (third (third object)) 1)] [by (min 1 (/ width (max 1 w)))]) (values (* by w) (+ (* by h) (/ break-high 4))))      ; it stands on the line, and letters go below that
              (text-size (substring words (car run) (cdr run)) (letters (car run)))))
        (values (+ wide w) (max high h))))
    (define tabs? (for/or ([i (in-range from to)]) (char=? (string-ref words i) #\tab)))
    (define lines (if tabs? 1 (max 1 (ceiling (/ wide (max 1 (- width (at to 'indent-start 0) (at to 'indent-end 0))))))))
    (define spacing (at to 'word-line-spacing))
    (+ (* lines (cond [(not spacing) high] [(equal? (second spacing) "auto") (* high (max 1 (/ (first spacing) 240)))] [else (max high (/ (first spacing) 15))]))
       (max 0 (at to 'space-before 0)) (max 0 (at to 'space-after 0))))
  (define (runs from to)
    (define (same? a b) (and (not (at a 'word-object)) (not (at b 'word-object)) (equal? (letters a) (letters b))))
    (let loop ([i from] [start from])
      (cond [(>= i to) (if (< start to) (list (cons start to)) '())]
            [(and (> i start) (not (same? (sub1 i) i))) (cons (cons start i) (loop i i))]
            [else (loop (add1 i) start)])))
  (define breaks (for/list ([c (in-string words)] [i (in-naturals)] #:when (char=? c #\newline)) i))
  ;; of the table that a place is in, the parts of its columns
  (define (columns-after i) (let ([b (findf (lambda (b) (and (>= b i) (eq? (at b 'ends) 'table))) breaks)]) (or (and b (at b 'column-widths)) '(1))))
  (define-values (whole _from _cell _row _column)
    (for/fold ([whole 0] [from 0] [cell 0] [row 0] [column 0]) ([b (in-list breaks)])
      (define ends (at b 'ends))
      (define (in-cell)
        (define widths (columns-after b))
        (height from b (max 1 (* width (/ (list-ref widths (min column (sub1 (length widths)))) (max 1 (apply + widths)))))))
      (case ends
        [(cell-paragraph) (values whole (add1 b) (+ cell (in-cell)) row column)]
        [(cell) (values whole (add1 b) 0 (max row (+ cell (in-cell))) (+ column (at b 'column-span 1)))]
        [(row) (values (+ whole row) (add1 b) 0 0 0)]
        [(table) (values whole (add1 b) 0 0 0)]
        [else (values (+ whole (height from b width)) (add1 b) 0 0 0)])))
  whole)
(define keys '(word-font word-size bold word-object word-line-spacing space-before space-after indent-start indent-end ends column-widths column-span))
