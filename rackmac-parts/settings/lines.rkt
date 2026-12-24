#lang rackmac/part
;; The person's settings as text: (rackmac-settings 1 (name value [scope]) ...). Pure. A change touches the one line it is
;; about, so what the person wrote round it stays as it was.
(require racket/list rackmac/data)
(provide no-settings text->lines line-edit protected-lines)

(define no-settings "(rackmac-settings 1)\n")

;; -> (listof (list name value scope line)), scope as data or #f for everywhere; or a string that says what is wrong.
(define (text->lines text)
  (with-handlers ([exn:fail? exn-message])
    (map (lambda (e) (append (entry-of e) (list (fourth e)))) (entries text))))

;; The edit that sets the name at the scope to the one element of `value`, or removes it when that is #f: (list from to new),
;; or #f when there is nothing to do. Raises when the text cannot be read.
(define (line-edit text name scope value)
  (define old (findf (lambda (e) (let ([l (entry-of e)]) (and (eq? (first l) name) (equal? (third l) scope)))) (reverse (entries text))))
  (define new (and value (format "~s" (list* name (first value) (if scope (list scope) '())))))
  (cond
    [(and old new) (list (second old) (third old) new)]
    [old (list (line-start text (second old)) (third old) "")]
    [new (define end (closing text)) (list end end (string-append "\n " new))]
    [else #f]))

;; The settings that only the person may change: the kernel's own, and who provides a service.
(define (protected-lines lines)
  (for/list ([l (in-list lines)] #:when (regexp-match? #rx"^(kernel|services)[.]" (symbol->string (first l)))) (take l 3)))

(define (entries text)
  (define all (read-elements text))
  (unless (and (>= (length all) 2) (equal? (map first (take all 2)) '(rackmac-settings 1)))
    (error "The settings do not start with (rackmac-settings 1."))
  (drop all 2))
(define (entry-of e)
  (define d (first e))
  (cond [(and (list? d) (<= 2 (length d) 3) (symbol? (first d))) (list (first d) (second d) (and (= (length d) 3) (third d)))]
        [else (error (format "Line ~a is not (name value) or (name value scope)." (fourth e)))]))

;; Where the last parenthesis stands, after the last element and what is written behind it.
(define (closing text)
  (define after (third (last (read-elements text))))
  (let loop ([i after] [comment? #f])
    (define c (string-ref text i))
    (cond [comment? (loop (add1 i) (not (char=? c #\newline)))]
          [(char=? c #\;) (loop (add1 i) #t)]
          [(char=? c #\)) i]
          [else (loop (add1 i) #f)])))
;; Back over the blanks and the one line break before a position.
(define (line-start text at)
  (let loop ([i at])
    (cond [(zero? i) i]
          [(char=? (string-ref text (sub1 i)) #\newline) (sub1 i)]
          [(char-whitespace? (string-ref text (sub1 i))) (loop (sub1 i))]
          [else at])))
