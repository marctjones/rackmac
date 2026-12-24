#lang racket/base
;; A formula's text as a tree, and what it names.
;;
;; A tree is a value (a number, a string, 'TRUE, 'FALSE, an error such as '|#N/A|), or a list: (place reference), (name string), (table name words), (call name tree ...),
;; (negated tree), (percent tree), (array row ...) with rows of values, (missing) for an argument left out, or an operator as a symbol and its two trees.
(require racket/contract/base racket/list racket/string "references.rkt" "scan.rkt")
(provide
 (contract-out
  ;; tree: #f for what cannot be read. uses: references, names, and (cons table-name words). roams?: whether it can read cells that it does not name.
  [struct formula ([tree any/c] [uses list?] [roams? boolean?])]
  [read-formula (-> string? formula?)]
  [formula-problem (-> string? (or/c #f string?))]))      ; why what somebody typed after the = is none that Excel would open, in words for the person

(struct formula (tree uses roams?))

;; A column of formulas has its text once, so each is read once. Weak: they are forgotten with the sheets that have them.
(define known (make-weak-hash))
(define (read-formula text)
  (define kept (hash-ref known text #f))
  (or (and kept (ephemeron-value kept))
      (let ([made (parsed text)]) (hash-set! known text (make-ephemeron text made)) made)))

(define roaming '("INDIRECT" "OFFSET" "CELL" "INFO" "GETPIVOTDATA" "CUBEVALUE"))
(define (parsed text)
  (define all (filter (lambda (p) (not (and (piece? p) (eq? (piece-kind p) 'space)))) (formula-pieces text)))
  (define uses
    (let next ([all all] [out '()])
      (cond
        [(null? all) out]
        [(reference? (car all)) (next (cdr all) (cons (car all) out))]
        [(eq? (piece-kind (car all)) 'bracket) (next (cdr all) (cons (cons "" (piece-text (car all))) out))]
        [(eq? (piece-kind (car all)) 'name)
         (if (and (pair? (cdr all)) (piece? (cadr all)) (eq? (piece-kind (cadr all)) 'bracket))
             (next (cddr all) (cons (cons (piece-text (car all)) (piece-text (cadr all))) out))
             (next (cdr all) (cons (piece-text (car all)) out)))]
        [else (next (cdr all) out)])))
  (define roams?
    (for/or ([p (in-list all)])
      (and (piece? p) (or (and (eq? (piece-kind p) 'function) (member (function-name (piece-text p)) roaming)) (and (eq? (piece-kind p) 'operator) (string=? (piece-text p) ":"))) #t)))
  (formula (let/ec escape (tree-of all (lambda () (escape #f)))) (remove-duplicates uses) roams?))

;; Excel writes _xlfn. before the name of a function that is newer than the format.
(define (function-name s) (string-upcase (regexp-replace #rx"^(?:_xlfn[.]|_xlws[.])+" s "")))

(define levels '(("=" "<>" "<" ">" "<=" ">=") ("&") ("+" "-") ("*" "/") ("^")))
(define (tree-of all give-up)
  (define left all)
  (define (next) (and (pair? left) (car left)))
  (define (take!) (begin0 (car left) (set! left (cdr left))))
  (define (is? kind [text #f]) (let ([p (next)]) (and (piece? p) (eq? (piece-kind p) kind) (or (not text) (string=? (piece-text p) text)))))
  (define (operator-in texts) (and (is? 'operator) (member (piece-text (next)) texts) #t))
  (define (binary levels)
    (cond
      [(null? levels) (signed)]
      [else
       (let more ([a (binary (cdr levels))])
         (cond [(operator-in (car levels)) (define op (string->symbol (piece-text (take!)))) (more (list op a (binary (cdr levels))))]
               [else a]))]))
  (define (signed)      ; a sign binds closer than ^ in a spreadsheet
    (cond [(is? 'operator "-") (take!) (list 'negated (signed))]
          [(is? 'operator "+") (take!) (signed)]
          [(is? 'operator "@") (take!) (signed)]
          [else (let more ([a (one)]) (cond [(is? 'operator "%") (take!) (more (list 'percent a))] [else a]))]))
  (define (one)
    (define p (if (pair? left) (take!) (give-up)))
    (cond
      [(reference? p) (list 'place p)]
      [else
       (define text (piece-text p))
       (case (piece-kind p)
         [(number) (or (read-number text) (give-up))]
         [(text) (string->immutable-string (string-replace (substring text 1 (sub1 (string-length text))) "\"\"" "\""))]
         [(error) (string->symbol text)]
         [(bracket) (list 'table "" text)]
         [(name) (cond [(is? 'bracket) (list 'table text (piece-text (take!)))]
                       [(member (string-upcase text) '("TRUE" "FALSE")) (string->symbol (string-upcase text))]
                       [else (list 'name text)])]
         [(function) (take!) (list* 'call (function-name text) (arguments))]
         [(open) (begin0 (binary levels) (if (is? 'close) (take!) (give-up)))]
         [(other) (if (string=? text "{") (array) (give-up))]
         [else (give-up)])]))
  (define (arguments)
    (cond
      [(is? 'close) (take!) '()]
      [else
       (let more ([out '()])
         (define a (if (or (is? 'comma) (is? 'close)) '(missing) (binary levels)))
         (cond [(is? 'comma) (take!) (more (cons a out))]
               [(is? 'close) (take!) (reverse (cons a out))]
               [else (give-up)]))]))
  (define (array)
    (define (constant) (let ([v (signed)]) (cond [(and (pair? v) (eq? (car v) 'negated) (real? (cadr v))) (- (cadr v))] [(pair? v) (give-up)] [else v])))
    (let more ([row '()] [rows '()])
      (define now (cons (constant) row))
      (cond [(is? 'comma) (take!) (more now rows)]
            [(is? 'other ";") (take!) (more '() (cons (reverse now) rows))]
            [(is? 'other "}") (take!) (let ([all (reverse (cons (reverse now) rows))]) (if (apply = (length (car all)) (map length all)) (cons 'array all) (give-up)))]
            [else (give-up)])))
  (define made (binary levels))
  (if (null? left) made (give-up)))

(define (formula-problem text)
  (cond [(string=? (string-trim text) "") "There is nothing after the = sign."]
        [(> (string-length text) 8192) "This formula is too long."]
        [(formula-tree (read-formula text)) #f]
        [else "This formula cannot be read. Check its brackets, its quotes and the commas between its values."]))
