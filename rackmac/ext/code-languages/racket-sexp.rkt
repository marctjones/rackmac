#lang racket/base
;; Racket's brackets and indentation, read from Racket's own lexer (the developers-and-modes plan, A1).
;; Pure: no GUI, no state. Positions are 0-based offsets into a string, as the buffer API counts them.
;;
;; Everything here lexes with syntax-color/racket-lexer, the lexer the coloring already uses, so a
;; bracket inside a string, a character constant (#\() or a comment is never taken for a real one,
;; and the rules agree with the colors on screen. Rather than lex the whole file for every keystroke,
;; the indenter and the bracket search start from the top-level form around the position: the
;; nearest line before it that begins with an open bracket in its first column (the convention every
;; Racket file follows, and the one Emacs's beginning-of-defun relies on).
;;
;;   (racket-tokens str [start end])   -> the tokens in [start, end): (vector type paren from to)
;;   (matching-bracket str pos)        -> the bracket matching the one just before or at pos:
;;                                        (cons this other), (cons this #f) when unmatched, or #f
;;   (forward-expression str pos)      -> the end of the expression after pos, or #f
;;   (backward-expression str pos)     -> the start of the expression before pos, or #f
;;   (enclosing-open str pos)          -> the open bracket of the innermost form holding pos, or #f
;;   (racket-indent str line-start)    -> how many spaces the line starting at line-start should have
(require racket/list racket/string syntax-color/racket-lexer)
(provide racket-tokens top-level-start matching-bracket forward-expression backward-expression
         enclosing-open racket-indent body-form-args)

;; ---- tokens ----------------------------------------------------------------------------------------

(define opens '(|(| |[| |{|))
(define closes '(|)| |]| |}|))
(define (open? t) (and (memq (vector-ref t 1) opens) #t))
(define (close? t) (and (memq (vector-ref t 1) closes) #t))
(define (skip? t) (memq (vector-ref t 0) '(white-space comment sexp-comment)))
(define (tok-from t) (vector-ref t 2))
(define (tok-to t) (vector-ref t 3))

;; The tokens of str between start and end, each (vector type paren from to) with 0-based offsets.
(define (racket-tokens str [start 0] [end (string-length str)])
  (define in (open-input-string (substring str start end)))
  (port-count-lines! in)
  (let loop ([acc '()])
    (define-values (_lexeme type paren from to) (racket-lexer in))
    (if (eq? type 'eof)
        (reverse acc)
        (loop (cons (vector type paren (+ start (sub1 from)) (+ start (sub1 to))) acc)))))

;; Where the top-level form holding pos starts: the start of the nearest line before pos that begins
;; with an open parenthesis, else 0. (Not a square bracket: a binding or a clause typed at the left edge
;; is common in code not yet indented.)
(define (top-level-start str pos)
  (let loop ([p (min pos (string-length str))])
    (define ls (line-start str p))
    (cond [(and (< ls (string-length str)) (char=? (string-ref str ls) #\() (< ls pos)) ls]
          [(zero? ls) 0]
          [else (loop (sub1 ls))])))

(define (line-start str pos)
  (let loop ([p pos]) (if (or (zero? p) (char=? (string-ref str (sub1 p)) #\newline)) p (loop (sub1 p)))))
(define (column str pos) (- pos (line-start str pos)))

;; ---- brackets and expressions ------------------------------------------------------------------------

;; The unclosed open brackets before `pos` (tokens), innermost first, lexing from `from`.
(define (open-stack str from pos)
  (for/fold ([stack '()]) ([t (in-list (racket-tokens str from pos))])
    (cond [(open? t) (cons t stack)]
          [(and (close? t) (pair? stack)) (cdr stack)]
          [else stack])))

(define (enclosing-open str pos)
  (define stack (open-stack str (top-level-start str pos) pos))
  (and (pair? stack) (tok-from (car stack))))

;; The tokens from `from` to the end of the text, lazily enough: a window that grows until the
;; form closes. Simple version: to the end of the next top-level form after pos.
(define (tokens-after str pos)
  (racket-tokens str pos (string-length str)))

;; Given a list of tokens starting at an expression's first token, the index just past that expression.
(define (expression-end toks)
  (let loop ([ts toks] [depth 0] [end #f])
    (cond
      [(null? ts) (and (zero? depth) end)]
      [else
       (define t (car ts))
       (cond
         [(skip? t) (if (and end (zero? depth)) end (loop (cdr ts) depth end))]
         [(open? t) (loop (cdr ts) (add1 depth) end)]
         [(close? t)
          (cond [(zero? depth) end]                               ; a close with nothing open: stop
                [(= depth 1) (tok-to t)]
                [else (loop (cdr ts) (sub1 depth) end)])]
         [(memq (vector-ref t 0) '(constant)) ; a quote prefix ('  `  ,  #') joins the next datum
          (if (and (zero? depth) (regexp-match? #px"^(?:'|`|,@?|#'|#`|#,@?)$" (substring* t)))
              (loop (cdr ts) depth end)
              (if (zero? depth) (tok-to t) (loop (cdr ts) depth end)))]
         [else (if (zero? depth) (tok-to t) (loop (cdr ts) depth end))])])))

(define current-text (make-parameter ""))
(define (substring* t) (substring (current-text) (tok-from t) (tok-to t)))

(define (forward-expression str pos)
  (parameterize ([current-text str])
    (expression-end (tokens-after str pos))))

;; The start of the expression that ends at or before pos.
(define (backward-expression str pos)
  (define toks (racket-tokens str (top-level-start str pos) pos))
  (let loop ([ts (reverse toks)] [depth 0])
    (cond
      [(null? ts) #f]
      [else
       (define t (car ts))
       (cond
         [(skip? t) (loop (cdr ts) depth)]
         [(close? t) (loop (cdr ts) (add1 depth))]
         [(open? t)
          (cond [(zero? depth) #f]                                ; at the start of the enclosing form
                [(= depth 1) (with-prefix str (cdr ts) (tok-from t))]
                [else (loop (cdr ts) (sub1 depth))])]
         [(zero? depth) (with-prefix str (cdr ts) (tok-from t))]
         [else (loop (cdr ts) depth)])])))

;; A quote prefix just before an expression belongs to it.
(define (with-prefix str before start)
  (if (and (pair? before) (= (tok-to (car before)) start)
           (regexp-match? #px"^(?:'|`|,@?|#'|#`|#,@?)$" (substring str (tok-from (car before)) start)))
      (tok-from (car before))
      start))

;; The bracket just before pos, or else at pos, and its partner.
(define (matching-bracket str pos)
  (define (bracket-at p)
    (and (< -1 p (string-length str)) (memv (string-ref str p) '(#\( #\) #\[ #\] #\{ #\}))
         (let ([toks (racket-tokens str (line-start str p) (min (string-length str) (add1 (line-end str p))))])
           (findf (lambda (t) (and (= (tok-from t) p) (or (open? t) (close? t)))) toks))))
  (define t (or (let ([b (bracket-at (sub1 pos))]) (and b (close? b) b))
                (let ([b (bracket-at pos)]) (and b (open? b) b))
                (bracket-at (sub1 pos))))
  (cond
    [(not t) #f]
    [(open? t) (define end (forward-expression str (tok-from t)))
               (cons (tok-from t) (and end (> end 0) (memv (string-ref str (sub1 end)) '(#\) #\] #\}))
                                       (sub1 end)))]
    [else (define start (backward-expression str (tok-to t)))
          (define open (and start (let ([s (skip-prefix str start)]) (and (memv (string-ref str s) '(#\( #\[ #\{)) s))))
          (cons (tok-from t) open)]))

(define (skip-prefix str p)
  (let loop ([p p]) (if (and (< p (string-length str)) (memv (string-ref str p) '(#\' #\` #\, #\@ #\#))) (loop (add1 p)) p)))

(define (line-end str pos)
  (let loop ([p pos]) (if (or (= p (string-length str)) (char=? (string-ref str p) #\newline)) p (loop (add1 p)))))

;; ---- indentation ----------------------------------------------------------------------------------

;; Forms whose body is indented by 2 after `n` distinguished arguments (Racket style, as racket-mode
;; and DrRacket indent them). A distinguished argument on a line of its own is indented by 4.
(define body-form-args
  (hasheq 'define 1 'define-values 1 'define-syntax 1 'define-syntax-rule 1 'define-for-syntax 1
          'define-command 1 'define-setting 1 'define-mode 1 'define-panel 1
          'lambda 1 'λ 1 'case-lambda 0 'let 1 'let* 1 'letrec 1 'let-values 1 'let*-values 1
          'letrec-values 1 'let-syntax 1 'letrec-syntax 1 'parameterize 1 'with-handlers 1
          'when 1 'unless 1 'case 1 'match 1 'match* 1 'match-define 1 'match-lambda 0
          'syntax-case 2 'syntax-parse 1 'syntax-rules 1 'module 2 'module* 2 'module+ 1
          'struct 1 'class 1 'class* 2 'begin 0 'begin0 1 'begin-for-syntax 0 'cond 0
          'dynamic-wind 0 'with-syntax 1 'test-case 1 'test-suite 1 'for 1 'for* 1
          'unit 0 'instantiate 2 'new 1 'send 2 'thunk 0 'delay 0 'lazy 0 'do 2))

;; How many distinguished arguments a head symbol takes before its body, or #f for an ordinary call.
(define (body-args head)
  (or (hash-ref body-form-args head #f)
      (let ([s (symbol->string head)])
        (cond [(regexp-match? #px"^(?:for\\*?/|with-|call-with-|define-)" s) 1]
              [(regexp-match? #px"^def" s) 1]
              [else #f]))))

;; The column the line that starts at `ls` should be indented to.
(define (racket-indent str ls)
  (define from (top-level-start str ls))
  (define stack (open-stack str from ls))
  (cond
    [(null? stack) 0]
    [else
     (define o (car stack))
     (define ocol (column str (tok-from o)))
     ;; the complete elements of the form before this line, at depth 1: (from . first-token-type)
     (define elems (form-elements str (tok-to o) ls))
     (define head (and (pair? elems) (car elems)))
     (define head-sym (and head (eq? (cdr head) 'symbol)
                           (string->symbol (substring str (car head) (or (forward-expression str (car head)) (car head))))))
     (define n (and head-sym (eq? (vector-ref o 1) '|(|) (body-args head-sym)))
     (cond
       [(null? elems) (add1 ocol)]
       [n (if (< (- (length elems) 1) n) (+ ocol 4) (+ ocol 2))]
       [(or (not head-sym) (not (eq? (vector-ref o 1) '|(|)))
        (column str (car head))]                                  ; data, a clause, a binding: under the first
       [(and (pair? (cdr elems)) (= (line-start str (car (cadr elems))) (line-start str (car head))))
        (column str (car (cadr elems)))]                          ; a call: under its first argument
       [(pair? (cdr elems)) (column str (car (cadr elems)))]
       [else (add1 ocol)])]))

;; The elements of a form whose contents start at `inside` and that is still open at `upto`: each
;; (start . type) for the first token of an element at depth 0 of the contents, quote prefixes joined.
(define (form-elements str inside upto)
  (define toks (racket-tokens str inside upto))
  (let loop ([ts toks] [depth 0] [acc '()] [prefix #f])
    (cond
      [(null? ts) (reverse acc)]
      [else
       (define t (car ts))
       (define lexeme (substring str (tok-from t) (tok-to t)))
       (cond
         [(skip? t) (loop (cdr ts) depth acc #f)]
         [(and (zero? depth) (regexp-match? #px"^(?:'|`|,@?|#'|#`|#,@?)$" lexeme))
          (loop (cdr ts) depth acc (or prefix (tok-from t)))]
         [(open? t) (loop (cdr ts) (add1 depth)
                          (if (zero? depth) (cons (cons (or prefix (tok-from t)) 'form) acc) acc) #f)]
         [(close? t) (loop (cdr ts) (max 0 (sub1 depth)) acc #f)]
         [(zero? depth) (loop (cdr ts) depth (cons (cons (or prefix (tok-from t)) (vector-ref t 0)) acc) #f)]
         [else (loop (cdr ts) depth acc #f)])])))
