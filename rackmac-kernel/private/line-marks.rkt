#lang racket/base
;; Has a module remember, while it runs, which of its lines it is at, so that an error can name the line (rackmac #684). Racket's own
;; messages name the place of a mistake in reading or expanding; for one in running they name at most the function. errortrace marks every
;; call, which is slow: here a call has a mark only where its line is another than that of what is around it.
;;
;; It needs nothing but what comes with every Racket, since it also runs in the program that runs a person's script (rackmac-shell/code-runner.rkt).
(require syntax/kerncase (for-template '#%kernel))
(provide mark-lines line-reached lines-reached)

(define key 'rackmac-line)

;; expanded: a fully expanded module, or a form of one. name-of: what syntax-source says -> the name for the marks, a string, or #f for what the person did not
;; write, such as what a macro from elsewhere brought in. A mark is a pair of the name and the line.
(define (mark-lines expanded name-of)
  (define (again stx . parts) (datum->syntax stx (apply list* parts) stx stx))
  (define (line-of stx) (let ([name (name-of (syntax-source stx))]) (and name (syntax-line stx) (cons name (syntax-line stx)))))
  (define (marked call line) (with-syntax ([key key] [mark line] [call call]) #'(with-continuation-mark 'key 'mark call)))
  ;; around: the mark that is the newest when the expression begins, or #f when that is not known. loops: the names of the local functions, as a loop has.
  ;; last?: whether what it gives is what the function gives, so that a call there takes the place of the function's own. Such a call of a local function has no
  ;; mark: the function's own marks would replace it at once, and it would make a loop that does little take four times as long as without marks, and not two.
  (define (expression stx around loops last?)
    (define (part e) (expression e around loops #f))
    (define (end e) (expression e around loops last?))
    (define (parts exprs) (map part (syntax->list exprs)))
    (define (sequence exprs) (in-order (syntax->list exprs) part end))
    (define (clauses its) (again its (for/list ([c (in-list (syntax->list its))]) (syntax-case c () [(names e) (again c #'names (list (part #'e)))]))))
    (define (loop? e) (and last? (identifier? e) (for/or ([l (in-list loops)]) (free-identifier=? l e))))
    (kernel-syntax-case stx #f
      [(#%plain-app) stx]
      [(#%plain-app f e ...)
       (let ([line (line-of stx)])
         (if (and line (not (equal? line around)) (not (loop? #'f)))
             (marked (again stx (stx-first stx) (for/list ([e (in-list (syntax->list #'(f e ...)))]) (expression e line loops #f))) line)
             (again stx (stx-first stx) (parts #'(f e ...)))))]
      [(#%plain-lambda names e ...) (again stx (stx-first stx) #'names (body #'(e ...) loops))]
      [(case-lambda clause ...)
       (again stx (stx-first stx) (for/list ([c (in-list (syntax->list #'(clause ...)))]) (syntax-case c () [(names e ...) (again c #'names (body #'(e ...) loops))])))]
      [(if test yes no) (again stx (stx-first stx) (list (part #'test) (end #'yes) (end #'no)))]
      [(begin e ...) (again stx (stx-first stx) (sequence #'(e ...)))]
      [(begin0 e ...) (again stx (stx-first stx) (parts #'(e ...)))]
      [(#%expression e) (again stx (stx-first stx) (list (end #'e)))]
      [(with-continuation-mark k v e) (again stx (stx-first stx) (list (part #'k) (part #'v) (end #'e)))]
      [(let-values its e ...) (again stx (stx-first stx) (clauses #'its) (sequence #'(e ...)))]
      [(letrec-values its e ...)
       (let ([more (append (functions-in #'its) loops)])
         (define (inside e at-end?) (expression e around more at-end?))
         (again stx (stx-first stx)
                (again #'its (for/list ([c (in-list (syntax->list #'its))]) (syntax-case c () [(names e) (again c #'names (list (inside #'e #f)))])))
                (in-order (syntax->list #'(e ...)) (lambda (e) (inside e #f)) (lambda (e) (inside e last?)))))]
      [(quote . _) stx]
      [(quote-syntax . _) stx]
      [(#%top . _) stx]
      [(#%variable-reference . _) stx]
      [(assigns name e) (again stx #'assigns #'name (list (part #'e)))]      ; the one form that is left
      [_ stx]))
  ;; The body of a function runs wherever that is called from.
  (define (body exprs loops) (in-order (syntax->list exprs) (lambda (e) (expression e #f loops #f)) (lambda (e) (expression e #f loops #t))))
  (define (in-order exprs each last) (let loop ([es exprs]) (cond [(null? es) '()] [(null? (cdr es)) (list (last (car es)))] [else (cons (each (car es)) (loop (cdr es)))])))
  (define (form stx)
    (define (forms its) (map form (syntax->list its)))
    (kernel-syntax-case stx #f
      [(module name language its) (again stx (stx-first stx) #'name #'language (list (form #'its)))]
      [(module* name language its) (syntax-e #'language) (again stx (stx-first stx) #'name #'language (list (form #'its)))]
      [(#%plain-module-begin its ...) (again stx (stx-first stx) (forms #'(its ...)))]
      [(begin its ...) (again stx (stx-first stx) (forms #'(its ...)))]
      [(define-values names e) (again stx (stx-first stx) #'names (list (expression #'e #f '() #f)))]
      [(define-syntaxes . _) stx]
      [(begin-for-syntax . _) stx]
      [(#%require . _) stx]
      [(#%provide . _) stx]
      [(#%declare . _) stx]
      [_ (expression stx #f '() #f)]))
  (form expanded))
(define (stx-first stx) (car (syntax-e stx)))

;; The names that a letrec-values gives to functions.
(define (functions-in clauses)
  (for*/list ([c (in-list (syntax->list clauses))]
              [name (in-value (syntax-case c () [((name) e) (kernel-syntax-case #'e #f [(#%plain-lambda . _) #'name] [(case-lambda . _) #'name] [_ #f])] [_ #f]))]
              #:when name)
    name))

;; The name and the line of the mark that was newest where it was raised, or #f; and those of all that it was in, the newest first.
(define (line-reached e)
  (define at (and (exn? e) (continuation-mark-set-first (exn-continuation-marks e) key)))
  (and (mark? at) at))
(define (lines-reached e)
  (for/list ([m (in-list (if (exn? e) (continuation-mark-set->list (exn-continuation-marks e) key) '()))] #:when (mark? m)) m))
(define (mark? v) (and (pair? v) (string? (car v)) (exact-positive-integer? (cdr v))))
