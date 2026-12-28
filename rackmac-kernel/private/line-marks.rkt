#lang racket/base
;; Has a module remember, while it runs, which of its lines it is at, so that an error can name the line (rackmac #684). Racket's own
;; messages name the place of a mistake in reading or expanding; for one in running they name at most the function. errortrace marks every
;; call, which is slow: here a call has a mark only where its line is another than that of what is around it.
;;
;; It needs nothing but what comes with every Racket, since it also runs in the program that runs a person's script (rackmac-shell/code-runner.rkt).
(require syntax/kerncase (for-template '#%kernel))
(provide mark-lines line-reached lines-reached)

(define key 'rackmac-line)

;; expanded: a fully expanded module, or a form of one. source: what syntax-source says of what the person wrote; what a macro from elsewhere
;; brought in has another. name: a string, for the marks. A mark is a pair of the name and the line.
(define (mark-lines expanded source name)
  (define (again stx . parts) (datum->syntax stx (apply list* parts) stx stx))
  (define (line-of stx) (and (equal? (syntax-source stx) source) (syntax-line stx)))
  (define (marked call line) (with-syntax ([key key] [mark (cons name line)] [call call]) #'(with-continuation-mark 'key 'mark call)))
  ;; around: the line that the newest mark has when the expression begins, or #f when that is not known.
  (define (expression stx around)
    (define (all exprs) (for/list ([e (in-list (syntax->list exprs))]) (expression e around)))
    (define (clauses its) (again its (for/list ([c (in-list (syntax->list its))]) (syntax-case c () [(names e) (again c #'names (list (expression #'e around)))]))))
    (kernel-syntax-case stx #f
      [(#%plain-app) stx]
      [(#%plain-app e ...)
       (let ([line (line-of stx)])
         (if (and line (not (eqv? line around)))
             (marked (again stx (stx-first stx) (for/list ([e (in-list (syntax->list #'(e ...)))]) (expression e line))) line)
             (again stx (stx-first stx) (all #'(e ...)))))]
      [(#%plain-lambda names e ...) (again stx (stx-first stx) #'names (body #'(e ...)))]
      [(case-lambda clause ...)
       (again stx (stx-first stx) (for/list ([c (in-list (syntax->list #'(clause ...)))]) (syntax-case c () [(names e ...) (again c #'names (body #'(e ...)))])))]
      [(if e ...) (again stx (stx-first stx) (all #'(e ...)))]
      [(begin e ...) (again stx (stx-first stx) (all #'(e ...)))]
      [(begin0 e ...) (again stx (stx-first stx) (all #'(e ...)))]
      [(#%expression e) (again stx (stx-first stx) (all #'(e)))]
      [(with-continuation-mark e ...) (again stx (stx-first stx) (all #'(e ...)))]
      [(let-values its e ...) (again stx (stx-first stx) (clauses #'its) (all #'(e ...)))]
      [(letrec-values its e ...) (again stx (stx-first stx) (clauses #'its) (all #'(e ...)))]
      [(quote . _) stx]
      [(quote-syntax . _) stx]
      [(#%top . _) stx]
      [(#%variable-reference . _) stx]
      [(assigns name e) (again stx #'assigns #'name (all #'(e)))]      ; the one form that is left
      [_ stx]))
  ;; The body of a function runs wherever that is called from.
  (define (body exprs) (for/list ([e (in-list (syntax->list exprs))]) (expression e #f)))
  (define (form stx)
    (define (forms its) (map form (syntax->list its)))
    (kernel-syntax-case stx #f
      [(module name language its) (again stx (stx-first stx) #'name #'language (list (form #'its)))]
      [(module* name language its) (syntax-e #'language) (again stx (stx-first stx) #'name #'language (list (form #'its)))]
      [(#%plain-module-begin its ...) (again stx (stx-first stx) (forms #'(its ...)))]
      [(begin its ...) (again stx (stx-first stx) (forms #'(its ...)))]
      [(define-values names e) (again stx (stx-first stx) #'names (list (expression #'e #f)))]
      [(define-syntaxes . _) stx]
      [(begin-for-syntax . _) stx]
      [(#%require . _) stx]
      [(#%provide . _) stx]
      [(#%declare . _) stx]
      [_ (expression stx #f)]))
  (form expanded))
(define (stx-first stx) (car (syntax-e stx)))

;; The name and the line of the mark that was newest where it was raised, or #f; and those of all that it was in, the newest first.
(define (line-reached e)
  (define at (and (exn? e) (continuation-mark-set-first (exn-continuation-marks e) key)))
  (and (mark? at) at))
(define (lines-reached e)
  (for/list ([m (in-list (if (exn? e) (continuation-mark-set->list (exn-continuation-marks e) key) '()))] #:when (mark? m)) m))
(define (mark? v) (and (pair? v) (string? (car v)) (exact-positive-integer? (cdr v))))
