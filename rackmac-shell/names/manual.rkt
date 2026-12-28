#lang racket/base
;; What a manual written in Scribble says of each name: how it is used, and what it does, in plain words. It reads the pages as data, so nothing of them runs.
(require racket/contract/base racket/list racket/match racket/string scribble/reader)
(provide (contract-out [manual-entries (-> (listof path?) (hash/c symbol? (cons/c string? string?)))]))     ; name -> its use and the words; the first entry for a name counts

(define (read-page file)
  (parameterize ([read-accept-reader #t])
    (call-with-input-file file (lambda (in) (void (read-line in)) (syntax->datum (read-syntax-inside file in))))))

(define (manual-entries files)
  (for*/fold ([found (hasheq)]) ([file (in-list files)] [form (in-list (forms-in (read-page file)))] [e (in-list (entries-of form ""))] #:unless (hash-has-key? found (car e)))
    (hash-set found (car e) (cdr e))))

(define entry-forms '(defproc defproc* defthing defstruct* defform defidform defparam constructor-entry deftogether))
(define (forms-in v)
  (cond [(not (pair? v)) '()]
        [(and (memq (car v) entry-forms) (list? v)) (list v)]
        [else (append (forms-in (car v)) (forms-in (cdr v)))]))

;; (cons name (cons use words)) for each name of a form. shared: the words of the form that it stands in.
(define (entries-of form shared)
  (define (one name use body) (cons name (cons use (let ([its (words-of body)]) (if (string=? its "") shared its)))))
  (match form
    [(list 'deftogether (list forms ...) body ...) (define its (words-of body)) (append-map (lambda (f) (if (pair? f) (entries-of f its) '())) forms)]
    [(list 'defproc (list (? symbol? name) arguments ...) result body ...) (list (one name (procedure-use name arguments result) body))]
    [(list 'defproc* (list (list (list (? symbol? names) arguments ...) results) ...) body ...)
     (for/list ([name (in-list (remove-duplicates names))])
       (one name (string-join (for/list ([n (in-list names)] [a (in-list arguments)] [r (in-list results)] #:when (eq? n name)) (procedure-use n a r)) "\n") body))]
    [(list 'constructor-entry (list _ (? symbol? name)) '#:content _ (list arguments ...) result body ...) (list (one name (constructor-use name arguments result) body))]
    [(list 'constructor-entry (list _ (? symbol? name)) (list arguments ...) result body ...) (list (one name (constructor-use name arguments result) body))]
    [(list 'defthing (? symbol? name) contract body ...) (list (one name (format "~a : ~a" name (written contract)) body))]
    [(list 'defparam (? symbol? name) argument contract body ...) (list (one name (format "(~a) \u2192 ~a\n(~a ~a) \u2192 void?\n  ~a : ~a" name (written contract) name argument argument (written contract)) body))]
    [(list 'defform (cons (? symbol? name) more) body ...) (list (one name (written (cons name more)) body))]
    [(list 'defidform (? symbol? name) body ...) (list (one name (symbol->string name) body))]
    [(list 'defstruct* named (list fields ...) body ...)
     (define name (if (pair? named) (car named) named))
     (define use (string-append (format "(struct ~a ~a)" name (written (map field-name fields))) (string-append* (for/list ([f (in-list fields)] #:when (pair? f)) (format "\n  ~a : ~a" (car f) (written (cadr f)))))))
     (define its (append (list name (joined name "?")) (map (lambda (f) (joined name "-" (field-name f))) fields)))
     (map (lambda (n) (one n use body)) its)]
    [_ '()]))
(define (field-name f) (let ([n (if (pair? f) (car f) f)]) (if (pair? n) (car n) n)))
(define (joined . parts) (string->symbol (string-append* (map (lambda (p) (format "~a" p)) parts))))

;; A datum as a program writes it.
(define (written v)
  (match v
    [(list 'quote x) (string-append "'" (written x))]
    [(? list?) (string-append "(" (string-join (map written v) " ") ")")]
    [(cons a b) (format "(~a . ~a)" (written a) (written b))]
    [_ (format "~s" v)]))

;; An argument is (name contract), (name contract default), either with a keyword before the name, or ... after one.
(define (procedure-use name arguments result)
  (define-values (called said)
    (let loop ([left arguments] [called '()] [said '()])
      (match left
        ['() (values (reverse called) (reverse said))]
        [(cons (or (and (list (? keyword?) _ _ _ ...) (list keyword argument contract default ...)) (and (list argument contract default ...) (app (lambda (_) #f) keyword))) more)
         (define shown (if keyword (format "~a ~a" keyword argument) (format "~a" argument)))
         (loop more (cons (if (null? default) shown (format "[~a]" shown)) called)
               (cons (string-append (format "\n  ~a : ~a" argument (written contract)) (if (null? default) "" (string-append " = " (written (car default))))) said))]
        [(cons other more) (loop more (cons (format "~a" other) called) said)])))
  (string-append "(" (string-join (cons (symbol->string name) called) " ") ") \u2192 " (written result) (string-append* said)))
;; The keywords of an element are in the module that makes it, and not on the page.
(define (constructor-use name arguments result) (procedure-use name (append arguments '(keywords)) result))

;; ---- the words --------------------------------------------------------------------------------------

(define (words-of body)
  (define said (string-append* (map plain (without-keywords body))))
  (string-trim (string-join (map string-normalize-spaces (regexp-split #px"\n[ \t]*\n\\s*" said)) "\n")))
(define (without-keywords body)
  (match body [(cons (? keyword?) (cons _ more)) (without-keywords more)] [(cons a more) (cons a (without-keywords more))] [_ '()]))
(define (plain v)
  (match v
    [(? string?) v]
    [(list (or 'racket 'racketidfont 'racketid 'racketvalfont 'racketresult) data ...) (string-join (map written data) " ")]
    [(list 'racketmodname name _ ...) (format "~a" name)]
    [(list (or 'examples 'racketblock 'racketinput 'interaction 'example 'codeblock 'tabular 'index 'eval:alts) _ ...) ""]
    [(list 'secref tag _ ...) (format "\u201C~a\u201D" tag)]
    [(list (or 'itemlist 'itemize) items ...) (string-append (string-append* (map plain (without-keywords items))) "\n\n")]
    [(list 'item said ...) (string-append "\n\n\u2022 " (string-append* (map plain (without-keywords said))))]
    [(list 'linebreak) "\n\n"]
    [(list 'hyperlink _ said ...) (string-append* (map plain said))]
    ['mdash "\u2014"] ['ndash "\u2013"]
    [(list (? symbol?) said ...) (string-append* (map plain (without-keywords said)))]
    [_ ""]))
