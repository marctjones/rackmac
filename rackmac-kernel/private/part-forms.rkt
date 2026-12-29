#lang racket/base
;; The forms in the text of a part's module, and the definitions among them (docs/REDESIGN.md §3.10). They are read as data: nothing of the part runs.
(require racket/port racket/string)
(provide read-forms read-form (struct-out part-definition) definitions-in-module replace-definitions form-name form-around)

;; The forms after the first line, which must name the language. Every reader extension is off, so nothing of the file runs
;; while it is read (#851).
(define (read-forms name content) (forms-from name (open-input-bytes content)))
(define (forms-from name in)
  (port-count-lines! in)
  (unless (equal? (read-line in 'any) "#lang rackmac/part")
    (error 'part "~a does not begin with the line #lang rackmac/part" name))
  (for/list ([form (in-port (lambda (in) (read-form name in)) in)]) form))
(define (read-form name in)
  (parameterize ([read-accept-reader #f] [read-accept-lang #f] [read-accept-compiled #f] [read-accept-graph #f]
                 [read-accept-infix-dot #f] [read-case-sensitive #t] [current-readtable #f])
    (read-syntax name in)))

;; What a form defines: the name in (define name ...), (define (name ...) ...), (define-command (name ...) ...), (struct name ...) and the like, and
;; the first one of (define-values (name ...) ...); or #f for a form that is no definition.
(define (form-name form)
  (define parts (syntax->list form))
  (define head (and parts (pair? parts) (pair? (cdr parts)) (syntax-e (car parts))))
  (and (symbol? head) (or (eq? head 'struct) (string-prefix? (symbol->string head) "define"))
       (let innermost ([i (cadr parts)])
         (define v (syntax-e i))
         (cond [(symbol? v) v] [(pair? v) (innermost (car v))] [else #f]))))

;; from, to: where it stands, in characters, with each end of a line as one. hash: of what it says, so not of its comments or how its lines are broken.
(struct part-definition (name from to text hash) #:transparent)
(define (definitions-in-module name content)
  (define text (string-replace (bytes->string/utf-8 content #\?) "\r\n" "\n"))
  (for*/list ([form (in-list (forms-from name (open-input-string text)))] [its (in-value (form-name form))] #:when its)
    (define from (sub1 (syntax-position form)))
    (define to (+ from (syntax-span form)))
    (part-definition its from to (substring text from to) (form-hash form))))
(define (form-hash form)
  (define written (parameterize ([print-graph #f]) (format "~s" (syntax->datum form))))
  (apply string-append (for/list ([b (in-bytes (sha256-bytes (string->bytes/utf-8 written)))]) (string-append (if (< b 16) "0" "") (number->string b 16)))))

;; The form at the top of a module's text that a place is in, or that ends there: (list name from to), the name #f for one that is no definition; or #f. What comes
;; after it may be unfinished.
(define (form-around text at)
  (define in (open-input-string text))
  (port-count-lines! in)
  (when (regexp-match-peek #rx"^#lang " in) (void (read-line in 'any)))
  (let next ()
    (define form (with-handlers ([exn:fail:read? (lambda (_) eof)]) (read-form 'program in)))
    (define from (and (syntax? form) (sub1 (syntax-position form))))
    (cond [(or (not from) (< at from)) #f]
          [(<= at (+ from (syntax-span form))) (list (form-name form) from (+ from (syntax-span form)))]
          [else (next)])))

;; The forms with others in the place of some definitions: name -> forms.
(define (replace-definitions forms new)
  (if (hash-empty? new) forms
      (apply append (for/list ([f (in-list forms)]) (hash-ref new (form-name f) (lambda () (list f)))))))
