#lang racket/base
;; The definitions in a module of a part's, as text (rackmac #1060): where each stands, and the module with some of them replaced. Nothing is run or expanded.
(require racket/list)
(provide (struct-out module-definition) module-definitions module-definition-hash with-definitions)

;; name: a symbol. from, to: where its text begins and ends in the module, counted in bytes. text: that text, in bytes.
(struct module-definition (name from to text) #:transparent)

;; What a module defines, in its order. A form counts when its head begins with `define`; it has the first name that it gives.
(define (module-definitions content)
  (for*/list ([form (in-list (forms-in content))] [name (in-value (defined-name (syntax->datum form)))] #:when name)
    (define from (sub1 (syntax-position form)))
    (define to (+ from (syntax-span form)))
    (module-definition name from to (subbytes content from to))))

(define (defined-name form)
  (define (first-name v) (cond [(symbol? v) v] [(pair? v) (first-name (car v))] [else #f]))
  (and (pair? form) (pair? (cdr form)) (symbol? (car form)) (regexp-match? #rx"^define" (symbol->string (car form))) (first-name (cadr form))))

;; The forms after the first line, which names the language. Lines are not counted, so positions are in bytes. Every reader extension is off.
(define (forms-in content)
  (define in (open-input-bytes content))
  (void (read-line in 'any))
  (parameterize ([read-accept-reader #f] [read-accept-lang #f] [read-accept-compiled #f] [read-accept-graph #f]
                 [read-accept-infix-dot #f] [read-case-sensitive #t] [current-readtable #f])
    (for/list ([form (in-port (lambda (in) (read-syntax 'part in)) in)]) form)))

;; Of its text as it stands, so also a changed comment inside it counts.
(define (module-definition-hash d)
  (apply string-append (for/list ([b (in-bytes (sha256-bytes (module-definition-text d)))]) (string-append (if (< b 16) "0" "") (number->string b 16)))))

;; content with each definition of these names as `own`, another module, has it. What else `own` has after its first line comes at the end, for what the new ones need.
;; missing: called with a name that one of the two does not define.
(define (with-definitions content own names missing)
  (define (of name all) (or (findf (lambda (d) (eq? name (module-definition-name d))) all) (missing name)))
  (define-values (theirs mine) (values (module-definitions content) (module-definitions own)))
  (define-values (old new) (values (for/list ([n (in-list names)]) (of n theirs)) (for/list ([n (in-list names)]) (of n mine))))
  (define start (let ([m (regexp-match-positions #rx#"\r\n|\r|\n" own)]) (if m (cdar m) (bytes-length own))))
  (bytes-append (spliced content 0 old (map module-definition-text new)) #"\n"
                (spliced own start new (map (lambda (_) #"") new))))
;; content from there on, with other texts for these definitions.
(define (spliced content start ds texts)
  (define-values (pieces end)
    (for/fold ([pieces '()] [at start]) ([d+text (in-list (sort (map cons ds texts) < #:key (lambda (p) (module-definition-from (car p)))))])
      (define d (car d+text))
      (values (list* (cdr d+text) (subbytes content at (module-definition-from d)) pieces) (module-definition-to d))))
  (apply bytes-append (reverse (cons (subbytes content end) pieces))))
