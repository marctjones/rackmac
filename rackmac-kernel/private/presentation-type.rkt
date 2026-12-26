#lang racket/base
;; Presentation types (docs/PRESENTATIONS.md §4): named flat contracts that type a command's arguments, and the nine
;; the kernel needs itself. They are registry entries, so an extension adds one and unloading takes it away.
(require (for-syntax racket/base racket/syntax syntax/parse) racket/contract/base racket/match racket/treelist
         "context.rkt" "errors.rkt" "presentable.rkt" "presented.rkt" "register.rkt" "registry.rkt" "text.rkt" "value.rkt")
(provide (struct-out presentation-type) make-presentation-type define-presentation-type
         presentation-type-accepts? presentation-type-ancestors
         document-reference document-dereference
         value-type text-type text-range-type document-type number-type string-type boolean-type symbol-type one-of-type)

;; read: string -> value or #f. candidates: context -> a sequence of values, presented or plain. default: a command's name.
;; reference: (value workspace) -> plain data, and dereference: (data workspace) -> value or #f, for a recording
;; (KERNEL.md §7.9), when the values are not plain data themselves.
;; A type is tested many times for one menu, so its contract is flat.
(struct presentation-type (name contract parent noun read candidates default reference dereference examples doc)
  #:transparent
  #:guard (struct-guard/c symbol? flat-contract? (or/c #f symbol?) string? (or/c #f procedure?) (or/c #f procedure?) (or/c #f symbol?)
                          (or/c #f procedure?) (or/c #f procedure?) list? (or/c #f string?)))

(define (make-presentation-type name contract #:noun noun #:parent [parent 'value] #:read [read #f] #:candidates [candidates #f]
                                #:default [default #f] #:reference [reference #f] #:dereference [dereference #f]
                                #:examples [examples '()] #:doc [doc #f])
  (presentation-type name contract parent noun read candidates default reference dereference examples doc))

(define (presentation-type-accepts? t v) (and ((flat-contract-predicate (presentation-type-contract t)) v) #t))

;; The type's parents, nearest first, as names.
(define (presentation-type-ancestors t r)
  (let loop ([name (presentation-type-parent t)] [seen (list (presentation-type-name t))])
    (define e (and name (not (memq name seen)) (newest-entry r 'presentation-type name)))
    (if e (cons name (loop (presentation-type-parent (entry-value e)) (cons name seen))) '())))

;; A type's own examples must be accepted by it and by its parent: "a markdown-file is a file" is checked, not promised.
(define (check-type r e)
  (define t (entry-value e))
  (define parent (presentation-type-parent t))
  (define parent-entry (and parent (newest-entry r 'presentation-type parent)))
  (when (and parent (not parent-entry)) (raise-unknown "~a: there is no presentation type named ~a to be its parent" (entry-key e) parent))
  (for ([x (in-list (presentation-type-examples t))])
    (unless (presentation-type-accepts? t x) (raise-arguments-error 'register! "the type does not accept its own example" "type" (entry-key e) "example" x))
    (unless (or (not parent-entry) (presentation-type-accepts? (entry-value parent-entry) x))
      (raise-arguments-error 'register! "the type's parent does not accept its example" "type" (entry-key e) "parent" parent "example" x)))
  t)

(define-registry-kind presentation-type
  #:key symbol? #:value presentation-type? #:role 'data #:prepare check-type
  #:doc "What a command's argument must be: a named contract over values.")

;; Binds <name>-type, like the built-in ones: the name itself is often the struct's.
(define-syntax (define-presentation-type stx)
  (syntax-parse stx
    [(_ name:id #:contract contract:expr (~seq kw:keyword value:expr) ...)
     #:with type-id (format-id #'name "~a-type" #'name #:source #'name)
     (quasisyntax/loc stx
       (define type-id
         (let ([t (keyword-apply/sort make-presentation-type 'name contract (list (cons 'kw value) ...))])
           ;; The binding is the registered value, whose procedures are the owner's whoever calls them.
           (registered-value (register!* 'presentation-type 'name t #:doc (presentation-type-doc t) #:site #,(site-of stx))))))]))
(define (keyword-apply/sort f name contract options)
  (define sorted (sort options keyword<? #:key car))
  (keyword-apply f (map car sorted) (map cdr sorted) name contract '()))

;; ---- the built-in types (§4.2) --------------------------------------------------------------------

(define-syntax-rule (define-builtin id name contract option ...)
  (define id (let ([t (make-presentation-type 'name contract option ...)])
               (registered-value (register! 'presentation-type 'name t #:doc (presentation-type-doc t))))))

(define (open-documents ctx)
  (define w (context-workspace ctx))
  (for/list ([ref (in-treelist (workspace-order w))]) (present-root w ref)))

;; A document's number does not outlive the session, so a recording names a document by its file, or by its place among those open.
(define (document-reference record w)
  (define ref (document-record-ref record))
  (define source (document-record-source record))
  (define place (treelist-index-of (workspace-order w) ref))
  (cond [source (list 'file (path->string source))]
        [place (list 'open place)]
        [else (raise-arguments-error 'document-reference "the document has no tab" "document" ref)]))
(define (document-dereference datum w)
  (define (record-where ok?) (for/first ([r (in-hash-values (workspace-documents w))] #:when (ok? r)) r))
  (match datum
    [(list 'file path) (record-where (lambda (r) (equal? (document-record-source r) (string->path path))))]
    [(list 'open n) (and (< n (treelist-length (workspace-order w))) (workspace-document w (treelist-ref (workspace-order w) n)))]
    [_ #f]))

(define-builtin value-type value presentable? #:noun "value" #:parent #f #:doc "Anything that can be shown." #:examples '("a" 1))
(define-builtin text-type text (or/c string? text?) #:noun "text" #:read values #:doc "A string or a rope." #:examples '("" "words"))
(define-builtin string-type string string? #:noun "text" #:parent 'text #:read values #:doc "A string." #:examples '("" "words"))
(define-builtin number-type number number? #:noun "number" #:read string->number #:doc "A number." #:examples '(0 1.5))
(define-builtin boolean-type boolean boolean? #:noun "yes or no" #:doc "Yes or no." #:examples '(#t #f)
  #:read (lambda (s) (cond [(member (string-downcase s) '("yes" "y" "on" "true")) #t] [else #f])))
(define-builtin symbol-type symbol symbol? #:noun "name" #:read string->symbol #:doc "A name." #:examples '(a))
;; Texts of which one is chosen. It is no entry: it goes with the argument that has it, and to others its values are strings. texts: a list, or a procedure
;; that gives those there are when a person is asked, from the context. Then any string will do for who gives one, as a recording does.
(define (one-of-type noun texts) (if (procedure? texts) (one-of-those-then noun texts) (one-of-these noun texts)))
(define (one-of-those-then noun texts)
  (make-presentation-type 'string string? #:noun noun #:parent 'text #:candidates (lambda (ctx) (map string->immutable-string (texts ctx)))))
(define (one-of-these noun texts)
  (define its (map string->immutable-string texts))
  (make-presentation-type 'string (lambda (v) (and (member v its) #t)) #:noun noun #:parent 'text #:candidates (lambda (_ctx) its)
                          #:read (lambda (s) (and (member s its) s)) #:examples its))
(define-builtin document-type document document-record? #:noun "document" #:doc "An open document: its record."
  #:examples (list (new-document-record 1 'text "words" #f))
  #:candidates open-documents
  #:reference document-reference
  #:dereference document-dereference)
(define-builtin text-range-type text-range text-range? #:noun "part of a text" #:doc "A range of a document's text."
  #:examples (list (text-range 1 0 0))
  #:reference (lambda (r w) (list (document-reference (workspace-document w (text-range-ref r)) w) (text-range-from r) (text-range-to r)))
  #:dereference (lambda (d w) (let ([record (document-dereference (car d) w)])
                                (and record (text-range (document-record-ref record) (cadr d) (caddr d))))))
