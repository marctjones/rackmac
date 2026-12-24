#lang racket/base
;; XML parts as trees that keep what a faithful writer needs (docs/RICH-DOCUMENTS-DESIGN.md
;; §2.2-2.3): qualified names with their prefixes, attributes in source order, text exactly,
;; comments and processing instructions, and the XML declaration verbatim. Parsing uses the
;; standard `xml` reader, which does no namespace processing -- exactly what keeps `w:p`,
;; `w14:paraId` and `mc:AlternateContent` as they were written.
;;
;; `canonical=?` is the round-trip test's notion of equality (§2.3): same element tree and
;; qualified names, attributes as a set, identical text, whitespace-only text between elements
;; ignored unless `xml:space="preserve"` is in scope, comments and PIs kept.
(require racket/list racket/port racket/string xml)
(provide (struct-out x) (struct-out xcomment) (struct-out xpi) (struct-out xdoc)
         bytes->xdoc xdoc->bytes x->string
         x-attr x-set-attr x-remove-attr x-kids-named x-kid x-elements x-text
         canonical canonical=? canonical-difference)

(struct x (name attrs kids) #:transparent)       ; attrs: (listof (cons symbol string)) in order
(struct xcomment (text) #:transparent)
(struct xpi (target text) #:transparent)
;; encoding: 'utf-8 'utf-8-bom 'utf-16le 'utf-16be; decl: the declaration's inner text or #f;
;; gap: what separated the declaration from the root; before/after: comments and PIs outside it.
(struct xdoc (encoding decl gap before root after) #:transparent)

;; ---- reading -------------------------------------------------------------------------------

(define replacement-char (integer->char #xFFFD))

(define (decode-bytes bs)
  (define n (bytes-length bs))
  (define (from-utf16 big?)
    (define conv (bytes-open-converter (if big? "UTF-16BE" "UTF-16LE") "UTF-8"))
    (define-values (out used status) (bytes-convert conv bs 2 n))
    (bytes-close-converter conv)
    (bytes->string/utf-8 out replacement-char))
  (cond
    [(and (>= n 3) (= (bytes-ref bs 0) #xEF) (= (bytes-ref bs 1) #xBB) (= (bytes-ref bs 2) #xBF))
     (values 'utf-8-bom (bytes->string/utf-8 (subbytes bs 3) replacement-char))]
    [(and (>= n 2) (= (bytes-ref bs 0) #xFF) (= (bytes-ref bs 1) #xFE)) (values 'utf-16le (from-utf16 #f))]
    [(and (>= n 2) (= (bytes-ref bs 0) #xFE) (= (bytes-ref bs 1) #xFF)) (values 'utf-16be (from-utf16 #t))]
    [else (values 'utf-8 (bytes->string/utf-8 bs replacement-char))]))

(define (entity->string e)
  (define t (entity-text e))
  (cond
    [(exact-integer? t) (string (integer->char t))]
    [else (case t [(amp) "&"] [(lt) "<"] [(gt) ">"] [(quot) "\""] [(apos) "'"]
            [else (format "&~a;" t)])]))

(define (cdata-inner c)
  (define s (cdata-string c))
  (if (and (string-prefix? s "<![CDATA[") (string-suffix? s "]]>"))
      (substring s 9 (- (string-length s) 3))
      s))

;; Adjacent character data (pcdata pieces, entities, CDATA) becomes one string.
(define (convert-content items)
  (define out '())
  (define buf #f)
  (define (flush!) (when buf (set! out (cons (get-output-string buf) out)) (set! buf #f)))
  (define (add-text! s) (unless buf (set! buf (open-output-string))) (write-string s buf))
  (for ([it (in-list items)])
    (cond
      [(pcdata? it) (add-text! (pcdata-string it))]
      [(entity? it) (add-text! (entity->string it))]
      [(cdata? it) (add-text! (cdata-inner it))]
      [else
       (flush!)
       (set! out (cons (convert-item it) out))]))
  (flush!)
  (reverse out))

(define (convert-item it)
  (cond
    [(element? it)
     (x (element-name it)
        (for/list ([a (in-list (element-attributes it))]) (cons (attribute-name a) (attribute-value a)))
        (convert-content (element-content it)))]
    [(comment? it) (xcomment (comment-text it))]
    [(p-i? it) (xpi (p-i-target-name it) (p-i-instruction it))]
    [else (error 'bytes->xdoc "unexpected XML item: ~e" it)]))

(define (convert-misc items)
  (filter values (for/list ([it (in-list items)])
                   (cond [(comment? it) (xcomment (comment-text it))]
                         [(and (p-i? it) (not (eq? (p-i-target-name it) (quote xml)))) (xpi (p-i-target-name it) (p-i-instruction it))]
                         [else #f]))))

(define decl-rx #px"^\\s*<\\?xml\\s+(.*?)\\?>(\\s*)")

;; Limits on what is read into a tree, which takes many times the room of its text (#861). A DOCTYPE is refused as well: no
;; Office file has one, and it is where entities that expand are declared.
(define max-characters (* 64 1024 1024))
(define max-tags 2000000)
(define max-depth 500)
(define (refuse why) (raise-user-error (string-append "This file cannot be opened: " why)))

;; One pass over the characters. A "/>" inside an attribute counts as an end, which only makes the depth too small.
(define (check-size str)
  (define n (string-length str))
  (when (> n max-characters) (refuse "one of its parts is too large."))
  (define (at i) (if (< i n) (string-ref str i) #\nul))
  (for/fold ([tags 0] [depth 0] #:result (void)) ([c (in-string str)] [i (in-naturals)] #:when (memv c '(#\< #\/)))
    (when (> tags max-tags) (refuse "one of its parts has too many elements."))
    (when (> depth max-depth) (refuse "its elements are nested too deeply."))
    (define next (at (add1 i)))
    (cond
      [(eqv? c #\/) (values tags (if (eqv? next #\>) (sub1 depth) depth))]
      [(eqv? next #\/) (values (add1 tags) (sub1 depth))]
      [(eqv? next #\?) (values tags depth)]
      [(eqv? next #\!)
       (when (eqv? (at (+ i 2)) #\D) (refuse "it has a document type declaration, which no Office file has."))
       (values tags depth)]
      [else (values (add1 tags) (add1 depth))])))

(define (bytes->xdoc bs)
  (define-values (enc str) (decode-bytes bs))
  (check-size str)
  (define m (regexp-match decl-rx str))
  (define d (parameterize ([read-comments #t] [collapse-whitespace #f])
              (read-xml (open-input-string str))))
  (define pro (document-prolog d))
  (xdoc enc (and m (cadr m)) (if m (caddr m) "")
        (convert-misc (append (prolog-misc pro) (prolog-misc2 pro)))
        (convert-item (document-element d))
        (convert-misc (document-misc d))))

;; ---- writing -------------------------------------------------------------------------------

(define (write-escaped s out attr?)
  (define n (string-length s))
  (let loop ([i 0] [start 0])
    (cond
      [(= i n) (write-string s out start n)]
      [else
       (define c (string-ref s i))
       (define rep
         (case c
           [(#\&) "&amp;"] [(#\<) "&lt;"] [(#\>) "&gt;"]
           [(#\") (and attr? "&quot;")]
           [(#\tab) (and attr? "&#9;")] [(#\newline) (and attr? "&#10;")] [(#\return) (and attr? "&#13;")]
           [else #f]))
       (cond
         [rep (write-string s out start i) (write-string rep out) (loop (add1 i) (add1 i))]
         [else (loop (add1 i) start)])])))

(define (write-node n out)
  (cond
    [(string? n) (write-escaped n out #f)]
    [(x? n)
     (write-char #\< out)
     (write-string (symbol->string (x-name n)) out)
     (for ([a (in-list (x-attrs n))])
       (write-char #\space out)
       (write-string (symbol->string (car a)) out)
       (write-string "=\"" out)
       (write-escaped (cdr a) out #t)
       (write-char #\" out))
     (cond
       [(null? (x-kids n)) (write-string "/>" out)]
       [else
        (write-char #\> out)
        (for ([k (in-list (x-kids n))]) (write-node k out))
        (write-string "</" out)
        (write-string (symbol->string (x-name n)) out)
        (write-char #\> out)])]
    [(xcomment? n) (write-string "<!--" out) (write-string (xcomment-text n) out) (write-string "-->" out)]
    [(xpi? n) (write-string (format "<?~a ~a?>" (xpi-target n) (xpi-text n)) out)]))

(define (x->string n)
  (define out (open-output-string))
  (write-node n out)
  (get-output-string out))

(define (xdoc->bytes d)
  (define out (open-output-string))
  (when (xdoc-decl d)
    (write-string "<?xml " out) (write-string (xdoc-decl d) out) (write-string "?>" out)
    (write-string (xdoc-gap d) out))
  (for ([m (in-list (xdoc-before d))]) (write-node m out))
  (write-node (xdoc-root d) out)
  (for ([m (in-list (xdoc-after d))]) (write-node m out))
  (define s (get-output-string out))
  (case (xdoc-encoding d)
    [(utf-8-bom) (bytes-append #"\357\273\277" (string->bytes/utf-8 s))]
    [(utf-16le utf-16be)
     (define big? (eq? (xdoc-encoding d) 'utf-16be))
     (define conv (bytes-open-converter "UTF-8" (if big? "UTF-16BE" "UTF-16LE")))
     (define-values (body used status) (bytes-convert conv (string->bytes/utf-8 s)))
     (bytes-close-converter conv)
     (bytes-append (if big? #"\376\377" #"\377\376") body)]
    [else (string->bytes/utf-8 s)]))

;; ---- small accessors -----------------------------------------------------------------------

(define (x-attr e name [default #f])
  (cond [(assq name (x-attrs e)) => cdr] [else default]))
(define (x-set-attr e name v)
  (if (assq name (x-attrs e))
      (struct-copy x e [attrs (for/list ([a (in-list (x-attrs e))]) (if (eq? (car a) name) (cons name v) a))])
      (struct-copy x e [attrs (append (x-attrs e) (list (cons name v)))])))
(define (x-remove-attr e name)
  (struct-copy x e [attrs (filter (lambda (a) (not (eq? (car a) name))) (x-attrs e))]))
(define (x-elements e) (filter x? (x-kids e)))
(define (x-kids-named e name) (filter (lambda (k) (and (x? k) (eq? (x-name k) name))) (x-kids e)))
(define (x-kid e name) (let ([ks (x-kids-named e name)]) (and (pair? ks) (car ks))))
;; All character data under e, in order (for tests and diagnostics, not for Word semantics).
(define (x-text e)
  (cond [(string? e) e]
        [(x? e) (string-append* (map x-text (x-kids e)))]
        [else ""]))

;; ---- canonical form ------------------------------------------------------------------------

(define (preserve-value e inherited)
  (define v (x-attr e 'xml:space))
  (cond [(equal? v "preserve") #t] [(equal? v "default") #f] [else inherited]))

(define (normalize-newlines s) (string-replace s "\r\n" "\n"))

;; A plain s-expression: (name sorted-attrs kid ...), strings merged, separators dropped.
(define (canonical n [preserve? #f])
  (cond
    [(x? n)
     (define p? (preserve-value n preserve?))
     (define has-elements? (ormap x? (x-kids n)))
     (define kids
       (let loop ([ks (x-kids n)] [acc '()])
         (cond
           [(null? ks) (reverse acc)]
           [(string? (car ks))
            (define s (normalize-newlines (car ks)))
            (cond
              [(and has-elements? (not p?) (string=? (string-trim s) "")) (loop (cdr ks) acc)]
              [(and (pair? acc) (string? (car acc))) (loop (cdr ks) (cons (string-append (car acc) s) (cdr acc)))]
              [else (loop (cdr ks) (cons s acc))])]
           [else (loop (cdr ks) (cons (canonical (car ks) p?) acc))])))
     (list* (x-name n)
            (sort (x-attrs n) (lambda (a b) (string<? (symbol->string (car a)) (symbol->string (car b)))))
            kids)]
    [(xcomment? n) (list '!comment (xcomment-text n))]
    [(xpi? n) (list '!pi (xpi-target n) (string-trim (xpi-text n)))]
    [else n]))

(define (canonical-doc d)
  (list (and (xdoc-decl d) (string-normalize-spaces (xdoc-decl d)))
        (map canonical (xdoc-before d)) (canonical (xdoc-root d)) (map canonical (xdoc-after d))))

(define (canonical=? a b)
  (if (and (xdoc? a) (xdoc? b))
      (equal? (canonical-doc a) (canonical-doc b))
      (equal? (canonical a) (canonical b))))

;; #f when canonically equal; otherwise a short description of the first difference and where.
(define (canonical-difference a b)
  (define (walk ca cb path)
    (cond
      [(equal? ca cb) #f]
      [(and (pair? ca) (pair? cb) (symbol? (car ca)) (eq? (car ca) (car cb)) (pair? (cdr ca)) (pair? (cdr cb)))
       (define here (cons (car ca) path))
       (cond
         [(not (equal? (cadr ca) (cadr cb)))
          (format "attributes differ at ~a: ~s vs ~s" (path-string here) (cadr ca) (cadr cb))]
         [else
          (define ka (cddr ca))
          (define kb (cddr cb))
          (or (for/or ([x (in-list ka)] [y (in-list kb)] [i (in-naturals)])
                (walk x y (cons i here)))
              (and (not (= (length ka) (length kb)))
                   (format "~a children vs ~a at ~a" (length ka) (length kb) (path-string here))))])]
      [else (format "~s vs ~s at ~a" (shorten ca) (shorten cb) (path-string path))]))
  (if (and (xdoc? a) (xdoc? b))
      (let ([da (canonical-doc a)] [db (canonical-doc b)])
        (cond [(not (equal? (car da) (car db))) (format "declarations differ: ~s vs ~s" (car da) (car db))]
              [(not (equal? (cadr da) (cadr db))) (format "content before the root differs: ~s vs ~s" (cadr da) (cadr db))]
              [(not (equal? (cadddr da) (cadddr db))) (format "content after the root differs: ~s vs ~s" (cadddr da) (cadddr db))]
              [else (walk (caddr da) (caddr db) '())]))
      (walk (canonical a) (canonical b) '())))

(define (shorten v)
  (define s (format "~s" v))
  (if (> (string-length s) 120) (string-append (substring s 0 117) "...") s))
(define (path-string p) (string-join (map (lambda (s) (format "~a" s)) (reverse p)) "/"))
