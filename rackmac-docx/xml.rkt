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
         bytes->xdoc xdoc->bytes x->string with-usual-prefixes bytes-with-usual-prefixes with-root-declarations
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
  (define d (with-handlers ([exn:xml? (lambda (_) (refuse "one of its parts is damaged."))])
              (parameterize ([read-comments #t] [collapse-whitespace #f])
                (read-xml (open-input-string str)))))
  (define pro (document-prolog d))
  (xdoc enc (and m (cadr m)) (if m (caddr m) "")
        (convert-misc (append (prolog-misc pro) (prolog-misc2 pro)))
        (convert-item (document-element d))
        (convert-misc (document-misc d))))

;; ---- prefixes ------------------------------------------------------------------------------
;; The parser does nothing with namespaces, and the code here names elements and attributes by the prefix that Office itself uses, or that OpenDocument gives. So a part that is read has its
;; prefixes changed to those where it has others, and one that is written declares every prefix that is in it: without that nothing but this library opens the file.

(define usual-prefixes
  (hash "w" "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
        "r" "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
        "a" "http://schemas.openxmlformats.org/drawingml/2006/main"
        "pic" "http://schemas.openxmlformats.org/drawingml/2006/picture"
        "wp" "http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing"
        "p" "http://schemas.openxmlformats.org/presentationml/2006/main"
        "m" "http://schemas.openxmlformats.org/officeDocument/2006/math"
        "v" "urn:schemas-microsoft-com:vml"
        "o" "urn:schemas-microsoft-com:office:office"
        "w10" "urn:schemas-microsoft-com:office:word"
        "mc" "http://schemas.openxmlformats.org/markup-compatibility/2006"
        "w14" "http://schemas.microsoft.com/office/word/2010/wordml"
        "w15" "http://schemas.microsoft.com/office/word/2012/wordml"
        "w16cid" "http://schemas.microsoft.com/office/word/2016/wordml/cid"
        "w16se" "http://schemas.microsoft.com/office/word/2015/wordml/symex"
        "wp14" "http://schemas.microsoft.com/office/word/2010/wordprocessingDrawing"
        "wps" "http://schemas.microsoft.com/office/word/2010/wordprocessingShape"
        "wpg" "http://schemas.microsoft.com/office/word/2010/wordprocessingGroup"
        "wpc" "http://schemas.microsoft.com/office/word/2010/wordprocessingCanvas"))
(define open-document-prefixes
  (for*/hash ([all (in-list '(("urn:oasis:names:tc:opendocument:xmlns:~a:1.0" "office" "style" "text" "table" "presentation" "meta" "config" "chart" "form" "script" "manifest")
                              ("urn:oasis:names:tc:opendocument:xmlns:~a-compatible:1.0" "svg" "smil")))]
              [prefix (in-list (rest all))])
    (values prefix (format (first all) prefix))))
(define known-prefixes
  (for/fold ([all usual-prefixes])
            ([(prefix namespace) (in-hash (hash-set* open-document-prefixes
                                                     "draw" "urn:oasis:names:tc:opendocument:xmlns:drawing:1.0"
                                                     "fo" "urn:oasis:names:tc:opendocument:xmlns:xsl-fo-compatible:1.0"
                                                     "number" "urn:oasis:names:tc:opendocument:xmlns:datastyle:1.0"
                                                     "anim" "urn:oasis:names:tc:opendocument:xmlns:animation:1.0"
                                                     "dr3d" "urn:oasis:names:tc:opendocument:xmlns:dr3d:1.0"
                                                     "drawooo" "http://openoffice.org/2010/draw"
                                                     "xlink" "http://www.w3.org/1999/xlink"
                                                     "dc" "http://purl.org/dc/elements/1.1/"
                                                     "loext" "urn:org:documentfoundation:names:experimental:office:xmlns:loext:1.0"))])
    (hash-set all prefix namespace)))
;; The Strict edition of Office's standard has namespaces of its own for the same names.
(define strict-ones
  (hash "http://purl.oclc.org/ooxml/officeDocument/relationships" "r" "http://purl.oclc.org/ooxml/drawingml/main" "a" "http://purl.oclc.org/ooxml/drawingml/picture" "pic"
        "http://purl.oclc.org/ooxml/drawingml/wordprocessingDrawing" "wp" "http://purl.oclc.org/ooxml/presentationml/main" "p"
        "http://purl.oclc.org/ooxml/officeDocument/math" "m" "http://purl.oclc.org/ooxml/wordprocessingml/main" "w"))
(define usual-of (for/fold ([all strict-ones]) ([(prefix namespace) (in-hash known-prefixes)]) (hash-set all namespace prefix)))
;; What Word of 2007 does not know, and may leave out.
(define newer '("w14" "w15" "w16cid" "w16se" "wp14"))

;; "" is the default namespace.
(define (declared-prefix name)
  (define s (symbol->string name))
  (cond [(string=? s "xmlns") ""] [(string-prefix? s "xmlns:") (substring s 6)] [else #f]))
(define (declaration prefix) (string->symbol (if (string=? prefix "") "xmlns" (string-append "xmlns:" prefix))))
;; Kept, since a document has a few hundred names and tens of thousands of elements, and is written every few seconds while it is typed in.
(define names (make-weak-hasheq))
(define (split-name name)              ; -> prefix, local name
  (define (split)
    (define m (regexp-match #rx"^([^:]*):(.*)$" (symbol->string name)))
    (if m (cons (second m) (third m)) (cons "" (symbol->string name))))
  (define its (or (hash-ref names name #f) (let ([made (split)]) (hash-set! names name made) made)))
  (values (car its) (cdr its)))
(define (join-name prefix local) (string->symbol (if (string=? prefix "") local (string-append prefix ":" local))))
(define (declarations e) (for*/list ([a (in-list (x-attrs e))] [prefix (in-value (declared-prefix (car a)))] #:when prefix) (cons prefix (cdr a))))
;; The attributes whose value is a list of prefixes.
(define (lists-prefixes? e name) (or (memq name '(mc:Ignorable mc:MustUnderstand)) (and (eq? name 'Requires) (eq? (x-name e) 'mc:Choice))))

;; The tree with the usual prefix for each namespace that has one; another namespace that has such a prefix gets one of its own.
(define (with-usual-prefixes root)
  (define (new-prefix prefix namespace)
    (cond [(hash-ref usual-of namespace #f)] [(hash-ref known-prefixes prefix #f) (string-append "other-" prefix)] [else prefix]))
  (define usual?
    (let all-usual? ([e root])
      (or (not (x? e)) (and (for/and ([d (in-list (declarations e))]) (string=? (car d) (new-prefix (car d) (cdr d)))) (andmap all-usual? (x-kids e))))))
  (if usual?
      root
      (let loop ([e root] [now (hash)])
        (cond
          [(x? e)
           (define here (for/fold ([now now]) ([d (in-list (declarations e))]) (hash-set now (car d) (new-prefix (car d) (cdr d)))))
           (define (renamed name attribute?)
             (define-values (prefix local) (split-name name))
             (if (and attribute? (string=? prefix "")) name (join-name (hash-ref here prefix prefix) local)))
           (define name (renamed (x-name e) #f))
           (define attrs
             (for/list ([a (in-list (x-attrs e))])
               (define prefix (declared-prefix (car a)))
               (define its (if prefix (declaration (hash-ref here prefix)) (renamed (car a) #t)))
               (cons its (if (lists-prefixes? (x name '() '()) its) (string-join (for/list ([p (in-list (string-split (cdr a)))]) (hash-ref here p p))) (cdr a)))))
           (x name (remove-duplicates attrs #:key car) (for/list ([k (in-list (x-kids e))]) (loop k here)))]
          [else e]))))

;; For a reader of bytes, which makes no tree: a part whose outermost element declares other prefixes is written again with the usual ones.
(define (bytes-with-usual-prefixes bs)
  (define start (regexp-match #px#"<[A-Za-z_][^<>]*>" bs))
  (define (other? d)
    (define usual (hash-ref usual-of (bytes->string/utf-8 (third d) #\?) #f))
    (and usual (not (equal? (second d) (string->bytes/utf-8 usual)))))
  (cond [(and start (ormap other? (regexp-match* #px#"\\sxmlns(?::([^=\\s]+))?\\s*=\\s*[\"']([^\"']*)[\"']" (first start) #:match-select values)))
         (define d (bytes->xdoc bs))
         (xdoc->bytes (struct-copy xdoc d [root (with-usual-prefixes (xdoc-root d))]))]
        [else bs]))

;; The prefixes that are used where nothing declares them.
(define (undeclared root)
  (define missing (make-hash))
  (let loop ([e root] [known '("xml" "")])
    (when (x? e)
      (define here (append (map car (declarations e)) known))
      (define (use! prefix) (unless (member prefix here) (hash-set! missing prefix #t)))
      (define (use-name! name) (let-values ([(prefix _local) (split-name name)]) (use! prefix)))
      (use-name! (x-name e))
      (for ([a (in-list (x-attrs e))] #:unless (declared-prefix (car a)))
        (use-name! (car a))
        (when (lists-prefixes? e (car a)) (for-each use! (string-split (cdr a)))))
      (for ([k (in-list (x-kids e))]) (loop k here))))
  (sort (hash-keys missing) string<?))
;; A prefix that is not known here and that the file did not declare stays as it came.
(define (with-declarations root)
  (define missing (filter (lambda (p) (hash-has-key? known-prefixes p)) (undeclared root)))
  (define ignorable (filter (lambda (p) (member p newer)) missing))
  (define already (x-attr root 'mc:Ignorable))
  (define declared (map car (declarations root)))
  (cond
    [(null? missing) root]
    [else
     (define all (if (or (null? ignorable) (member "mc" missing) (member "mc" declared)) missing (append missing '("mc"))))
     (define its (struct-copy x root [attrs (append (x-attrs root) (for/list ([p (in-list all)]) (cons (declaration p) (hash-ref known-prefixes p))))]))
     (define all-ignorable (remove-duplicates (append (string-split (or already "")) ignorable)))
     (if (null? ignorable) its (x-set-attr its 'mc:Ignorable (string-join all-ignorable)))]))
;; With what the root of another tree declares and this one does not, for what is taken over from there.
(define (with-root-declarations root other)
  (define have (map car (declarations root)))
  (define more (filter (lambda (d) (not (or (string=? (car d) "") (member (car d) have)))) (declarations other)))
  (if (null? more) root (struct-copy x root [attrs (append (x-attrs root) (for/list ([d (in-list more)]) (cons (declaration (car d)) (cdr d))))])))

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
  (define out (open-output-bytes))
  (when (xdoc-decl d)
    (write-string "<?xml " out) (write-string (xdoc-decl d) out) (write-string "?>" out)
    (write-string (xdoc-gap d) out))
  (for ([m (in-list (xdoc-before d))]) (write-node m out))
  (write-node (with-declarations (xdoc-root d)) out)
  (for ([m (in-list (xdoc-after d))]) (write-node m out))
  (define made (get-output-bytes out))       ; in UTF-8
  (case (xdoc-encoding d)
    [(utf-8-bom) (bytes-append #"\357\273\277" made)]
    [(utf-16le utf-16be)
     (define big? (eq? (xdoc-encoding d) 'utf-16be))
     (define conv (bytes-open-converter "UTF-8" (if big? "UTF-16BE" "UTF-16LE")))
     (define-values (body used status) (bytes-convert conv made))
     (bytes-close-converter conv)
     (bytes-append (if big? #"\376\377" #"\377\376") body)]
    [else made]))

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
