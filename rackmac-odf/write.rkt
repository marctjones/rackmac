#lang racket/base
;; A changed OpenDocument file: every part that did not change stays the bytes that it was, and the list of the parts is kept in step.
(require racket/contract/base racket/list racket/string "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "package.rkt")
(provide
 (contract-out
  ;; content, styles: the outermost elements, or #f where the part stays. pictures: name -> bytes, for those that are new. without: which parts go. cannot: given why, raises the
  ;; sentence for the person.
  [packed (->* (office-file? kind/c #:cannot (-> string? none/c)) (#:content (or/c #f x?) #:styles (or/c #f x?) #:pictures (hash/c string? bytes?) #:without (-> string? any/c)) bytes?)]))

;; The names that the standard gives its prefixes, for what is new in a file whose program did not use them.
(define spaces
  (let ([oasis (lambda (name) (string-append "urn:oasis:names:tc:opendocument:xmlns:" name ":1.0"))])
    (hash "office" (oasis "office") "text" (oasis "text") "table" (oasis "table") "style" (oasis "style") "draw" (oasis "drawing") "fo" (oasis "xsl-fo-compatible") "svg" (oasis "svg-compatible")
          "xlink" "http://www.w3.org/1999/xlink" "dc" "http://purl.org/dc/elements/1.1/" "presentation" (oasis "presentation") "loext" "urn:org:documentfoundation:names:experimental:office:xmlns:loext:1.0")))
(define (with-spaces-declared root)
  (define missing (make-hash))
  (define declared (for/hash ([a (in-list (x-attrs root))]) (values (symbol->string (car a)) #t)))
  (define (note! name) (let ([m (regexp-match #rx"^([^:]+):" (symbol->string name))]) (when (and m (hash-ref spaces (second m) #f) (not (hash-ref declared (string-append "xmlns:" (second m)) #f))) (hash-set! missing (second m) #t))))
  (let look ([e root]) (note! (x-name e)) (for ([a (in-list (x-attrs e))]) (note! (car a))) (for ([k (in-list (x-kids e))] #:when (x? k)) (look k)))
  (struct-copy x root [attrs (append (for/list ([p (in-list (sort (hash-keys missing) string<?))]) (cons (string->symbol (string-append "xmlns:" p)) (hash-ref spaces p))) (x-attrs root))]))

(define most (* 1024 1024 1024))
(define (packed f kind #:content [content #f] #:styles [styles #f] #:pictures [pictures (hash)] #:without [without (lambda (_name) #f)] #:cannot cannot)
  (define (xml root) (xdoc->bytes (xdoc 'utf-8 "version=\"1.0\" encoding=\"UTF-8\"" "\n" '() (with-spaces-declared root) '())))
  (define names (office-part-names f))
  (define new (append (if content (list (cons "content.xml" (xml content))) '()) (if styles (list (cons "styles.xml" (xml styles))) '())
                      (for/list ([name (in-list (sort (hash-keys pictures) string<?))]) (cons name (hash-ref pictures name)))))
  (define (gone? name) (or (string-prefix? name "Thumbnails/") (without name)))      ; a picture of the first page as it was
  (define type (office-part f "mimetype" 200))
  (define kept (filter (lambda (n) (not (or (member n '("mimetype" "META-INF/manifest.xml")) (gone? n) (string-suffix? n "/")))) names))
  (define others                       ; the parts but for the list of them, which LibreOffice does not open a file without
    (for/list ([name (in-list (append kept (filter (lambda (n) (not (member n kept))) (map car new))))])
      (cons name (cond [(assoc name new) => cdr]
                       [else (or (office-part f name most) (cannot (string-append "its part " name " cannot be read")))]))))
  (define manifest (whole-manifest (office-tree f "META-INF/manifest.xml" (* 16 1024 1024)) (if type (bytes->string/latin-1 type) (type-of-kind kind)) (map car others) gone?))
  (define parts (append others (list (cons "META-INF/manifest.xml" (xdoc->bytes (xdoc 'utf-8 "version=\"1.0\" encoding=\"UTF-8\"" "\n" '() manifest '()))))))
  (odf-bytes kind parts #:type type))

;; The list of a package's parts with all of these in it, made when the file has none. gone?: names that are not to be in it.
(define (whole-manifest old type names gone?)
  (define (path e) (x-attr e 'manifest:full-path ""))
  (define (entry name media) (x 'manifest:file-entry (list (cons 'manifest:full-path name) (cons 'manifest:media-type media)) '()))
  (define root (or old (x 'manifest:manifest '((xmlns:manifest . "urn:oasis:names:tc:opendocument:xmlns:manifest:1.0") (manifest:version . "1.3")) '())))
  (define left (filter (lambda (k) (not (and (x? k) (gone? (path k))))) (x-kids root)))
  (define listed (for/hash ([k (in-list left)] #:when (x? k)) (values (path k) #t)))
  (struct-copy x root
               [kids (append (if (hash-ref listed "/" #f) '() (list (entry "/" type)))
                             left
                             ;; signatures and the list itself are not parts of the document
                             (for/list ([n (in-list names)] #:unless (or (hash-ref listed n #f) (string-prefix? n "META-INF/"))) (entry n (media-type n))))]))
(define (media-type name)
  (case (let ([m (regexp-match #rx"[.]([^./]*)$" name)]) (and m (string-downcase (cadr m))))
    [("xml") "text/xml"] [("rdf") "application/rdf+xml"] [("png") "image/png"] [("jpg" "jpeg") "image/jpeg"] [("gif") "image/gif"] [("bmp") "image/bmp"] [("svg") "image/svg+xml"] [else ""]))
