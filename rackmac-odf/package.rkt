#lang racket/base
;; The zip package of an OpenDocument file (OASIS OpenDocument 1.3, part 2): what kind of file it is, whether it can be opened, and its parts as trees.
;; Names are taken with the prefixes that the standard gives them, which a part gets as it is read when its program wrote others.
(require racket/contract/base racket/list racket/string file/zip "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt")
(provide
 (contract-out
  [kind/c flat-contract?]
  [type-of-kind (-> kind/c string?)]                     ; as the file says it
  ;; Its package, when it is of this kind and has no password; or exn:fail:user, in words for the person.
  [open-odf (-> bytes? kind/c office-file?)]
  [content-most exact-positive-integer?]               ; bytes of a content.xml that is not read as one tree
  ;; What is in the first element of this name in the bytes of a part, read as a tree without the rest of the part; #f when there is none.
  [tree-within (-> bytes? bytes? (or/c #f x?))]
  [element (-> (or/c #f x?) symbol? ... (or/c #f x?))]  ; the first of the first name in it, in that the first of the next name, and so on
  [place-of (-> string? string?)]                       ; where a link goes, from its xlink:href
  ;; The pictures of one frame, draw:image, in the order to try: SVG drawings last, since a program keeps a complete picture of one beside it.
  [pixels-first (-> (listof x?) (listof x?))]
  ;; The bytes of a package with these parts, name -> its text: the least that is a file of the kind. type: what the file says that it is, such as a template.
  [odf-bytes (->* (kind/c (listof (cons/c string? (or/c string? bytes?)))) (#:type (or/c #f bytes?)) bytes?)]
  [empty-odf-bytes (-> kind/c bytes?)]))

(define kind/c (or/c 'text 'sheets 'slides))
(define (type-of kind) (case kind [(text) "text"] [(sheets) "spreadsheet"] [else "presentation"]))
(define (type-of-kind kind) (string-append prefix (type-of kind)))
(define prefix "application/vnd.oasis.opendocument.")
(define content-most (* 512 1024 1024))

(define not-one "it is damaged, or it is not an OpenDocument file.")
(define password "This file needs a password. Rackmac does not open such a file: open it in LibreOffice and save it without one.")

(define (open-odf bytes kind)
  (define f (open-office-file bytes #:not-one not-one #:locked "This is a file of an older Office program, and not an OpenDocument file."))
  (define said (let ([b (office-part f "mimetype" 200)]) (and b (string-trim (bytes->string/utf-8 b #\?)))))
  (define type (and said (string-prefix? said prefix) (car (string-split (substring said (string-length prefix)) "-"))))
  (cond
    [(and said (not type)) (refuse-file not-one)]
    [(and type (not (string=? type (type-of kind)))) (refuse-file (format "it is an OpenDocument ~a file, and its name says that it is a ~a." type (type-of kind)))])
  (define manifest (office-part f "META-INF/manifest.xml" (* 16 1024 1024)))
  (when (and manifest (regexp-match? #rx#"<([a-z]+:)?encryption-data[ >/]" manifest)) (raise-user-error password))
  (unless (member "content.xml" (office-part-names f))
    (refuse-file (if (and type (member "styles.xml" (office-part-names f))) "it is a template that has only styles, and nothing to show." not-one)))
  f)

(define (pixels-first images)
  (define-values (drawings others) (partition (lambda (i) (regexp-match? #rx"(?i:[.]svg)$" (x-attr i 'xlink:href ""))) images))
  (append others drawings))

(define (tree-within bs name)
  (define open (regexp-match-positions (byte-regexp (bytes-append #"<" (regexp-quote name) #"(?=[ \t\r\n/>])")) bs))
  (and open
       (let* ([from (caar open)]
              [end (regexp-match-positions #rx#">" bs from)]
              [close (and end (if (eqv? (bytes-ref bs (sub1 (caar end))) (char->integer #\/))
                                  end
                                  (regexp-match-positions (byte-regexp (bytes-append #"</" (regexp-quote name) #"[ \t\r\n]*>")) bs from)))])
         (unless close (refuse-file not-one))
         (xdoc-root (bytes->xdoc (subbytes bs from (cdar close)))))))

(define (element e . names)
  (for/fold ([e e]) ([name (in-list names)]) (and e (for/first ([k (in-list (x-kids e))] #:when (and (x? k) (eq? (x-name k) name))) k))))

;; Where a link goes: LibreOffice writes "#Name|outline" for a heading and says in the same way what else is meant.
(define (place-of href)
  (string->immutable-string (if (string-prefix? href "#") (regexp-replace #rx"[|](outline|table|graphic|frame|region|ole|text|sequence)$" href "") href)))

;; ---- making one -------------------------------------------------------------------------------------

(define (odf-bytes kind parts #:type [type #f])
  (define out (open-output-bytes))
  (zip->output
   (for/list ([p (in-list (cons (cons "mimetype" (or type (type-of-kind kind))) parts))] [i (in-naturals)])
     (define b (if (string? (cdr p)) (string->bytes/utf-8 (cdr p)) (cdr p)))
     (make-zip-entry 'file (car p) b (bytes-length b) (hash) (if (zero? i) 0 6)))
   out #:timestamp 1577880000 #:utc-timestamps? #t)
  (get-output-bytes out))

(define (empty-odf-bytes kind)
  (define ns "urn:oasis:names:tc:opendocument:xmlns:")
  (define body
    (case kind
      [(text) "<office:text><text:p/></office:text>"]
      [(sheets) "<office:spreadsheet><table:table table:name=\"Sheet1\"><table:table-column/><table:table-row><table:table-cell/></table:table-row></table:table></office:spreadsheet>"]
      [else "<office:presentation/>"]))
  (odf-bytes kind
             (list (cons "content.xml"
                         (format "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<office:document-content xmlns:office=\"~aoffice:1.0\" xmlns:text=\"~atext:1.0\" xmlns:table=\"~atable:1.0\" office:version=\"1.3\"><office:body>~a</office:body></office:document-content>"
                                 ns ns ns body))
                   (cons "META-INF/manifest.xml"
                         (format "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<manifest:manifest xmlns:manifest=\"~amanifest:1.0\" manifest:version=\"1.3\"><manifest:file-entry manifest:full-path=\"/\" manifest:media-type=\"~a~a\"/><manifest:file-entry manifest:full-path=\"content.xml\" manifest:media-type=\"text/xml\"/></manifest:manifest>"
                                 ns prefix (type-of kind))))))
