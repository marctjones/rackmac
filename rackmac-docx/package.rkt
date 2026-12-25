#lang racket/base
;; The zip package (OPC) of a .docx: its parts in their original order, as bytes
;; (docs/RICH-DOCUMENTS-DESIGN.md §2.2). Reading uses `file/unzip`; writing uses `file/zip`'s
;; `zip-entry` (Racket 9.2.0.5 and later), which writes entries in the order given and takes a
;; per-entry compression level. A part the caller did not replace is written back with its
;; bytes unchanged (deflated again, so only the compressed stream may differ).
;;
;; Writing always goes to a file path or a byte string built in memory, never a non-seekable
;; port: to one of those `zip->output` sets bit 3 and moves the sizes into a data descriptor
;; after the data (file/zip.rkt), which ODF's mimetype rule and some readers do not accept.
(require racket/date racket/list racket/port racket/set racket/string racket/file file/zip file/unzip "xml.rkt")
(provide (struct-out part) (struct-out pkg) (struct-out rel)
         read-package package->bytes write-package!
         package-ref package-xdoc package-set package-without package-names
         package-with-part package-with-new-part part-rels main-document-name rels-name resolve-target content-type)

(struct part (name data) #:transparent)          ; name: "word/document.xml"; data: bytes
(struct pkg (parts) #:transparent)
(struct rel (id type target mode) #:transparent) ; target as written; mode: "External" or #f

;; What a file may hold (#861). A zip of a few kilobytes can inflate to gigabytes, so a part is read only as far as this and the
;; file is refused when there is more. The largest real documents, full of pictures, stay well below.
(define max-parts 10000)
(define max-part-bytes (* 256 1024 1024))
(define max-total-bytes (* 512 1024 1024))
(define (refuse why) (raise-user-error (string-append "This file cannot be opened: " why)))

;; A Word file with a password to open is an OLE compound file (encrypted), as is an old binary
;; .doc; neither is a zip. Refuse both plainly rather than with a zip error.
(define ole-signature #"\320\317\21\340\241\261\32\341")
(define (head-bytes src n)
  (if (bytes? src) (subbytes src 0 (min n (bytes-length src))) (call-with-input-file src (lambda (in) (let ([b (read-bytes n in)]) (if (eof-object? b) #"" b))))))

(define (read-package src)
  (when (equal? (head-bytes src 8) ole-signature)
    (raise-user-error 'read-package
                      "this file is a password-protected (encrypted) Word document or an old binary .doc; Rackmac does not open these, so open it in Word"))
  (define parts '())
  (define names (mutable-set))     ; as they are looked up, so in one case
  (define total 0)
  (define (reader name-bytes dir? in)
    (unless dir?
      (define name (bytes->string/utf-8 name-bytes #\?))
      (define key (string-foldcase name))
      (when (set-member? names key) (refuse "it has two parts of the same name, so programs would not agree on what it says."))
      (when (>= (set-count names) max-parts) (refuse "it has too many parts."))
      (define room (min max-part-bytes (- max-total-bytes total)))
      (define data (port->bytes (make-limited-input-port in (add1 room) #f)))
      (when (> (bytes-length data) room) (refuse "it is too large when it is unpacked."))
      (set-add! names key)
      (set! total (+ total (bytes-length data)))
      (set! parts (cons (part name data) parts))))
  (cond
    [(bytes? src) (unzip (open-input-bytes src) reader)]
    [else (call-with-input-file src (lambda (in) (unzip in reader)))])
  (define p (pkg (reverse parts)))
  (unless (package-ref p "[Content_Types].xml")
    (raise-arguments-error 'read-package "not an Office Open XML package: no [Content_Types].xml"
                           "source" (if (bytes? src) '<bytes> src)))
  p)

(define (package-names p) (map part-name (pkg-parts p)))

(define (package-ref p name)
  (for/first ([pt (in-list (pkg-parts p))] #:when (string-ci=? (part-name pt) name))
    (part-data pt)))

(define (package-xdoc p name)
  (define bs (package-ref p name))
  (define xd (and bs (bytes->xdoc bs)))
  (and xd (struct-copy xdoc xd [root (with-usual-prefixes (xdoc-root xd))])))

;; Replace a part in place, or append it when it is new. `data` may be bytes or an xdoc.
(define (package-set p name data)
  (define bs (if (xdoc? data) (xdoc->bytes data) data))
  (if (package-ref p name)
      (pkg (for/list ([pt (in-list (pkg-parts p))])
             (if (string-ci=? (part-name pt) name) (part (part-name pt) bs) pt)))
      (pkg (append (pkg-parts p) (list (part name bs))))))

(define (package-without p name) (pkg (filter (lambda (pt) (not (string-ci=? (part-name pt) name))) (pkg-parts p))))

;; A fixed timestamp keeps output deterministic: same parts in, same bytes out.
(define fixed-timestamp (find-seconds 0 0 12 1 1 2020 #f))

(define (package->bytes p #:stored [stored '()])
  (define entries
    (for/list ([pt (in-list (pkg-parts p))])
      (make-zip-entry 'file (part-name pt) (part-data pt) (bytes-length (part-data pt)) #hash()
                      (if (member (part-name pt) stored) 0 6))))
  ;; A byte-string port is seekable, so the sizes go in the local headers.
  (define out (open-output-bytes))
  (zip->output entries out #:timestamp fixed-timestamp #:utc-timestamps? #t)
  (get-output-bytes out))

(define (write-package! p path #:stored [stored '()])
  (call-with-atomic-output-file path (lambda (out tmp) (write-bytes (package->bytes p #:stored stored) out)))
  (void))

;; ---- relationships and content types -------------------------------------------------------

(define (rels-name part-name)
  (define-values (dir file)
    (let ([i (let loop ([i (sub1 (string-length part-name))])
               (cond [(< i 0) #f] [(char=? (string-ref part-name i) #\/) i] [else (loop (sub1 i))]))])
      (if i (values (substring part-name 0 (add1 i)) (substring part-name (add1 i))) (values "" part-name))))
  (string-append dir "_rels/" file ".rels"))

(define (part-rels p part-name)
  (define d (package-xdoc p (if (string=? part-name "") "_rels/.rels" (rels-name part-name))))
  (if d
      (for/list ([e (in-list (x-elements (xdoc-root d)))] #:when (regexp-match? #rx"Relationship$" (symbol->string (x-name e))))
        (rel (x-attr e 'Id) (x-attr e 'Type) (x-attr e 'Target) (x-attr e 'TargetMode)))
      '()))

;; A relationship target is relative to the source part's folder; "/word/x.xml" is absolute.
(define (resolve-target source-part target)
  (cond
    [(string-prefix? target "/") (substring target 1)]
    [else
     (define base (let ([parts (string-split source-part "/")]) (if (null? parts) '() (drop-right parts 1))))
     (string-join
      (for/fold ([acc (reverse base)] #:result (reverse acc)) ([seg (in-list (string-split target "/"))])
        (cond [(string=? seg "..") (if (pair? acc) (cdr acc) acc)]
              [(string=? seg ".") acc]
              [else (cons seg acc)]))
      "/")]))

(define (main-document-name p)
  (define r (for/first ([r (in-list (part-rels p ""))] #:when (regexp-match? #rx"/officeDocument$" (or (rel-type r) "")))
              r))
  (if r (resolve-target "" (rel-target r)) "word/document.xml"))

;; With this part that `main` leads to: replaced when it is there, else added with its content type and its relationship.
(define (package-with-part p main name data relationship type)
  (if (for/or ([r (in-list (part-rels p main))]) (equal? (rel-type r) relationship))
      (with-typed-part p name data type)
      (let-values ([(new _id) (package-with-new-part p main name data relationship type)]) new)))
;; With another part that `main` leads to, and the id of the relationship.
(define (package-with-new-part p main name data relationship type)
  (define with-type (with-typed-part p name data type))
  (define its (part-rels with-type main))
  (define highest
    (for/fold ([m 0]) ([r (in-list its)])
      (define n (regexp-match #px"^rId([0-9]+)$" (or (rel-id r) "")))
      (if n (max m (string->number (cadr n))) m)))
  (define id (format "rId~a" (add1 highest)))
  (define folder (cadr (regexp-match #rx"^(.*/|)[^/]*$" main)))
  (define new (x 'Relationship (list (cons 'Id id) (cons 'Type relationship)
                                     (cons 'Target (if (string-prefix? name folder) (substring name (string-length folder)) (string-append "/" name))))
                 '()))
  (define rels (package-xdoc with-type (rels-name main)))
  (values (package-set with-type (rels-name main)
                       (if rels
                           (with-kid rels new)
                           (xdoc 'utf-8 "version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"" "\r\n" '()
                                 (x 'Relationships '((xmlns . "http://schemas.openxmlformats.org/package/2006/relationships")) (list new)) '())))
          id))
(define (with-kid xd kid) (struct-copy xdoc xd [root (struct-copy x (xdoc-root xd) [kids (append (x-kids (xdoc-root xd)) (list kid))])]))
(define (with-typed-part p name data type)
  (define with-data (package-set p name data))
  (define types (package-xdoc with-data "[Content_Types].xml"))
  (define declared?
    (or (not types)
        (for/or ([k (in-list (x-elements (xdoc-root types)))])
          (and (eq? (x-name k) 'Override) (string-ci=? (string-trim (or (x-attr k 'PartName) "") "/" #:right? #f) name)))))
  (if declared?
      with-data
      (package-set with-data "[Content_Types].xml"
                   (with-kid types (x 'Override (list (cons 'PartName (string-append "/" name)) (cons 'ContentType type)) '())))))

(define (content-type p name)
  (define d (package-xdoc p "[Content_Types].xml"))
  (define kids (if d (x-elements (xdoc-root d)) '()))
  (or (for/first ([e (in-list kids)]
                  #:when (and (regexp-match? #rx"Override$" (symbol->string (x-name e)))
                              (string-ci=? (string-trim (or (x-attr e 'PartName) "") "/" #:right? #f) name)))
        (x-attr e 'ContentType))
      (let ([ext (cond [(regexp-match #rx"[.]([^./]+)$" name) => cadr] [else ""])])
        (for/first ([e (in-list kids)]
                    #:when (and (regexp-match? #rx"Default$" (symbol->string (x-name e)))
                                (string-ci=? (or (x-attr e 'Extension) "") ext)))
          (x-attr e 'ContentType)))))
