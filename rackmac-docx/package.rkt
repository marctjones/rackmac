#lang racket/base
;; The zip package (OPC) of a .docx: its parts in their original order, as bytes
;; (docs/RICH-DOCUMENTS-DESIGN.md §2.2). Reading goes through office-file.rkt and writing through zipped.rkt: a part the caller did not
;; replace is written back as it stood packed in the file.
(require racket/list racket/promise racket/string racket/file
         (only-in "office-file.rkt" office-packed office-part office-part-names open-office-file refuse-file) "xml.rkt" "zipped.rkt")
(provide part part? part-name part-data (struct-out pkg) (struct-out rel)
         read-package package->bytes write-package!
         package-ref package-picture package-xdoc package-set package-without package-names
         package-with-part package-with-new-part part-rels related-name related-root part-targets rel-outside? main-document-name rels-name resolve-target content-type)

(struct part (name held) #:transparent)          ; name: "word/document.xml"; held: bytes, or a waiting
(struct waiting (packed bytes))                  ; where it stands packed in the file, and a promise of its bytes
(define (part-data p) (define its (part-held p)) (if (waiting? its) (force (waiting-bytes its)) its))
(struct pkg (parts) #:transparent)
(struct rel (id type target mode) #:transparent) ; target as written; mode: "External" or #f

;; What a file may hold (#861). A zip of a few kilobytes can inflate to gigabytes, so a part is read only as far as this and the
;; file is refused when there is more. The largest real documents, full of pictures, stay well below.
(define max-parts 10000)
(define max-part-bytes (* 256 1024 1024))
(define max-total-bytes (* 512 1024 1024))
(define not-one "it is damaged, or it is not a .docx, .xlsx or .pptx file.")
(define locked "This file needs a password or is in the format from before 2007. Rackmac opens neither here: open it in the program that made it and save it in today's format without a password.")

;; src: bytes, or the path of a file. read-before?: these bytes were opened before, and are read now to be written again. So a part is unpacked only
;; when it is asked for, and the others, such as photographs, go into the new file as they are.
(define (read-package src #:read-before? [read-before? #f])
  (define f (open-office-file (if (bytes? src) src (file->bytes src)) #:not-one not-one #:locked locked))
  (define names (office-part-names f))
  (when (> (length names) max-parts) (refuse-file "it has too many parts."))
  (define-values (parts _room)
    (for/fold ([parts '()] [room max-total-bytes]) ([name (in-list names)])
      (define packed (and read-before? (office-packed f name)))
      (define data (if packed (waiting packed (delay (office-part f name max-part-bytes))) (office-part f name (min room max-part-bytes))))
      (values (cons (part name data) parts) (if packed room (- room (bytes-length data))))))
  (define p (pkg (reverse parts)))
  (unless (package-ref p "[Content_Types].xml") (refuse-file not-one))
  p)

(define (package-names p) (map part-name (pkg-parts p)))

(define (package-ref p name)
  (for/first ([pt (in-list (pkg-parts p))] #:when (string-ci=? (part-name pt) name))
    (part-data pt)))

;; The bytes of a part that is shown, such as a photograph, immutable. While somebody has them, reading the same bytes of the same file again gives
;; them again, so that a document that is read for each save has its photographs unpacked and in memory once.
(define shown (make-ephemeron-hasheq))        ; bytes of a file -> where in it -> a weak box of what is there
(define (package-picture p name)
  (define its (for/first ([pt (in-list (pkg-parts p))] #:when (string-ci=? (part-name pt) name)) pt))
  (define held (and its (part-held its)))
  (define from (cond [(waiting? held) (waiting-packed held)] [held (packed-origin held)] [else #f]))
  (define known (and from (hash-ref! shown (packed-file from) make-hasheqv)))
  (or (and known (let ([box (hash-ref known (packed-from from) #f)]) (and box (weak-box-value box))))
      (and its
           (let ([made (bytes->immutable-bytes (part-data its))])
             (when known (hash-set! known (packed-from from) (make-weak-box made)))
             made))))

;; The bytes of a part -> its tree, for as long as somebody has them. Styles are asked for many times, and a document can have megabytes of them.
(define trees (make-ephemeron-hasheq))
(define (package-xdoc p name)
  (define bs (package-ref p name))
  (define (read)
    (define xd (bytes->xdoc bs))
    (struct-copy xdoc xd [root (with-usual-prefixes (xdoc-root xd))]))
  (and bs (or (hash-ref trees bs #f) (let ([made (read)]) (hash-set! trees bs made) made))))

;; Replace a part in place, or append it when it is new. `data` may be bytes or an xdoc.
(define (package-set p name data)
  (define bs (if (xdoc? data) (xdoc->bytes data) data))
  ;; By its name: package-ref would unpack what is replaced here.
  (if (for/or ([pt (in-list (pkg-parts p))]) (string-ci=? (part-name pt) name))
      (pkg (for/list ([pt (in-list (pkg-parts p))])
             (if (string-ci=? (part-name pt) name) (part (part-name pt) bs) pt)))
      (pkg (append (pkg-parts p) (list (part name bs))))))

(define (package-without p name) (pkg (filter (lambda (pt) (not (string-ci=? (part-name pt) name))) (pkg-parts p))))

(define (package->bytes p #:stored [stored '()])
  (zip-bytes (for/list ([pt (in-list (pkg-parts p))]) (cons (part-name pt) (let ([its (part-held pt)]) (if (waiting? its) (waiting-packed its) its))))
             #:stored? (lambda (name) (member name stored))))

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

;; Kept as long as the tree that they are in: a long document asks for its styles, comments and pictures again and again, and can have a thousand relationships.
(define relations (make-ephemeron-hasheq))
(define (part-rels p part-name)
  (define d (package-xdoc p (if (string=? part-name "") "_rels/.rels" (rels-name part-name))))
  (define (read)
    (for/list ([e (in-list (x-elements (xdoc-root d)))] #:when (regexp-match? #rx"Relationship$" (symbol->string (x-name e))))
      (rel (x-attr e 'Id) (x-attr e 'Type) (x-attr e 'Target) (x-attr e 'TargetMode))))
  (cond [(not d) '()]
        [(hash-ref relations d #f)]
        [else (define made (read)) (hash-set! relations d made) made]))

;; Relationship id -> the relationship, with a target in the file as the name of its part. Every text box is read as a document of its own, and asks for this.
(define targets (make-ephemeron-hasheq))
(define (part-targets p from)
  (define its (part-rels p from))
  (define (read)
    (for/hash ([r (in-list its)])
      (values (rel-id r) (if (rel-outside? r) r (struct-copy rel r [target (resolve-target from (or (rel-target r) ""))])))))
  (cond [(null? its) (hash)]
        [(hash-ref targets its #f)]
        [else (define made (read)) (hash-set! targets its made) made]))
(define (rel-outside? r) (equal? (rel-mode r) "External"))

;; The part that `from` leads to by a relationship whose type ends with /kind, or #f: its name, and the root of its tree.
(define (related-name p from kind)
  (define end (string-append "/" kind))
  (define r (findf (lambda (r) (string-suffix? (or (rel-type r) "") end)) (part-rels p from)))
  (and r (resolve-target from (rel-target r))))
(define (related-root p from kind)
  (define name (related-name p from kind))
  (define d (and name (package-xdoc p name)))
  (and d (xdoc-root d)))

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
