#lang racket/base
;; What changing a .pptx file is made of: its parts as trees, their names, types and relationships. A change is a procedure from the package to
;; the parts that are other than before: name -> bytes, or #f for one that goes. edit.rkt and those beside it say what a person can do with these.
(require racket/contract/base racket/list racket/string "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "file.rkt" (only-in "new-parts.rkt" new-part))
(define parts/c (hash/c string? (or/c bytes? #f)))
(define change/c (-> office-file? parts/c))
(define tree-change/c (-> x? x?))
(provide
 (contract-out
  [moved-on string?]                                     ; what is said when the file is not as it was when the person looked
  [presentation-slides (-> presentation? (listof string?))]                       ; their names, in order
  [same-name? (-> string? string? boolean?)]
  [place-of (-> presentation? string? exact-nonnegative-integer?)]                ; of a slide, from 0; or exn:fail:user
  ;; Several changes, each looking at what the one before it made. The same presentation when they say nothing new. The small picture of the first slide goes too: it shows what was there before.
  [in-turn (->* (presentation?) #:rest (listof change/c) presentation?)]
  ;; The same for changes in one part, which is named first. What only the part's old letters and objects led to is no longer in the file: a link's address, a picture.
  [in-turn-within (->* (presentation? string?) #:rest (listof change/c) presentation?)]
  [most-tree exact-positive-integer?]                    ; bytes of a part that is read as a tree
  [root-of (-> office-file? string? (or/c #f x?))]
  [changed (-> office-file? string? tree-change/c bytes?)]                        ; the part with another root
  [relationships (-> office-file? string? (listof x?))]
  [type-of (-> x? string?)] [type-base (-> x? string?)]                           ; of a relationship: the last word of its type, and what is before that
  [outside? (-> x? boolean?)]
  [named-by (-> string? x? string?)]                                              ; the part that a relationship of this one leads to
  [relationship-to (-> office-file? string? string? (or/c #f x?))]
  [relationship-of-type (-> office-file? string? string? (or/c #f x?))]
  [without-summary change/c]
  [without-elements (-> x? (-> x? any/c) x?)]
  [with-elements (-> x? (-> x? (listof x?)) x?)]
  [swap (-> list? any/c any/c list?)]                                             ; kids with one of them another
  [tree-changed (-> x? (-> x? (or/c #f x?)) (or/c #f x?))]                        ; a slide's root with its spTree changed, or #f
  [slide-tree-changed (-> string? (-> x? x? (or/c #f x?)) change/c)]              ; given the root and the spTree; #f for not as it was
  [free-name (-> office-file? string? string?)]
  [types-name string?]
  [path-of (-> x? string?)]
  [content-type (-> office-file? string? (or/c #f string?))]
  [with-types (-> office-file? (listof (cons/c string? (or/c #f string?))) bytes?)]
  [relative-target (-> string? string? string?)]
  [with-relationship (->* (office-file? string? string? string?) (#:outside? boolean?) (values bytes? string?))]        ; outside?: the target is an address
  [new-relations (-> (listof (list/c string? string? string?)) bytes?)]           ; each: id, type and target
  [beside (-> x? string? symbol?)]                                                 ; a name with the prefix that this element has
  [without-what-only (-> string? change/c)]
  [without-fragment (-> string? string?)]
  [most-copied exact-positive-integer?]))

(define moved-on "The slides have changed since. Try it again.")
(define (presentation-slides p) (let-values ([(_f _root _relations slides) (presentation-parts p)]) slides))
(define (same-name? a b) (string=? (part-key a) (part-key b)))
(define (place-of p slide) (or (index-where (presentation-slides p) (lambda (s) (same-name? s slide))) (raise-user-error moved-on)))

;; ---- parts ------------------------------------------------------------------------------------------

(define most-tree (* 32 1024 1024))
(define (document-of f name) (let ([b (office-part f name most-tree)]) (and b (let ([d (bytes->xdoc b)]) (struct-copy xdoc d [root (with-usual-prefixes (xdoc-root d))])))))
(define (root-of f name) (let ([d (document-of f name)]) (and d (xdoc-root d))))
;; The part as bytes, with its root changed.
(define (changed f name change)
  (define d (or (document-of f name) (raise-user-error "A part of the file is missing, so this cannot be changed.")))
  (xdoc->bytes (struct-copy xdoc d [root (change (xdoc-root d))])))
(define (relationships f name) (named (root-of f (relations-name name)) "Relationship"))
(define (type-of r) (last (string-split (x-attr r 'Type "") "/")))
(define (outside? r) (equal? (x-attr r 'TargetMode) "External"))
(define (named-by name r) (resolve-target name (x-attr r 'Target "")))
(define (relationship-to f name target) (findf (lambda (r) (and (not (outside? r)) (same-name? (named-by name r) target))) (relationships f name)))

(define (in-turn p . changes)
  (define (with p change)
    (define f (presentation-office p))
    (define parts (for/hash ([(name new) (in-hash (change f))] #:unless (equal? new (office-part f name most-copied))) (values name new)))
    (if (hash-empty? parts) p (presentation-with p parts)))
  (define new (for/fold ([p p]) ([change (in-list changes)]) (with p change)))
  (if (eq? new p) p (with new without-thumbnail)))
(define (in-turn-within p name . changes)
  (define (led-by f) (used-in-part f name))
  (define old (led-by (presentation-office p)))
  (define new (apply in-turn p changes))
  (define f (presentation-office new))
  (define gone (remove* (led-by f) old))
  (define rs (filter (lambda (r) (member (x-attr r 'Id) gone)) (relationships f name)))
  (cond
    [(null? rs) new]
    [else
     (define (without-them f) (hash (relations-name name) (changed f (relations-name name) (lambda (root) (without-elements root (lambda (k) (member (x-attr k 'Id) gone)))))))
     (apply in-turn new without-them (map without-what-only (remove-duplicates (for/list ([r (in-list rs)] #:unless (outside? r)) (without-fragment (named-by name r))))))]))
;; Those of a part. A diagram's drawing is named in the diagram's data alone, and the old drawing of objects from other programs nowhere.
(define (used-in-part f name)
  (define root (root-of f name))
  (define ids (used-in root))
  (define (of-type type) (filter (lambda (r) (and (string=? (type-of r) type) (not (outside? r)))) (relationships f name)))
  (define (has? e names) (and e (or (member (local-name e) names) (for/or ([k (in-list (x-elements e))]) (has? k names))) #t))
  (append ids
          (for*/list ([r (in-list (of-type "diagramData"))] #:when (member (x-attr r 'Id) ids)
                      [ext (in-list (named (first-named (root-of f (named-by name r)) "extLst") "ext"))]
                      [id (in-value (let ([d (first-named ext "dataModelExt")]) (and d (x-attr d 'relId))))] #:when id)
            id)
          (if (has? root '("oleObj" "control")) (map (lambda (r) (x-attr r 'Id)) (of-type "vmlDrawing")) '())))
;; The ids of the relationships that an element and all in it name.
(define (used-in e)
  (if e (append (for/list ([a (in-list (x-attrs e))] #:when (regexp-match? #rx"^r:" (symbol->string (car a)))) (cdr a)) (append-map used-in (x-elements e))) '()))

(define (without-elements e gone?)
  (struct-copy x e [kids (for/list ([k (in-list (x-kids e))] #:unless (and (x? k) (gone? k))) (if (x? k) (without-elements k gone?) k))]))
(define (with-elements e change)          ; change: an element -> those that come instead of it
  (struct-copy x e [kids (append-map (lambda (k) (if (x? k) (map (lambda (n) (if (eq? n k) (with-elements k change) n)) (change k)) (list k))) (x-kids e))]))

;; The program that wrote the file noted the slides' titles in it, and kept a picture of the first one.
(define (without-summary f)
  (define its (relationship-of-type f "" "extended-properties"))
  (define name (and its (named-by "" its)))
  (if (and name (office-part f name most-tree))
      (hash name (changed f name (lambda (root) (without-elements root (lambda (k) (member (local-name k) '("TitlesOfParts" "HeadingPairs" "Slides" "Notes" "HiddenSlides" "Words" "Paragraphs")))))))
      (hash)))
(define (without-thumbnail f)
  (define its (relationship-of-type f "" "thumbnail"))
  (if its
      (hash (named-by "" its) #f
            (relations-name "") (changed f (relations-name "") (lambda (root) (without-elements root (lambda (k) (equal? (x-attr k 'Id) (x-attr its 'Id)))))))
      (hash)))
(define (relationship-of-type f name type) (findf (lambda (r) (string=? (type-of r) type)) (relationships f name)))

(define (tree-changed root change)
  (define data (first-named root "cSld"))
  (define tree (first-named data "spTree"))
  (define made (and tree (change tree)))
  (and made (struct-copy x root [kids (swap (x-kids root) data (struct-copy x data [kids (swap (x-kids data) tree made)]))])))
;; The change to a slide's part.
(define ((slide-tree-changed slide change) f)
  (hash slide (changed f slide (lambda (root) (or (tree-changed root (lambda (tree) (change root tree))) (raise-user-error moved-on))))))
(define (swap ks old new) (map (lambda (k) (if (eq? k old) new k)) ks))

;; ---- names, types and relationships -----------------------------------------------------------------

;; A name like this one that no part has or had: with the next number.
(define (free-name f name)
  (define-values (stem end) (let ([m (regexp-match #px"^(.*?)[0-9]*([.][^./]*)?$" name)]) (values (cadr m) (or (caddr m) ""))))
  (define rx (pregexp (string-append "^" (regexp-quote (part-key stem)) "([0-9]{1,9})" (regexp-quote (part-key end)) "$")))
  (define highest (for/fold ([n 0]) ([other (in-list (office-part-names f))]) (let ([m (regexp-match rx (part-key other))]) (if m (max n (string->number (cadr m))) n))))
  (string-append stem (number->string (add1 highest)) end))

(define types-name "[Content_Types].xml")
(define (path-of o) (string-trim (x-attr o 'PartName "") "/" #:right? #f))
(define (content-type f name)
  (define root (root-of f types-name))
  (define extension (let ([m (regexp-match #rx"[.]([^./]*)$" name)]) (if m (cadr m) "")))
  (define its (or (findf (lambda (o) (same-name? (path-of o) name)) (named root "Override"))
                  (findf (lambda (d) (string-ci=? (x-attr d 'Extension "") extension)) (named root "Default"))))
  (and its (x-attr its 'ContentType)))
(define (with-types f new)
  (changed f types-name
           (lambda (root)
             (define name (beside root "Override"))
             (struct-copy x root [kids (append (x-kids root)
                                               (for/list ([n (in-list new)] #:when (cdr n)) (x name `((PartName . ,(string-append "/" (car n))) (ContentType . ,(cdr n))) '())))]))))
(define (beside root name) (string->symbol (regexp-replace #rx"[^:]*$" (symbol->string (x-name root)) name)))

(define (type-base r) (regexp-replace #rx"[^/]*$" (x-attr r 'Type "") ""))
(define (relative-target from to)
  (define (folders s) (drop-right (string-split s "/" #:trim? #f) 1))
  (let on ([a (folders from)] [b (string-split to "/")])
    (if (and (pair? a) (pair? (cdr b)) (string=? (car a) (car b)))
        (on (cdr a) (cdr b))
        (string-join (append (map (lambda (_) "..") a) b) "/"))))
;; -> the relations of a part with one more, as bytes, and its id.
(define (with-relationship f name type target #:outside? [outside? #f])
  (define old (relationships f name))
  (define highest (for/fold ([n 0]) ([r (in-list old)]) (let ([m (regexp-match #px"^rId([0-9]{1,9})$" (x-attr r 'Id ""))]) (if m (max n (string->number (cadr m))) n))))
  (define id (format "rId~a" (add1 highest)))
  (define its (list* id type (if outside? (list target '(TargetMode . "External")) (list (relative-target name target)))))
  (values (if (office-part f (relations-name name) most-tree)
              (changed f (relations-name name) (lambda (root) (struct-copy x root [kids (append (x-kids root) (list (relationship (beside root "Relationship") its)))])))
              (new-relations (list its)))
          id))
(define (relationship name its) (x name `((Id . ,(first its)) (Type . ,(second its)) (Target . ,(third its)) ,@(drop its 3)) '()))
(define (new-relations all)
  (xdoc->bytes (new-part (x 'Relationships '((xmlns . "http://schemas.openxmlformats.org/package/2006/relationships")) (map (lambda (r) (relationship 'Relationship r)) all)))))

(define most-copied (* 256 1024 1024))
(define (without-fragment name) (car (regexp-match #rx"^[^#]*" name)))

;; Takes out a part that nothing leads to any longer, with all that only it led to: what a person took out must not stay in the file. What nothing
;; led to before stays.
(define ((without-what-only name) f)
  (define (reached starts)
    (let on ([left starts] [seen (hash)])
      (cond [(null? left) seen]
            [(hash-has-key? seen (part-key (car left))) (on (cdr left) seen)]
            [else
             (define name (car left))
             (on (append (for/list ([r (in-list (relationships f name))] #:unless (outside? r)) (without-fragment (named-by name r))) (cdr left)) (hash-set seen (part-key name) name))])))
  (define kept (reached '("")))
  (define gone (for/list ([(key name) (in-hash (reached (list name)))] #:unless (hash-has-key? kept key) #:when (office-part f name most-copied)) name))
  (define keys (map part-key gone))
  (for/fold ([parts (hash types-name (changed f types-name (lambda (root) (without-elements root (lambda (k) (and (string=? (local-name k) "Override") (member (part-key (path-of k)) keys)))))))])
            ([name (in-list gone)])
    (define its (relations-name name))
    (define without (hash-set parts name #f))
    (if (office-part f its most-tree) (hash-set without its #f) without)))
