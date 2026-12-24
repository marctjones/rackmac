#lang racket/base
;; What a person changes in a PowerPoint file: the words on a slide, its notes, and which slides there are, in which order. Each makes another presentation
;; of one (file.rkt) and raises exn:fail:user, in words for the person, when it cannot be done.
;;
;; A slide goes by the name of its part in the file, which stays its own wherever it is moved, and a shape by its place in it (body.rkt). Whoever asks
;; says which words were there, since the slide may have changed since they were read.
(require racket/contract/base racket/list racket/string
         "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "body.rkt" "file.rkt" "new-notes.rkt")
(define place/c (listof exact-nonnegative-integer?))
(provide
 (contract-out
  [presentation-slides (-> presentation? (listof string?))]               ; their names, in order
  [with-slide-words (-> presentation? string? place/c string? string? presentation?)]   ; slide, shape, the words that were there, the new ones
  [with-slide-notes (-> presentation? string? string? string? presentation?)]
  [with-slide-moved (-> presentation? string? exact-nonnegative-integer? presentation?)] ; to that place, from 0
  [with-slide-copied (-> presentation? string? presentation?)]            ; the copy comes right after it
  [without-slide (-> presentation? string? presentation?)]))

(define moved-on "The slides have changed since. Try it again.")
(define (presentation-slides p) (let-values ([(_f _root _relations slides) (presentation-parts p)]) slides))
(define (same-name? a b) (string=? (part-key a) (part-key b)))
(define (place-of p slide) (or (index-where (presentation-slides p) (lambda (s) (same-name? s slide))) (raise-user-error moved-on)))

;; ---- parts ------------------------------------------------------------------------------------------

(define most-tree (* 32 1024 1024))
(define (document-of f name) (let ([b (office-part f name most-tree)]) (and b (bytes->xdoc b))))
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

;; Several changes one after another, each looking at what the one before it made.
(define (in-turn p . changes) (for/fold ([p p]) ([change (in-list changes)]) (presentation-with p (change (presentation-office p)))))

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

;; ---- words ------------------------------------------------------------------------------------------

(define (with-slide-words p slide place old new)
  (void (place-of p slide))
  (in-turn p
           (lambda (f) (hash slide (changed f slide (lambda (root) (or (tree-changed root (lambda (tree) (tree-with-shape tree place (lambda (sp) (with-words root sp old new)))))
                                                                       (raise-user-error moved-on))))))
           without-summary))
(define (tree-changed root change)
  (define data (first-named root "cSld"))
  (define tree (first-named data "spTree"))
  (define made (and tree (change tree)))
  (and made (struct-copy x root [kids (swap (x-kids root) data (struct-copy x data [kids (swap (x-kids data) tree made)]))])))
(define (swap ks old new) (map (lambda (k) (if (eq? k old) new k)) ks))

(define (with-words root sp old new)
  (define body (first-named sp "txBody"))
  (unless (string=? (body-words body) old) (raise-user-error moved-on))
  (cond
    [body (struct-copy x sp [kids (swap (x-kids sp) body (body-with-words body new))])]
    [else
     (define name (string->symbol (regexp-replace #rx"[^:]*$" (symbol->string (x-name sp)) "txBody")))
     (define-values (before after) (splitf-at (x-kids sp) (lambda (k) (not (and (x? k) (string=? (local-name k) "extLst"))))))
     (struct-copy x sp [kids (append before (list (body-with-words (new-body name (drawing-names root)) new)) after)])]))

;; ---- notes ------------------------------------------------------------------------------------------

(define (notes-shape tree)
  (for/first ([sp (in-list (named tree "sp"))]
              #:when (let ([ph (first-named (first-named (first-named sp "nvSpPr") "nvPr") "ph")]) (and ph (equal? (x-attr ph 'type) "body"))))
    sp))
(define (with-slide-notes p slide old new)
  (void (place-of p slide))
  (define its (relationship-of-type (presentation-office p) slide "notesSlide"))
  (cond
    [its
     (define notes (named-by slide its))
     (in-turn p
              (lambda (f)
                (hash notes
                      (changed f notes
                               (lambda (root)
                                 (or (tree-changed root (lambda (tree)
                                                          (define sp (notes-shape tree))
                                                          (cond [sp (struct-copy x tree [kids (swap (x-kids tree) sp (with-words root sp old new))])]
                                                                [(string=? old "") (struct-copy x tree [kids (append (x-kids tree) (list (with-words root (new-notes-shape root) old new)))])]
                                                                [else #f])))
                                     (raise-user-error moved-on))))))
              without-summary)]
    [(not (string=? old "")) (raise-user-error moved-on)]
    [(string=? new "") p]
    [else
     (define made (in-turn p with-notes-master (lambda (f) (with-empty-notes f slide)) without-summary))
     (with-slide-notes made slide "" new)]))

;; Notes need a master in the file, and that a theme. One without gets a plain one, with the theme of its slides.
(define (with-notes-master f)
  (define main (presentation-name f))
  (cond
    [(relationship-of-type f main "notesMaster") (hash)]
    [else
     (define slides-master (relationship-of-type f main "slideMaster"))
     (define its-master (and slides-master (named-by main slides-master)))
     (define its-theme (and its-master (let ([r (relationship-of-type f its-master "theme")]) (and r (named-by its-master r)))))
     (unless (and its-theme (office-part f its-theme most-tree)) (raise-user-error "Notes cannot be added to this file: its theme is missing."))
     (define theme (free-name f its-theme))
     (define master (free-name f (resolve-target main "notesMasters/notesMaster1.xml")))
     (define base (type-base slides-master))
     (define-values (relations id) (with-relationship f main (string-append base "notesMaster") master))
     (define theme-relations (office-part f (relations-name its-theme) most-tree))
     (define parts
       (hash theme (office-part f its-theme most-tree)
             master (xdoc->bytes (new-notes-master (root-of f main)))
             (relations-name master) (new-relations (list (list "rId1" (string-append base "theme") (relative-target master theme))))
             (relations-name main) relations
             main (changed f main (lambda (root) (with-notes-master-listed root id)))
             types-name (with-types f (list (cons theme (content-type f its-theme)) (cons master notes-master-type)))))
     (if theme-relations (hash-set parts (relations-name theme) theme-relations) parts)]))
(define (with-empty-notes f slide)
  (define main (presentation-name f))
  (define master (named-by main (relationship-of-type f main "notesMaster")))
  (define notes (free-name f (resolve-target main "notesSlides/notesSlide1.xml")))
  (define base (type-base (relationship-of-type f main "notesMaster")))
  (define-values (relations _id) (with-relationship f slide (string-append base "notesSlide") notes))
  (hash notes (xdoc->bytes (new-notes (root-of f slide)))
        (relations-name notes) (new-relations (list (list "rId1" (string-append base "notesMaster") (relative-target notes master))
                                                    (list "rId2" (string-append base "slide") (relative-target notes slide))))
        (relations-name slide) relations
        types-name (with-types f (list (cons notes notes-type)))))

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
(define (with-relationship f name type target)
  (define old (relationships f name))
  (define highest (for/fold ([n 0]) ([r (in-list old)]) (let ([m (regexp-match #px"^rId([0-9]{1,9})$" (x-attr r 'Id ""))]) (if m (max n (string->number (cadr m))) n))))
  (define id (format "rId~a" (add1 highest)))
  (define its (list id type (relative-target name target)))
  (values (if (office-part f (relations-name name) most-tree)
              (changed f (relations-name name) (lambda (root) (struct-copy x root [kids (append (x-kids root) (list (relationship (beside root "Relationship") its)))])))
              (new-relations (list its)))
          id))
(define (relationship name its) (x name `((Id . ,(first its)) (Type . ,(second its)) (Target . ,(third its))) '()))
(define (new-relations all)
  (xdoc->bytes (new-part (x 'Relationships '((xmlns . "http://schemas.openxmlformats.org/package/2006/relationships")) (map (lambda (r) (relationship 'Relationship r)) all)))))

;; ---- which slides, and in which order ---------------------------------------------------------------

;; Sections, which PowerPoint keeps for the thumbnails, list the slides again by their numbers, in the same order.
(define (section-slides? e) (and (string=? (local-name e) "sldIdLst") (not (first-named e "none"))))
(define (slide-list root) (first-named root "sldIdLst"))
(define (slide-entries root) (named (slide-list root) "sldId"))
(define (id-of e) (x-attr e 'id ""))
(define (in-sections root change)          ; change: the kids of a section's list -> its new ones
  (define extras (first-named root "extLst"))
  (define (walk e)
    (if (section-slides? e)
        (struct-copy x e [kids (change (x-kids e))])
        (struct-copy x e [kids (map (lambda (k) (if (x? k) (walk k) k)) (x-kids e))])))
  (if extras (struct-copy x root [kids (swap (x-kids root) extras (walk extras))]) root))
(define (with-entries root entries)
  (define its (slide-list root))
  (struct-copy x root [kids (swap (x-kids root) its (struct-copy x its [kids (append entries (filter (lambda (k) (and (x? k) (not (string=? (local-name k) "sldId")))) (x-kids its)))]))]))
(define (is? id) (lambda (k) (and (x? k) (string=? (id-of k) id))))
;; Beside the slide that is now before it, or else the one after it.
(define (listed-beside root id entries at)
  (define section-name #f)
  (define old (in-sections root (lambda (ks) (define its (findf (lambda (k) (and (x? k) (string=? (local-name k) "sldId"))) ks)) (when its (set! section-name (x-name its))) (remf* (is? id) ks))))
  (define-values (near after?) (cond [(positive? at) (values (id-of (list-ref entries (sub1 at))) #t)] [(pair? (cdr entries)) (values (id-of (second entries)) #f)] [else (values #f #f)]))
  (if (and section-name near)
      (in-sections old (lambda (ks) (append-map (lambda (k) (define new (x section-name `((id . ,id)) '())) (cond [(not ((is? near) k)) (list k)] [after? (list k new)] [else (list new k)])) ks)))
      old))

(define (with-slide-moved p slide to)
  (define from (place-of p slide))
  (define last-place (sub1 (presentation-count p)))
  (define at (min to last-place))
  (cond
    [(= from at) p]
    [else
     (in-turn p
              (lambda (f)
                (define main (presentation-name f))
                (hash main (changed f main
                                    (lambda (root)
                                      (define entries (slide-entries root))
                                      (define its (entry-of f main entries slide))
                                      (define-values (before after) (split-at (remq its entries) at))
                                      (define new (append before (list its) after))
                                      (listed-beside (with-entries root new) (id-of its) new at)))))
              without-summary
              (if (or (zero? from) (zero? at)) without-thumbnail (lambda (_f) (hash))))]))
(define (entry-of f main entries slide)
  (define r (relationship-to f main slide))
  (or (findf (lambda (e) (equal? (x-attr e 'r:id) (and r (x-attr r 'Id)))) entries) (raise-user-error moved-on)))

;; What a copy has in common with the slide it was made from; anything else that only one may have, such as notes and a chart, is copied too. Comments
;; are left out: they were said of the other slide.
(define shared '("slideLayout" "slideMaster" "notesMaster" "theme" "image" "media" "video" "audio" "font" "slide" "hyperlink" "hdphoto" "vmlDrawing"))
(define (with-slide-copied p slide)
  (define from (place-of p slide))
  (in-turn p
           (lambda (f)
             (define main (presentation-name f))
             (define-values (parts copy) (copied f slide))
             (define-values (relations id) (with-relationship f main (x-attr (relationship-to f main slide) 'Type) copy))
             (hash-set* parts
                        (relations-name main) relations
                        main (changed f main
                                      (lambda (root)
                                        (define entries (slide-entries root))
                                        (define its (entry-of f main entries slide))
                                        (define number (free-number (filter values (map (lambda (e) (string->number (id-of e))) entries))))
                                        (define new-entry (x (x-name its) `((id . ,(number->string number)) (r:id . ,id)) '()))
                                        (define at (add1 (index-of entries its eq?)))
                                        (define new (append (take entries at) (list new-entry) (drop entries at)))
                                        (listed-beside (with-entries root new) (id-of new-entry) new at)))))
           without-summary))
(define (free-number used)
  (define next (add1 (apply max 255 used)))
  (if (< next 2147483648) next (for/first ([n (in-naturals 256)] #:unless (memv n used)) n)))

;; -> the parts to add, with their types, and the copy's name.
(define (copied f slide)
  (define names (make-hash))               ; the key of a part -> its copy's name
  (define parts (make-hash))
  (define types '())
  (define (copy! name)
    (or (hash-ref names (part-key name) #f)
        (let ([new (free-name (office-file-with f (for/hash ([n (in-hash-values names)]) (values n #""))) name)]
              [content (office-part f name most-copied)])
          (hash-set! names (part-key name) new)
          (when content
            (hash-set! parts new content)
            (when (overridden? f name) (set! types (cons (cons new (content-type f name)) types)))
            (when (office-part f (relations-name name) most-tree)
              (hash-set! parts (relations-name new)
                         (changed f (relations-name name)
                                  (lambda (root)
                                    (with-elements root (lambda (r) (if (string=? (local-name r) "Relationship") (its-relationship name new r) (list r)))))))))
          new)))
  (define (its-relationship name new r)
    (define type (type-of r))
    (cond
      [(or (outside? r) (not (x-attr r 'Target))) (list r)]
      [(member type '("comments" "commentAuthors")) '()]
      [else
       (define target (named-by name r))
       (define its (if (and (member type shared) (not (hash-has-key? names (part-key target)))) target (copy! target)))
       (list (x-set-attr r 'Target (string-append (relative-target new its) (fragment (x-attr r 'Target)))))]))
  (define copy (copy! slide))
  (values (for/fold ([all (hash types-name (with-types f (reverse types)))]) ([(name b) (in-hash parts)]) (hash-set all name b)) copy))
(define most-copied (* 256 1024 1024))
(define (fragment target) (let ([m (regexp-match #rx"#.*$" target)]) (if m (car m) "")))
(define (overridden? f name) (for/or ([o (in-list (named (root-of f types-name) "Override"))]) (same-name? (path-of o) name)))

(define (without-slide p slide)
  (define from (place-of p slide))
  (in-turn p
           (lambda (f)
             (define main (presentation-name f))
             (define its (relationship-to f main slide))
             (define r:id (x-attr its 'Id))
             (define id (id-of (entry-of f main (slide-entries (root-of f main)) slide)))
             (hash main (changed f main
                                 (lambda (root)
                                   (in-sections (without-elements root (lambda (k) (and (member (local-name k) '("sldId" "sld")) (equal? (x-attr k 'r:id) r:id))))
                                                (lambda (ks) (remf* (is? id) ks)))))
                   (relations-name main) (changed f (relations-name main) (lambda (root) (without-elements root (lambda (k) (equal? (x-attr k 'Id) r:id)))))))
           (lambda (f) (without-links-to f slide))
           (lambda (f) (without-what-only f slide))
           without-summary
           (if (zero? from) without-thumbnail (lambda (_f) (hash)))))

;; Links on other slides that led to it. Its own notes point at it too, and go with it.
(define (without-links-to f slide)
  (define main (presentation-name f))
  (for*/fold ([parts (hash)]) ([e (in-list (slide-entries (root-of f main)))]
                               [r (in-value (findf (lambda (r) (equal? (x-attr r 'Id) (x-attr e 'r:id))) (relationships f main)))] #:when r
                               [name (in-value (named-by main r))]
                               [ids (in-value (for/list ([l (in-list (relationships f name))] #:when (and (not (outside? l)) (same-name? (without-fragment (named-by name l)) slide))) (x-attr l 'Id)))]
                               #:when (pair? ids))
    (hash-set* parts
               name (changed f name (lambda (root) (without-elements root (lambda (k) (and (member (local-name k) '("hlinkClick" "hlinkHover" "hlinkMouseOver")) (member (x-attr k 'r:id) ids))))))
               (relations-name name) (changed f (relations-name name) (lambda (root) (without-elements root (lambda (k) (member (x-attr k 'Id) ids))))))))
(define (without-fragment name) (car (regexp-match #rx"^[^#]*" name)))

;; Takes out what nothing leads to now that the slide has gone, of all that it led to: its words must not stay in the file. What nothing led to before stays.
(define (without-what-only f slide)
  (define (reached starts)
    (let on ([left starts] [seen (hash)])
      (cond [(null? left) seen]
            [(hash-has-key? seen (part-key (car left))) (on (cdr left) seen)]
            [else
             (define name (car left))
             (on (append (for/list ([r (in-list (relationships f name))] #:unless (outside? r)) (without-fragment (named-by name r))) (cdr left)) (hash-set seen (part-key name) name))])))
  (define kept (reached '("")))
  (define gone (for/list ([(key name) (in-hash (reached (list slide)))] #:unless (hash-has-key? kept key) #:when (office-part f name most-copied)) name))
  (define keys (map part-key gone))
  (for/fold ([parts (hash types-name (changed f types-name (lambda (root) (without-elements root (lambda (k) (and (string=? (local-name k) "Override") (member (part-key (path-of k)) keys)))))))])
            ([name (in-list gone)])
    (define its (relations-name name))
    (define without (hash-set parts name #f))
    (if (office-part f its most-tree) (hash-set without its #f) without)))
