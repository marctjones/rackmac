#lang racket/base
;; What a person changes in a .pptx file: the words on a slide, its notes, and which slides there are, in which order. Each makes another presentation
;; of one (file.rkt) and raises exn:fail:user, in words for the person, when it cannot be done.
;;
;; A slide goes by the name of its part in the file, which stays its own wherever it is moved, and a shape by its place in it (body.rkt). Whoever asks
;; says which words were there, since the slide may have changed since they were read.
(require racket/contract/base racket/list racket/string (only-in file/sha1 bytes->hex-string)
         "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "body.rkt" "change.rkt" "file.rkt" "new-parts.rkt")
(define place/c (listof exact-nonnegative-integer?))
(provide
 presentation-slides                                                      ; change.rkt
 (contract-out
  [slide-words (-> presentation? string? place/c (or/c #f string?))]                    ; those of a shape or a cell now, or #f where there is none
  [with-slide-words (->* (presentation? string? place/c string? string?) (#:above (or/c #f exact-nonnegative-integer?)) presentation?)]   ; slide, shape or cell, the words that were there, the new ones; above: as body-with-words has it
  [with-slide-notes (-> presentation? string? string? string? presentation?)]
  [struct file-layout ([part string?] [name string?] [type string?])]    ; what a new slide can be made from. type: the standard's word for it
  [presentation-layouts (-> presentation? (listof file-layout?))]        ; of all masters, in their order
  [layout-after (-> presentation? (or/c #f string?) (or/c #f file-layout?))]      ; that of a new slide after this one, or of the first
  [with-slide-added (-> presentation? string? (or/c #f string?) presentation?)]    ; from the layout of that part, after that slide or, with #f, at the end
  [with-slide-moved (-> presentation? string? exact-nonnegative-integer? presentation?)] ; to that place, from 0
  [with-slide-copied (-> presentation? string? presentation?)]            ; the copy comes right after it
  [without-slide (-> presentation? string? presentation?)]))

;; ---- words ------------------------------------------------------------------------------------------

(define (slide-words p slide place)
  (define f (presentation-office p))
  (define tree (and (office-part f slide most-tree) (first-named (first-named (root-of f slide) "cSld") "spTree")))
  (define e (for/fold ([e tree]) ([i (in-list place)]) (let ([ks (if e (x-elements e) '())]) (and (< i (length ks)) (list-ref ks i)))))
  (and e (member (local-name e) '("sp" "tc")) (body-words (first-named e "txBody"))))
(define (with-slide-words p slide place old new #:above [above #f])
  (void (place-of p slide))
  (in-turn-within p slide
                  (slide-tree-changed slide (lambda (root tree) (tree-with-element tree place (lambda (e) (and (member (local-name e) '("sp" "tc")) (with-words root e old new above))))))
                  without-summary))

(define (with-words root sp old new [above #f])
  (define body (first-named sp "txBody"))
  (unless (string=? (body-words body) old) (raise-user-error moved-on))
  (cond
    [body (struct-copy x sp [kids (swap (x-kids sp) body (body-with-words body new #:above above))])]
    [else
     (define name (string->symbol (regexp-replace #rx"[^:]*$" (symbol->string (x-name sp)) "txBody")))
     (define-values (before after) (splitf-at (x-kids sp) (lambda (k) (not (and (x? k) (member (local-name k) '("tcPr" "extLst")))))))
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
     (in-turn-within p notes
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
;; A presentation that never had a slide may have no list of them.
(define (with-slide-list root)
  (cond
    [(slide-list root) root]
    [else
     (define-values (before after)
       (splitf-at (x-kids root) (lambda (k) (or (not (x? k)) (member (local-name k) '("sldMasterIdLst" "notesMasterIdLst" "handoutMasterIdLst"))))))
     (struct-copy x root [kids (append before (list (x (beside root "sldIdLst") '() '())) after)])]))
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
              without-summary)]))
(define (entry-of f main entries slide)
  (define r (relationship-to f main slide))
  (or (findf (lambda (e) (equal? (x-attr e 'r:id) (and r (x-attr r 'Id)))) entries) (raise-user-error moved-on)))

;; What a copy has in common with the slide it was made from; anything else that only one may have, such as notes, comments and a chart, is copied too.
(define shared '("slideLayout" "slideMaster" "notesMaster" "theme" "image" "media" "video" "audio" "font" "slide" "hyperlink" "hdphoto" "vmlDrawing" "commentAuthors"))
(define (with-slide-copied p slide)
  (define from (place-of p slide))
  (in-turn p
           (lambda (f)
             (define main (presentation-name f))
             (define-values (parts copy) (copied f slide))
             (for/fold ([all parts]) ([(name b) (in-hash (listed f copy slide (x-attr (relationship-to f main slide) 'Type)))]) (hash-set all name b)))
           (comments-made-own (add1 from))
           without-summary))
;; A slide's comments that were copied with it get names of their own, which other programs tell them apart by, and so do the answers in them. PowerPoint writes
;; them in one of two forms: numbered for each author, with the last number in the list of authors, or with an id each and the number of the slide.
(define ((comments-made-own at) f)
  (define main (presentation-name f))
  (define entry (list-ref (slide-entries (root-of f main)) at))
  (define slide (named-by main (findf (lambda (r) (equal? (x-attr r 'Id) (x-attr entry 'r:id))) (relationships f main))))
  (define its (for/list ([r (in-list (relationships f slide))] #:when (and (string=? (type-of r) "comments") (not (outside? r)))) (named-by slide r)))
  (define authors (let ([r (relationship-of-type f main "commentAuthors")]) (and r (named-by main r))))
  (define-values (parts lasts)
    (for/fold ([parts (hash)] [lasts (if authors (last-numbers (root-of f authors)) (hash))]) ([name (in-list its)])
      (define said (comments-in (root-of f name)))
      (define numbered (remove-duplicates (for/list ([c (in-list said)] #:when (x-attr c 'idx)) (cons (x-attr c 'authorId "") (x-attr c 'idx)))))
      (define-values (numbers after)
        (for/fold ([numbers (hash)] [lasts lasts]) ([n (in-list numbered)])
          (define next (add1 (hash-ref lasts (car n) (lambda () (apply max 0 (for/list ([o (in-list numbered)] #:when (equal? (car o) (car n))) (or (string->number (cdr o)) 0)))))))
          (values (hash-set numbers n (number->string next)) (hash-set lasts (car n) next))))
      (define ids (for*/hash ([c (in-list said)] [id (in-value (x-attr c 'id))] #:when id) (values id (id-like id (id-of entry)))))
      (define (own e)
        (define number (hash-ref numbers (cons (x-attr e 'authorId "") (x-attr e 'idx)) #f))
        (struct-copy x e
                     [attrs (for/list ([a (in-list (x-attrs e))])
                              (cons (car a) (cond [(and number (eq? (car a) 'idx)) number]
                                                  [(and (eq? (car a) 'sldId) (string=? (local-name e) "sldMk")) (id-of entry)]
                                                  [else (hash-ref ids (cdr a) (cdr a))])))]
                     [kids (map (lambda (k) (if (x? k) (own k) k)) (x-kids e))]))
      (values (hash-set parts name (changed f name own)) after)))
  (if (and authors (pair? its))
      (hash-set parts authors
                (changed f authors (lambda (root) (with-elements root (lambda (a) (list (let ([n (hash-ref lasts (x-attr a 'id "") #f)]) (if (and n (x-attr a 'lastIdx)) (x-set-attr a 'lastIdx (number->string n)) a))))))))
      parts))
(define (comments-in e) (append (if (member (local-name e) '("cm" "reply")) (list e) '()) (append-map comments-in (x-elements e))))
(define (last-numbers root) (for*/hash ([a (in-list (named root "cmAuthor"))] [n (in-value (string->number (x-attr a 'lastIdx "")))] #:when n) (values (x-attr a 'id "") n)))
;; Another id in the form of {00000000-0000-4000-8000-000000000000}: the same change always gives the same file.
(define (id-like id slide)
  (define digits (string-upcase (bytes->hex-string (sha1-bytes (string->bytes/utf-8 (string-append id " " slide))))))
  (format "{~a-~a-4~a-8~a-~a}" (substring digits 0 8) (substring digits 8 12) (substring digits 12 15) (substring digits 15 18) (substring digits 18 30)))
;; The presentation's own part and its relations with one more slide in them, after that one or at the end.
(define (listed f new after type)
  (define main (presentation-name f))
  (define-values (relations id) (with-relationship f main type new))
  (hash (relations-name main) relations
        main (changed f main
                      (lambda (before)
                        (define root (with-slide-list before))
                        (define entries (slide-entries root))
                        (define number (free-number (filter values (map (lambda (e) (string->number (id-of e))) entries))))
                        (define entry (x (beside root "sldId") `((id . ,(number->string number)) (r:id . ,id)) '()))
                        (define at (if after (add1 (index-of entries (entry-of f main entries after) eq?)) (length entries)))
                        (define all (append (take entries at) (list entry) (drop entries at)))
                        (listed-beside (with-entries root all) (id-of entry) all at)))))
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
      [else
       (define target (named-by name r))
       (define its (if (and (member type shared) (not (hash-has-key? names (part-key target)))) target (copy! target)))
       (list (x-set-attr r 'Target (string-append (relative-target new its) (fragment (x-attr r 'Target)))))]))
  (define copy (copy! slide))
  (values (for/fold ([all (hash types-name (with-types f (reverse types)))]) ([(name b) (in-hash parts)]) (hash-set all name b)) copy))
(define (fragment target) (let ([m (regexp-match #rx"#.*$" target)]) (if m (car m) "")))
(define (overridden? f name) (for/or ([o (in-list (named (root-of f types-name) "Override"))]) (same-name? (path-of o) name)))

;; ---- a new slide ------------------------------------------------------------------------------------

(struct file-layout (part name type) #:transparent)
(define (presentation-layouts p)
  (define f (presentation-office p))
  (define main (presentation-name f))
  (for*/list ([master (in-list (led-to f main (first-named (root-of f main) "sldMasterIdLst") "slideMaster"))]
              [layout (in-list (led-to f master (first-named (root-of f master) "sldLayoutIdLst") "slideLayout"))]
              [root (in-value (root-of f layout))]
              #:when root)
    (file-layout layout (x-attr (or (first-named root "cSld") root) 'name "Layout") (x-attr root 'type "cust"))))
;; The parts of a type that a part leads to: in the order of its list, or without one as its relationships stand.
(define (led-to f name its-list type)
  (define all (filter (lambda (r) (and (string=? (type-of r) type) (not (outside? r)))) (relationships f name)))
  (define in-order
    (if its-list
        (filter values (for/list ([e (in-list (x-elements its-list))]) (findf (lambda (r) (equal? (x-attr r 'Id) (x-attr e 'r:id))) all)))
        all))
  (map (lambda (r) (named-by name r)) in-order))

;; As PowerPoint has it: the layout of the slide before, but after a title the one with a title and text.
(define (layout-after p slide)
  (define all (presentation-layouts p))
  (define (of-type type) (findf (lambda (l) (string=? (file-layout-type l) type)) all))
  (define its (and slide (findf (lambda (l) (same-name? (file-layout-part l) (or (layout-of p slide) ""))) all)))
  (cond [(null? all) #f]
        [(not its) (or (of-type (if (zero? (presentation-count p)) "title" "obj")) (car all))]
        [(string=? (file-layout-type its) "title") (or (of-type "obj") its)]
        [else its]))
(define (layout-of p slide)
  (define f (presentation-office p))
  (define r (relationship-of-type f slide "slideLayout"))
  (and r (named-by slide r)))

(define (with-slide-added p layout after)
  (when after (void (place-of p after)))
  (unless (findf (lambda (l) (string=? (file-layout-part l) layout)) (presentation-layouts p)) (raise-user-error moved-on))
  (in-turn p
           (lambda (f)
             (define main (presentation-name f))
             (define base (type-base (relationship-of-type f main "slideMaster")))
             (define new (free-name f (resolve-target main "slides/slide1.xml")))
             (define before (and after (first-named (first-named (root-of f after) "cSld") "spTree")))
             (define kept
               (for*/list ([e (in-list (if before (x-elements before) '()))]
                           [ph (in-value (placeholder-in e))]
                           #:when (and ph (member (x-attr ph 'type) '("dt" "ftr" "sldNum")))
                           [its (in-value (without-elements e link?))]
                           #:unless (leads-somewhere? its))
                 its))
             (hash-set* (listed f new after (string-append base "slide"))
                        new (xdoc->bytes (new-slide (root-of f layout) kept))
                        (relations-name new) (new-relations (list (list "rId1" (string-append base "slideLayout") (relative-target new layout))))
                        types-name (with-types f (list (cons new slide-type)))))
           without-summary))

;; What a part leads to is in its own relationships, which another part does not have.
(define (link? e) (and (member (local-name e) '("hlinkClick" "hlinkHover" "hlinkMouseOver")) #t))
(define (leads-somewhere? e)
  (or (for/or ([a (in-list (x-attrs e))]) (regexp-match? #rx"^r:" (symbol->string (car a)))) (ormap leads-somewhere? (x-elements e))))

;; ---- without a slide --------------------------------------------------------------------------------

(define (without-slide p slide)
  (void (place-of p slide))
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
           (without-what-only slide)
           without-summary))

;; Links on other slides that led to it. Its own notes point at it too, and go with it.
(define (without-links-to f slide)
  (define main (presentation-name f))
  (for*/fold ([parts (hash)]) ([e (in-list (slide-entries (root-of f main)))]
                               [r (in-value (findf (lambda (r) (equal? (x-attr r 'Id) (x-attr e 'r:id))) (relationships f main)))] #:when r
                               [name (in-value (named-by main r))]
                               [ids (in-value (for/list ([l (in-list (relationships f name))] #:when (and (not (outside? l)) (same-name? (without-fragment (named-by name l)) slide))) (x-attr l 'Id)))]
                               #:when (pair? ids))
    (hash-set* parts
               name (changed f name (lambda (root) (without-elements root (lambda (k) (and (link? k) (member (x-attr k 'r:id) ids))))))
               (relations-name name) (changed f (relations-name name) (lambda (root) (without-elements root (lambda (k) (member (x-attr k 'Id) ids))))))))
