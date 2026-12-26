#lang racket/base
;; Something that stands on a slide put on another one as well, or on the same again, or on one of another presentation. As in edit.rkt, a change makes
;; another presentation of one and raises exn:fail:user, in words for the person, when it cannot be done.
;;
;; A copy has ids of its own, and what it leads to in the package is said in the other slide's relationships. What it had from the layout of its slide it is given
;; itself, since the other slide may have another one: its box, and how its words look.
(require racket/contract/base racket/list racket/string
         "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" (only-in "../rackmac-docx/drawing-colors.rkt" number-in) (only-in "../rackmac-slides/main.rkt" rect-h rect-w rect-x rect-y)
         "body.rkt" "change.rkt" "file.rkt" (only-in "look.rkt" body-with-own-looks) (only-in "main.rkt" movable-box presentation-looks presentation-movable) "things.rkt")
(provide
 (contract-out
  ;; Whether it can be, which is to be asked before it is cut.
  [slide-copy-possible? (-> presentation? string? thing/c boolean?)]
  ;; Onto that slide, on top: from which presentation, slide and what there. It is where it was, or a little beside something that is already there.
  [with-slide-copy (-> presentation? string? presentation? string? thing/c presentation?)]))

(define (slide-copy-possible? p slide thing)
  (define f (presentation-office p))
  (define ids (relation-ids (find-thing (slide-tree f slide) thing)))
  (for/and ([r (in-list (relationships f slide))] #:when (member (x-attr r 'Id) ids)) (or (outside? r) (and (member (type-of r) (list* "slide" "chart" media)) #t))))
(define (with-slide-copy p slide from from-slide thing)
  (void (place-of p slide))
  (define source (presentation-office from))
  (define tree (slide-tree source from-slide))
  (define e (find-thing tree thing))
  (define alone (own-looking (without-elements e (lambda (k) (string=? (local-name k) "creationId"))) from from-slide (list (index-of (x-elements tree) e eq?))))
  (define spaced (with-spaces alone (list (root-of source from-slide) (first-named (root-of source from-slide) "cSld") tree)))
  (define same-file? (same-origin? p from))
  (in-turn p (lambda (f) (pasted f slide spaced source from-slide same-file?)) without-summary))
(define (pasted f slide e source from-slide same-file?)
  (define-values (now ids) (with-led-to f slide e source from-slide same-file?))
  (define its (with-relations (without-elements e (lambda (k) (and (link? k) (for/or ([id (in-list (relation-ids k))]) (not (hash-has-key? ids id)))))) ids))
  (define placed
    ((slide-tree-changed slide
                         (lambda (root tree)
                           (define highest (for/fold ([n 1]) ([s (in-list (ids-in root))]) (max n (or (string->number s 10) 0))))
                           (define new-ids (for/hash ([id (in-list (remove-duplicates (ids-in its)))] [n (in-naturals (add1 highest))]) (values id (number->string n))))
                           (define-values (before after) (splitf-at (x-kids tree) (lambda (k) (not (and (x? k) (string=? (local-name k) "extLst"))))))
                           (struct-copy x tree [kids (append before (list (beside-others (without-spaces-of root (with-ids its new-ids)) tree)) after)])))
     (car now)))
  (for/fold ([all (cdr now)]) ([(name b) (in-hash placed)]) (hash-set all name b)))

(define (link? k) (and (member (local-name k) '("hlinkClick" "hlinkHover" "hlinkMouseOver")) #t))
(define (relation? a) (regexp-match? #rx"^r:" (symbol->string (car a))))
(define (mapped e change) (change (struct-copy x e [kids (map (lambda (k) (if (x? k) (mapped k change) k)) (x-kids e))])))

;; A line that was tied to something that does not come along is tied no more.
(define (with-ids e new)
  (define (tie? k) (and (member (local-name k) '("stCxn" "endCxn")) #t))
  (mapped (without-elements e (lambda (k) (and (tie? k) (not (hash-has-key? new (x-attr k 'id ""))))))
          (lambda (k) (if (or (tie? k) (string=? (local-name k) "cNvPr")) (x-set-attr k 'id (hash-ref new (x-attr k 'id "0"))) k))))

;; ---- what it leads to -------------------------------------------------------------------------------

(define (with-relations e ids)
  (mapped e (lambda (k) (struct-copy x k [attrs (map (lambda (a) (if (relation? a) (cons (car a) (hash-ref ids (cdr a) "")) a)) (x-attrs k))]))))
(define (relation-ids e) (remove-duplicates (append (for/list ([a (in-list (x-attrs e))] #:when (and (relation? a) (not (string=? (cdr a) "")))) (cdr a)) (append-map relation-ids (x-elements e)))))

;; now: the package with all that was brought until here, and the parts that are new or other in it.
(define (with-parts now parts) (cons (office-file-with (car now) parts) (for/fold ([all (cdr now)]) ([(name b) (in-hash parts)]) (hash-set all name b))))

;; -> now, and for each id in the element the one on the other slide. A link to a slide of another presentation leads nowhere there, and has none.
(define (with-led-to f slide e source from-slide same-file?)
  (define theirs (relationships source from-slide))
  (for/fold ([now (cons f (hash))] [ids (hash)]) ([id (in-list (relation-ids e))])
    (define r (or (findf (lambda (r) (equal? (x-attr r 'Id) id)) theirs) (raise-user-error moved-on)))
    (define (related now target outside?)
      (define-values (relations new-id) (with-relationship (car now) slide (x-attr r 'Type) target #:outside? outside?))
      (values (with-parts now (hash (relations-name slide) relations)) (hash-set ids id new-id)))
    (cond
      [(outside? r) (related now (x-attr r 'Target "") #t)]
      [(string=? (type-of r) "slide")
       (define target (named-by from-slide r))
       (if (and same-file? (office-part f (without-fragment target) most-copied)) (related now target #f) (values now ids))]
      [(member (type-of r) (cons "chart" media))
       (define-values (with-it name _names) (brought now source (named-by from-slide r) (type-of r) same-file? (hash)))
       (related with-it name #f)]
      [else (raise-user-error "A diagram or an object of another program cannot be copied here yet.")])))

;; What many may lead to. Anything else gets a copy of its own, as a chart does, whose numbers are changed for one of them.
(define media '("image" "media" "video" "audio" "hdphoto"))

;; A part of the source, with all that it leads to; names: the keys of what is brought already -> their names. -> now, its name there, and names
(define (brought now source name type same-file? names)
  (define content (or (office-part source name most-copied) (raise-user-error "A part of the file is missing, so this cannot be copied.")))
  (cond
    [(hash-ref names (part-key name) #f) => (lambda (its) (values now its names))]
    ;; with the same content: after Undo another part may have come under its name
    [(and same-file? (member type media) (equal? (office-part (car now) name most-copied) content)) (values now name (hash-set names (part-key name) name))]
    [else
     (define new (free-name (car now) name))
     (define its-type (content-type source name))
     (define types (with-types (car now) (list (cons new (and (not (equal? (content-type (car now) new) its-type)) its-type)))))
     (define relations (relations-name name))
     (define-values (with-others targets all)
       (for/fold ([now (with-parts now (hash new content types-name types))] [targets (hash)] [names (hash-set names (part-key name) new)])
                 ([r (in-list (relationships source name))] #:unless (outside? r))
         (define-values (next its all) (brought now source (named-by name r) (type-of r) same-file? names))
         (values next (hash-set targets (x-attr r 'Id) (relative-target new its)) all)))
     (values (if (office-part source relations most-tree)
                 (with-parts with-others
                   (hash (relations-name new)
                         (changed source relations
                                  (lambda (root) (mapped root (lambda (r) (let ([to (hash-ref targets (x-attr r 'Id "") #f)]) (if to (x-set-attr r 'Target to) r))))))))
                 with-others)
             new all)]))

;; ---- how it looks by itself -------------------------------------------------------------------------

;; What stands in a place of the layout, as a title does, is a thing of its own in the copy.
(define (own-looking e p slide place)
  (define about (findf (lambda (k) (regexp-match? #rx"^nv.*Pr$" (local-name k))) (x-elements e)))
  (define more (first-named about "nvPr"))
  (define ph (first-named more "ph"))
  (cond
    [(not ph) e]
    [else
     (define m (presentation-movable p slide place))
     (define looks (or (presentation-looks p slide place) '()))
     (define its-about (struct-copy x about [kids (swap (x-kids about) more (struct-copy x more [kids (remq ph (x-kids more))]))]))
     (define (own k)
       (cond [(eq? k about) its-about]
             [(and (x? k) (string=? (local-name k) "spPr")) (boxed k m (beside-drawing p slide))]
             [(and (x? k) (string=? (local-name k) "txBody") (pair? looks)) (body-with-own-looks k looks)]
             [else k]))
     (struct-copy x e [kids (map own (x-kids e))])]))
(define (beside-drawing p slide) (drawing-names (root-of (presentation-office p) slide)))
(define (boxed look m a)
  (define (whole v) (number->string (inexact->exact (round (* 12700 v)))))
  (define (part name keys) (x (a name) (map (lambda (k v) (cons k (whole v))) (map car keys) (map cdr keys)) '()))
  (define kids (x-kids look))
  (define xfrm
    (cond [(first-named look "xfrm") => list]
          [m (define b (movable-box m))
             (list (x (a "xfrm") '() (list (part "off" `((x . ,(rect-x b)) (y . ,(rect-y b)))) (part "ext" `((cx . ,(rect-w b)) (cy . ,(rect-h b)))))))]
          [else '()]))
  (define (form? k) (and (x? k) (member (local-name k) '("custGeom" "prstGeom")) #t))
  (define form (let ([its (filter form? kids)]) (if (null? its) (list (x (a "prstGeom") '((prst . "rect")) (list (x (a "avLst") '() '())))) its)))
  (struct-copy x look [kids (append xfrm form (filter (lambda (k) (not (or (form? k) (and (x? k) (string=? (local-name k) "xfrm"))))) kids))]))

;; The element with the names of the spaces that its prefixes stand for, which the other slide may not have, or have for others.
(define (with-spaces e holders)
  (define all (for*/fold ([all (hasheq)]) ([h (in-list holders)] [a (in-list (x-attrs h))] #:when (space? a)) (hash-set all (car a) (cdr a))))
  (define (prefix name) (cond [(regexp-match #rx"^([^:]+):" (symbol->string name)) => (lambda (m) (list (string->symbol (string-append "xmlns:" (cadr m)))))] [else '()]))
  (define (used k)
    (append (prefix (x-name k)) (append-map (lambda (a) (if (space? a) '() (prefix (car a)))) (x-attrs k))
            (map (lambda (w) (string->symbol (string-append "xmlns:" w))) (string-split (x-attr k 'Requires "")))
            (append-map used (x-elements k))))
  (define here (map car (filter space? (x-attrs e))))
  (define missing (for/list ([name (in-list (sort (remove-duplicates (used e)) symbol<?))] #:when (and (hash-has-key? all name) (not (memq name here)))) (cons name (hash-ref all name))))
  (struct-copy x e [attrs (append missing (x-attrs e))]))

;; Without those that the other slide has too.
(define (without-spaces-of root e) (struct-copy x e [attrs (filter (lambda (a) (not (and (space? a) (equal? (x-attr root (car a)) (cdr a))))) (x-attrs e))]))
(define (space? a) (regexp-match? #rx"^xmlns(:|$)" (symbol->string (car a))))

;; A little beside, where something has that corner already.
(define (beside-others e tree)
  (define holder (or (first-named e "spPr") (first-named e "grpSpPr")))
  (define xfrm (first-named (or holder e) "xfrm"))
  (define off (first-named xfrm "off"))
  (define-values (left top) (values (and off (number-in off 'x)) (and off (number-in off 'y))))
  (cond
    [(not (and left top)) e]
    [else
     (define-values (x-now y-now) (free-corner tree left top +inf.0 +inf.0))
     (define (whole v) (number->string (inexact->exact (round v))))
     (define new (struct-copy x xfrm [kids (swap (x-kids xfrm) off (x-set-attr (x-set-attr off 'x (whole x-now)) 'y (whole y-now)))]))
     (if holder
         (struct-copy x e [kids (swap (x-kids e) holder (struct-copy x holder [kids (swap (x-kids holder) xfrm new)]))])
         (struct-copy x e [kids (swap (x-kids e) xfrm new)]))]))
