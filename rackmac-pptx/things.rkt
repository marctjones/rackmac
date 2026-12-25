#lang racket/base
;; What a person puts on a slide and takes from it: a text box, a shape, a line, a table or a picture, and which of them lies on top. As in edit.rkt, a
;; change makes another presentation of one and raises exn:fail:user, in words for the person, when it cannot be done.
;;
;; What stands on the slide itself is meant here, a group as a whole.
(require racket/contract/base racket/list racket/match
         "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" (only-in "../rackmac-docx/drawing-colors.rkt" number-in)
         "body.rkt" "change.rkt" "file.rkt" (only-in "main.rkt" thing-id) (only-in "objects.rkt" with-picture-part))
(define most-cells 75)       ; rows or columns, as in PowerPoint
(define size/c (integer-in 1 most-cells))
(define shapes '("rect" "roundRect" "ellipse" "triangle" "rightArrow" "leftArrow" "star5" "wedgeRoundRectCallout"))
(define new-thing/c
  (or/c 'text-box 'line (cons/c 'shape (apply or/c shapes))
        (list/c 'table size/c size/c)                                                            ; columns, rows
        (list/c 'picture bytes? (cons/c exact-positive-integer? exact-positive-integer?))))      ; a file's bytes, and how many pixels wide and high
;; Where it is among the elements of the spTree, and its id there, by which it is found when others have come or gone since.
(define thing/c (cons/c exact-nonnegative-integer? (or/c #f string?)))
(provide
 (contract-out
  [new-thing/c flat-contract?] [thing/c contract?]
  [most-cells exact-positive-integer?]
  [with-slide-thing (-> presentation? string? new-thing/c presentation?)]                         ; in the middle of the slide, on top of all
  [last-thing-place (-> presentation? string? (list/c exact-nonnegative-integer?))]              ; of the one on top
  ;; For paste.rkt: a slide's spTree, the thing in it, all ids in an element, and a corner where nothing else has its own, in the file's units.
  [slide-tree (-> office-file? string? x?)]
  [find-thing (-> x? thing/c x?)]
  [ids-in (-> x? (listof string?))]
  [free-corner (-> x? real? real? real? real? (values real? real?))]
  [without-slide-thing (-> presentation? string? thing/c presentation?)]
  [with-slide-thing-order (-> presentation? string? thing/c (or/c 'front 'back 'forward 'backward) presentation?)]))

;; ---- what stands on a slide -------------------------------------------------------------------------

(define (drawn? e) (not (member (local-name e) '("nvGrpSpPr" "grpSpPr" "extLst"))))
(define (find-thing tree thing)
  (define all (x-elements tree))
  (define there (and (< (car thing) (length all)) (list-ref all (car thing))))
  (define (its? e) (and (drawn? e) (equal? (thing-id e) (cdr thing))))
  (define same (filter its? all))
  (cond [(and there (its? there)) there]
        [(and (cdr thing) (= (length same) 1)) (car same)]
        [else (raise-user-error moved-on)]))
;; The kids of the spTree with these in the places of those that are drawn.
(define (redrawn tree new)
  (struct-copy x tree [kids (let on ([ks (x-kids tree)] [new new])
                              (cond [(null? ks) '()]
                                    [(and (x? (car ks)) (drawn? (car ks))) (cons (car new) (on (cdr ks) (cdr new)))]
                                    [else (cons (car ks) (on (cdr ks) new))]))]))

(define (with-slide-thing-order p slide thing to)
  (void (place-of p slide))
  (in-turn p
           (slide-tree-changed
            slide
            (lambda (_root tree)
              (define all (filter drawn? (x-elements tree)))
              (define e (find-thing tree thing))
              (define at (index-of all e eq?))
              (define-values (before after) (split-at (remq e all) (max 0 (min (sub1 (length all)) (case to [(front) (sub1 (length all))] [(back) 0] [(forward) (add1 at)] [else (sub1 at)])))))
              (redrawn tree (append before (list e) after))))))

(define (slide-tree f slide) (or (first-named (first-named (root-of f slide) "cSld") "spTree") (raise-user-error moved-on)))
(define (last-thing-place p slide)
  (define all (x-elements (slide-tree (presentation-office p) slide)))
  (list (last (indexes-where all drawn?))))

(define (without-slide-thing p slide thing)
  (void (place-of p slide))
  (in-turn-within p slide
                  (lambda (f)
                    (define e (find-thing (slide-tree f slide) thing))
                    (define ids (filter values (let ids ([e e]) (append (if (string=? (local-name e) "cNvPr") (list (x-attr e 'id)) '()) (append-map ids (x-elements e))))))
                    (hash slide
                          (changed f slide
                                   (lambda (root)
                                     (define left (tree-changed root (lambda (tree)
                                                                       (define its (find-thing tree thing))
                                                                       (unglued (struct-copy x tree [kids (remq its (x-kids tree))]) ids))))
                                     (define timing (first-named left "timing"))
                                     (define still (and timing (without-effects timing ids)))
                                     (struct-copy x left [kids (filter values (map (lambda (k) (if (and timing (eq? k timing)) still k)) (x-kids left)))])))))
                  without-summary))
;; A line that was tied to it is no longer.
(define (unglued tree ids) (without-elements tree (lambda (k) (and (member (local-name k) '("stCxn" "endCxn")) (member (x-attr k 'id) ids)))))

;; Animations without those of what is gone, or #f when none are left. An element of the timing goes with a part that it cannot be without, and a list with
;; the last that was in it.
(define lists '("childTnLst" "tnLst" "bldLst" "stCondLst" "endCondLst" "prevCondLst" "nextCondLst"))
(define (without-effects e ids)
  (define name (local-name e))
  (cond
    [(member (x-attr e 'spid) ids) #f]
    [else
     (define olds (x-elements e))
     (define news (map (lambda (k) (without-effects k ids)) olds))
     (define gone (for/list ([o (in-list olds)] [n (in-list news)] #:unless n) (local-name o)))
     (cond
       [(null? gone) (if (andmap eq? olds news) e (with-kids e olds news))]
       [(if (member name lists) (not (ormap values news)) (pair? (remove* '("bldLst" "endCondLst" "prevCondLst" "nextCondLst") gone))) #f]
       [else (with-kids e olds news)])]))
(define (with-kids e olds news)
  (define new-of (for/hasheq ([o (in-list olds)] [n (in-list news)]) (values o n)))
  (struct-copy x e [kids (filter values (map (lambda (k) (if (x? k) (hash-ref new-of k) k)) (x-kids e)))]))

;; ---- a new one --------------------------------------------------------------------------------------

(define units 12700)         ; in a point
(define (whole v) (number->string (inexact->exact (round v))))
(define-values (line-height row-height cascade) (values 369332 370840 (* 14 units)))      ; the first two as PowerPoint has them, for letters of 18 points
(define table-uri "http://schemas.openxmlformats.org/drawingml/2006/table")
(define table-style "{5C22544A-7EE6-4342-B048-85BDC9FD1C3A}")
(define relations-space "http://schemas.openxmlformats.org/officeDocument/2006/relationships")

(define (with-slide-thing p slide thing)
  (void (place-of p slide))
  (match thing
    [(list 'picture bytes extent)
     (in-turn p (lambda (f) (with-picture-part f slide bytes (lambda (id) (added f slide thing id)))))]
    [_ (in-turn p (lambda (f) (added f slide thing #f)) without-summary)]))

(define (added f slide thing r:id)
  (define size (first-named (root-of f (presentation-name f)) "sldSz"))
  (define-values (wide high) (values (or (number-in size 'cx) 12192000) (or (number-in size 'cy) 6858000)))
  ((slide-tree-changed slide
                       (lambda (root tree)
                         (define-values (w h) (extent-of thing wide high))
                         (define-values (left top) (free-corner tree (/ (- wide w) 2) (/ (- high h) 2) (- wide w) (- high h)))
                         (define id (add1 (for/fold ([n 1]) ([s (in-list (ids-in root))]) (max n (or (string->number s 10) 0)))))
                         (define e (element root thing id left top w h r:id))
                         (define-values (before after) (splitf-at (x-kids tree) (lambda (k) (not (and (x? k) (string=? (local-name k) "extLst"))))))
                         (struct-copy x tree [kids (append before (list e) after)])))
   f))
(define (ids-in e) (append (if (string=? (local-name e) "cNvPr") (list (x-attr e 'id "0")) '()) (append-map ids-in (x-elements e))))

(define (extent-of thing wide high)
  (match thing
    ['text-box (values (/ wide 3) line-height)]
    ['line (values (/ wide 4) 0)]
    [(cons 'shape _) (let ([h (/ high 5)]) (values (* 3/2 h) h))]
    [(list 'table _ rows) (values (* 4/5 wide) (* rows row-height))]
    [(list 'picture _ (cons w h))        ; at 96 pixels an inch, or as much of the slide as there is
     (define by (min 9525 (/ (* 4/5 wide) w) (/ (* 4/5 high) h)))
     (values (* by w) (* by h))]))
;; Where nothing else has its corner, so that a second one does not hide the first.
(define (free-corner tree left top most-left most-top)
  (define taken
    (for/list ([e (in-list (x-elements tree))])
      (define xfrm (or (first-named (or (first-named e "spPr") (first-named e "grpSpPr")) "xfrm") (first-named e "xfrm")))
      (define off (first-named xfrm "off"))
      (and off (cons (or (number-in off 'x) 0) (or (number-in off 'y) 0)))))
  (let on ([left left] [top top])
    (define there? (for/or ([t (in-list taken)]) (and t (< (abs (- (car t) left)) cascade) (< (abs (- (cdr t) top)) cascade))))
    (if (and there? (<= (+ left cascade) most-left) (<= (+ top cascade) most-top)) (on (+ left cascade) (+ top cascade)) (values left top))))

(define (element root thing id left top w h r:id)
  (define a (drawing-names root))
  (define (p name) (string->symbol (regexp-replace #rx"[^:]*$" (symbol->string (x-name root)) name)))
  (define (e name [attrs '()] . kids) (x name attrs kids))
  (define (named kind what . inside) (e (p kind) '() (e (p "cNvPr") `((id . ,(number->string id)) (name . ,(format "~a ~a" what (sub1 id))))) (car inside) (e (p "nvPr"))))
  (define (box name) (e name '() (e (a "off") `((x . ,(whole left)) (y . ,(whole top)))) (e (a "ext") `((cx . ,(whole w)) (cy . ,(whole h))))))
  (define (form prst) (e (a "prstGeom") `((prst . ,prst)) (e (a "avLst"))))
  (define (color name . kids) (x (a "schemeClr") `((val . ,name)) kids))
  (define (style line line-color fill words)
    (e (p "style") '() (e (a "lnRef") `((idx . ,line)) line-color) (e (a "fillRef") `((idx . ,fill)) (color "accent1")) (e (a "effectRef") '((idx . "0")) (color "accent1"))
       (e (a "fontRef") '((idx . "minor")) (color words))))
  (define (empty-words name body-attrs said . inside)
    (e name '() (x (a "bodyPr") body-attrs inside) (e (a "lstStyle")) (x (a "p") '() said)))
  (match thing
    ['text-box
     (e (p "sp") '() (named "nvSpPr" "TextBox" (e (p "cNvSpPr") '((txBox . "1")))) (e (p "spPr") '() (box (a "xfrm")) (form "rect") (e (a "noFill")))
        (empty-words (p "txBody") '((wrap . "square") (rtlCol . "0")) '() (e (a "spAutoFit"))))]
    [(cons 'shape prst)
     (e (p "sp") '() (named "nvSpPr" "Shape" (e (p "cNvSpPr"))) (e (p "spPr") '() (box (a "xfrm")) (form prst))
        (style "2" (color "accent1" (e (a "shade") '((val . "50000")))) "1" "lt1")
        (empty-words (p "txBody") '((rtlCol . "0") (anchor . "ctr")) (list (e (a "pPr") '((algn . "ctr"))))))]
    ['line
     (e (p "cxnSp") '() (named "nvCxnSpPr" "Line" (e (p "cNvCxnSpPr"))) (e (p "spPr") '() (box (a "xfrm")) (form "line")) (style "1" (color "accent1") "0" "tx1"))]
    [(list 'table columns rows)
     (define-values (each-w each-h) (values (quotient (inexact->exact (round w)) columns) row-height))
     (e (p "graphicFrame") '() (named "nvGraphicFramePr" "Table" (e (p "cNvGraphicFramePr") '() (e (a "graphicFrameLocks") '((noGrp . "1"))))) (box (p "xfrm"))
        (e (a "graphic") '()
           (e (a "graphicData") `((uri . ,table-uri))
              (x (a "tbl") '()
                 (list* (e (a "tblPr") '((firstRow . "1") (bandRow . "1")) (e (a "tableStyleId") '() table-style))
                        (x (a "tblGrid") '() (for/list ([_ (in-range columns)]) (e (a "gridCol") `((w . ,(whole each-w))))))
                        (for/list ([_ (in-range rows)])
                          (x (a "tr") `((h . ,(whole each-h))) (for/list ([_ (in-range columns)]) (e (a "tc") '() (empty-words (a "txBody") '() '()) (e (a "tcPr")))))))))))]
    [(list 'picture _ _)
     (e (p "pic") '() (named "nvPicPr" "Picture" (e (p "cNvPicPr") '() (e (a "picLocks") '((noChangeAspect . "1")))))
        (e (p "blipFill") '()
           (e (a "blip") (if (assq 'xmlns:r (x-attrs root)) `((r:embed . ,r:id)) `((xmlns:r . ,relations-space) (r:embed . ,r:id))))
           (e (a "stretch") '() (e (a "fillRect"))))
        (e (p "spPr") '() (box (a "xfrm")) (form "rect")))]))
