#lang racket/base
;; What a person changes about a thing on a slide other than its words: where it is and how large, and which picture it shows. As in edit.rkt, a change
;; makes another presentation of one and raises exn:fail:user, in words for the person, when it cannot be done.
(require racket/contract/base racket/list
         "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" (only-in "../rackmac-docx/drawing-colors.rkt" emu number-in)
         (only-in "../rackmac-slides/main.rkt" rect rect-h rect-w rect-x rect-y rect?)
         "body.rkt" "change.rkt" "file.rkt" (only-in "main.rkt" movable-box movable-degrees movable-flip-h? movable-flip-v? movable-place movable?))
(define place/c (listof exact-nonnegative-integer?))
(provide
 (contract-out
  ;; Puts it in another box, in points. It is as the reader gave it.
  [with-slide-box (-> presentation? string? movable? rect? presentation?)]
  ;; Shows another picture there: a file's bytes, PNG, JPEG, GIF or BMP, and how many pixels wide and high it is. It is as large as fits in the box, which is
  ;; what the reader gave, with its own form and in the middle.
  [with-slide-picture (-> presentation? string? place/c bytes? (cons/c exact-positive-integer? exact-positive-integer?) rect? presentation?)]))

(define units 12700)         ; in a point
(define (whole v) (number->string (inexact->exact (round v))))
(define (near? a b) (< (abs (- a b)) 1/100))
(define (one-of e name) (first-named e name))
(define (changed-kid e name change) (let ([k (one-of e name)]) (if k (struct-copy x e [kids (swap (x-kids e) k (change k))]) e)))

;; ---- where it is ------------------------------------------------------------------------------------

(define (with-slide-box p slide m box)
  (void (place-of p slide))
  (if (equal? box (movable-box m))
      p
      (in-turn p (slide-tree-changed slide (lambda (root tree) (tree-with-element tree (movable-place m) (lambda (e) (boxed root e m box))))))))

;; The element with its box another, or #f when it is not where it was.
(define (boxed root e m box)
  (define-values (holder old) (holder-of e))
  (define was (movable-box m))
  (define (same? name x-key y-key a b) (let ([k (one-of old name)]) (and k (near? (or (emu k x-key) 0) a) (near? (or (emu k y-key) 0) b))))
  (define there? (or (not old) (not (one-of old "off")) (and (same? "off" 'x 'y (rect-x was) (rect-y was)) (same? "ext" 'cx 'cy (rect-w was) (rect-h was)))))
  (and there? (or holder old)
       (let* ([new (with-box root old m box (string=? (local-name e) "grpSp"))]
              [e (if holder
                     (struct-copy x e [kids (swap (x-kids e) holder (if old (struct-copy x holder [kids (swap (x-kids holder) old new)]) (struct-copy x holder [kids (cons new (x-kids holder))])))])
                     (struct-copy x e [kids (swap (x-kids e) old new)]))])
         (case (local-name e)
           [("cxnSp") (unglued e)]
           [("graphicFrame") (insides-boxed e was box new)]
           [else e]))))
;; The element that has the xfrm in it, or #f where e has it itself, and the xfrm, or #f where it has none of its own.
(define (holder-of e)
  (if (string=? (local-name e) "graphicFrame")
      (values #f (one-of e "xfrm"))
      (let ([holder (or (one-of e "spPr") (one-of e "grpSpPr"))]) (values holder (one-of holder "xfrm")))))

;; Lengths that stay are not written anew, so that nothing moves by what rounding makes of it.
(define (with-box root old m box group?)
  (define was (movable-box m))
  (define-values (x-moved? sized?)
    (values (not (and (= (rect-x box) (rect-x was)) (= (rect-y box) (rect-y was)))) (not (and (= (rect-w box) (rect-w was)) (= (rect-h box) (rect-h was))))))
  (define drawing (drawing-names root))
  (define (part name keys a b) (x (drawing name) (list (cons (car keys) (whole (* units a))) (cons (cadr keys) (whole (* units b)))) '()))
  (define off (part "off" '(x y) (rect-x box) (rect-y box)))
  (define ext (part "ext" '(cx cy) (rect-w box) (rect-h box)))
  (cond
    [(and old (one-of old "off") (one-of old "ext"))
     (define at (if x-moved? (struct-copy x old [kids (swap (x-kids old) (one-of old "off") off)]) old))
     (define its (if sized? (struct-copy x at [kids (swap (x-kids at) (one-of at "ext") ext)]) at))
     ;; a group without a measure for what is in it had that of its box
     (if (and group? (not (one-of old "chOff")))
         (struct-copy x its [kids (append (x-kids its) (list (part "chOff" '(x y) (rect-x was) (rect-y was)) (part "chExt" '(cx cy) (rect-w was) (rect-h was))))])
         its)]
    [else
     (define turned (inexact->exact (round (* 60000 (movable-degrees m)))))
     (x (if old (x-name old) (drawing "xfrm"))
        (append (if (zero? turned) '() (list (cons 'rot (number->string turned))))
                (if (movable-flip-h? m) '((flipH . "1")) '()) (if (movable-flip-v? m) '((flipV . "1")) '()))
        (list off ext))]))

;; A line that was tied to two shapes is where a person puts it, and no longer goes with them.
(define (unglued e) (without-elements e (lambda (k) (member (local-name k) '("stCxn" "endCxn")))))

;; A table is as large as its columns and rows, and an object of another program has a picture with a box of its own.
(define (insides-boxed e was box new)
  (define-values (across down) (values (if (positive? (rect-w was)) (/ (rect-w box) (rect-w was)) 1) (if (positive? (rect-h was)) (/ (rect-h box) (rect-h was)) 1)))
  (define (scaled k key by) (let ([n (number-in k key)]) (if (and n (not (= by 1))) (x-set-attr k key (whole (* by n))) k)))
  (define (walk k)
    (cond
      [(not (x? k)) k]
      [else
       (case (local-name k)
         [("gridCol") (scaled k 'w across)]
         [("tr") (scaled k 'h down)]
         [("tblGrid" "tbl" "graphic" "graphicData" "AlternateContent" "Choice" "Fallback" "oleObj") (struct-copy x k [kids (map walk (x-kids k))])]
         [("pic") (changed-kid k "spPr" (lambda (look) (changed-kid look "xfrm" (lambda (old) (struct-copy x old [kids (for/list ([o (in-list (x-kids old))]) (or (and (x? o) (one-of new (local-name o))) o))])))))]
         [else k])]))
  (changed-kid e "graphic" walk))

;; ---- a picture --------------------------------------------------------------------------------------

(define (kind-of bytes)      ; -> the end of its name and its type
  (cond [(regexp-match? #rx#"^\211PNG\r\n\32\n" bytes) '("png" . "image/png")]
        [(regexp-match? #rx#"^\377\330\377" bytes) '("jpeg" . "image/jpeg")]
        [(regexp-match? #rx#"^GIF8[79]a" bytes) '("gif" . "image/gif")]
        [(regexp-match? #rx#"^BM" bytes) '("bmp" . "image/bmp")]
        [else (raise-user-error "Only PNG, JPEG, GIF and BMP pictures can be put on a slide.")]))
(define most-picture (* 64 1024 1024))

(define (with-slide-picture p slide place bytes extent box)
  (void (place-of p slide))
  (define kind (kind-of bytes))
  (when (> (bytes-length bytes) most-picture) (raise-user-error "This picture is too large to be put on a slide."))
  (define old-relations '())        ; the ids that the picture of before went by
  (define old-parts '())
  (define new
    (in-turn p
             (lambda (f)
               (define its-layout (or (relationship-of-type f slide "slideLayout") (raise-user-error moved-on)))
               (define media (free-name f (resolve-target (presentation-name f) (string-append "media/image1." (car kind)))))
               (define-values (relations id) (with-relationship f slide (string-append (type-base its-layout) "image") media))
               (define parts
                 ((slide-tree-changed slide
                                      (lambda (root tree)
                                        (tree-with-element tree place
                                                           (lambda (e)
                                                             (and (string=? (local-name e) "pic") (one-of e "blipFill")
                                                                  (begin (set! old-relations (used-in (one-of (one-of e "blipFill") "blip")))
                                                                         (with-blip root e id extent box)))))))
                  f))
               (hash-set* parts media bytes (relations-name slide) relations
                          types-name (with-types f (list (cons media (if (equal? (content-type f media) (cdr kind)) #f (cdr kind)))))))
             (lambda (f)
               (define still (used-in (root-of f slide)))
               (define gone (remove* still old-relations))
               (define rs (filter (lambda (r) (member (x-attr r 'Id) gone)) (relationships f slide)))
               (set! old-parts (for/list ([r (in-list rs)] #:unless (outside? r)) (named-by slide r)))
               (if (null? rs) (hash) (hash (relations-name slide) (changed f (relations-name slide) (lambda (root) (without-elements root (lambda (k) (member (x-attr k 'Id) gone))))))))))
  (apply in-turn new (map without-what-only (remove-duplicates old-parts))))
;; The ids of the relationships that an element and all in it name.
(define (used-in e)
  (if e (append (for/list ([a (in-list (x-attrs e))] #:when (regexp-match? #rx"^r:" (symbol->string (car a)))) (cdr a)) (append-map used-in (x-elements e))) '()))

;; What was said of the old picture, how it was cut and coloured, and the words for who does not see it, go with it.
(define (with-blip root e id extent box)
  (define a (drawing-names root))
  (define fill (one-of e "blipFill"))
  (define new-fill (x (x-name fill) (x-attrs fill) (list (x (a "blip") `((r:embed . ,id)) '()) (x (a "stretch") '() (list (x (a "fillRect") '() '()))))))
  (define its-look (or (one-of e "spPr") (raise-user-error moved-on)))
  (define old (one-of its-look "xfrm"))
  (define-values (off ext) (values (one-of old "off") (one-of old "ext")))
  (define-values (left top w h)       ; in the file's units; inside a group they are those of the group
    (if (and off ext)
        (values (or (number-in off 'x) 0) (or (number-in off 'y) 0) (or (number-in ext 'cx) 0) (or (number-in ext 'cy) 0))
        (values (* units (rect-x box)) (* units (rect-y box)) (* units (rect-w box)) (* units (rect-h box)))))
  (define by (min (/ w (car extent)) (/ h (cdr extent))))
  (define-values (new-w new-h) (values (* by (car extent)) (* by (cdr extent))))
  (define new-xfrm
    (x (if old (x-name old) (a "xfrm")) (if old (x-attrs old) '())
       (list (x (a "off") `((x . ,(whole (+ left (/ (- w new-w) 2)))) (y . ,(whole (+ top (/ (- h new-h) 2))))) '())
             (x (a "ext") `((cx . ,(whole new-w)) (cy . ,(whole new-h))) '()))))
  (define new-look (struct-copy x its-look [kids (if old (swap (x-kids its-look) old new-xfrm) (cons new-xfrm (x-kids its-look)))]))
  (struct-copy x e [kids (for/list ([k (in-list (x-kids e))])
                             (cond [(eq? k fill) new-fill] [(eq? k its-look) new-look]
                                   [(and (x? k) (regexp-match? #rx"^nv" (local-name k))) (changed-kid k "cNvPr" (lambda (n) (x-remove-attr (x-remove-attr n 'descr) 'title)))]
                                   [else k]))]))
