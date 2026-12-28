#lang racket/base
;; The colour of a shape and of its line, and how wide the line is. As in edit.rkt, a change makes another presentation of one and raises
;; exn:fail:user, in words for the person, when it cannot be done.
(require racket/contract/base racket/list racket/match "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "change.rkt" "body.rkt" "file.rkt")
(define color/c (or/c 'none (and/c string? #px"^#[0-9a-fA-F]{6}$")))
(define paint/c (or/c (cons/c 'fill color/c) (cons/c 'line color/c) (cons/c 'line-width (and/c real? (between/c 1/4 1584)))))      ; in points, at most as in PowerPoint
(provide
 (contract-out
  [paint/c flat-contract?]
  ;; Which shape, line, picture or cell of a table. A cell has a fill alone, and a line and a picture have no fill.
  [with-slide-paint (-> presentation? string? (listof exact-nonnegative-integer?) paint/c presentation?)]))

(define (with-slide-paint p slide place change)
  (void (place-of p slide))
  (in-turn-within p slide (slide-tree-changed slide (lambda (root tree) (tree-with-element tree place (lambda (e) (painted e (drawing-names root) change)))))))

(define fills '("noFill" "solidFill" "gradFill" "blipFill" "pattFill" "grpFill"))
(define (named? names) (lambda (k) (and (x? k) (member (local-name k) names) #t)))
(define (painted e a change)
  (define fill? (eq? (car change) 'fill))
  (define kind (local-name e))
  (define (with-look name change-look)
    (define look (first-named e name))
    (and look (struct-copy x e [kids (swap (x-kids e) look (change-look look))])))
  (cond
    [(and fill? (member kind '("cxnSp" "pic"))) (raise-user-error (if (string=? kind "pic") "A picture has no fill color." "A line has no fill color. Choose Line Color instead."))]
    [(member kind '("sp" "cxnSp" "pic"))
     ((if fill? without-ground values)
      (with-look "spPr" (lambda (look) (if fill? (filled look a (cdr change) '("xfrm" "custGeom" "prstGeom")) (lined look a change)))))]
    [(string=? kind "tc")
     (unless fill? (raise-user-error "The lines of a table cannot be changed here."))
     (define its (if (first-named e "tcPr") e (struct-copy x e [kids (append (x-kids e) (list (x (a "tcPr") '() '())))])))
     (define look (first-named its "tcPr"))
     (struct-copy x its [kids (swap (x-kids its) look (filled look a (cdr change) '("lnL" "lnR" "lnT" "lnB" "lnTlToBr" "lnBlToTr" "cell3D")))])]
    [else (raise-user-error "Choose a shape, a line or a cell of a table first.")]))

;; PowerPoint fills a shape that says so with what the slide has there, whatever else it says.
(define (without-ground e) (and e (struct-copy x e [attrs (filter (lambda (a) (not (eq? (car a) 'useBgFill))) (x-attrs e))])))
;; The element with this fill in the place of its own, after what comes before a fill in it.
(define (filled e a color before)
  (define fill (if (eq? color 'none) (x (a "noFill") '() '()) (x (a "solidFill") '() (list (x (a "srgbClr") (list (cons 'val (string-upcase (substring color 1)))) '())))))
  (after e before fill (filter (lambda (k) (not ((named? fills) k))) (x-kids e))))
(define (after e before new kids)
  (define-values (first-ones others) (partition (named? before) kids))
  (struct-copy x e [kids (append first-ones (list new) others)]))

(define (lined look a change)
  (define old (or (first-named look "ln") (x (a "ln") '() '())))
  (define new
    (match change
      [(cons 'line color) (filled old a color '())]
      [(cons _ points) (x-set-attr old 'w (number->string (inexact->exact (round (* 12700 points)))))]))
  (after look `("xfrm" "custGeom" "prstGeom" ,@fills) new (remq old (x-kids look))))
