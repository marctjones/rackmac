#lang racket/base
;; Parts that a change adds to a file: a slide made from a layout, and what notes need in a file that has none yet, the page they are on and its
;; master (ECMA-376 part 1, 19.3.1.26, 19.3.1.27 and 19.3.1.38).
(require racket/contract/base racket/list "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "body.rkt")
(provide notes-type notes-master-type slide-type
         (contract-out
          [new-part (-> x? xdoc?)]
          ;; From the root of a layout. kept: of the slide it comes after, the shapes with the date, the footer and the slide's number.
          [new-slide (-> x? (listof x?) xdoc?)]
          [placeholder-in (-> x? (or/c #f x?))]                ; the ph of a shape, or #f for one that is no placeholder
          [new-notes (-> x? xdoc?)]                            ; like: the root of a part of the file, whose names for the standard's parts it takes
          [new-notes-shape (-> x? x?)]                         ; the one with the words, empty, for a notes page with this root
          [new-notes-master (-> x? xdoc?)]
          [with-notes-master-listed (-> x? string? x?)]))      ; the presentation's root, and the id of its relationship

(define notes-type "application/vnd.openxmlformats-officedocument.presentationml.notesSlide+xml")
(define notes-master-type "application/vnd.openxmlformats-officedocument.presentationml.notesMaster+xml")
(define slide-type "application/vnd.openxmlformats-officedocument.presentationml.slide+xml")
(define (new-part root) (xdoc 'utf-8 "version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"" "\r\n" '() root '()))

(define (prefix-of root) (cadr (regexp-match #rx"^(.*:|)[^:]*$" (symbol->string (x-name root)))))
(define (own root) (let ([p (prefix-of root)]) (lambda (name) (string->symbol (string-append p name)))))
(define (spaces root) (filter (lambda (a) (regexp-match? #rx"^xmlns" (symbol->string (car a)))) (x-attrs root)))
;; Every space that a part made here uses, also where the root it is like leaves one out.
(define (spaces-with-drawing root)
  (define its (spaces root))
  (define a (string->symbol (regexp-replace #rx":.*$" (symbol->string ((drawing-names root) "x")) "")))
  (define key (string->symbol (format "xmlns:~a" a)))
  (if (assq key its) its (append its (list (cons key "http://schemas.openxmlformats.org/drawingml/2006/main")))))

;; Shapes of any kind have an nvPr in the first of their elements, whose name says the kind.
(define (placeholder-in e)
  (define own (findf (lambda (k) (regexp-match? #rx"^nv" (local-name k))) (x-elements e)))
  (first-named (first-named own "nvPr") "ph"))

(define (tree p a . shapes)
  (x (p "cSld") '() (list (x (p "spTree") '()
                             (list* (x (p "nvGrpSpPr") '() (list (x (p "cNvPr") '((id . "1") (name . "")) '()) (x (p "cNvGrpSpPr") '() '()) (x (p "nvPr") '() '())))
                                    (x (p "grpSpPr") '() '())
                                    shapes)))))
(define (shape p a id name holder locks box #:geometry? [geometry? #f] #:body? [body? #t])
  (x (p "sp") '()
     (append
      (list (x (p "nvSpPr") '() (list (x (p "cNvPr") `((id . ,id) (name . ,name)) '())
                                      (x (p "cNvSpPr") '() (list (x (a "spLocks") locks '())))
                                      (x (p "nvPr") '() (list (x (p "ph") holder '())))))
            (x (p "spPr") '()
               (append (if box
                           (list (x (a "xfrm") '() (list (x (a "off") `((x . ,(first box)) (y . ,(second box))) '()) (x (a "ext") `((cx . ,(third box)) (cy . ,(fourth box))) '()))))
                           '())
                       (if geometry? (list (x (a "prstGeom") '((prst . "rect")) (list (x (a "avLst") '() '())))) '()))))
      (if body? (list (new-body (p "txBody") a)) '()))))
(define picture-locks '((noGrp . "1") (noRot . "1") (noChangeAspect . "1")))

(define (new-notes-shape root) (shape (own root) (drawing-names root) "3" "Notes Placeholder 2" '((type . "body") (idx . "1")) '((noGrp . "1")) #f))
(define (new-notes root)
  (define-values (p a) (values (own root) (drawing-names root)))
  (new-part
   (x (p "notes") (spaces-with-drawing root)
      (list (tree p a (shape p a "2" "Slide Image Placeholder 1" '((type . "sldImg")) picture-locks #f #:body? #f) (new-notes-shape root))
            (x (p "clrMapOvr") '() (list (x (a "masterClrMapping") '() '())))))))

;; ---- a slide ----------------------------------------------------------------------------------------

;; Each placeholder of the layout, empty, where the layout has it. The date, the footer and the number come along where the slide before has them.
(define (new-slide layout kept)
  (define-values (p a) (values (own layout) (drawing-names layout)))
  (define shapes
    (for*/fold ([made '()] #:result (reverse made))
               ([e (in-list (x-elements (first-named (first-named layout "cSld") "spTree")))] [ph (in-value (placeholder-in e))] #:when ph)
      (define type (x-attr ph 'type "obj"))
      (define id (number->string (+ 2 (length made))))
      (define holder (filter (lambda (a) (memq (car a) '(type orient sz idx))) (x-attrs ph)))
      (cond
        [(member type '("dt" "ftr" "sldNum"))
         (define its (findf (lambda (k) (equal? (x-attr (placeholder-in k) 'type) type)) kept))
         (if its (cons (renumbered its id holder) made) made)]
        [else
         (cons (shape p a id (name-of e) holder '((noGrp . "1")) #f #:body? (and (member type '("title" "ctrTitle" "subTitle" "body" "obj" "vertTitle" "vertBody" "vertObj")) #t)) made)])))
  (new-part
   (x (p "sld") (spaces-with-drawing layout)
      (list (apply tree p a shapes)
            (x (p "clrMapOvr") '() (list (x (a "masterClrMapping") '() '())))))))
(define (name-of e)
  (define own (findf (lambda (k) (regexp-match? #rx"^nv" (local-name k))) (x-elements e)))
  (define its (first-named own "cNvPr"))
  (or (and its (x-attr its 'name)) "Placeholder"))
;; The same shape with another number, and as the layout's placeholder of its kind.
(define (renumbered e id holder)
  (struct-copy x e
               [kids (for/list ([k (in-list (x-kids e))])
                       (cond
                         [(not (x? k)) k]
                         [(string=? (local-name k) "cNvPr") (x-set-attr k 'id id)]
                         [(string=? (local-name k) "ph") (struct-copy x k [attrs holder])]
                         [(string=? (local-name k) "txBody") k]
                         [else (renumbered k id holder)]))]))

;; ---- notes ------------------------------------------------------------------------------------------

(define colors
  '((bg1 . "lt1") (tx1 . "dk1") (bg2 . "lt2") (tx2 . "dk2") (accent1 . "accent1") (accent2 . "accent2") (accent3 . "accent3") (accent4 . "accent4")
    (accent5 . "accent5") (accent6 . "accent6") (hlink . "hlink") (folHlink . "folHlink")))
;; A page of 7.5 by 10 inches, with the slide above and the words below.
(define (new-notes-master root)
  (define-values (p a) (values (own root) (drawing-names root)))
  (new-part
   (x (p "notesMaster") (spaces-with-drawing root)
      (list (tree p a
                  (shape p a "2" "Slide Image Placeholder 1" '((type . "sldImg") (idx . "2")) picture-locks '("685800" "1143000" "5486400" "3086100") #:geometry? #t #:body? #f)
                  (shape p a "3" "Notes Placeholder 2" '((type . "body") (sz . "quarter") (idx . "3")) '((noGrp . "1")) '("685800" "4400550" "5486400" "3600450") #:geometry? #t))
            (x (p "clrMap") colors '())))))

(define (with-notes-master-listed root id)
  (define p (own root))
  (define new (x (p "notesMasterIdLst") '() (list (x (p "notesMasterId") `((r:id . ,id)) '()))))
  (define-values (before after)
    (splitf-at (x-kids root) (lambda (k) (or (not (x? k)) (string=? (local-name k) "sldMasterIdLst")))))
  (struct-copy x root [kids (append before (list new) after)]))
