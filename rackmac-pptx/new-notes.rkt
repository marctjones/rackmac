#lang racket/base
;; The parts that notes need in a file that has none yet (ECMA-376 part 1, 19.3.1.26 and 19.3.1.27): the page they are on, and its master.
(require racket/contract/base racket/list "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "body.rkt")
(provide notes-type notes-master-type
         (contract-out
          [new-part (-> x? xdoc?)]
          [new-notes (-> x? xdoc?)]                            ; like: the root of a part of the file, whose names for the standard's parts it takes
          [new-notes-shape (-> x? x?)]                         ; the one with the words, empty, for a notes page with this root
          [new-notes-master (-> x? xdoc?)]
          [with-notes-master-listed (-> x? string? x?)]))      ; the presentation's root, and the id of its relationship

(define notes-type "application/vnd.openxmlformats-officedocument.presentationml.notesSlide+xml")
(define notes-master-type "application/vnd.openxmlformats-officedocument.presentationml.notesMaster+xml")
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
