#lang racket/base
;; Pictures from a file's bytes put in a document (docs/WORD-PROCESSOR.md). A place is one of the text that text.rkt gives, where a picture is one character.
(require racket/contract/base racket/list
         "model.rkt" (only-in "objects.rkt" local-name find-desc named? picture-in) "package.rkt" "references.rkt" "sections.rkt" "text.rkt" "xml.rkt" (only-in "ops.rkt" call-with-id-source)
         (only-in (submod "ops.rkt" internals) cut-kids next-id! replace-paragraphs))
(define pixels/c (cons/c exact-positive-integer? exact-positive-integer?))     ; how wide and how high
(provide (contract-out
          ;; about: what it shows, in words, for people who do not see it. It is made smaller where the page has no room for it, and never larger.
          [with-picture (-> docx? exact-nonnegative-integer? bytes? pixels/c string? track/c docx?)]
          ;; The picture at a place gets this width, in pixels, and keeps its shape. / It says this of itself, "" for nothing.
          [with-picture-width (-> docx? exact-nonnegative-integer? (and/c rational? (>/c 0)) docx?)]
          [with-picture-description (-> docx? exact-nonnegative-integer? string? docx?)]
          ;; for headers.rkt. The document with the bytes as a part that the part of this name refers to, and the reference's id.
          [with-picture-part (-> docx? string? bytes? (values docx? string?))]
          [picture-of (-> para? (or/c #f list?))] [with-picture-of (-> para? (-> x? x?) para?)] [given-width (-> (and/c rational? (>/c 0)) (-> x? x?))] [given-description (-> string? (-> x? x?))]
          ;; most-wide, most-high: in twips
          [picture-run (->* (string? pixels/c #:most-wide (>/c 0) #:most-high (>/c 0)) (#:about string? #:look (or/c #f x?)) run?)]))

(define (cannot why) (raise-user-error why))
(define (kind-of-picture bytes)      ; -> the end of its name and its type
  (cond [(regexp-match? #rx#"^\211PNG\r\n\32\n" bytes) (values "png" "image/png")]
        [(regexp-match? #rx#"^\377\330\377" bytes) (values "jpeg" "image/jpeg")]
        [(regexp-match? #rx#"^GIF8[79]a" bytes) (values "gif" "image/gif")]
        [(regexp-match? #rx#"^BM" bytes) (values "bmp" "image/bmp")]
        [else (cannot "Only PNG, JPEG, GIF and BMP pictures can be put in a document.")]))
(define relationship "http://schemas.openxmlformats.org/officeDocument/2006/relationships")

(define (with-picture-part d name bytes)
  (define-values (end type) (kind-of-picture bytes))
  (define folder (cadr (regexp-match #rx"^(.*/|)[^/]*$" (docx-main d))))
  (define media (for*/first ([n (in-naturals 1)] [m (in-value (format "~amedia/image~a.~a" folder n end))] #:unless (package-ref (docx-pkg d) m)) m))
  (define-values (pk id) (package-with-new-part (docx-pkg d) name media bytes (string-append relationship "/image") type))
  (values (struct-copy docx d [pkg pk]) id))

(define drawing "http://schemas.openxmlformats.org/drawingml/2006/")
(define (picture-run relation pixels #:most-wide most-wide #:most-high most-high #:about [about ""] #:look [look #f])
  (define-values (wide high) (values (* 9525 (car pixels)) (* 9525 (cdr pixels))))       ; in the file's units, 914400 to an inch and 635 to a twip
  (define by (min 1 (/ (* 635 most-high) high) (/ (* 635 most-wide) wide)))
  (define (measure name keys) (x name (map (lambda (k n) (cons k (number->string (max 1 (inexact->exact (round (* by n))))))) keys (list wide high)) '()))
  (define number (number->string (next-id!)))
  (define name (string-append "Picture " number))
  (define said (append (list (cons 'id number) (cons 'name name)) (if (string=? about "") '() (list (cons 'descr about)))))
  (define picture-ns (string-append drawing "picture"))
  (run '() look
    (list
     (x 'w:drawing '()
       (list
        (x 'wp:inline (list (cons 'xmlns:wp (string-append drawing "wordprocessingDrawing")) '(distT . "0") '(distB . "0") '(distL . "0") '(distR . "0"))
          (list
           (measure 'wp:extent '(cx cy))
           (x 'wp:docPr said '())
           (x 'a:graphic (list (cons 'xmlns:a (string-append drawing "main")))
             (list
              (x 'a:graphicData (list (cons 'uri picture-ns))
                (list
                 (x 'pic:pic (list (cons 'xmlns:pic picture-ns))
                   (list
                    (x 'pic:nvPicPr '() (list (x 'pic:cNvPr said '()) (x 'pic:cNvPicPr '() '())))
                    (x 'pic:blipFill '()
                      (list (x 'a:blip (list (cons 'xmlns:r relationship) (cons 'r:embed relation)) '())
                            (x 'a:stretch '() (list (x 'a:fillRect '() '())))))
                    (x 'pic:spPr '()
                      (list (x 'a:xfrm '() (list (x 'a:off '((x . "0") (y . "0")) '()) (measure 'a:ext '(cx cy))))
                            (x 'a:prstGeom '((prst . "rect")) (list (x 'a:avLst '() '()))))))))))))))))))

(define (with-picture d at bytes pixels about track)
  (call-with-id-source d
    (lambda ()
      (define place (place-in d at))
      (define pages (docx-pages d))
      (define breaks (for/sum ([s (in-list (word-text-settings (docx->text d)))] #:when (and (eq? (third s) 'word-section) (<= (second s) at))) (- (second s) (first s))))
      (define its (list-ref pages (min breaks (sub1 (length pages)))))
      (define (room . lengths) (max 720 (apply - lengths)))
      (define-values (new id) (with-picture-part d (docx-main d) bytes))
      (put-in new place
              (lambda (look)
                (list (picture-run id pixels #:about about #:look look
                                   #:most-wide (room (page-width its) (page-left its) (page-right its))
                                   ;; with a line of words above or below it
                                   #:most-high (room (page-height its) (page-top its) (page-bottom its) 720))))
              track))))

;; ---- a picture that is there -----------------------------------------------------------------------------

(define (with-picture-width d at wide) (with-drawing d at (given-width wide)))
(define (with-picture-description d at about) (with-drawing d at (given-description about)))

;; Each: w:drawing -> w:drawing.
(define ((given-width wide) drawing)
  (define its (picture-in drawing))
  (define data (find-desc drawing (named? "graphicData")))
  (unless (and (second its) (third its) data (equal? (map local-name (x-elements data)) '("pic"))) (cannot "The size of this picture cannot be changed here."))
  (define by (/ wide (second its)))
  (define (scaled e names)
    (struct-copy x e [attrs (for/list ([a (in-list (x-attrs e))])
                              (define n (and (memq (car a) names) (string->number (cdr a) 10)))
                              (if n (cons (car a) (number->string (max 1 (inexact->exact (round (* by n)))))) a))]))
  (define (within e change) (struct-copy x e [kids (filter values (map (lambda (k) (if (x? k) (change k) k)) (x-kids e)))]))
  ;; both sizes grow by the same, so that a picture that is turned stays right
  (define (frame e)
    (case (local-name e)
      [("extent") (scaled e '(cx cy))]
      [("sizeRelH" "sizeRelV") #f]                  ; a size as a part of the page's, which would count for more
      [("graphic" "graphicData" "pic" "spPr" "xfrm") (within e frame)]
      [("ext") (scaled e '(cx cy))]
      [else e]))
  (within drawing (lambda (e) (within e frame))))
(define ((given-description about) drawing)
  (define (said e)
    (define others (filter (lambda (a) (not (eq? (car a) 'descr))) (x-attrs e)))
    (struct-copy x e [attrs (if (string=? about "") others (append others (list (cons 'descr about))))]))
  ;; one that is marked as only an ornament is passed over by what reads aloud
  (define (ornament? k) (and (x? k) (equal? (local-name k) "extLst") (find-desc k (named? "decorative")) #t))
  (let look ([e drawing])
    (case (local-name e)
      [("docPr") (let ([new (said e)]) (if (string=? about "") new (struct-copy x new [kids (filter (lambda (k) (not (ornament? k))) (x-kids e))])))]
      [("cNvPr") (said e)]
      [else (struct-copy x e [kids (map (lambda (k) (if (x? k) (look k) k)) (x-kids e))])])))

;; The first picture in a paragraph, for headers.rkt: as picture-in gives it, or #f; and the paragraph with that one changed.
(define (picture-of p) (let ([drawing (first-drawing (para-kids p) picture-in)]) (and drawing (picture-in drawing))))
(define (with-picture-of p change)
  (define drawing (first-drawing (para-kids p) picture-in))
  (if (and drawing (eq? (x-name drawing) 'w:drawing))
      (struct-copy para p [kids (map (lambda (k) (replaced k drawing change)) (para-kids p))])
      (cannot "This picture is kept in a way that Rackmac cannot change.")))

;; The document with the w:drawing of the picture at a place changed.
(define (with-drawing d at change)
  (define settings (filter (lambda (s) (and (<= (first s) at) (< at (second s)))) (word-text-settings (docx->text d))))
  (define its (for/first ([s (in-list settings)] #:when (and (eq? (third s) 'word-object) (eq? (first (fourth s)) 'image))) (third (fourth s))))
  (unless (and (list? its) (not (findf (lambda (s) (eq? (third s) 'deleted)) settings))) (cannot "There is no picture here that can be changed."))
  (define place (place-in d at))
  (define (this? e) (and (eq? (x-name e) 'w:drawing) (let ([found (picture-in e)]) (and found (equal? (rest found) (take (rest its) 3))))))
  (define changed? #f)
  (define new
    (docx-with-body d
      (replace-paragraphs (docx-body d)
        (hash (car place)
              (lambda (p)
                (define-values (_before after _split?) (cut-kids (para-kids p) '() (cdr place) #:any-depth? #t))
                (define wanted (first-drawing after this?))
                (if wanted (struct-copy para p [kids (map (lambda (k) (replaced k wanted (lambda (e) (set! changed? #t) (change e)))) (para-kids p))]) p))))))
  (unless changed? (cannot "This picture is kept in a way that Rackmac cannot change."))
  new)

(define (kids-of k) (cond [(run? k) (run-items k)] [(rev? k) (rev-kids k)] [(wrap? k) (wrap-kids k)] [(x? k) (x-kids k)] [else '()]))
(define (first-drawing kids this?) (for/or ([k (in-list kids)]) (if (and (x? k) (this? k)) k (first-drawing (kids-of k) this?))))
;; k with this very element in it changed
(define (replaced k element change)
  (define (all kids) (map (lambda (k) (replaced k element change)) kids))
  (cond [(eq? k element) (change k)]
        [(run? k) (struct-copy run k [items (all (run-items k))])]
        [(rev? k) (struct-copy rev k [kids (all (rev-kids k))])]
        [(wrap? k) (struct-copy wrap k [kids (all (wrap-kids k))])]
        [(x? k) (struct-copy x k [kids (all (x-kids k))])]
        [else k]))
