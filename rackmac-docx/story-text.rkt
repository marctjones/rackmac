#lang racket/base
;; A header or a footer as a text with properties, for whoever draws it on a page. It is as text.rkt gives the document itself, with fonts, colours, tables and pictures, but what
;; has a place of its own on the page in Word is put into its lines, since a header of Rally's is a text and nothing beside it:
;;
;; - a paragraph in a frame stands where the frame says, at the left, in the middle or at the right;
;; - so does a picture that floats, beside the words of its paragraph where they leave it room and else above them. One so large that it can only be a
;;   ground for the whole page, such as a watermark, is left out;
;; - the words of text boxes, as Word's own page numbers often are, stand below the rest. Other shapes, which often are only a line or a mark behind the text, are left out.
(require racket/contract/base racket/list racket/string
         "model.rkt" (only-in "objects.rkt" chart-in find-desc has-text-box? named? picture-in) "package.rkt" "sections.rkt" (only-in "styles.rkt" docx-formatting paragraph-format) "text.rkt" "xml.rkt"
         (only-in "ops.rkt" paragraph-length))
(provide (contract-out
          ;; Of the part with this name, on such a page. A paragraph that shows otherwise than it is in the file has 'word-fixed there instead of 'word-paragraph: it cannot be changed
          ;; as text.
          [part-as-text (-> docx? string? page? word-text?)]
          [shown-blocks (-> docx? string? page? list?)]          ; what that is read from
          [blocks-of (-> docx? string? list?)]))                ; what is in it

;; Page numbers that Word put there itself stand in a control that names the gallery they are from. They are read, and written when the header is changed, without it.
(define (blocks-of d name)
  (define (from-gallery? k) (and (x? k) (eq? (x-name k) 'w:sdt) (let ([p (x-kid k 'w:sdtPr)]) (and p (x-kid p 'w:docPartObj) #t))))
  (define (opened kids) (append* (for/list ([k (in-list kids)]) (if (from-gallery? k) (opened (let ([c (x-kid k 'w:sdtContent)]) (if c (x-kids c) '()))) (list k)))))
  (read-story-blocks (opened (x-kids (xdoc-root (package-xdoc (docx-pkg d) name)))) (string-append name ":")))

(define (part-as-text d name page)
  (define all (shown-blocks d name page))
  (define own (make-hash))
  (void (map-paragraphs (lambda (p) (hash-set! own (para-id p) p) (list p)) (blocks-of d name)))
  (define fixed (for/hash ([p (in-list (all-paragraphs all))] #:unless (equal? p (hash-ref own (para-id p) #f))) (values (para-id p) #t)))
  (define t (with-tab-places (docx->text (docx-with-body d all) #:part name) (for*/hash ([p (in-list all)] #:when (para? p) [its (in-value (tabs-to-sides (para-kids p)))] #:when (pair? its)) (values (para-id p) its)) (text-width page)))
  (struct-copy word-text t
    [settings (for/list ([s (in-list (word-text-settings t))])
                (if (and (eq? (third s) 'word-paragraph) (hash-ref fixed (fourth s) #f)) (list (first s) (second s) 'word-fixed (fourth s)) s))]))
(define (shown-blocks d name page)
  (define formatting (docx-formatting d))
  (define blocks (blocks-of d name))
  (define own
    (map-paragraphs
     (lambda (p) (if (memq p blocks) (with-floating (as-framed p) (align-of formatting p) page) (list (struct-copy para p [kids (car (without-floating (para-kids p) page))]))))
     blocks))
  (define boxed
    (append* (for/list ([box (in-list (text-boxes (xdoc-root (package-xdoc (docx-pkg d) name))))] [n (in-naturals)])
               (for/list ([b (in-list (read-story-blocks (x-kids (cdr box)) (format "~a:box~a:" name n)))] #:unless (blank? b))
                 (if (and (para? b) (car box)) (aligned b (car box)) b)))))
  ;; a picture that floats took no line in the file, and the empty ones below it were left for it
  (define left-for-more? (or (pair? boxed) (for/or ([b (in-list blocks)]) (and (para? b) (pair? (cdr (without-floating (para-kids b) page)))))))
  (if left-for-more? (append (reverse (dropf (reverse own) blank?)) boxed) own))
(define (blank? b) (and (para? b) (zero? (paragraph-length b))))

(define (aligned p side)
  (define ppr (or (para-ppr p) (x 'w:pPr '() '())))
  (struct-copy para p [ppr (struct-copy x ppr [kids (append (filter (lambda (k) (not (and (x? k) (eq? (x-name k) 'w:jc)))) (x-kids ppr)) (list (x 'w:jc (list (cons 'w:val side)) '())))])]))
(define (align-of f p) (hash-ref (paragraph-format f p) 'jc #f))
(define (side-named s) (cond [(assoc s '(("center" . "center") ("right" . "right") ("outside" . "right"))) => cdr] [else #f]))

;; ---- frames and text boxes ---------------------------------------------------------------------------------

(define (as-framed p)
  (define frame (and (para-ppr p) (x-kid (para-ppr p) 'w:framePr)))
  (define side (and frame (side-named (x-attr frame 'w:xAlign))))
  (if side (aligned p side) p))
;; The text boxes in an element, each once: (cons side w:txbxContent), side being "center" or "right" when the shape is put there, else #f. A shape may be written
;; twice, the second time for programs that do not know the first way.
(define (text-boxes e [side #f])
  (cond
    [(not (x? e)) '()]
    [(eq? (x-name e) 'w:txbxContent) (list (cons side e))]
    [(eq? (x-name e) 'mc:AlternateContent) (let ([ways (x-elements e)]) (if (pair? ways) (text-boxes (first ways) side) '()))]
    [else (define here (or (side-named (said-side e)) side)) (append-map (lambda (k) (text-boxes k here)) (x-kids e))]))
;; What an element says of where the shape in it is from left to right, in a word, or #f.
(define (said-side e)
  (cond [(eq? (x-name e) 'wp:anchor) (let* ([p (x-kid e 'wp:positionH)] [a (and p (x-kid p 'wp:align))]) (and a (string-trim (x-text a))))]
        [(regexp-match #px"mso-position-horizontal:\\s*([a-z]+)" (or (x-attr e 'style) "")) => second]
        [else #f]))

;; ---- pictures that float -------------------------------------------------------------------------------------

(define drawn '(w:drawing w:pict w:object mc:AlternateContent))
(define (anchor-of e) (find-desc e (lambda (k) (eq? (x-name k) 'wp:anchor))))
(define (style-of e) (let ([s (find-desc e (named? "shape"))]) (or (and s (x-attr s 'style)) "")))
(define (floats? e) (or (and (anchor-of e) #t) (regexp-match? #px"position:\\s*absolute" (style-of e))))
;; As large as this it lies behind the text of the page. In the pixels of picture-in, as `page` is in twips.
(define (ground? found page)
  (define-values (w h) (values (or (second found) 0) (or (third found) 0)))
  (> (* 15 h) (/ (page-height page) 3)))
;; "left", "center" or "right", by what it says or by where its middle is
(define (side-of e found page)
  (define anchor (anchor-of e))
  (define said (or (and anchor (said-side anchor)) (let ([s (find-desc e (named? "shape"))]) (and s (said-side s)))))
  (define position (and anchor (x-kid anchor 'wp:positionH)))
  (define offset
    (cond [position (let ([o (x-kid position 'wp:posOffset)]) (and o (let ([n (string->number (string-trim (x-text o)) 10)]) (and n (/ n 635)))))]
          [(regexp-match #px"margin-left:\\s*(-?[0-9]+(?:[.][0-9]+)?)pt" (style-of e)) => (lambda (m) (* 20 (string->number (second m) 10 'number-or-false 'decimal-as-exact)))]
          [else #f]))
  (cond
    [(and said (member said '("left" "inside" "center" "right" "outside"))) (or (side-named said) "left")]
    [offset
     (define from (if (and position (equal? (x-attr position 'relativeFrom) "page")) (- offset (page-left page)) offset))
     (define middle (/ (+ from (/ (* 15 (or (second found) 0)) 2)) (max 1 (text-width page))))
     (cond [(< middle 3/8) "left"] [(<= middle 5/8) "center"] [else "right"])]
    [else "left"]))

;; -> (cons kids floating): the kids without the shapes that are left out and the pictures that float, and those: (cons side run) each
(define (without-floating kids page)
  (define floating '())
  (define (kept kids) (filter values (map kept-of kids)))
  (define (kept-of k)
    (cond
      [(run? k)
       (define items (filter values (for/list ([i (in-list (run-items k))]) (if (and (x? i) (memq (x-name i) drawn)) (shown i k) i))))
       (if (and (null? items) (pair? (run-items k))) #f (struct-copy run k [items items]))]
      [(rev? k) (struct-copy rev k [kids (kept (rev-kids k))])]
      [(wrap? k) (struct-copy wrap k [kids (kept (wrap-kids k))])]
      [else k]))
  (define (shown i r)
    (define found (picture-in i))
    (cond [(or (has-text-box? i) (not (or found (chart-in i)))) #f]
          [(not (floats? i)) i]
          [(or (not found) (ground? found page)) #f]
          [else (set! floating (cons (cons (side-of i found page) (struct-copy run r [items (list i)])) floating)) #f]))
  (define its (kept kids))
  (cons its (reverse floating)))
;; -> paragraphs
(define (with-floating p align page)
  (define its (without-floating (para-kids p) page))
  (define bare (struct-copy para p [kids (car its)]))
  (define (at side) (for/list ([f (in-list (cdr its))] #:when (equal? (car f) side)) (cdr f)))
  (define-values (left middle right) (values (at "left") (at "center") (at "right")))
  (define (to side runs) (if (null? runs) '() (cons (run '() #f (list (x 'w:ptab (list (cons 'w:relativeTo "margin") (cons 'w:alignment side) (cons 'w:leader "none")) '()))) runs)))
  (define (all-in p) (struct-copy para p [kids (append left (para-kids p) (to "center" middle) (to "right" right))]))
  (cond
    [(null? (cdr its)) (list bare)]
    [(blank? bare)
     (list (cond [(and (null? left) (null? right)) (aligned (struct-copy para bare [kids middle]) "center")]
                 [(and (null? left) (null? middle)) (aligned (struct-copy para bare [kids right]) "right")]
                 [else (aligned (all-in bare) "left")]))]
    [(and (member align '(#f "left" "start" "both")) (not (has-tab? (para-kids bare)))) (list (all-in bare))]
    [else (append (with-floating (struct-copy para p [id (string-append (para-id p) ":floating")] [kids (map cdr (cdr its))]) #f page) (list bare))]))
(define (items-in kids) (append* (for/list ([k (in-list kids)]) (cond [(run? k) (filter x? (run-items k))] [(rev? k) (items-in (rev-kids k))] [(wrap? k) (items-in (wrap-kids k))] [else '()]))))
(define (has-tab? kids) (for/or ([i (in-list (items-in kids))]) (memq (x-name i) '(w:tab w:ptab))))

;; ---- the places for tabs --------------------------------------------------------------------------------------

;; Tabs that go to the middle or to an end of the line whatever its places are: "center" or "right" each
(define (tabs-to-sides kids)
  (for*/list ([i (in-list (items-in kids))] #:when (eq? (x-name i) 'w:ptab) [side (in-value (x-attr i 'w:alignment))] #:when (member side '("center" "right"))) side))
;; Those of the paragraphs in `sided` get their places here. One at the right that is beyond the margin, as that of a header for other paper is, is at the margin, as in Word.
(define (with-tab-places t sided width)
  (define settings (word-text-settings t))
  (define at-breaks (for/list ([s (in-list settings)] #:when (and (eq? (third s) 'word-paragraph) (hash-has-key? sided (fourth s)))) (cons (first s) (hash-ref sided (fourth s)))))
  (define (place side) (list side (if (equal? side "right") width (/ width 2)) "none"))
  (define (within stops)
    (define-values (in out) (partition (lambda (s) (or (not (real? (second s))) (<= (second s) width))) stops))
    (append in (if (for/or ([s (in-list out)]) (member (first s) '("right" "end"))) (list (place "right")) '())))
  (struct-copy word-text t
    [settings
     (sort (append (for/list ([b (in-list at-breaks)]) (list (car b) (add1 (car b)) 'word-tabs (map place (remove-duplicates (cdr b)))))
                   (append* (for/list ([s (in-list settings)])
                              (if (eq? (third s) 'word-tabs)
                                  (for/list ([i (in-range (first s) (second s))] #:unless (assv i at-breaks)) (list i (add1 i) 'word-tabs (within (fourth s))))
                                  (list s)))))
           < #:key first)]))
