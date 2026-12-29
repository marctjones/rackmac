#lang racket/base
;; An OpenDocument presentation as a value, and what a person changes in it: the words on a slide, its notes, what stands where, how words look, and which slides there are, in which
;; order (docs/OPEN-DOCUMENT.md, section 6). It is the file as it was read and beside it the tree of its content.xml as it is now, so a change makes a new value, shares all that is
;; the same with the old one, and is taken back by putting the old tree back. A file without changes is written as it was read.
;;
;; A change raises exn:fail:user, in words for the person, when it cannot be done. Whoever asks says what was there, since the slide may have changed since it was read.
(require racket/contract/base racket/list racket/string
         (only-in "../rackmac-docx/author-marks.rkt" asks-for-reading) "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" (only-in "../rackmac-flow/main.rkt" cell-attrs flow-doc-blocks row-cells table-rows) "../rackmac-slides/main.rkt"
         (only-in "../rackmac-pptx/main.rkt" movable? movable-box movable-place paragraph-look-stretches)
         (only-in "../rackmac-pptx/look.rkt" next-size size-before) "file-settings.rkt" "package.rkt" "slide-places.rkt" "slide-text.rkt" "slides.rkt" (only-in "styles.rkt" points) "write.rkt")
(define place/c (listof exact-nonnegative-integer?))
(define thing/c (cons/c exact-nonnegative-integer? (or/c #f string?)))
(define range/c (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))
(provide
 (contract-out
  [odf-slides? (-> any/c boolean?)]
  [open-odf-slides (-> bytes? odf-slides?)]                               ; or exn:fail:user
  [odf-slides-bytes (-> odf-slides? bytes?)]                              ; the file; it takes its time when there are changes
  [odf-slides-names (-> odf-slides? (listof string?))]                    ; what the slides go by, in order
  [odf-slides-asks (-> odf-slides? (listof string?))]                     ; what its author asks of others, in sentences
  [odf-slides-signed? (-> odf-slides? boolean?)]                          ; a changed one is written without its signature
  [read-slides-of (->* (odf-slides?) (#:only (or/c #f string?)) slides-view?)]
  [odf-slides-same? (-> odf-slides? odf-slides? boolean?)]
  ;; What leads from one to another of the same file, and that done: -> the other, and what leads back.
  [odf-slides-difference (-> odf-slides? odf-slides? odf-difference?)]
  [odf-slides-apply (-> odf-difference? odf-slides? (values odf-slides? odf-difference?))]
  [odf-difference? (-> any/c boolean?)]
  ;; Slides go by their names here, and what is on them by its place (slide-places.rkt) or, as a whole, as things-on has it.
  [odf-words (-> odf-slides? string? place/c (or/c #f string?))]
  [with-odf-words (->* (odf-slides? string? place/c string? string?) (#:above (or/c #f exact-nonnegative-integer?)) odf-slides?)]
  [with-odf-notes (-> odf-slides? string? string? string? odf-slides?)]
  [with-odf-look (-> odf-slides? string? place/c (or/c #f string?) range/c any/c odf-slides?)]     ; change: as rackmac-pptx/look.rkt has it, but for lists
  [with-odf-box (-> odf-slides? string? movable? rect? odf-slides?)]
  [with-odf-text-box (-> odf-slides? string? odf-slides?)]
  [with-odf-picture (-> odf-slides? string? bytes? (cons/c exact-positive-integer? exact-positive-integer?) odf-slides?)]
  [odf-last-place (-> odf-slides? string? (list/c exact-nonnegative-integer?))]
  [without-odf-thing (-> odf-slides? string? thing/c odf-slides?)]
  [with-odf-thing-order (-> odf-slides? string? thing/c (or/c 'front 'back 'forward 'backward) odf-slides?)]
  [with-odf-copy (-> odf-slides? string? odf-slides? string? thing/c odf-slides?)]
  [with-odf-slide-added (-> odf-slides? (or/c #f string?) odf-slides?)]   ; empty, after that one or, with #f, at the end
  [with-odf-slide-moved (-> odf-slides? string? exact-nonnegative-integer? odf-slides?)]
  [with-odf-slide-copied (-> odf-slides? string? odf-slides?)]
  [without-odf-slide (-> odf-slides? string? odf-slides?)]))

;; first: the tree as it was read. new: name -> the bytes of a picture that was put in.
(struct odf-slides (file first root new)
  #:property prop:equal+hash
  (list (lambda (a b _equal) (odf-slides-same? a b)) (lambda (p _hash) (eq-hash-code (odf-slides-root p))) (lambda (p _hash) (eq-hash-code (odf-slides-file p)))))
(struct odf-difference (root new))
(define moved-on "The slides have changed since. Try it again.")
(define (gone) (raise-user-error moved-on))

(define (open-odf-slides bytes)
  (define its (bytes->immutable-bytes bytes))
  (define root (office-tree (open-odf its 'slides) "content.xml" content-most))
  (unless (element root 'office:body 'office:presentation) (refuse-file "it has no slides."))
  (odf-slides its root root (hash)))
(define (odf-slides-same? a b) (and (eq? (odf-slides-file a) (odf-slides-file b)) (eq? (odf-slides-root a) (odf-slides-root b))))
(define (odf-slides-difference _from to) (odf-difference (odf-slides-root to) (odf-slides-new to)))
(define (odf-slides-apply d p)
  (define next (struct-copy odf-slides p [root (odf-difference-root d)] [new (odf-difference-new d)]))
  (values next (odf-slides-difference next p)))
(define (untouched? p) (eq? (odf-slides-root p) (odf-slides-first p)))
(define (signature? name) (string=? name "META-INF/documentsignatures.xml"))
(define (odf-slides-signed? p) (and (untouched? p) (ormap signature? (office-part-names (open-odf (odf-slides-file p) 'slides)))))
(define (odf-slides-asks p) (if (recommends-reading? (open-odf (odf-slides-file p) 'slides)) (list asks-for-reading) '()))
(define (odf-slides-names p) (page-keys (pages-in (odf-slides-root p))))

;; Pictures that were just put in are not in the file yet.
(define (read-slides-of p #:only [only #f])
  (read-odf-slides (if (hash-empty? (odf-slides-new p)) (odf-slides-file p) (odf-slides-bytes p)) #:content (odf-slides-root p) #:only only))

;; ---- the file ---------------------------------------------------------------------------------------

(define (odf-slides-bytes p)
  (cond
    [(untouched? p) (odf-slides-file p)]
    [else
     (define f (open-odf (odf-slides-file p) 'slides))
     (define now (parts-named (odf-slides-root p)))
     (define shared (parts-named (office-tree f "styles.xml" content-most)))
     ;; what a person took out must not stay in the file
     (define out (for/list ([name (in-hash-keys (parts-named (odf-slides-first p)))] #:unless (or (hash-ref now name #f) (hash-ref shared name #f))) name))
     (define (without? name) (or (signature? name) (for/or ([o (in-list out)]) (or (string=? name o) (string-prefix? name (string-append o "/"))))))
     (packed f 'slides #:content (odf-slides-root p) #:without without? #:pictures (for/hash ([(name b) (in-hash (odf-slides-new p))] #:when (hash-ref now name #f)) (values name b))
             #:cannot (lambda (why) (raise-user-error (string-append "This change cannot be saved: " why "."))))]))
;; What an element and all in it lead to in the file: name -> #t.
(define (parts-named root)
  (define found (make-hash))
  (when root
    (let walk ([e root])
      (define to (x-attr e 'xlink:href))
      (when (and to (not (string=? to "")) (not (regexp-match? #rx"^(#|[a-zA-Z][-a-zA-Z0-9+.]*:|[.][.]/)" to))) (hash-set! found (string-trim (regexp-replace #rx"^[.]/" to "") "/" #:left? #f) #t))
      (for ([k (in-list (x-kids e))] #:when (x? k)) (walk k))))
  found)

;; ---- the slides in the tree --------------------------------------------------------------------------

(define (page-of p slide) (or (for/first ([page (in-list (pages-in (odf-slides-root p)))] [key (in-list (odf-slides-names p))] #:when (string=? key slide)) page) (gone)))
(define (page? k) (and (x? k) (eq? (x-name k) 'draw:page)))
;; change: the kids of office:presentation -> the new ones
(define (in-presentation root change)
  (define (inside e name change) (struct-copy x e [kids (map (lambda (k) (if (and (x? k) (eq? (x-name k) name)) (change k) k)) (x-kids e))]))
  (inside root 'office:body (lambda (b) (inside b 'office:presentation (lambda (e) (struct-copy x e [kids (change (x-kids e))]))))))
(define (with-pages p change)            ; change: the slides -> the new ones, which stand where these did
  (define root
    (in-presentation (odf-slides-root p)
                     (lambda (ks)
                       (define-values (before others) (splitf-at ks (lambda (k) (not (or (page? k) (and (x? k) (eq? (x-name k) 'presentation:settings)))))))
                       (append before (change (filter page? others)) (filter (lambda (k) (not (page? k))) others)))))
  (struct-copy odf-slides p [root root]))
(define (with-page p slide change)
  (define old (page-of p slide))
  (define new (change old))
  (if (equal? new old) p (struct-copy odf-slides p [root (in-presentation (odf-slides-root p) (lambda (ks) (map (lambda (k) (if (eq? k old) new k)) ks)))])))
(define (with-thing p slide place change) (with-page p slide (lambda (page) (or (with-element page place change) (gone)))))
(define (thing-element page thing) (let ([e (element-at page (list (car thing)))]) (if (and e (member thing (things-on page))) e (gone))))

;; ---- words ------------------------------------------------------------------------------------------

(define (odf-words p slide place)
  (define e (element-at (page-of p slide) place))
  (define its (and e (holder-in e)))
  (and its (holder-words its)))
(define (worded e old new above)
  (define its (or (holder-in e) (gone)))
  (unless (string=? (holder-words its) old) (gone))
  (define made (with-holder e (lambda (h) (holder-with-words h new #:above above))))
  (if (string=? new "") made (x-remove-attr made 'presentation:placeholder)))
(define (with-odf-words p slide place old new #:above [above #f])
  (if (string=? old new) p (with-thing p slide place (lambda (e) (worded e old new above)))))

(define (with-odf-notes p slide old new)
  (cond
    [(string=? old new) p]
    [else
     (with-page p slide
       (lambda (page)
         (define notes (element page 'presentation:notes))
         (define its (notes-frame page))
         (define (swap e a b) (struct-copy x e [kids (map (lambda (k) (if (eq? k a) b k)) (x-kids e))]))
         (cond
           [its (swap page notes (swap notes its (worded its old new #f)))]
           [(not (string=? old "")) (gone)]
           [else
            (define made (worded (new-notes-frame p page) "" new #f))
            (if notes
                (swap page notes (struct-copy x notes [kids (append (x-kids notes) (list made))]))
                (struct-copy x page [kids (append (x-kids page) (list (x 'presentation:notes '() (list made))))]))])))]))
(define (new-notes-frame p page)
  (define its (for/first ([e (in-list (master-frames p page))] #:when (equal? (x-attr e 'presentation:class) "notes")) e))
  (define (measure name usual) (cons name (or (and its (x-attr its name)) usual)))
  (x 'draw:frame
     (list (cons 'presentation:style-name (string-append (x-attr page 'draw:master-page-name "Default") "-notes")) '(draw:layer . "layout")
           (measure 'svg:width "16.8cm") (measure 'svg:height "13.4cm") (measure 'svg:x "2.1cm") (measure 'svg:y "14.1cm") '(presentation:class . "notes"))
     (list (x 'draw:text-box '() '()))))

;; The frames of a slide's master page, those of its notes too.
(define (master-frames p page)
  (define styles (office-tree (open-odf (odf-slides-file p) 'slides) "styles.xml" content-most))
  (define all (element styles 'office:master-styles))
  (define its (and all (findf (lambda (m) (equal? (x-attr m 'style:name) (x-attr page 'draw:master-page-name ""))) (x-elements all))))
  (define (frames e) (if e (filter (lambda (k) (eq? (x-name k) 'draw:frame)) (x-elements e)) '()))
  (append (frames its) (frames (element its 'presentation:notes))))

;; ---- how words look ----------------------------------------------------------------------------------

(define (with-odf-look p slide place words range change)
  (define page (page-of p slide))
  (define e (or (element-at page place) (gone)))
  (define its (or (holder-in e) (gone)))
  (define all (holder-words its))
  (when (and words (not (string=? words all))) (gone))
  (define looks (looks-at p slide place))
  (define-values (from to) (if range (let ([a (min (car range) (string-length all))] [b (min (cdr range) (string-length all))]) (if (= a b) (word-round all a) (values a b))) (values 0 (string-length all))))
  (define stretches (for*/list ([l (in-list looks)] [s (in-list (paragraph-look-stretches l))] #:when (and (< (first s) to) (> (second s) from))) s))
  (define (everywhere? key) (and (pair? stretches) (andmap (lambda (s) (hash-ref (third s) key #f)) stretches)))
  (define (size-at at) (for/or ([s (in-list stretches)]) (and (<= (first s) at) (< at (second s)) (hash-ref (third s) 'size #f))))
  (define-values (styles style!) (style-maker (odf-slides-root p)))
  (define (letters says)                 ; says: from a letter's place, what its style is to say
    (when (= from to) (raise-user-error "There are no words here yet."))
    (lambda (h)
      ;; one size may end where another begins, inside one span
      (define cuts (if (memq change '(larger smaller)) (remove-duplicates (append (list from to) (for*/list ([s (in-list stretches)] [at (in-list (take s 2))] #:when (< from at to)) at))) (list from to)))
      (define in-order (sort cuts <))
      (for/fold ([h h]) ([a (in-list in-order)] [b (in-list (cdr in-order))])
        (holder-with-styles h a b #:letters (lambda (name at) (style! "text" name 'style:text-properties (says at)))))))
  (define (three name . values) (append* (for/list ([v (in-list values)]) (for/list ([end (in-list '("" "-asian" "-complex"))]) (cons (string->symbol (string-append (if (string=? end "") "fo:" "style:") name end)) v)))))
  (define (size n) (three "font-size" (string-append (in-short n) "pt")))
  (define relook
    (case (if (pair? change) (car change) change)
      [(bold) (let ([v (if (everywhere? 'bold) "normal" "bold")]) (letters (lambda (_) (three "font-weight" v))))]
      [(italic) (let ([v (if (everywhere? 'italic) "normal" "italic")]) (letters (lambda (_) (three "font-style" v))))]
      [(underline) (letters (if (everywhere? 'underline)
                                (lambda (_) '((style:text-underline-style . "none")))
                                (lambda (_) '((style:text-underline-style . "solid") (style:text-underline-width . "auto") (style:text-underline-color . "font-color")))))]
      [(larger) (letters (lambda (at) (size (next-size (or (size-at at) 18.0)))))]
      [(smaller) (letters (lambda (at) (size (size-before (or (size-at at) 18.0)))))]
      [(size) (letters (lambda (_) (size (cdr change))))]
      [(color) (letters (lambda (_) (list (cons 'fo:color (string-downcase (cdr change))) '(style:use-window-font-color . "false"))))]
      [(align)
       (define v (case (cdr change) [(center) "center"] [(right) "end"] [else "start"]))
       (lambda (h) (holder-with-styles h from to #:paragraph (lambda (name _n) (style! "paragraph" name 'style:paragraph-properties (list (cons 'fo:text-align v))))))]
      [else (raise-user-error "This cannot be changed in an OpenDocument presentation here. Rackmac changes it in .pptx files only.")]))
  (define changed (with-thing p slide place (lambda (e) (with-holder e relook))))
  (struct-copy odf-slides changed [root (styles (odf-slides-root changed))]))
(define (looks-at p slide place)
  (define s (first (deck-slides (slides-view-deck (read-slides-of (struct-copy odf-slides p [new (hash)]) #:only slide)))))
  (define (its attrs) (and (equal? (hash-ref attrs 'place #f) place) (hash-ref attrs 'looks #f)))
  (or (for/or ([f (in-list (slide-frames s))]) (or (its (frame-attrs f)) (and (eq? (frame-kind f) 'table) (cells-look f its)))) '()))
;; With the caret in a word and nothing chosen, that word.
(define (word-round s at)
  (define (letter? i) (and (< -1 i (string-length s)) (let ([c (string-ref s i)]) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\' #\’))))))
  (values (let on ([i at]) (if (letter? (sub1 i)) (on (sub1 i)) i)) (let on ([i at]) (if (letter? i) (on (add1 i)) i))))
(define (in-short n) (let ([r (/ (round (* 100 (inexact->exact n))) 100)]) (if (integer? r) (number->string r) (number->string (exact->inexact r)))))

;; -> what puts the new styles in a tree, and what gives the name of one that says all that another does and this over it.
(define (style-maker root)
  (define old (filter x? (x-kids (or (element root 'office:automatic-styles) (x 'office:automatic-styles '() '())))))
  (define new '())
  (define names (for/hash ([s (in-list old)]) (values (x-attr s 'style:name "") #t)))
  (define (style! family base properties says)
    (define its (and base (findf (lambda (s) (and (equal? (x-attr s 'style:name) base) (equal? (x-attr s 'style:family) family))) (append new old))))
    (define start
      (cond [its (x-remove-attr its 'style:name)]
            [else (x 'style:style (append (list (cons 'style:family family)) (if base (list (cons 'style:parent-style-name base)) '())) '())]))
    (define kids (filter x? (x-kids start)))
    (define there (findf (lambda (k) (eq? (x-name k) properties)) kids))
    (define with (for/fold ([e (or there (x properties '() '()))]) ([s (in-list says)]) (x-set-attr e (car s) (cdr s))))
    ;; the standard has the letters' properties last
    (define made (struct-copy x start [kids (cond [there (map (lambda (k) (if (eq? k there) with k)) kids)] [(eq? properties 'style:text-properties) (append kids (list with))] [else (cons with kids)])]))
    (define (says-the-same? s) (and (equal? (x-kids s) (x-kids made)) (equal? (sort-attrs (x-remove-attr s 'style:name)) (sort-attrs made))))
    (define same (findf says-the-same? (append new old)))
    (cond [same (x-attr same 'style:name)]
          [else
           (define name (free (string-append "rackmac-" (substring family 0 1)) (lambda (n) (or (hash-ref names n #f) (ormap (lambda (s) (equal? (x-attr s 'style:name) n)) new)))))
           (set! new (cons (struct-copy x made [attrs (cons (cons 'style:name name) (x-attrs made))]) new))
           name]))
  (define (put root)
    (cond
      [(null? new) root]
      [(element root 'office:automatic-styles)
       => (lambda (all) (struct-copy x root [kids (map (lambda (k) (if (eq? k all) (struct-copy x all [kids (append (x-kids all) (reverse new))]) k)) (x-kids root))]))]
      [else
       (define-values (before after) (splitf-at (x-kids root) (lambda (k) (not (and (x? k) (eq? (x-name k) 'office:body))))))
       (struct-copy x root [kids (append before (list (x 'office:automatic-styles '() (reverse new))) after)])]))
  (values put style!))
(define (sort-attrs e) (sort (x-attrs e) symbol<? #:key car))
(define (free stem taken?) (for/first ([i (in-naturals 1)] #:unless (taken? (format "~a~a" stem i))) (format "~a~a" stem i)))
(define (cells-look f its)
  (for*/or ([r (in-list (table-rows (first (flow-doc-blocks (frame-content f)))))] [c (in-list (row-cells r))]) (its (cell-attrs c))))

;; ---- what stands where -------------------------------------------------------------------------------

(define (in-cm n) (string-append (let ([r (/ (round (* 1000 (/ (inexact->exact n) (inexact->exact 28.346456692913385)))) 1000)]) (if (integer? r) (number->string r) (number->string (exact->inexact r)))) "cm"))
(define (with-odf-box p slide m box)
  (define was (movable-box m))
  (define-values (dx dy) (values (- (rect-x box) (rect-x was)) (- (rect-y box) (rect-y was))))
  (define (near? a b) (< (abs (- a b)) 1/20))
  (define (length e name) (or (points (x-attr e name)) (gone)))
  (define (put e name n) (x-set-attr e name (in-cm n)))
  (define (moved e)
    (case (x-name e)
      [(draw:g) (struct-copy x e [kids (map (lambda (k) (if (and (x? k) (hash-ref movable-kinds (x-name k) #f)) (moved k) k)) (x-kids e))])]
      [(draw:line) (for/fold ([e e]) ([name (in-list '(svg:x1 svg:y1 svg:x2 svg:y2))] [by (in-list (list dx dy dx dy))]) (put e name (+ (length e name) by)))]
      [else
       (cond [(x-attr e 'draw:transform) => (lambda (t) (x-set-attr e 'draw:transform (format "~a translate (~a ~a)" t (in-cm dx) (in-cm dy))))]
             [else (put (put e 'svg:x (+ (or (points (x-attr e 'svg:x)) 0) dx)) 'svg:y (+ (or (points (x-attr e 'svg:y)) 0) dy))])]))
  (define (sized e)
    (case (x-name e)
      [(draw:line)
       (define (along name start size new-start new-size) (if (positive? size) (+ new-start (* new-size (/ (- (length e name) start) size))) new-start))
       (define (x-of name) (along name (rect-x was) (rect-w was) (rect-x box) (rect-w box)))
       (define (y-of name) (along name (rect-y was) (rect-h was) (rect-y box) (rect-h box)))
       ;; a level line that is made higher slopes down
       (define (end-y) (if (positive? (rect-h was)) (y-of 'svg:y2) (+ (rect-y box) (rect-h box))))
       (define (end-x) (if (positive? (rect-w was)) (x-of 'svg:x2) (+ (rect-x box) (rect-w box))))
       (put (put (put (put e 'svg:x1 (x-of 'svg:x1)) 'svg:y1 (y-of 'svg:y1)) 'svg:x2 (end-x)) 'svg:y2 (end-y))]
      [else (put (put (moved e) 'svg:width (rect-w box)) 'svg:height (rect-h box))]))
  (define same-size? (and (= (rect-w box) (rect-w was)) (= (rect-h box) (rect-h was))))
  (cond
    [(equal? box was) p]
    [else
     (define now (findf (lambda (n) (equal? (movable-place n) (movable-place m))) (hash-ref (slide-attrs (first (deck-slides (slides-view-deck (read-slides-of (struct-copy odf-slides p [new (hash)]) #:only slide))))) 'movables '())))
     (unless (and now (let ([b (movable-box now)]) (and (near? (rect-x b) (rect-x was)) (near? (rect-y b) (rect-y was)) (near? (rect-w b) (rect-w was)) (near? (rect-h b) (rect-h was))))) (gone))
     (with-thing p slide (movable-place m)
       (lambda (e)
         (define new (if same-size? (moved e) (sized e)))
         ;; its layout no longer says where it is
         (if (x-attr new 'presentation:class) (x-set-attr new 'presentation:user-transformed "true") new)))]))
(define movable-kinds
  (for/hasheq ([k (in-list '(draw:g draw:line draw:frame draw:custom-shape draw:rect draw:ellipse draw:circle draw:polyline draw:polygon draw:regular-polygon draw:path))]) (values k #t)))

;; What is new goes on top of all, before what is no drawing, such as the notes.
(define (on-top page e)
  (define last-one (for/last ([k (in-list (x-kids page))] #:when (and (x? k) (hash-ref all-kinds (x-name k) #f))) k))
  (define-values (before after)
    (if last-one (let ([i (add1 (index-of (x-kids page) last-one eq?))]) (split-at (x-kids page) i))
        (splitf-at (x-kids page) (lambda (k) (not (and (x? k) (memq (x-name k) '(presentation:notes anim:par anim:seq presentation:animations))))))))
  (struct-copy x page [kids (append before (list e) after)]))
(define all-kinds (for/fold ([h movable-kinds]) ([k (in-list '(draw:a draw:connector draw:measure draw:caption dr3d:scene draw:control))]) (hash-set h k #t)))
(define (odf-last-place p slide) (let ([its (things-on (page-of p slide))]) (if (null? its) (gone) (list (car (last its))))))
(define (free-thing-name page stem)
  (define names (let walk ([e page]) (append (let ([n (x-attr e 'draw:name)]) (if n (list n) '())) (append-map walk (x-elements e)))))
  (free (string-append stem " ") (lambda (n) (member n names))))
(define (size-of p) (define d (slides-view-deck (read-slides-of (struct-copy odf-slides p [new (hash)]) #:only ""))) (values (deck-width d) (deck-height d)))
;; A corner where nothing else has its own.
(define (corner page left top)
  (define taken (for/list ([e (in-list (x-elements page))]) (cons (or (points (x-attr e 'svg:x)) -1) (or (points (x-attr e 'svg:y)) -1))))
  (let on ([x left] [y top] [n 0]) (if (and (< n 50) (ormap (lambda (t) (and (< (abs (- (car t) x)) 4) (< (abs (- (cdr t) y)) 4))) taken)) (on (+ x 12) (+ y 12) (add1 n)) (values x y))))
(define (put-on p slide says name w h inside)
  (define-values (wide high) (size-of p))
  (define-values (styles style!) (style-maker (odf-slides-root p)))
  (define style (style! "graphic" #f 'style:graphic-properties says))
  (define new
    (with-page p slide
      (lambda (page)
        (define-values (left top) (corner page (/ (- wide w) 2) (/ (- high h) 2)))
        (on-top page (x 'draw:frame (list (cons 'draw:name (free-thing-name page name)) (cons 'draw:style-name style) '(draw:layer . "layout") (cons 'svg:width (in-cm w)) (cons 'svg:height (in-cm h)) (cons 'svg:x (in-cm left)) (cons 'svg:y (in-cm top)))
                        (list inside))))))
  (struct-copy odf-slides new [root (styles (odf-slides-root new))]))
(define plain-frame '((draw:stroke . "none") (draw:fill . "none")))
(define (with-odf-text-box p slide)
  (define-values (wide _high) (size-of p))
  (put-on p slide (append plain-frame '((draw:auto-grow-height . "true") (fo:wrap-option . "wrap"))) "Text Box" (/ wide 3) 36 (x 'draw:text-box '() (list (x 'text:p '() '())))))
(define most-picture (* 64 1024 1024))
(define (with-odf-picture p slide bytes extent)
  (define ending
    (cond [(regexp-match? #rx#"^\211PNG\r\n\32\n" bytes) "png"] [(regexp-match? #rx#"^\377\330\377" bytes) "jpg"] [(regexp-match? #rx#"^GIF8[79]a" bytes) "gif"] [(regexp-match? #rx#"^BM" bytes) "bmp"]
          [else (raise-user-error "Only PNG, JPEG, GIF and BMP pictures can be put on a slide.")]))
  (when (> (bytes-length bytes) most-picture) (raise-user-error "This picture is too large to be put on a slide."))
  (define names (append (hash-keys (odf-slides-new p)) (office-part-names (open-odf (odf-slides-file p) 'slides))))
  (define name (string-append (free "Pictures/rackmac" (lambda (n) (member (string-append n "." ending) names))) "." ending))
  (define-values (wide high) (size-of p))
  ;; as large as it is at 96 pixels to the inch, and no more than half of the slide
  (define by (min 0.75 (/ (* 0.5 wide) (car extent)) (/ (* 0.6 high) (cdr extent))))
  (define new (put-on p slide plain-frame "Picture" (* by (car extent)) (* by (cdr extent))
                      (x 'draw:image (list (cons 'xlink:href name) '(xlink:type . "simple") '(xlink:show . "embed") '(xlink:actuate . "onLoad")) '())))
  (struct-copy odf-slides new [new (hash-set (odf-slides-new new) name (bytes->immutable-bytes bytes))]))

(define (ids-in e) (append (filter values (list (x-attr e 'xml:id) (x-attr e 'draw:id))) (append-map ids-in (x-elements e))))
;; Without the animations of what has gone, and those that have nothing left in them.
(define (without-animations e ids)
  (define (animation? k) (regexp-match? #rx"^anim:" (symbol->string (x-name k))))
  (struct-copy x e
               [kids (append* (for/list ([k (in-list (x-kids e))])
                                (cond [(not (x? k)) (list k)]
                                      [(member (x-attr k 'smil:targetElement) ids) '()]
                                      [(animation? k)
                                       (define new (without-animations k ids))
                                       (if (and (pair? (x-elements k)) (null? (x-elements new))) '() (list new))]
                                      [else (list k)])))]))
(define (without-odf-thing p slide thing)
  (with-page p slide
    (lambda (page)
      (define e (thing-element page thing))
      (without-animations (struct-copy x page [kids (remq e (x-kids page))]) (ids-in e)))))
(define (with-odf-thing-order p slide thing to)
  (with-page p slide
    (lambda (page)
      (define e (thing-element page thing))
      (define all (map (lambda (t) (element-at page (list (car t)))) (things-on page)))
      (define at (index-of all e eq?))
      (define end (sub1 (length all)))
      (define new-at (case to [(front) end] [(back) 0] [(forward) (min end (add1 at))] [else (max 0 (sub1 at))]))
      (define-values (before after) (split-at (remq e all) new-at))
      (define in-order (append before (list e) after))
      ;; each where another drawing was, so that nothing else moves. A number for the order would go over it.
      (define-values (kids _left)
        (for/fold ([made '()] [left in-order] #:result (values (reverse made) left)) ([k (in-list (x-kids page))])
          (if (memq k all) (values (cons (x-remove-attr (car left) 'draw:z-index) made) (cdr left)) (values (cons k made) left))))
      (if (= at new-at) page (struct-copy x page [kids kids])))))

;; Others for all ids in an element, and in what names them.
(define (with-own-ids e taken)
  (define ids (remove-duplicates (ids-in e)))
  (define-values (new _all)
    (for/fold ([new (hash)] [all taken]) ([id (in-list ids)]) (let ([its (free (string-append id "-") (lambda (n) (member n all)))]) (values (hash-set new id its) (cons its all)))))
  (define naming '(xml:id draw:id smil:targetElement draw:start-shape draw:end-shape draw:shape-id presentation:master-element))
  (let walk ([e e])
    (struct-copy x e [attrs (for/list ([a (in-list (x-attrs e))]) (if (memq (car a) naming) (cons (car a) (hash-ref new (cdr a) (cdr a))) a))] [kids (map (lambda (k) (if (x? k) (walk k) k)) (x-kids e))])))
;; A thing of this presentation, as it is or was, once more on that slide. Its styles are those of this file.
(define (with-odf-copy p slide from from-slide thing)
  (unless (eq? (odf-slides-file p) (odf-slides-file from)) (raise-user-error "What was copied from another OpenDocument presentation can be pasted only there. Copy its words instead."))
  (define e (thing-element (page-of from from-slide) thing))
  (define (style-names e) (append (filter values (map (lambda (a) (x-attr e a)) '(draw:style-name presentation:style-name draw:text-style-name text:style-name table:style-name))) (append-map style-names (x-elements e))))
  (define (styles-of p) (for/hash ([s (in-list (let ([a (element (odf-slides-root p) 'office:automatic-styles)]) (if a (x-elements a) '())))]) (values (x-attr s 'style:name "") s)))
  (define-values (here there) (values (styles-of p) (styles-of from)))
  (define missing (for*/list ([n (in-list (remove-duplicates (style-names e)))] [s (in-value (hash-ref there n #f))] #:when (and s (not (hash-ref here n #f)))) s))
  (define with-it
    (with-page p slide
      (lambda (page)
        (define own (with-own-ids e (ids-in (odf-slides-root p))))
        (define named (x-set-attr own 'draw:name (free-thing-name page (regexp-replace #rx" [0-9]+$" (x-attr e 'draw:name "Copy") ""))))
        (define placed
          (cond [(and (x-attr named 'svg:x) (x-attr named 'svg:y) (not (x-attr named 'draw:transform)))
                 (define-values (left top) (corner page (or (points (x-attr named 'svg:x)) 0) (or (points (x-attr named 'svg:y)) 0)))
                 (x-set-attr (x-set-attr named 'svg:x (in-cm left)) 'svg:y (in-cm top))]
                [else named]))
        (on-top page placed))))
  (define root (odf-slides-root with-it))
  (struct-copy odf-slides with-it
               [new (for/fold ([all (odf-slides-new p)]) ([(k v) (in-hash (odf-slides-new from))]) (hash-set all k v))]
               [root (if (null? missing) root
                         (struct-copy x root [kids (map (lambda (k) (if (and (x? k) (eq? (x-name k) 'office:automatic-styles)) (struct-copy x k [kids (append (x-kids k) missing)]) k)) (x-kids root))]))]))

;; ---- which slides, and in which order ----------------------------------------------------------------

(define (place-among p slide) (or (index-of (odf-slides-names p) slide) (gone)))
(define (new-page-name p)
  (define names (map (lambda (e) (x-attr e 'draw:name "")) (pages-in (odf-slides-root p))))
  (define count (length names))
  ;; LibreOffice takes page and a number for the slide's own number, and says no name then
  (or (for/first ([i (in-naturals (add1 count))] #:unless (member (format "page~a" i) names)) (format "page~a" i))))
(define (put-in pages at new) (append (take pages at) (list new) (drop pages at)))

(define (with-odf-slide-moved p slide to)
  (define from (place-among p slide))
  (define its (page-of p slide))
  (define at (min to (sub1 (length (odf-slides-names p)))))
  (if (= from at) p (with-pages p (lambda (pages) (put-in (remq its pages) at its)))))
(define (with-odf-slide-copied p slide)
  (define its (page-of p slide))
  (define new (x-set-attr (with-own-ids its (ids-in (odf-slides-root p))) 'draw:name (new-page-name p)))
  (with-pages p (lambda (pages) (put-in pages (add1 (index-of pages its eq?)) new))))
(define (without-odf-slide p slide)
  (define its (page-of p slide))
  (define name (x-attr its 'draw:name))
  (define without (with-pages p (lambda (pages) (remq its pages))))
  ;; links that led to it, and the shows that a person put together of some of the slides
  (define (leads? to) (and name to (regexp-match? (regexp (string-append "^#" (regexp-quote name) "([|].*)?$")) to)))
  (struct-copy odf-slides without
               [root (let walk ([e (odf-slides-root without)])
                       (define kids
                         (append* (for/list ([k (in-list (x-kids e))])
                                    (cond [(not (x? k)) (list k)]
                                          [(and (eq? (x-name k) 'presentation:event-listener) (leads? (x-attr k 'xlink:href))) '()]
                                          [(and (eq? (x-name k) 'text:a) (leads? (x-attr k 'xlink:href))) (x-kids k)]
                                          [else (list (walk k))]))))
                       (define shown (and name (eq? (x-name e) 'presentation:show) (x-attr e 'presentation:pages)))
                       (define new (if (andmap eq? kids (x-kids* e kids)) e (struct-copy x e [kids kids])))
                       (if shown (x-set-attr new 'presentation:pages (string-join (remove* (list name) (string-split shown ",")) ",")) new))]))
(define (x-kids* e kids) (if (= (length (x-kids e)) (length kids)) (x-kids e) (map (lambda (_) #f) kids)))

;; Laid out like the slide before it, but after a title like one with a title and a text.
(define (with-odf-slide-added p after)
  (define pages (pages-in (odf-slides-root p)))
  (define its (cond [after (page-of p after)] [(pair? pages) (last pages)] [else #f]))
  (define (asked e) (filter (lambda (k) (and (eq? (x-name k) 'draw:frame) (member (x-attr k 'presentation:class) '("title" "subtitle" "outline")) #t)) (x-elements e)))
  (define (has? e class) (for/or ([k (in-list (asked e))]) (equal? (x-attr k 'presentation:class) class)))
  (define master (if its (x-attr its 'draw:master-page-name "Default") (first-master p)))
  (define like
    (cond [(and its (or (has? its "outline") (not (has? its "subtitle")))) its]
          ;; a file that came from PowerPoint has a master for each layout
          [else (define all (filter (lambda (e) (has? e "outline")) pages))
                (or (findf (lambda (e) (equal? (x-attr e 'draw:master-page-name) master)) all) (and (pair? all) (first all)))]))
  ;; With its place and its style, and nothing of what was in it but how its first line looks: a file that came from PowerPoint says that in the line, and not in the style.
  (define (emptied k)
    (define its (or (holder-in k) (x 'draw:text-box '() '())))
    (define lines (holder-lines its))
    (define bare (if (or (null? lines) (string=? (holder-words its) "")) (struct-copy x its [kids '()]) (holder-with-words (holder-with-words its (first lines)) "")))
    (x 'draw:frame
       (append (filter (lambda (a) (memq (car a) '(presentation:style-name draw:text-style-name draw:layer svg:width svg:height svg:x svg:y draw:transform presentation:class presentation:user-transformed))) (x-attrs k))
               '((presentation:placeholder . "true")))
       (list bare)))
  (define blank (x 'draw:page (list (cons 'draw:master-page-name master)) '()))
  (define frames
    (cond [like (map emptied (asked like))]
          [else
           ;; the place of the master's own, in the style that it gives them
           (define its (filter (lambda (k) (member (x-attr k 'presentation:class) '("title" "outline"))) (master-frames p blank)))
           (for/list ([k (in-list its)])
             (define class (x-attr k 'presentation:class))
             (x-set-attr (struct-copy x (x-remove-attr (emptied k) 'draw:text-style-name) [kids (list (x 'draw:text-box '() '()))]) 'presentation:style-name (string-append master (if (string=? class "title") "-title" "-outline1"))))]))
  (define source (or like its blank))
  (define new
    (x 'draw:page
       (append (list (cons 'draw:name (new-page-name p)))
               (filter (lambda (a) (memq (car a) '(draw:style-name draw:master-page-name presentation:presentation-page-layout-name presentation:use-footer-name presentation:use-header-name presentation:use-date-time-name)))
                       (x-attrs source)))
       frames))
  (with-pages p (lambda (pages) (put-in pages (if after (add1 (index-of pages its eq?)) (length pages)) new))))
(define (first-master p)
  (define all (element (office-tree (open-odf (odf-slides-file p) 'slides) "styles.xml" content-most) 'office:master-styles))
  (define its (and all (findf (lambda (e) (eq? (x-name e) 'style:master-page)) (x-elements all))))
  (or (and its (x-attr its 'style:name)) (raise-user-error "This presentation has no master slide to make a slide from.")))
