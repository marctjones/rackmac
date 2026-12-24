#lang racket/base
;; OpenDocument texts, .odt, as a text with properties: those that a Word document has (rackmac-docx/text.rkt), so what shows one shows the other. Of what
;; is there for writing a Word file, such as word-paragraph, nothing is said. One property is only here:
;;   word-label      on the break that ends the first line of a list's item, or of a numbered heading: its number or bullet
(require racket/contract/base racket/list racket/string "../rackmac-docx/numbering.rkt" "../rackmac-docx/objects.rkt" "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt"
         "package.rkt" "styles.rkt")
(provide (contract-out [odt->text (-> bytes? (cons/c string? (listof list?)))]))      ; the settings, each (list from to key value); or exn:fail:user

(define most-characters 20000000)
(define most-picture-bytes (* 256 1024 1024))        ; of all pictures of a file together
(define largest-picture (* 64 1024 1024))
(define max-columns 200)
(define max-levels 10)
(define most-counted 30000)          ; the largest number that a list begins with

(define object-mark (string #\uFFFC))
(define page-mark (string #\page))
(define (pixels p) (/ (round (* 400/3 (inexact->exact p))) 100))
(define (given . pairs) (filter cdr pairs))

;; ---- the text as it is written ----------------------------------------------------------------------

;; Neighbours of one key with equal values become one range. open: key -> (vector from to value), its last range.
(struct builder (out [at #:mutable] open [settings #:mutable]))
(define (write-text! b s)
  (write-string s (builder-out b))
  (set-builder-at! b (+ (builder-at b) (string-length s)))
  (when (> (builder-at b) most-characters) (refuse-file "it has more text than Rackmac can show.")))
(define (put! b from to key value)
  (when (< from to)
    (define last-one (hash-ref (builder-open b) key #f))
    (cond [(and last-one (= (vector-ref last-one 1) from) (equal? (vector-ref last-one 2) value)) (vector-set! last-one 1 to)]
          [else (when last-one (close-range! b key last-one))
                (hash-set! (builder-open b) key (vector from to value))])))
(define (close-range! b key r) (set-builder-settings! b (cons (list (vector-ref r 0) (vector-ref r 1) key (vector-ref r 2)) (builder-settings b))))
(define (put-all! b from to pairs) (for ([p (in-list pairs)]) (put! b from to (car p) (cdr p))))
(define (built b)
  (for ([(key r) (in-hash (builder-open b))]) (close-range! b key r))
  (cons (string->immutable-string (get-output-string (builder-out b))) (sort (builder-settings b) < #:key car)))

;; ---- looks ------------------------------------------------------------------------------------------

(define (letters-of st look)
  (define (its name) (said look 'style:text-properties name))
  (define (drawn? name) (let ([v (its name)]) (and v (not (string=? v "none")))))
  (define position (its 'style:text-position))
  (define color (color-of (its 'fo:color)))
  (given (cons 'bold (and (member (its 'fo:font-weight) '("bold" "600" "700" "800" "900")) #t))
         (cons 'italic (and (member (its 'fo:font-style) '("italic" "oblique")) #t))
         (cons 'underline (drawn? 'style:text-underline-style))
         (cons 'strike (or (drawn? 'style:text-line-through-style) (drawn? 'style:text-line-through-type)))
         (cons 'word-font (let ([f (font-of st look)]) (and f (string->immutable-string f))))
         (cons 'word-size (let ([p (points (its 'fo:font-size))]) (if (and p (positive? p)) (inexact->exact p) 12)))
         (cons 'word-color (and (not (equal? (its 'style:use-window-font-color) "true")) color))
         (cons 'word-highlight (color-of (its 'fo:background-color)))
         (cons 'word-caps (cond [(equal? (its 'fo:text-transform) "uppercase") 'all] [(equal? (its 'fo:font-variant) "small-caps") 'small] [else #f]))
         (cons 'word-position (cond [(not position) #f] [(regexp-match? #px"^\\s*(super|0*[1-9][0-9.]*%)" position) 'super] [(regexp-match? #px"^\\s*(sub|-)" position) 'sub] [else #f]))
         (cons 'word-hidden (equal? (its 'text:display) "none"))))

;; ---- lists ------------------------------------------------------------------------------------------

;; counts: of each level, the number of its last item, or #f.
(define (new-counts) (make-vector max-levels #f))
;; The levels of a list style, or of the headings: a vector of elements or #f.
(define (levels-of e)
  (define v (make-vector max-levels #f))
  (for ([k (in-list (if e (x-elements e) '()))])
    (define n (count-of (x-attr k 'text:level) 0 1000))
    (when (<= 1 n max-levels) (vector-set! v (sub1 n) k)))
  v)
;; The next item of a level (from 0) is counted.
(define (count-item! counts levels level start)
  (define first-one (count-of (let ([e (vector-ref levels level)]) (and e (x-attr e 'text:start-value))) 1 most-counted))
  (vector-set! counts level (cond [start (count-of start 1 most-counted)] [(vector-ref counts level) => add1] [else first-one]))
  (for ([i (in-range (add1 level) max-levels)]) (vector-set! counts i #f)))
(define (label-of counts levels level)
  (define e (vector-ref levels level))
  (define (number-at i)
    (define its (vector-ref levels i))
    (define kind (and its (case (x-attr its 'style:num-format) [("" #f) #f] [("i") "lowerRoman"] [("I") "upperRoman"] [("a") "lowerLetter"] [("A") "upperLetter"] [else "decimal"])))
    (define n (or (vector-ref counts i) (count-of (and its (x-attr its 'text:start-value)) 1 most-counted)))
    (and kind (or (format-number n kind) (number->string n))))
  (define (around s) (string-append (plain (x-attr e 'style:num-prefix "")) s (plain (x-attr e 'style:num-suffix ""))))
  (define label
    (case (and e (x-name e))
      [(#f) ""]
      [(text:list-level-style-bullet) (let ([c (x-attr e 'text:bullet-char "")]) (if (string=? c "") "" (around (bullet (string-ref c 0)))))]
      [(text:list-level-style-image) "\u2022"]
      [else
       (define shape (x-attr e 'loext:num-list-format))
       (cond [(not (number-at level)) ""]
             [(and shape (regexp-match? #rx"%[0-9]+%" shape))
              (regexp-replace* #px"%([0-9]{1,2})%" shape (lambda (_all n) (let ([i (sub1 (string->number n))]) (or (and (<= 0 i level) (number-at i)) ""))))]
             [else (define shown (count-of (x-attr e 'text:display-levels) 1 max-levels))
                   (around (string-join (filter values (for/list ([i (in-range (max 0 (- (add1 level) shown)) (add1 level))]) (number-at i))) "."))])]))
  (string->immutable-string (if (> (string-length label) 60) (substring label 0 60) label)))
;; One of a font of pictures has no meaning in another font.
(define (of-pictures? c) (memv (char-general-category c) '(co cn cc)))
(define (bullet c) (if (of-pictures? c) "\u2022" (string c)))
(define (plain s) (list->string (filter (lambda (c) (not (of-pictures? c))) (string->list s))))
;; Where the items of a level stand, in points: (cons indent first-line).
(define (level-indents e)
  (define p (element e 'style:list-level-properties))
  (define aligned (element p 'style:list-level-label-alignment))
  (define (length-in x name) (or (points (and x (x-attr x name))) 0))
  (cond [(and aligned (or (x-attr aligned 'fo:margin-left) (x-attr aligned 'fo:text-indent))) (cons (length-in aligned 'fo:margin-left) (length-in aligned 'fo:text-indent))]
        [else (define label (length-in p 'text:min-label-width))
              (cons (+ (length-in p 'text:space-before) label) (- label))]))

;; What is said of a paragraph that is in a list, or of a numbered heading. label: #f for one that goes on an item. level: from 1.
(struct item (label level indent first-line))
;; Letters of a paragraph's style, or of a span's in it: how they look, that as properties, and the places in spans in it, by the span's style.
(struct place (look letters spans))

;; ---- the document -----------------------------------------------------------------------------------

(define (odt->text bytes)
  (define f (open-odf bytes 'text))
  (define root (office-tree f "content.xml" content-most))
  (define automatic (element root 'office:automatic-styles))
  (define body (element root 'office:body 'office:text))
  (unless body (refuse-file "it has no text."))
  (define-values (st _masters) (read-styles f automatic (element root 'office:font-face-decls)))
  (define own-styles (for/hash ([e (in-list (if automatic (x-elements automatic) '()))] #:when (equal? (x-attr e 'style:family) "paragraph")) (values (x-attr e 'style:name "") #t)))
  (define b (builder (open-output-string) 0 (make-hash) '()))

  ;; ---- styles, each worked out once

  (define places (make-hash))           ; a paragraph's style -> the place of its letters
  (define (place-with look) (place look (letters-of st look) (make-hash)))
  (define (place-in-paragraph style) (hash-ref! places style (lambda () (place-with (style-look st "paragraph" style)))))
  (define (place-in-span outer style) (hash-ref! (place-spans outer) style (lambda () (place-with (look-over st (place-look outer) "text" style)))))
  (define list-levels (make-hash))
  (define (levels-named name) (hash-ref! list-levels name (lambda () (levels-of (style-named st 'text:list-style name)))))
  (define outline (levels-of (element (styles-root st) 'office:styles 'text:outline-style)))
  (define outline-counts (new-counts))

  ;; ---- changes and comments

  (define regions        ; id -> (vector kind author time element)
    (for*/hash ([r (in-list (let ([t (element body 'text:tracked-changes)]) (if t (x-elements t) '())))] [e (in-list (x-elements r))])
      (define info (element e 'office:change-info))
      (define (its name) (let ([k (element info name)]) (and k (string->immutable-string (x-text k)))))
      (values (or (x-attr r 'xml:id) (x-attr r 'text:id) "") (vector (x-name e) (its 'dc:creator) (its 'dc:date) e))))
  (define inserting '())      ; (cons id (list author time)), the innermost first
  (define (change-mark! e)
    (define id (x-attr e 'text:change-id ""))
    (define r (hash-ref regions id #f))
    (when r
      (case (x-name e)
        [(text:change-start) (when (eq? (vector-ref r 0) 'text:insertion) (set! inserting (cons (cons id (list (vector-ref r 1) (vector-ref r 2))) inserting)))]
        [(text:change-end) (set! inserting (filter (lambda (i) (not (string=? (car i) id))) inserting))]
        [else (void)])))
  (define comments (make-hash))         ; name -> (vector from value), of those whose end has not come
  (define comment-count 0)
  (define waiting '())                  ; (cons key value) of comments on nothing, for the break that comes next
  (define (comment-start! e)
    (set! comment-count (add1 comment-count))
    (define name (x-attr e 'office:name))
    (define (its what) (let ([k (element e what)]) (and k (string->immutable-string (x-text k)))))
    (define v (list (its 'dc:creator) (its 'dc:date) (words-in (filter (lambda (k) (memq (x-name k) '(text:p text:list))) (x-elements e))) (x-attr e 'loext:parent-name) (equal? (x-attr e 'loext:resolved) "true")))
    (define key (cons 'comment (string->immutable-string (or name (format "~a" comment-count)))))
    (if name
        (hash-set! comments name (vector (builder-at b) key v))
        (comment-end! key v (if (> (builder-at b) line-from) (sub1 (builder-at b)) (builder-at b)))))
  (define (comment-end! key v from)
    (if (= from (builder-at b)) (set! waiting (cons (cons key v) waiting)) (put! b from (builder-at b) key v)))

  ;; ---- lines

  (define line-from 0)
  (define in-cell? #f)
  (define pending #f)                   ; (vector place space-after contextual? style) of the last paragraph's break, until it is known what follows
  ;; ends: what that break ends in a table. drop?: whether the space after it goes.
  (define (settle! ends [more '()] #:drop? [drop? #f])
    (when pending
      (define at (vector-ref pending 0))
      (define after (vector-ref pending 1))
      (when (and after (not drop?)) (put! b at (add1 at) 'space-after after))
      (when ends (put! b at (add1 at) 'ends ends))
      (put-all! b at (add1 at) more)
      (set! pending #f)))
  (define (next-line!) (settle! (and in-cell? 'cell-paragraph)))
  (define (break! ends more)            ; of a line with nothing in it
    (define at (builder-at b))
    (write-text! b "\n")
    (when ends (put! b at (add1 at) 'ends ends))
    (put-all! b at (add1 at) more)
    (set! line-from (builder-at b)))

  ;; ---- a paragraph

  (define boxes '())                    ; what is in the text boxes of the paragraph that is being read, the last first; it comes after it
  (define pictures (make-hash))         ; part -> its bytes, or #f
  (define picture-bytes 0)
  (define (picture-at href)
    (define part (regexp-replace #rx"^[.]/" (or href "") ""))
    (hash-ref! pictures part
               (lambda ()
                 (define bs (and (< picture-bytes most-picture-bytes) (with-handlers ([exn:fail:user? (lambda (_) #f)]) (office-part f part largest-picture))))      ; #f too for one that is too large
                 (cond [(and bs (regexp-match? #rx#"^(?:\211PNG|\377\330|GIF8|BM)" bs)) (set! picture-bytes (+ picture-bytes (bytes-length bs))) (bytes->immutable-bytes bs)]
                       [else #f]))))

  (define (paragraph! e its [before-it void])      ; its: an item, or #f
    (define style (x-attr e 'text:style-name))
    (define look (style-look st "paragraph" style))
    (define (say name) (said look 'style:paragraph-properties name))
    (define chain (style-chain st "paragraph" style))
    (define own (and (pair? chain) (element (first chain) 'style:paragraph-properties)))
    (define heading? (eq? (x-name e) 'text:h))
    (define level (and heading? (max 1 (min 6 (count-of (x-attr e 'text:outline-level) 1 100)))))
    (define base (if (and style (hash-ref own-styles style #f)) (x-attr (first chain) 'style:parent-style-name) style))
    (define contextual? (equal? (say 'style:contextual-spacing) "true"))
    (define near? (and pending (equal? (vector-ref pending 3) base)))
    (settle! (and in-cell? 'cell-paragraph) #:drop? (and near? (vector-ref pending 2)))
    (when (and (not in-cell?) (positive? (builder-at b))
               (or (equal? (say 'fo:break-before) "page") (let ([m (and (pair? chain) (x-attr (first chain) 'style:master-page-name))]) (and m (not (string=? m ""))))))
      (page-break!))
    (set! line-from (builder-at b))
    (define first-line? #t)
    (define space? #t)                  ; whether a space that comes now is one too many
    (define plain (place-in-paragraph style))

    (define (inserted) (if (pair? inserting) (list (cons 'inserted (cdr (first inserting)))) '()))
    (define (emit! s its-place around)
      (unless (string=? s "")
        (define from (builder-at b))
        (write-text! b s)
        (put-all! b from (builder-at b) (place-letters its-place))
        (put-all! b from (builder-at b) around)
        (unless (assq 'deleted around) (put-all! b from (builder-at b) (inserted)))))
    (define (object! what detail its-place around)
      (set! space? #f)
      (emit! object-mark its-place (cons (cons 'word-object (list what (what-label what) detail)) around)))
    (define (end-line! last? [around '()])
      (define at (builder-at b))
      (when level (put! b line-from at 'heading level))
      (write-text! b "\n")
      (define (say! key v) (when v (put! b at (add1 at) key v)))
      (put-all! b at (add1 at) (place-letters plain))
      (say! 'align (case (say 'fo:text-align) [("center") 'center] [("end" "right") 'end] [("justify") 'justify] [else #f]))
      (define (own-length name) (points (and own (x-attr own name))))
      (define indent (if its (or (own-length 'fo:margin-left) (item-indent its)) (or (points (say 'fo:margin-left)) 0)))
      (define first-in (if its (or (own-length 'fo:text-indent) (item-first-line its)) (or (points (say 'fo:text-indent)) 0)))
      (define labelled? (and first-line? its (item-label its) (not (string=? (item-label its) ""))))
      (define (length! key p) (when (and p (positive? p)) (say! key (pixels p))))
      (if labelled? (say! 'indent-start (pixels (max 0 indent))) (length! 'indent-start indent))
      (length! 'indent-end (points (say 'fo:margin-right)))
      (when first-line?
        ;; a line that goes on an item has no label to stand before it
        (define in (if (and its (not (item-label its))) 0 first-in))
        (when (or labelled? (not (zero? in))) (say! 'indent-first (pixels in)))
        (unless (and near? contextual?) (length! 'space-before (points (say 'fo:margin-top)))))
      (when labelled? (say! 'list-level (item-level its)) (say! 'word-label (item-label its)))
      (say! 'word-shading (color-of (say 'fo:background-color)))
      (put-all! b at (add1 at) around)
      (unless (assq 'deleted around) (put-all! b at (add1 at) (inserted)))
      (cond [last? (set! pending (let ([after (points (say 'fo:margin-bottom))]) (vector at (and after (positive? after) (pixels after)) contextual? base)))
                   (for ([w (in-list waiting)]) (put! b at (add1 at) (car w) (cdr w)))
                   (set! waiting '())]
            [else (say! 'word-break 'line)
                  (when in-cell? (say! 'ends 'cell-paragraph))])
      (set! first-line? #f)
      (set! space? #t)
      (set! line-from (builder-at b)))

    (define (words! s its-place around)
      (define t (regexp-replace* #px"[ \t\r\n\f\v]+" s " "))
      (define shown (if (and space? (string-prefix? t " ")) (substring t 1) t))
      (unless (string=? t "") (set! space? (string-suffix? t " ")))
      (emit! (string-replace shown "\uFFFC" "") its-place around))
    (define (inlines! kids its-place around)
      (for ([k (in-list kids)])
        (cond [(string? k) (words! k its-place around)]
              [(x? k) (inline! k its-place around)])))
    (define (inline! k its-place around)
      (define (inside [its-place its-place] [around around]) (inlines! (x-kids k) its-place around))
      (case (x-name k)
        [(text:span) (let ([name (x-attr k 'text:style-name)]) (inside (if name (place-in-span its-place name) its-place)))]
        [(text:s) (set! space? #f) (emit! (make-string (count-of (x-attr k 'text:c) 1 1000) #\space) its-place around)]
        [(text:tab) (set! space? #f) (emit! "\t" its-place around)]
        [(text:line-break) (end-line! #f around)]
        [(text:a) (let ([to (place-of (x-attr k 'xlink:href ""))]) (inside its-place (if (string=? to "") around (cons (cons 'link to) around))))]
        [(text:note)
         (define end? (equal? (x-attr k 'text:note-class) "endnote"))
         (define mark (let ([c (element k 'text:note-citation)]) (if c (string-trim (x-text c)) "")))
         (object! (if end? 'endnote 'footnote) (list (string->immutable-string mark) (words-in (let ([n (element k 'text:note-body)]) (if n (x-elements n) '())))) its-place around)]
        [(office:annotation) (comment-start! k)]
        [(office:annotation-end)
         (define name (x-attr k 'office:name ""))
         (define c (hash-ref comments name #f))
         (when c (hash-remove! comments name) (comment-end! (vector-ref c 1) (vector-ref c 2) (vector-ref c 0)))]
        [(text:change-start text:change-end) (change-mark! k)]
        [(text:change) (deletion! k its-place around)]
        [(text:ruby) (let ([base (element k 'text:ruby-base)]) (when base (inlines! (x-kids base) its-place around)))]
        [(text:soft-page-break text:bookmark text:bookmark-start text:bookmark-end text:reference-mark-start text:reference-mark-end text:hidden-paragraph text:script office:event-listeners) (void)]
        [else (if (regexp-match? #rx"^(draw|dr3d):" (symbol->string (x-name k))) (drawing! k its-place around) (inside))]))
    (define (deletion! k its-place around)
      (define r (hash-ref regions (x-attr k 'text:change-id "") #f))
      (when (and r (eq? (vector-ref r 0) 'text:deletion) (not (assq 'deleted around)))
        (define with (cons (cons 'deleted (list (vector-ref r 1) (vector-ref r 2))) around))
        (for ([p (in-list (paragraphs-in (x-elements (vector-ref r 3))))] [i (in-naturals)])
          (when (positive? i) (end-line! #f with))
          (inlines! (x-kids p) its-place with))))
    (define (drawing! k its-place around)
      (define (about) (let ([e (or (element k 'svg:title) (element k 'svg:desc))]) (and e (string->immutable-string (x-text e)))))
      (define (size name) (let ([p (points (x-attr k name))]) (and p (> p 0.75) (pixels p))))
      (define kids (x-elements k))
      (define (one name) (findf (lambda (e) (eq? (x-name e) name)) kids))
      (define texts (filter (lambda (e) (memq (x-name e) '(text:p text:list))) kids))
      (case (x-name k)
        [(draw:frame)
         (define shown (for/or ([i (in-list kids)] #:when (eq? (x-name i) 'draw:image)) (let ([bs (picture-at (x-attr i 'xlink:href))]) (and bs (cons (x-attr i 'xlink:href) bs)))))
         (cond [(one 'draw:text-box) => (lambda (box) (set! boxes (cons (x-kids box) boxes)))]
               [shown (object! 'image (list (string->immutable-string (car shown)) (size 'svg:width) (size 'svg:height) (about) (cdr shown)) its-place around)]
               [(one 'draw:image) (object! 'image #f its-place around)]
               [(pair? kids) (object! 'embedded #f its-place around)])]
        [(draw:a draw:g) (for ([e (in-list kids)] #:when (regexp-match? #rx"^draw:" (symbol->string (x-name e)))) (drawing! e its-place around))]
        [else (if (pair? texts) (set! boxes (cons texts boxes)) (object! 'shape #f its-place around))]))

    (before-it inline!)
    (inlines! (x-kids e) plain '())
    (end-line! #t)
    (define its-boxes (reverse boxes))
    (set! boxes '())
    (for ([box (in-list its-boxes)]) (blocks! box)))

  (define (page-break!)
    (define at (builder-at b))
    (write-text! b page-mark)
    (put! b at (add1 at) 'word-break 'page)
    (break! #f '()))

  ;; ---- blocks

  (define (blocks! kids) (for ([e (in-list kids)] #:when (x? e)) (block! e)))
  (define (block! e)
    (case (x-name e)
      [(text:p) (paragraph! e #f)]
      [(text:h) (paragraph! e (heading-item e))]
      [(text:list) (list! e)]
      [(table:table) (table! e)]
      [(text:section) (unless (equal? (x-attr e 'text:display) "none") (blocks! (x-kids e)))]
      [(text:table-of-content text:illustration-index text:table-index text:object-index text:user-index text:alphabetical-index text:bibliography)
       (let ([body (element e 'text:index-body)]) (when body (blocks! (x-kids body))))]
      [(text:index-title text:numbered-paragraph) (blocks! (x-kids e))]
      [(text:change-start text:change-end) (change-mark! e)]
      [(text:change) (when (hash-ref regions (x-attr e 'text:change-id "") #f) (alone! e))]
      [else (when (regexp-match? #rx"^draw:" (symbol->string (x-name e))) (alone! e))]))
  ;; what is in a paragraph elsewhere, on a line of its own
  (define (alone! e) (paragraph! (x 'text:p '() '()) #f (lambda (inline!) (inline! e (place-in-paragraph #f) '()))))

  (define (heading-item e)
    (define level (sub1 (max 1 (count-of (x-attr e 'text:outline-level) 1 max-levels))))
    (define its (vector-ref outline level))
    (cond [(or (not its) (member (x-attr its 'style:num-format) '("" #f)) (equal? (x-attr e 'text:is-list-header) "true")) #f]
          [else (count-item! outline-counts outline level (and (equal? (x-attr e 'text:restart-numbering) "true") (x-attr e 'text:start-value "1")))
                (define in (level-indents its))
                (item (label-of outline-counts outline level) (add1 level) (car in) (cdr in))]))

  (define counts-by-id (make-hash))
  (define counts-by-style (make-hash))
  (define (list! e [style #f] [level 0] [above #f])
    (define its-style
      (or (x-attr e 'text:style-name) style
          (for*/first ([p (in-list (paragraphs-in (list e) 1))] [s (in-list (style-chain st "paragraph" (x-attr p 'text:style-name)))] [name (in-value (x-attr s 'style:list-style-name))] #:when name) name)
          ""))
    (define levels (levels-named its-style))
    (define go-on? (equal? (x-attr e 'text:continue-numbering) "true"))
    (define counts
      (or above
          (hash-ref counts-by-id (x-attr e 'text:continue-list) #f)
          (and go-on? (hash-ref counts-by-style its-style #f))
          (new-counts)))
    (when (and above (not go-on?)) (vector-set! counts level #f))
    (unless above
      (hash-set! counts-by-style its-style counts)
      (when (x-attr e 'xml:id) (hash-set! counts-by-id (x-attr e 'xml:id) counts)))
    (define in (level-indents (vector-ref levels level)))
    (for ([i (in-list (x-elements e))] #:when (memq (x-name i) '(text:list-item text:list-header)))
      (define header? (eq? (x-name i) 'text:list-header))
      (for/fold ([first? (not header?)]) ([k (in-list (x-elements i))])
        (case (x-name k)
          [(text:p text:h)
           (when first? (count-item! counts levels level (x-attr i 'text:start-value)))
           (paragraph! k (item (and first? (label-of counts levels level)) (add1 level) (car in) (cdr in)))
           #f]
          [(text:list) (list! k its-style (min (sub1 max-levels) (add1 level)) counts) first?]
          [else (block! k) first?]))))

  ;; ---- tables

  (define (rows-in e)
    (append* (for/list ([k (in-list (x-elements e))])
               (case (x-name k) [(table:table-row) (list k)] [(table:table-header-rows table:table-rows table:table-row-group) (rows-in k)] [else '()]))))
  (define (columns-in e)
    (append* (for/list ([k (in-list (x-elements e))])
               (case (x-name k)
                 [(table:table-column) (make-list (max 1 (count-of (x-attr k 'table:number-columns-repeated) 1 max-columns))
                                                  (points (said (style-look st "table-column" (x-attr k 'table:style-name)) 'style:table-column-properties 'style:column-width)))]
                 [(table:table-header-columns table:table-columns table:table-column-group) (columns-in k)]
                 [else '()]))))
  (define (cell? k) (memq (x-name k) '(table:table-cell table:covered-table-cell)))
  (define (cells-in row)
    (define all
      (append* (for/list ([k (in-list (x-elements row))] #:when (cell? k)) (make-list (max 1 (count-of (x-attr k 'table:number-columns-repeated) 1 max-columns)) k))))
    (if (> (length all) max-columns) (take all max-columns) all))

  (define (table! e)
    (define rows (rows-in e))
    (cond
      ;; a text has no table in a cell: what is in its cells is shown one after another
      [in-cell? (for* ([r (in-list rows)] [c (in-list (x-elements r))] #:when (eq? (x-name c) 'table:table-cell)) (blocks! (x-kids c)))]
      [(pair? rows) (next-line!) (whole-table! e (map cells-in rows) rows)]))
  (define (whole-table! e rows row-elements)
    (define widths (let ([all (columns-in e)]) (if (> (length all) max-columns) (take all max-columns) all)))
    (define columns (max 1 (length widths) (apply max (map length rows))))
    (define (fill-of family name properties) (color-of (said (style-look st family name) properties 'fo:background-color)))
    (define under (fill-of "table" (x-attr e 'table:style-name) 'style:table-properties))
    (define covered (make-vector columns 0))      ; how many rows from this one on are covered by a cell above or before
    (for ([cells (in-list rows)] [r (in-list row-elements)] [left (in-range (length rows) 0 -1)])
      (define row-fill (or (fill-of "table-row" (x-attr r 'table:style-name) 'style:table-row-properties) under))
      (for/fold ([cells cells]) ([column (in-range columns)])
        (define c (and (pair? cells) (first cells)))
        (cond
          [(or (not c) (positive? (vector-ref covered column)) (eq? (x-name c) 'table:covered-table-cell)) (break! 'cell '())]
          [else
           (define wide
             (let ([most (min (- columns column) (max 1 (count-of (x-attr c 'table:number-columns-spanned) 1 max-columns)))])
               (or (for/first ([i (in-range 1 most)] #:when (positive? (vector-ref covered (+ column i)))) i) most)))
           (define high (max 1 (count-of (x-attr c 'table:number-rows-spanned) 1 left)))
           (for ([i (in-range wide)]) (vector-set! covered (+ column i) high))
           (define more
             (given (cons 'column-span (and (> wide 1) wide)) (cons 'row-span (and (> high 1) high))
                    (cons 'fill (or (fill-of "table-cell" (x-attr c 'table:style-name) 'style:table-cell-properties) row-fill))))
           (set! in-cell? #t)
           (blocks! (x-kids c))
           (if pending (settle! 'cell more) (break! 'cell more))
           (set! in-cell? #f)])
        (if (pair? cells) (rest cells) '()))
      (for ([i (in-range columns)]) (vector-set! covered i (max 0 (sub1 (vector-ref covered i)))))
      (break! 'row '()))
    (break! 'table (given (cons 'column-widths (and (= (length widths) columns) (andmap (lambda (w) (and w (positive? w))) widths) (map pixels widths))))))

  (blocks! (x-kids body))
  (settle! #f)
  (when (zero? (builder-at b)) (break! #f '()))
  (built b))

;; The paragraphs of a part of the document, those in lists and tables too; at most so many.
(define (paragraphs-in elements [most +inf.0])
  (define found '())
  (let look ([all elements])
    (for ([e (in-list all)] #:break (>= (length-up-to found 2) most))
      (case (x-name e)
        [(text:p text:h) (set! found (cons e found))]
        [(office:change-info office:annotation) (void)]
        [else (look (x-elements e))])))
  (reverse found))
(define (length-up-to l n) (cond [(or (null? l) (zero? n)) 0] [else (add1 (length-up-to (cdr l) (sub1 n)))]))

;; The words of a note or a comment.
(define (words-in elements)
  (define out (open-output-string))
  (for ([p (in-list (paragraphs-in elements))] [i (in-naturals)])
    (when (positive? i) (newline out))
    (let say ([e p])
      (for ([k (in-list (x-kids e))])
        (cond [(string? k) (write-string k out)]
              [(not (x? k)) (void)]
              [else (case (x-name k)
                      [(text:s) (write-string (make-string (count-of (x-attr k 'text:c) 1 100) #\space) out)]
                      [(text:tab text:line-break) (write-string " " out)]
                      [(text:note office:annotation) (void)]
                      [else (say k)])]))))
  (string->immutable-string (string-trim (get-output-string out))))

;; Where a link goes: LibreOffice writes "#Name|outline" for a heading and says in the same way what else is meant.
(define (place-of href)
  (string->immutable-string (if (string-prefix? href "#") (regexp-replace #rx"[|](outline|table|graphic|frame|region|ole|text|sequence)$" href "") href)))
