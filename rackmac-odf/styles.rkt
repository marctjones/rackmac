#lang racket/base
;; The styles of an OpenDocument file (part 3, chapters 16 and 20). A look is what a style comes to with the ones that it is based on and the default of its
;; family: a hash from a kind of properties, such as 'style:text-properties, to a hash from the name of each to what it says.
(require racket/contract/base racket/list racket/string "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "package.rkt")
(provide
 (contract-out
  [styles? (-> any/c boolean?)]
  ;; Two sets of a file: of what is in its content, and of what is in its styles.xml, such as master pages. Each has names of its own beside the common ones.
  [read-styles (-> office-file? (or/c #f x?) (or/c #f x?) (values styles? styles?))]      ; of content.xml: its automatic styles and its fonts
  [styles-in (-> (or/c #f x?) (or/c #f x?) (or/c #f x?) (values styles? styles?))]       ; the same, of the outermost element of styles.xml
  [styles-with (-> styles? x? boolean? styles?)]             ; with one more style, automatic or common
  [styles-root (-> styles? (or/c #f x?))]                    ; of styles.xml
  [style-look (-> styles? string? (or/c #f string?) hash?)]  ; family and name; #f for the default of the family
  [look-over (-> styles? hash? string? string? hash?)]       ; a look with a style of this family and name put over it, as for some letters of a paragraph
  [look-with (-> hash? x? hash?)]                            ; a look with what one style's own element says put over it
  [style-chain (-> styles? string? (or/c #f string?) (listof x?))]      ; the style and those it is based on, the nearest first
  [style-named (-> styles? symbol? string? (or/c #f x?))]    ; another element by its own name and its style:name, or draw:name, such as a list style
  [said (-> hash? symbol? symbol? (or/c #f string?))]        ; in a look: a kind of properties and one of them
  [font-of (-> styles? hash? (or/c #f string?))]
  ;; values
  [points (-> (or/c #f string?) (or/c #f real?))]            ; a length
  [part-of-one (-> (or/c #f string?) (or/c #f real?))]       ; "50%"
  [color-of (-> (or/c #f string?) (or/c #f string?))]        ; "#rrggbb"
  [border-of (-> (or/c #f string?) (or/c #f (list/c real? symbol? string?)))]      ; points, solid and so on, colour; #f for none
  [count-of (-> (or/c #f string?) exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer?)]))      ; the usual one and the most

;; named: (cons element's-name name) -> the element, and for a style (cons family name). defaults: family -> its element. fonts: name -> family.
(struct styles (root named defaults fonts looks))

(define (read-styles f automatic font-faces) (styles-in (office-tree f "styles.xml") automatic font-faces))
(define (styles-in root automatic font-faces)
  (define common (element root 'office:styles))
  (define fonts
    (for*/fold ([all (hash)]) ([faces (in-list (list (element root 'office:font-face-decls) font-faces))] #:when faces [e (in-list (x-elements faces))])
      (define family (x-attr e 'svg:font-family))
      (hash-set all (x-attr e 'style:name "") (if family (plain-family family) (x-attr e 'style:name "")))))
  (define shared (index (hash) common))
  (define defaults (for/hash ([e (in-list (if common (x-elements common) '()))] #:when (eq? (x-name e) 'style:default-style)) (values (x-attr e 'style:family "") e)))
  (define (with own) (styles root (index shared own) defaults fonts (make-hash)))
  (values (with automatic) (with (element root 'office:automatic-styles))))

(define (styles-with st e common?)
  (define root (styles-root st))
  ;; a file need not have common styles, nor styles.xml: a new one has neither
  (define (with-common root)
    (define its (element root 'office:styles))
    (define more (if its (struct-copy x its [kids (append (x-kids its) (list e))]) (x 'office:styles '() (list e))))
    (struct-copy x root [kids (if its (map (lambda (k) (if (eq? k its) more k)) (x-kids root)) (cons more (x-kids root)))]))
  (define new-root (if common? (with-common (or root (x 'office:document-styles '() '()))) root))
  (struct-copy styles st [root new-root] [named (hash-set (styles-named st) (cons (x-attr e 'style:family "") (x-attr e 'style:name "")) e)] [looks (make-hash)]))

(define (index all e)
  (for/fold ([all all]) ([s (in-list (if e (x-elements e) '()))])
    (define name (or (x-attr s 'style:name) (x-attr s 'draw:name)))
    (cond [(not name) all]
          [(eq? (x-name s) 'style:style) (hash-set all (cons (x-attr s 'style:family "") name) s)]
          [else (hash-set all (cons (x-name s) name) s)])))
(define (style-named st what name) (hash-ref (styles-named st) (cons what name) #f))

(define most-based 50)       ; how many styles one can be based on; a file can have them go in a circle
(define (style-chain st family name)
  (let next ([name name] [left most-based])
    (define e (and name (positive? left) (hash-ref (styles-named st) (cons family name) #f)))
    (if e (cons e (next (x-attr e 'style:parent-style-name) (sub1 left))) '())))

(define (style-look st family name)
  (hash-ref! (styles-looks st) (cons family name)
             (lambda ()
               (define default (hash-ref (styles-defaults st) family #f))
               (for/fold ([look (hasheq)]) ([e (in-list (append (if default (list default) '()) (reverse (style-chain st family name))))])
                 (over look e)))))
(define (look-over st look family name) (for/fold ([look look]) ([e (in-list (reverse (style-chain st family name)))]) (over look e)))
(define (look-with look e) (over look e))
(define (over look e)
  (for/fold ([look look]) ([p (in-list (x-elements e))] #:when (regexp-match? #rx"^(style|loext):.*-properties$" (symbol->string (x-name p))))
    ;; LibreOffice writes those that the standard has no place for under a name of its own
    (define kind (if (eq? (x-name p) 'loext:graphic-properties) 'style:graphic-properties (x-name p)))
    (hash-set look kind
              (for/fold ([its (hash-ref look kind (hasheq))]) ([a (in-list (x-attrs p))])
                (define-values (name v) (values (car a) (cdr a)))
                (case name
                  ;; a part of the size that is there without it
                  [(fo:font-size)
                   (define part (part-of-one v))
                   (define before (points (hash-ref its name #f)))
                   (cond [(not part) (hash-set its name v)] [before (hash-set its name (format "~apt" (exact->inexact (* part before))))] [else its])]
                  ;; the later of the two ways to name a font holds, and so does the later of all sides at once and one side
                  [(style:font-name) (hash-set (hash-remove its 'fo:font-family) name v)]
                  ;; a colour of its own is no longer the window's
                  [(fo:color) (hash-set (if (x-attr p 'style:use-window-font-color) its (hash-remove its 'style:use-window-font-color)) name v)]
                  [(fo:font-family) (if (x-attr p 'style:font-name) its (hash-set (hash-remove its 'style:font-name) name v))]
                  [(fo:border fo:padding fo:margin)
                   (for/fold ([its (hash-set its name v)]) ([side (in-list '(left right top bottom))])
                     (define one (string->symbol (format "~a-~a" name side)))
                     (if (x-attr p one) its (hash-remove its one)))]
                  [else (hash-set its name v)])))))

(define (said look properties name) (hash-ref (hash-ref look properties (hasheq)) name #f))
(define (font-of st look)
  (define family (said look 'style:text-properties 'fo:font-family))
  (define name (said look 'style:text-properties 'style:font-name))
  (define found (cond [family (plain-family family)] [name (hash-ref (styles-fonts st) name name)] [else #f]))
  (and found (not (string=? found "")) found))
;; The first of the names in a list as CSS writes one.
(define (plain-family s)
  (define m (regexp-match #px"^\\s*(?:'([^']*)'|\"([^\"]*)\"|([^,]*))" s))
  (string-trim (or (cadr m) (caddr m) (cadddr m) "")))

;; ---- values -----------------------------------------------------------------------------------------

(define longest 200000)       ; points
(define (number-of s) (string->number s 10 'read 'decimal-as-inexact))
(define (points s)
  (define m (and s (regexp-match #px"^\\s*([-+]?(?:[0-9]{1,9}(?:[.][0-9]{0,15})?|[.][0-9]{1,15}))\\s*(in|inch|cm|mm|pt|pc|px)?\\s*$" s)))
  (and m
       (let ([n (number-of (cadr m))]
             [unit (case (caddr m) [("in" "inch") 72] [("cm") 28.346456692913385] [("mm") 2.8346456692913385] [("pc") 12] [("px") 0.75] [("pt") 1] [else 0])])
         (max (- longest) (min longest (* 1.0 n unit))))))
(define (part-of-one s)
  (define m (and s (regexp-match #px"^\\s*([-+]?[0-9]{1,6}(?:[.][0-9]{0,15})?)%\\s*$" s)))
  (and m (/ (number-of (cadr m)) 100.0)))
(define (color-of s) (and s (regexp-match? #px"^#[0-9a-fA-F]{6}$" s) (string->immutable-string (string-downcase s))))
(define (border-of s)
  (define parts (string-split (or s "")))
  (define width (for/or ([p (in-list parts)]) (points p)))
  (define color (or (for/or ([p (in-list parts)]) (color-of p)) "#000000"))
  (define style (for/or ([p (in-list parts)]) (and (member p '("solid" "double" "dotted" "dashed" "fine-dashed" "dash-dot" "dash-dot-dot" "double-thin" "groove" "ridge" "inset" "outset")) (string->symbol p))))
  (and style (list (or width 0.75) style color)))
(define (count-of s usual most)
  (define n (and s (regexp-match? #px"^\\s*[0-9]{1,15}\\s*$" s) (string->number (string-trim s))))
  (min most (or n usual)))
