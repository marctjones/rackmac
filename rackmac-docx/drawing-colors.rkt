#lang racket/base
;; The colours, fills and lines of DrawingML (ECMA-376, part 1, chapter 20.1), worked out with a theme. A colour is "#rrggbb", or "#aarrggbb" when
;; something shows through it. What a file has wrong is taken for what is not there.
(require racket/contract/base racket/list racket/string "office-file.rkt" "xml.rkt")
(provide
 emu number-in hex->channels
 (contract-out
  [struct theme ([colors hash?] [major (or/c #f string?)] [minor (or/c #f string?)] [fills list?] [lines list?] [grounds list?])]
  [read-theme (-> (or/c #f x?) theme?)]
  ;; Names of a slide's own, such as tx1, for those of the theme, such as dk1: of a master's clrMap.
  [read-color-map (-> (or/c #f x?) hash?)]
  [struct palette ([theme theme?] [map hash?] [own (or/c #f string?)])]     ; own: what the colour phClr, for "that of the shape", stands for
  [color-in (-> (or/c #f x?) palette? (or/c #f string?))]                   ; of the first colour in an element
  ;; What an element that holds a fill is filled with: a colour, (list 'linear degrees stops turns?), (list 'radial stops middle), with stops as (cons part colour) and the
  ;; middle as parts of the width and the height, turns?: whether it is mirrored and turned with its shape, (list 'picture relation-id crop how), 'none, 'group for that of the group round it, or #f when it says nothing.
  ;; how: a hash that may have 'opacity; 'into, the parts at the left, top, right and bottom that a picture leaves free or, below 0, goes beyond; 'tile, (list x y
  ;; across down align), for one that is repeated: moved by x and y in points, that many times its size, and where the first one is, such as "tl"; 'colors, the
  ;; two between which its light and dark are; 'levels, (cons more times), what is added to its light and how far that is spread from the middle;
  ;; 'clear, the colour that is seen through; 'ground?, for one that a theme brings, whose name is one of the theme's relations.
  [fill-in (-> (or/c #f x?) palette? any/c)]
  ;; A line: (vector width fill dash head tail), each #f when it is not said; width in points, head and tail whether it has an arrow there.
  [line-of (-> (or/c #f x?) palette? (or/c #f vector?))]
  [themed-fill (-> (or/c #f x?) palette? any/c)]        ; of a shape's fillRef or a background's bgRef
  [themed-line (-> (or/c #f x?) palette? (or/c #f vector?))]))   ; of its lnRef

;; ---- numbers ----------------------------------------------------------------------------------------

(define (number-of s) (and s (regexp-match? #px"^\\s*[-+]?[0-9]{1,15}([.][0-9]{1,15})?\\s*$" s) (string->number (string-trim (string-trim s) "+" #:right? #f) 10)))
(define (number-in e name) (and e (number-of (x-attr e name))))
;; A length in points. There are 12,700 of the file's units in one. None is longer than fifty slides.
(define longest 200000)
(define (emu e name) (let ([n (number-in e name)]) (and n (max (- longest) (min longest (/ n 12700.0))))))
;; A part of one, in thousandths of a percent, or as "50%", which newer files write.
(define (part-of s)
  (cond [(not s) #f]
        [(regexp-match #rx"^(.*)%$" s) => (lambda (m) (let ([n (number-of (cadr m))]) (and n (/ n 100.0))))]
        [(number-of s) => (lambda (n) (/ n 100000.0))]
        [else #f]))
(define (part-in e name) (and e (part-of (x-attr e name))))

;; ---- colours ----------------------------------------------------------------------------------------

(struct theme (colors major minor fills lines grounds))
(struct palette (theme map own))

(define usual-colors
  (hash "dk1" "#000000" "lt1" "#ffffff" "dk2" "#44546a" "lt2" "#e7e6e6" "accent1" "#4472c4" "accent2" "#ed7d31" "accent3" "#a5a5a5" "accent4" "#ffc000"
        "accent5" "#5b9bd5" "accent6" "#70ad47" "hlink" "#0563c1" "folHlink" "#954f72"))
(define usual-map
  (hash "bg1" "lt1" "tx1" "dk1" "bg2" "lt2" "tx2" "dk2" "accent1" "accent1" "accent2" "accent2" "accent3" "accent3" "accent4" "accent4" "accent5" "accent5"
        "accent6" "accent6" "hlink" "hlink" "folHlink" "folHlink"))

(define (read-theme root)
  (define elements (or (first-named root "themeElements") root))      ; a chart's own colours stand in no themeElements
  (define nothing (palette (theme usual-colors #f #f '() '() '()) usual-map #f))
  (define colors
    (for/fold ([all usual-colors]) ([e (in-list (let ([s (first-named elements "clrScheme")]) (if s (x-elements s) '())))])
      (define c (color-in e nothing))
      (if c (hash-set all (local-name e) c) all)))
  (define fonts (first-named elements "fontScheme"))
  (define (font name)
    (define face (let ([e (first-named (first-named fonts name) "latin")]) (and e (x-attr e 'typeface))))
    (and face (not (string=? face "")) face))
  (define formats (first-named elements "fmtScheme"))
  (define (list-named name) (let ([e (first-named formats name)]) (if e (x-elements e) '())))
  (theme colors (font "majorFont") (font "minorFont") (list-named "fillStyleLst") (list-named "lnStyleLst") (list-named "bgFillStyleLst")))

(define (read-color-map e)
  (for/fold ([all usual-map]) ([a (in-list (if e (x-attrs e) '()))]) (hash-set all (symbol->string (car a)) (cdr a))))

(define color-elements '("srgbClr" "schemeClr" "sysClr" "prstClr" "scrgbClr" "hslClr"))
(define (color-element? e) (member (local-name e) color-elements))
(define (color-in e p)
  (define c (and e (findf color-element? (x-elements e))))
  (and c (color-of c p)))
(define (color-of c p)
  (define base (and (color-element? c) (channels-of c p)))
  (and base (changed base (x-elements c))))

;; Red, green, blue and how much it covers, from 0 to 1.
(define (channels-of c p)
  (case (local-name c)
    [("srgbClr") (hex->channels (x-attr c 'val ""))]
    [("sysClr") (or (hex->channels (x-attr c 'lastClr "")) (if (regexp-match? #rx"[Tt]ext" (x-attr c 'val "")) '(0.0 0.0 0.0 1.0) '(1.0 1.0 1.0 1.0)))]
    [("schemeClr")
     (define name (x-attr c 'val ""))
     (define its (if (string=? name "phClr") (palette-own p) (hash-ref (theme-colors (palette-theme p)) (hash-ref (palette-map p) name name) #f)))
     (and its (hex->channels its))]
    [("prstClr") (hex->channels (hash-ref named-colors (string-downcase (x-attr c 'val "")) "808080"))]
    [("scrgbClr") (append (for/list ([k (in-list '(r g b))]) (from-linear (held (or (part-in c k) 0.0)))) '(1.0))]
    [else (append (hsl->rgb (/ (or (number-in c 'hue) 0) 21600000.0) (held (or (part-in c 'sat) 0.0)) (held (or (part-in c 'lum) 0.0))) '(1.0))]))
(define (hex->channels s)
  (define m (regexp-match #px"^#?([0-9a-fA-F]{2})?([0-9a-fA-F]{6})$" s))
  (define (channel digits) (/ (string->number digits 16) 255.0))
  (and m (append (for/list ([i (in-list '(0 2 4))]) (channel (substring (caddr m) i (+ i 2)))) (list (if (cadr m) (channel (cadr m)) 1.0)))))
(define (channels->hex all)
  (define (two v) (let ([s (number->string (inexact->exact (round (* 255 (held v)))) 16)]) (if (= (string-length s) 1) (string-append "0" s) s)))
  (define alpha (two (fourth all)))
  (string->immutable-string (string-append* "#" (if (string=? alpha "ff") "" alpha) (map two (take all 3)))))
(define (held-within low high v) (max low (min high v)))
(define (held v) (max 0.0 (min 1.0 v)))

(define (to-linear v) (if (<= v 0.04045) (/ v 12.92) (expt (/ (+ v 0.055) 1.055) 2.4)))
(define (from-linear v) (if (<= v 0.0031308) (* v 12.92) (- (* 1.055 (expt v (/ 1 2.4))) 0.055)))

;; What the elements in a colour do to it, one after the other.
(define (changed base changes)
  (channels->hex
   ;; between gamma and invGamma, which PowerPoint writes for colours of its older files, light is counted as the numbers of the colour are
   (for/fold ([c base] [plain? #f] #:result c) ([e (in-list changes)])
     (define name (local-name e))
     (define v (or (part-in e 'val) 1.0))
     (define alpha (fourth c))
     (define (each f) (append (for/list ([x (in-list (take c 3))]) (held (f x))) (list alpha)))
     (define (by-hsl f)
       (define-values (h s l) (rgb->hsl (first c) (second c) (third c)))
       (define-values (h* s* l*) (f h s l))
       (append (hsl->rgb h* (held s*) (held l*)) (list alpha)))
     (define (lit f) (each (if plain? f (lambda (x) (from-linear (held (f (to-linear x))))))))
     (define its
      (case name
        [("alpha") (list (first c) (second c) (third c) (held v))]
        [("alphaMod") (list (first c) (second c) (third c) (held (* alpha v)))]
        [("alphaOff") (list (first c) (second c) (third c) (held (+ alpha v)))]
        [("lumMod") (by-hsl (lambda (h s l) (values h s (* l v))))]
        [("lumOff") (by-hsl (lambda (h s l) (values h s (+ l v))))]
        [("lum") (by-hsl (lambda (h s _l) (values h s v)))]
        [("satMod") (by-hsl (lambda (h s l) (values h (* s v) l)))]
        [("satOff") (by-hsl (lambda (h s l) (values h (+ s v) l)))]
        [("sat") (by-hsl (lambda (h _s l) (values h v l)))]
        [("hueOff") (by-hsl (lambda (h s l) (let ([t (+ h (/ (or (number-in e 'val) 0) 21600000.0))]) (values (- t (floor t)) s l))))]
        [("tint") (lit (lambda (x) (+ (* v x) (- 1 v))))]
        [("shade") (lit (lambda (x) (* v x)))]
        [("inv") (each (lambda (x) (- 1 x)))]
        [("gray") (define g (+ (* 0.3 (first c)) (* 0.59 (second c)) (* 0.11 (third c)))) (list g g g alpha)]
        [else c]))
     (values its (case name [("gamma") #t] [("invGamma") #f] [else plain?])))))

(define (rgb->hsl r g b)
  (define-values (high low) (values (max r g b) (min r g b)))
  (define l (/ (+ high low) 2))
  (define d (- high low))
  (cond
    [(< d 1e-9) (values 0.0 0.0 l)]
    [else
     (define s (/ d (if (> l 0.5) (- 2 high low) (+ high low))))
     (define h (cond [(= high r) (+ (/ (- g b) d) (if (< g b) 6 0))] [(= high g) (+ (/ (- b r) d) 2)] [else (+ (/ (- r g) d) 4)]))
     (values (/ h 6) s l)]))
(define (hsl->rgb h s l)
  (define q (if (< l 0.5) (* l (+ 1 s)) (- (+ l s) (* l s))))
  (define p (- (* 2 l) q))
  (for/list ([shift (in-list '(1/3 0 -1/3))])
    (define t (let ([t (+ h shift)]) (- t (floor t))))
    (exact->inexact (cond [(< t 1/6) (+ p (* (- q p) 6 t))] [(< t 1/2) q] [(< t 2/3) (+ p (* (- q p) (- 2/3 t) 6))] [else p]))))

;; Those that files use; another one is grey.
(define named-colors
  (hash "black" "000000" "white" "ffffff" "red" "ff0000" "green" "008000" "blue" "0000ff" "yellow" "ffff00" "cyan" "00ffff" "aqua" "00ffff" "magenta" "ff00ff"
        "fuchsia" "ff00ff" "gray" "808080" "grey" "808080" "ltgray" "d3d3d3" "lightgray" "d3d3d3" "dkgray" "a9a9a9" "darkgray" "a9a9a9" "silver" "c0c0c0"
        "maroon" "800000" "olive" "808000" "lime" "00ff00" "teal" "008080" "navy" "000080" "purple" "800080" "orange" "ffa500" "gold" "ffd700" "pink" "ffc0cb"
        "brown" "a52a2a" "tan" "d2b48c" "beige" "f5f5dc" "ivory" "fffff0" "indigo" "4b0082" "violet" "ee82ee" "coral" "ff7f50" "crimson" "dc143c"
        "dkblue" "00008b" "dkgreen" "006400" "dkred" "8b0000" "ltblue" "add8e6" "ltgreen" "90ee90" "steelblue" "4682b4" "slategray" "708090"))

;; ---- fills and lines --------------------------------------------------------------------------------

(define fill-elements '("noFill" "solidFill" "gradFill" "blipFill" "pattFill" "grpFill"))
(define (fill-in e p) (let ([f (and e (findf (lambda (k) (member (local-name k) fill-elements)) (x-elements e)))]) (and f (fill-of f p))))
(define (fill-of f p)
  (case (local-name f)
    [("noFill") 'none]
    [("grpFill") 'group]
    [("solidFill") (color-in f p)]
    [("gradFill")
     (define stops
       (sort (for*/list ([g (in-list (named (first-named f "gsLst") "gs"))] [c (in-value (color-in g p))] #:when c) (cons (held (or (part-in g 'pos) 0.0)) c))
             < #:key car))
     (define around (first-named f "path"))
     (cond [(null? stops) #f]
           [(null? (cdr stops)) (cdar stops)]
           [around                            ; from the middle out
            (define to (first-named around "fillToRect"))
            (define (side k) (or (part-in to k) 0.0))
            (define (between a b) (held (/ (+ a (- 1 b)) 2)))
            (list 'radial stops (if to (cons (between (side 'l) (side 'r)) (between (side 't) (side 'b))) '(0.5 . 0.5)))]
           [else (list 'linear (/ (or (number-in (first-named f "lin") 'ang) 0) 60000.0) stops (not (member (x-attr f 'rotWithShape "1") '("0" "false"))))])]
    [("pattFill") (mixed (color-in (first-named f "fgClr") p) (color-in (first-named f "bgClr") p))]
    [else
     (define blip (first-named f "blip"))
     (define crop (first-named f "srcRect"))
     (define id (and blip (x-attr blip 'r:embed)))
     (define sides '(l t r b))
     (define tile (first-named f "tile"))
     (define into (first-named (first-named f "stretch") "fillRect"))
     ;; less than nothing cut off is room beside the picture
     (define cuts (for/list ([k (in-list sides)]) (max -20.0 (min 0.99 (or (part-in crop k) 0.0)))))
     (define-values (across down) (values (max 0.01 (- 1 (first cuts) (third cuts))) (max 0.01 (- 1 (second cuts) (fourth cuts)))))
     (define places
       (for/list ([k (in-list sides)] [cut (in-list cuts)] [long (in-list (list across down across down))])
         (+ (max -20.0 (min 0.99 (or (part-in into k) 0.0))) (max 0.0 (/ (- cut) long)))))
     (define faded (part-in (first-named blip "alphaModFix") 'amt))
     (define tones (let ([d (first-named blip "duotone")]) (and d (filter values (for/list ([c (in-list (x-elements d))]) (color-of c p))))))
     (define light (first-named blip "lum"))
     (define-values (bright contrast) (values (or (part-in light 'bright) 0.0) (or (part-in light 'contrast) 0.0)))
     (define cleared
       (let* ([change (first-named blip "clrChange")] [to (first-named (first-named change "clrTo") "srgbClr")])
         (and to (let ([a (part-in (first-named to "alpha") 'val)]) (and a (zero? a))) (color-in (first-named change "clrFrom") p))))
     (define (times k) (let ([v (part-in tile k)]) (if (and v (> (abs v) 0.001)) (min 100.0 (abs v)) 1.0)))
     (define how
       (for/hasheq ([(k v) (in-hash (hasheq 'opacity (and faded (< faded 1) (held faded))
                                            'into (and (not (andmap zero? places)) places)
                                            'tile (and tile (list (or (emu tile 'tx) 0.0) (or (emu tile 'ty) 0.0) (times 'sx) (times 'sy) (x-attr tile 'algn "tl")))
                                            'colors (and tones (= (length tones) 2) tones)
                                            'levels (and (not (and (zero? bright) (zero? contrast)))
                                                         (cons (held-within -1.0 1.0 (/ bright 2)) (if (positive? contrast) (/ 1 (max 0.01 (- 1 contrast))) (max 0.0 (+ 1 contrast)))))
                                            'clear cleared))]
                    #:when v)
         (values k v)))
     (and id (list 'picture id (and crop (for/list ([cut (in-list cuts)]) (max 0.0 cut))) how))]))
;; A pattern of two colours looks from afar like the one between them.
(define (mixed a b)
  (cond [(and a b) (channels->hex (for/list ([x (in-list (hex->channels a))] [y (in-list (hex->channels b))]) (/ (+ x y) 2)))]
        [else (or a b)]))

(define (line-of e p)
  (and e
       (let ([dash (first-named e "prstDash")])
         (define (arrow? name) (let ([a (first-named e name)]) (and a (not (string=? (x-attr a 'type "none") "none")))))
         (vector (emu e 'w) (fill-in e p) (and dash (string->symbol (x-attr dash 'val "solid"))) (arrow? "headEnd") (arrow? "tailEnd")))))

;; The entry that a shape's style names by its number, from 1; 0 is none. It is drawn in the colour that the reference has.
(define (entry-named ref all) (let ([i (and ref (number-in ref 'idx))]) (and i (exact-positive-integer? i) (<= i (length all)) (list-ref all (sub1 i)))))
(define (in-its-color ref p) (struct-copy palette p [own (color-in ref p)]))
(define (themed-fill ref p)
  (define i (and ref (number-in ref 'idx)))
  (define t (palette-theme p))
  (cond [(not (exact-nonnegative-integer? i)) #f]
        [(or (= i 0) (= i 1000)) 'none]
        [else
         (define all (if (> i 1000) (theme-grounds t) (theme-fills t)))
         (define at (sub1 (if (> i 1000) (- i 1000) i)))
         (define f (and (< at (length all)) (list-ref all at)))
         (define its (and f (fill-of f (in-its-color ref p))))
         (cond [(and (pair? its) (eq? (car its) 'picture)) (list 'picture (second its) (third its) (hash-set (fourth its) 'ground? #t))]
               [(or (string? its) (pair? its)) its]
               [else (color-in ref p)])]))
(define (themed-line ref p) (line-of (entry-named ref (theme-lines (palette-theme p))) (in-its-color ref p)))
