#lang racket/base
;; A Markdown deck as a PowerPoint file (docs/SLIDES.md, "Slides from Markdown"): the one way that Rackmac shows, presents, prints and exports such a deck, so that all
;; of them look the same. The file is a whole one, with a master, layouts and a theme, so that a person can go on with it in PowerPoint.
;;
;; A deck says what is on a slide and not where. The title and the words go into the layout's own places; code, tables and pictures stand below one another between
;; them, or a picture beside the words where it would come out small below them. What does not fit is made smaller. How high words are is only guessed here, from the
;; number of letters: whoever draws them makes them fit.
(require racket/contract/base racket/list racket/match racket/math racket/string file/zip
         "../rackmac-flow/main.rkt" "../rackmac-slides/main.rkt")
(provide
 (contract-out
  ;; bytes: the .pptx file. steps: for each slide what comes later in a show: (cons place step), where place is the shape's among those of the slide, and step a number,
  ;; or a list of one for each paragraph. missing: for each slide, sentences about what is not on it. sources: for each slide what its shapes are made of, (cons place source): by the
  ;; 'source of a block (main.rkt) (list 'words id) with the first of its blocks, (list 'code id), (list 'table rows) with an id for each cell of a row, or #f, and
  ;; (list 'picture id n), the n-th picture of that block. What is on the slide without being in its text, such as the footer, has none.
  [struct made-pptx ([bytes bytes?]
                     [steps (listof (listof (cons/c exact-nonnegative-integer? (or/c exact-nonnegative-integer? (listof exact-nonnegative-integer?)))))]
                     [missing (listof (listof string?))]
                     [sources (listof (listof (cons/c exact-nonnegative-integer? (cons/c (or/c 'words 'code 'table 'picture) list?))))])]
  ;; picture: gives for an address the bytes of a PNG, JPEG, GIF or BMP file and its width and height, or #f.
  [deck->pptx (->* (slides-view?) (#:picture (-> string? (or/c #f (list/c bytes? exact-positive-integer? exact-positive-integer?)))) made-pptx?)]
  [deck-picture-refs (-> deck? (listof string?))]        ; the addresses of the pictures that it asks for
  ;; A color of CSS as six digits: #rgb, #rrggbb, rgb(…) or one of the usual names.
  [css-color (-> any/c (or/c #f string?))]))

(struct made-pptx (bytes steps missing sources))

;; ---- themes -----------------------------------------------------------------------------------------

;; After Marp's three. light, dark: each (cons background words), and dark is for a slide of the class `invert`.
(struct theme (light dark accent centered?))
(define themes
  (hasheq 'default (theme '("FFFFFF" . "1F2328") '("0D1117" . "E6EDF3") "0969DA" #f)
          'gaia (theme '("FFF8E1" . "455A64") '("455A64" . "FFF8E1") "0288D1" #f)
          'uncover (theme '("FDFCFF" . "202228") '("202228" . "FFFFFF") "009DD5" #t)))
(define (theme-named name) (hash-ref themes name (lambda () (hash-ref themes 'default))))

(define color-names
  (hash "black" "000000" "white" "FFFFFF" "red" "FF0000" "green" "008000" "blue" "0000FF" "yellow" "FFFF00" "orange" "FFA500" "purple" "800080" "gray" "808080" "grey" "808080"
        "silver" "C0C0C0" "maroon" "800000" "navy" "000080" "teal" "008080" "olive" "808000" "lime" "00FF00" "aqua" "00FFFF" "cyan" "00FFFF" "magenta" "FF00FF" "fuchsia" "FF00FF"
        "pink" "FFC0CB" "brown" "A52A2A" "gold" "FFD700" "beige" "F5F5DC" "ivory" "FFFFF0" "lightblue" "ADD8E6" "lightgray" "D3D3D3" "lightgrey" "D3D3D3" "lightyellow" "FFFFE0"
        "lightgreen" "90EE90" "darkblue" "00008B" "darkgreen" "006400" "darkred" "8B0000" "darkgray" "A9A9A9" "darkgrey" "A9A9A9" "midnightblue" "191970" "steelblue" "4682B4"
        "tomato" "FF6347" "coral" "FF7F50" "salmon" "FA8072" "crimson" "DC143C" "indigo" "4B0082" "violet" "EE82EE" "whitesmoke" "F5F5F5" "aliceblue" "F0F8FF"))
(define (css-color v)
  (define s (if (string? v) (string-downcase (string-trim (string-trim v) #px"[\"']")) ""))
  (match s
    [(pregexp #px"^#([0-9a-f])([0-9a-f])([0-9a-f])[0-9a-f]?$" (list _ r g b)) (string-upcase (string-append r r g g b b))]
    [(pregexp #px"^#([0-9a-f]{6})([0-9a-f]{2})?$" (list _ all _)) (string-upcase all)]
    [(pregexp #px"^rgba?\\(\\s*([0-9]{1,3})[\\s,]+([0-9]{1,3})[\\s,]+([0-9]{1,3})\\b" (list _ r g b))
     (string-append* (for/list ([n (in-list (list r g b))]) (hex (min 255 (string->number n)))))]
    [_ (hash-ref color-names s #f)]))
(define (hex n) (string-upcase (string-append (if (< n 16) "0" "") (number->string n 16))))

;; ---- XML --------------------------------------------------------------------------------------------

(define (escaped s)
  (define plain (regexp-replace* #px"[\u0001-\u0008\u000B\u000C\u000E-\u001F\uFFFE\uFFFF]" (string-replace s "\u0000" "") ""))
  (for/fold ([s plain]) ([p (in-list '(("&" . "&amp;") ("<" . "&lt;") (">" . "&gt;") ("\"" . "&quot;")))]) (string-replace s (car p) (cdr p))))
(define (emu points) (exact-round (* 12700 points)))
(define (joined all) (string-append* all))
(define office "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(define spaces
  (string-append "xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\" xmlns:r=\"" office "\" xmlns:p=\"http://schemas.openxmlformats.org/presentationml/2006/main\""))
;; each (list id type target), and #t after it for one outside the file
(define (relations all)
  (format "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">~a</Relationships>"
          (joined (for/list ([r (in-list all)])
                    (format "<Relationship Id=\"~a\" Type=\"~a/~a\" Target=\"~a\"~a/>" (first r) office (second r) (escaped (third r)) (if (= (length r) 4) " TargetMode=\"External\"" ""))))))
(define (solid color) (format "<a:solidFill><a:srgbClr val=\"~a\"/></a:solidFill>" color))
(define (themed name) (format "<a:solidFill><a:schemeClr val=\"~a\"/></a:solidFill>" name))
(define (place-xml box [tag "a:xfrm"])
  (match-define (rect x y w h) box)
  (format "<~a><a:off x=\"~a\" y=\"~a\"/><a:ext cx=\"~a\" cy=\"~a\"/></~a>" tag (emu x) (emu y) (max 1 (emu w)) (max 1 (emu h)) tag))
(define group-start "<p:nvGrpSpPr><p:cNvPr id=\"1\" name=\"\"/><p:cNvGrpSpPr/><p:nvPr/></p:nvGrpSpPr><p:grpSpPr/>")

;; ---- what is on a slide, in the order it stands there -------------------------------------------------

;; words: paragraphs, items and quotes that follow one another. A picture's words are those that Markdown has for it, with Marp's sizes in them.
(struct words (blocks) #:transparent)
(struct program (block) #:transparent)
(struct grid (block) #:transparent)
(struct shown (ref words step source) #:transparent)

(define (pieces-of blocks)
  (define (pictures-in b) (for/list ([i (in-list (filter picture? (text-block-content* b)))] [n (in-naturals)]) (shown (atom-value i) (or (atom-text i) "") (block-step b) (nth-picture b n))))
  (define-values (pieces run-of)
    (for/fold ([pieces '()] [together '()]) ([b (in-list blocks)])
      (define (close) (if (null? together) pieces (cons (words (reverse together)) pieces)))
      (match b
        [(? image?) (values (cons (shown (image-ref b) (image-alt b) (block-step b) (nth-picture b 0)) (close)) '())]
        [(? code?) (values (cons (program b) (close)) '())]
        [(? table?) (values (cons (grid b) (close)) '())]
        [(or (? para?) (? item?))
         (define its (pictures-in b))
         (cond [(null? its) (values pieces (cons b together))]
               [else
                (define rest (without-pictures b))
                (define before (if rest (cons rest together) together))
                (values (append (reverse its) (if (null? before) pieces (cons (words (reverse before)) pieces))) '())])]
        [(? blockquote?) (values pieces (cons b together))]
        [_ (values pieces together)])))
  (reverse (if (null? run-of) pieces (cons (words (reverse run-of)) pieces))))
(define (source-of b) (hash-ref (node-attrs b) 'source #f))
(define (nth-picture b n) (let ([id (source-of b)]) (and id (list 'picture id n))))
;; Of the first of these blocks, in a quotation too.
;; Words that stand there instead of a picture are that picture's.
(define (words-source blocks)
  (or (and (pair? blocks) (para? (car blocks)) (hash-ref (node-attrs (car blocks)) 'instead #f)) (blocks-source blocks)))
(define (blocks-source blocks) (let ([id (for/or ([b (in-list blocks)]) (if (blockquote? b) (let ([its (blocks-source (blockquote-children b))]) (and its (second its))) (source-of b)))]) (and id (list 'words id))))
(define (picture? i) (and (atom? i) (eq? (atom-kind i) 'image) (string? (atom-value i))))

(define (text-block-content* b) (if (para? b) (para-content b) (item-content b)))
(define (without-pictures b)
  (define left (filter (lambda (i) (not (picture? i))) (text-block-content* b)))
  (cond [(andmap (lambda (i) (and (run? i) (string=? (string-trim (run-text i)) ""))) left) #f]
        [(para? b) (struct-copy para b [content left])]
        [else (struct-copy item b [content left])]))

;; ---- how much room it takes -------------------------------------------------------------------------

(define body-size 24.0)
(define code-size 18.0)
(define table-size 18.0)
(define gap 12.0)
(define (level-size level) (max 16.0 (- body-size (* 3.0 level))))
(define (heading-size role) (max 20.0 (- 32.0 (* 2.0 (or (heading-level role) 1)))))
(define (letters content) (for/sum ([i (in-list content)]) (cond [(run? i) (string-length (run-text i))] [else 1])))
(define (lines-in content size width)
  (define wide (* 0.5 size))
  (define-values (count n)
    (for/fold ([count 1] [n 0]) ([i (in-list content)])
      (if (and (atom? i) (eq? (atom-kind i) 'break)) (values (+ count 1 (quotient (max 0 (sub1 n)) (max 1 (exact-floor (/ width wide))))) 0) (values count (+ n (letters (list i)))))))
  (+ count (quotient (max 0 (sub1 n)) (max 1 (exact-floor (/ width wide))))))
(define (block-height b width [in 0.0])
  (match b
    [(? para?)
     (define size (if (heading-level (para-role b)) (heading-size (para-role b)) body-size))
     (+ 8.0 (* 1.2 size (lines-in (para-content b) size (- width in))))]
    [(? item?)
     (define size (level-size (item-level b)))
     (+ 6.0 (* 1.2 size (lines-in (item-content b) size (- width in (* 24.0 (add1 (item-level b)))))))]
    [(? blockquote?) (for/sum ([c (in-list (blockquote-children b))]) (block-height c width (+ in 24.0)))]
    [_ 0.0]))
(define (code-lines b) (regexp-split #rx"\n" (string-append* (map run-text (filter run? (code-content b))))))
(define (columns-of t) (max 1 (for/fold ([m 1]) ([r (in-list (table-rows t))]) (max m (length (row-cells r))))))
;; By the longest words of each column, but none is very narrow.
(define (column-widths t width)
  (define longest
    (for/list ([k (in-range (columns-of t))])
      (for/fold ([m 8]) ([r (in-list (table-rows t))] #:when (< k (length (row-cells r))))
        (max m (min 40 (for/sum ([b (in-list (cell-children (list-ref (row-cells r) k)))] #:when (para? b)) (letters (para-content b))))))))
  (define all (apply + longest))
  (for/list ([n (in-list longest)]) (* width (/ n all))))
(define (row-heights t width size)
  (define widths (column-widths t width))
  (for/list ([r (in-list (table-rows t))])
    (+ 9.0 (for/fold ([m (* 1.2 size)]) ([c (in-list (row-cells r))] [each (in-list widths)])
             (max m (for/sum ([b (in-list (cell-children c))] #:when (para? b)) (* 1.2 size (lines-in (para-content b) size (- each 14.4)))))))))
;; With letters of this part of their usual size.
(define (piece-height p width scale)
  (match p
    [(words blocks) (+ 8.0 (* scale (for/sum ([b (in-list blocks)]) (block-height b (/ width scale)))))]
    [(program b)
     (define lines (code-lines b))
     (define wide (* 0.6 code-size scale))
     (define fit (max 1 (exact-floor (/ (- width 24.0) wide))))
     (+ 20.0 (* 1.2 code-size scale (for/sum ([l (in-list lines)]) (add1 (quotient (max 0 (sub1 (string-length l))) fit)))))]
    [(grid t) (apply + (row-heights t width (* table-size scale)))]))

;; ---- pictures ---------------------------------------------------------------------------------------

;; What Marp says in a picture's words: a size, and how a background lies. extent: the picture's own.
(struct photo (bytes width height ref words step source))
(define marp-words #px"(?:^|\\s+)(?:bg|fit|contain|cover|auto|vertical|(?:left|right)(?::[0-9.]+%)?|[0-9.]+%|(?:w|h|width|height):\\S+|(?:blur|brightness|contrast|drop-shadow|grayscale|hue-rotate|invert|opacity|saturate|sepia)(?::\\S+)?)(?=\\s|$)")
(define (plain-words s) (string-trim (let on ([s s]) (let ([less (regexp-replace marp-words s "")]) (if (string=? less s) s (on less))))))
(define (said-length s key)
  (define m (regexp-match (pregexp (format "(?:^|\\s)(?:~a|~a):([0-9.]+)(px|pt|cm|mm|in|em)?(?=\\s|$)" (substring key 0 1) key)) s))
  (define n (and m (string->number (cadr m))))
  (and n (positive? n) (* n (case (caddr m) [("pt") 1.0] [("cm") 28.35] [("mm") 2.835] [("in") 72.0] [("em") 24.0] [else 0.75]))))
;; The size in points that the picture has by itself, and never more than so much room. A browser's pixel is three quarters of a point on a slide of this size.
(define (photo-size p width height)
  (define-values (w h) (values (* 0.75 (photo-width p)) (* 0.75 (photo-height p))))
  (define-values (sw sh) (values (said-length (photo-words p) "width") (said-length (photo-words p) "height")))
  (define-values (pw ph)
    (cond [(and sw sh) (values sw sh)] [sw (values sw (* h (/ sw w)))] [sh (values (* w (/ sh h)) sh)] [else (values w h)]))
  (define part (min 1.0 (/ width pw) (/ height ph)))
  (values (* part pw) (* part ph)))
(define (extension bytes)
  (cond [(regexp-match? #rx#"^\211PNG" bytes) "png"] [(regexp-match? #rx#"^\377\330\377" bytes) "jpeg"] [(regexp-match? #rx#"^GIF8" bytes) "gif"] [(regexp-match? #rx#"^BM" bytes) "bmp"] [else #f]))

;; ---- a slide ----------------------------------------------------------------------------------------

(define layout-names '(title-content title section two-content title-only body-only blank))
(define (layout-number name) (add1 (index-of layout-names name)))

;; media: bytes -> its name in the file, for all slides. Gives the slide's XML, its relations, its steps and its missing.
(define (slide->xml s d media! picture number)
  (define-values (width height) (values (deck-width d) (deck-height d)))
  (define attrs (slide-attrs s))
  (define (said key) (hash-ref attrs key (lambda () (hash-ref (deck-meta d) key #f))))
  (define classes (let ([c (said 'class)]) (if (string? c) (string-split c) '())))
  (define look (theme-named (deck-theme d)))
  (define centered? (and (or (theme-centered? look) (member "lead" classes)) #t))
  (define inverted? (and (member "invert" classes) #t))
  ;; What the slide says of its own colours is written on it, since not every program follows a slide that turns those of the theme round.
  (define ink (or (css-color (said 'color)) (and inverted? (cdr (theme-dark look)))))
  (define ground (or (css-color (said 'backgroundColor)) (and inverted? (car (theme-dark look)))))
  (define (between part) (solid (mixed (or ground (car (theme-light look))) (or ink (cdr (theme-light look))) part)))
  (define panel (if (or ink ground) (between 0.1) (themed "bg2")))
  (define line-ink (if (or ink ground) (between 0.8) (themed "tx2")))
  (define missing '())
  (define (miss! words) (set! missing (cons words missing)))
  (define links '())                       ; relations, the last first
  (define (relation! type target . outside)
    (define known (findf (lambda (l) (equal? (cdr l) (list* type target outside))) links))
    (cond [known (car known)]
          [else (define id (format "rId~a" (+ 2 (length links)))) (set! links (cons (list* id type target outside) links)) id]))
  (define shapes '())
  (define steps '())
  (define sources '())
  (define (add! make step [source #f])     ; make: from the shape's id
    (define place (+ 2 (length shapes)))
    (when source (set! sources (cons (cons place source) sources)))
    (set! shapes (cons (make place) shapes))
    (unless (if (list? step) (andmap zero? step) (zero? step)) (set! steps (cons (cons place step) steps))))
  (define (photo-of ref its-words step source)
    (define its (picture ref))
    (cond [(and its (extension (car its))) (photo (car its) (cadr its) (caddr its) ref its-words step source)]
          [else (miss! (format "A picture is not shown: ~a" ref)) #f]))

  ;; ---- words
  (define (run-xml text marks size #:bold? [bold? #f] #:quiet? [quiet? #f] #:own? [own? #f])
    (define target (hash-ref marks 'link #f))
    (define link (and (string? target) (regexp-match? #px"^(?i:https?://|mailto:)" target) (relation! "hyperlink" target #t)))
    (define code? (hash-ref marks 'code #f))
    (format "<a:r><a:rPr lang=\"en-US\"~a~a~a~a dirty=\"0\">~a~a~a</a:rPr><a:t>~a</a:t></a:r>"
            (if size (format " sz=\"~a\"" (exact-round (* 100 size))) "") (if (or bold? (hash-ref marks 'bold #f)) " b=\"1\"" "") (if (hash-ref marks 'italic #f) " i=\"1\"" "")
            (if (hash-ref marks 'strike #f) " strike=\"sngStrike\"" "")
            (cond [ink (solid ink)] [quiet? (themed "tx2")] [own? (themed "tx1")] [else ""])
            (if code? "<a:latin typeface=\"Courier New\"/><a:cs typeface=\"Courier New\"/>" (if own? "<a:latin typeface=\"+mn-lt\"/>" ""))
            (if link (format "<a:hlinkClick r:id=\"~a\"/>" link) "")
            (escaped text)))
  (define (content-xml content size #:bold? [bold? #f] #:quiet? [quiet? #f] #:own? [own? #f])
    (joined (for/list ([i (in-list content)])
              (match i
                [(? run?) (run-xml (run-text i) (run-marks i) size #:bold? bold? #:quiet? quiet? #:own? own?)]
                [(? atom?) (if (eq? (atom-kind i) 'break) "<a:br/>" (run-xml (or (atom-text i) "") (atom-marks i) size #:bold? bold? #:own? own?))]))))
  (define align (if centered? " algn=\"ctr\"" ""))
  ;; own?: for a box that takes after no place of the layout's, and so says itself how its words look. -> the XML of each paragraph, with its step
  (define (paragraphs blocks own? [in 0] [quiet? #f])
    (define (size n) (and own? n))
    (append*
     (for/list ([b (in-list blocks)])
       (match b
         [(? para?)
          (define level (heading-level (para-role b)))
          (list (cons (format "<a:p><a:pPr marL=\"~a\" indent=\"0\"~a><a:buNone/></a:pPr>~a</a:p>" (emu (* 24 in)) align
                              (content-xml (para-content b) (if level (heading-size (para-role b)) (size body-size)) #:bold? level #:quiet? quiet? #:own? own?))
                      (block-step b)))]
         [(? item?)
          (define level (min 8 (item-level b)))
          (define left (* 24 (+ in 1 level)))
          (define sign
            (cond [(eq? (item-kind b) 'ordered) "<a:buFont typeface=\"+mj-lt\"/><a:buAutoNum type=\"arabicPeriod\"/>"]
                  [(memq (item-task b) '(done cancelled)) "<a:buFont typeface=\"Segoe UI Symbol\"/><a:buChar char=\"\u2611\"/>"]
                  [(item-task b) "<a:buFont typeface=\"Segoe UI Symbol\"/><a:buChar char=\"\u2610\"/>"]
                  [else "<a:buFont typeface=\"Arial\"/><a:buChar char=\"\u2022\"/>"]))
          (list (cons (format "<a:p><a:pPr marL=\"~a\" indent=\"~a\" lvl=\"~a\"~a>~a</a:pPr>~a</a:p>" (emu left) (emu -24) level align sign (content-xml (item-content b) (size (level-size level)) #:quiet? quiet? #:own? own?))
                      (block-step b)))]
         [(? blockquote?)
          (define inside (paragraphs (blockquote-children b) own? (add1 in) #t))
          (define step (block-step b))
          (for/list ([p (in-list inside)]) (cons (car p) (max step (cdr p))))]
         [_ '()]))))
  ;; holder: the ph element's attributes, or #f for a box of its own. scale: the part of their size that the letters have.
  (define (words! blocks box holder scale anchor #:name name #:source [source (words-source blocks)])
    (define its (paragraphs blocks (not holder)))
    (add! (lambda (id)
            (format "<p:sp><p:nvSpPr><p:cNvPr id=\"~a\" name=\"~a ~a\"/><p:cNvSpPr~a/><p:nvPr>~a</p:nvPr></p:nvSpPr><p:spPr>~a~a</p:spPr><p:txBody><a:bodyPr wrap=\"square\"~a><a:normAutofit~a/></a:bodyPr><a:lstStyle/>~a</p:txBody></p:sp>"
                    id name (sub1 id) (if holder "" " txBox=\"1\"") (if holder (format "<p:ph~a/>" holder) "") (if box (place-xml box) "")
                    (if holder "" "<a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom>") (if anchor (format " anchor=\"~a\"" anchor) "")
                    (if (< scale 1.0) (format " fontScale=\"~a\"" (exact-round (* 100000 scale))) "")
                    (if (null? its) "<a:p><a:endParaRPr lang=\"en-US\"/></a:p>" (joined (map car its)))))
          (map cdr its) source))

  ;; ---- the other pieces
  (define (code! b box scale)
    (define lines (code-lines b))
    (define marks (hasheq 'code #t))
    (add! (lambda (id)
            (format "<p:sp><p:nvSpPr><p:cNvPr id=\"~a\" name=\"Code ~a\"/><p:cNvSpPr txBox=\"1\"/><p:nvPr/></p:nvSpPr><p:spPr>~a<a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom>~a</p:spPr><p:txBody><a:bodyPr wrap=\"square\" lIns=\"~a\" tIns=\"~a\" rIns=\"~a\" bIns=\"~a\"><a:normAutofit~a/></a:bodyPr><a:lstStyle/>~a</p:txBody></p:sp>"
                    id (sub1 id) (place-xml box) panel (emu 12) (emu 8) (emu 12) (emu 8) (if (< scale 1.0) (format " fontScale=\"~a\"" (exact-round (* 100000 scale))) "")
                    (joined (for/list ([l (in-list lines)])
                              (define plain (string-replace l "\t" "    "))
                              (if (string=? plain "") (format "<a:p><a:endParaRPr lang=\"en-US\" sz=\"~a\"/></a:p>" (exact-round (* 100 code-size))) (format "<a:p>~a</a:p>" (run-xml plain marks code-size #:own? #t)))))))
          (block-step b) (and (source-of b) (list 'code (source-of b)))))
  (define (table! t box scale)
    (define size (* table-size scale))
    (define columns (columns-of t))
    (define widths (column-widths t (rect-w box)))
    (define aligned (hash-ref (node-attrs t) 'alignments '()))
    (define (cell-xml c i head?)
      (define how (and (< i (length aligned)) (list-ref aligned i)))
      (define under (format "<a:lnL w=\"0\"><a:noFill/></a:lnL><a:lnR w=\"0\"><a:noFill/></a:lnR><a:lnT w=\"0\"><a:noFill/></a:lnT><a:lnB w=\"~a\">~a</a:lnB>" (if head? 19050 6350) line-ink))
      (format "<a:tc><a:txBody><a:bodyPr/><a:lstStyle/><a:p><a:pPr algn=\"~a\"/>~a</a:p></a:txBody><a:tcPr anchor=\"ctr\">~a~a</a:tcPr></a:tc>"
              (case how [(right) "r"] [(center) "ctr"] [else "l"])
              (string-append (if c (joined (for/list ([b (in-list (cell-children c))] #:when (para? b)) (content-xml (para-content b) size #:bold? head? #:own? #t))) "")
                             (format "<a:endParaRPr lang=\"en-US\" sz=\"~a\"/>" (exact-round (* 100 size))))
              under (if head? panel "<a:noFill/>")))
    (add! (lambda (id)
            (format "<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id=\"~a\" name=\"Table ~a\"/><p:cNvGraphicFramePr><a:graphicFrameLocks noGrp=\"1\"/></p:cNvGraphicFramePr><p:nvPr/></p:nvGraphicFramePr>~a<a:graphic><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/table\"><a:tbl><a:tblPr firstRow=\"1\"/><a:tblGrid>~a</a:tblGrid>~a</a:tbl></a:graphicData></a:graphic></p:graphicFrame>"
                    id (sub1 id) (place-xml box "p:xfrm") (joined (for/list ([w (in-list widths)]) (format "<a:gridCol w=\"~a\"/>" (emu w))))
                    (joined (for/list ([r (in-list (table-rows t))] [high (in-list (row-heights t (rect-w box) size))] [i (in-naturals)])
                              (define cells (row-cells r))
                              (format "<a:tr h=\"~a\">~a</a:tr>" (emu high)
                                      (joined (for/list ([k (in-range columns)]) (cell-xml (and (< k (length cells)) (list-ref cells k)) k (zero? i)))))))))
          (block-step t) (list 'table (for/list ([r (in-list (table-rows t))]) (for/list ([c (in-list (row-cells r))]) (for/or ([b (in-list (cell-children c))]) (source-of b)))))))
  ;; crop: parts of the picture that are cut off at the left and right, and at the top and bottom
  (define (picture! p box [crop-x 0.0] [crop-y 0.0])
    (define id-of (relation! "image" (string-append "../media/" (media! (photo-bytes p)))))
    (define (thousandths v) (exact-round (* 100000 v)))
    (add! (lambda (id)
            (format "<p:pic><p:nvPicPr><p:cNvPr id=\"~a\" name=\"Picture ~a\" descr=\"~a\"/><p:cNvPicPr><a:picLocks noChangeAspect=\"1\"/></p:cNvPicPr><p:nvPr/></p:nvPicPr><p:blipFill><a:blip r:embed=\"~a\"/>~a<a:stretch><a:fillRect/></a:stretch></p:blipFill><p:spPr>~a<a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom></p:spPr></p:pic>"
                    id (sub1 id) (escaped (plain-words (photo-words p))) id-of
                    (if (and (zero? crop-x) (zero? crop-y)) "" (format "<a:srcRect l=\"~a\" t=\"~a\" r=\"~a\" b=\"~a\"/>" (thousandths crop-x) (thousandths crop-y) (thousandths crop-x) (thousandths crop-y)))
                    (place-xml box)))
          (photo-step p) (photo-source p)))

  ;; ---- the background
  (define background-words (hash-ref attrs 'background-words ""))
  (define behind (let ([ref (hash-ref attrs 'background-image #f)]) (and ref (photo-of ref background-words 0 (let ([id (hash-ref attrs 'background-source #f)]) (and id (list 'picture id 0)))))))
  (define side (cond [(not behind) #f] [(regexp-match #px"(?:^|\\s)(left|right)(?::([0-9.]+)%)?(?=\\s|$)" background-words) => cdr] [else #f]))
  (define part (if side (let ([n (and (cadr side) (string->number (cadr side)))]) (if n (max 0.1 (min 0.9 (/ n 100.0))) 0.5)) 0.0))
  (define picture-left? (and side (string=? (car side) "left")))
  (define page (rect (if picture-left? (* part width) 0.0) 0.0 (* (- 1.0 part) width) height))
  (define (cover p w h)                       ; what is cut off so that the picture fills this much
    (define-values (ratio its) (values (/ w h) (/ (photo-width p) (photo-height p))))
    (if (> its ratio) (values (/ (- 1.0 (/ ratio its)) 2.0) 0.0) (values 0.0 (/ (- 1.0 (/ its ratio)) 2.0))))
  (define contained? (regexp-match? #px"(?:^|\\s)(?:fit|contain)(?=\\s|$)" background-words))
  (define ground-xml
    (cond
      [(and behind (not side) (not contained?))
       (define-values (cx cy) (cover behind width height))
       (format "<p:bg><p:bgPr><a:blipFill><a:blip r:embed=\"~a\"/><a:srcRect l=\"~a\" t=\"~a\" r=\"~a\" b=\"~a\"/><a:stretch><a:fillRect/></a:stretch></a:blipFill><a:effectLst/></p:bgPr></p:bg>"
               (relation! "image" (string-append "../media/" (media! (photo-bytes behind)))) (exact-round (* 100000 cx)) (exact-round (* 100000 cy)) (exact-round (* 100000 cx)) (exact-round (* 100000 cy)))]
      [ground (format "<p:bg><p:bgPr>~a<a:effectLst/></p:bgPr></p:bg>" (solid ground))]
      [else ""]))
  (when (and behind (or side contained?))
    (define-values (x w) (cond [(not side) (values 0.0 width)] [picture-left? (values 0.0 (* part width))] [else (values (* (- 1.0 part) width) (* part width))]))
    (cond [contained?
           (define its (min (/ w (photo-width behind)) (/ height (photo-height behind))))
           (define-values (pw ph) (values (* its (photo-width behind)) (* its (photo-height behind))))
           (picture! behind (rect (+ x (/ (- w pw) 2.0)) (/ (- height ph) 2.0) pw ph))]
          [else (define-values (cx cy) (cover behind w height)) (picture! behind (rect x 0.0 w height) cx cy)]))

  ;; ---- where the pieces go
  (define frames (slide-frames s))
  (define (kind k) (filter (lambda (f) (eq? (frame-kind f) k)) frames))
  (define (blocks-of f) (flow-doc-blocks (frame-content f)))
  (define title (let ([f (kind 'title)]) (and (pair? f) (car f))))
  (define subtitle (let ([f (kind 'subtitle)]) (and (pair? f) (car f))))
  (define (only-words? f) (andmap words? (pieces-of (blocks-of f))))
  (define first-page? (and title (eq? (slide-layout s) 'title) (or (not subtitle) (only-words? subtitle))))
  (define section? (and title (not first-page?) (null? (kind 'body)) (not subtitle)))
  (define bodies (if first-page? '() (append (if subtitle (list subtitle) '()) (kind 'body))))
  (define margin (* 0.05 width))
  (define inner-x (+ (rect-x page) margin))
  (define inner-w (- (rect-w page) (* 2 margin)))
  (define whole? (not side))                 ; the layout's own places hold
  (define layout
    (cond [first-page? 'title] [section? 'section] [(and title (= (length bodies) 2)) 'two-content] [(and title (pair? bodies)) 'title-content] [title 'title-only] [(pair? bodies) 'body-only] [else 'blank]))
  (define middle (if centered? "ctr" #f))
  (define header? (let ([h (said 'header)]) (and (string? h) (not (string=? h "")))))
  (define footer? (let ([h (said 'footer)]) (and (string? h) (not (string=? h "")))))
  (define numbered? (and (member (let ([v (said 'paginate)]) (if (string? v) (string-downcase v) v)) '("true" #t)) #t))
  (define top (if title (+ title-top title-high 10.0) (if header? 48.0 36.0)))
  (define bottom (- height (if (or footer? numbered?) 48.0 32.0)))

  (define (heading! its box holder)
    (add! (lambda (id)
            (format "<p:sp><p:nvSpPr><p:cNvPr id=\"~a\" name=\"Title ~a\"/><p:cNvSpPr><a:spLocks noGrp=\"1\"/></p:cNvSpPr><p:nvPr><p:ph~a/></p:nvPr></p:nvSpPr><p:spPr>~a</p:spPr><p:txBody><a:bodyPr><a:normAutofit/></a:bodyPr><a:lstStyle/>~a</p:txBody></p:sp>"
                    id (sub1 id) holder (if box (place-xml box) "")
                    (joined (for/list ([b (in-list its)] #:when (para? b)) (format "<a:p>~a~a</a:p>" (if centered? "<a:pPr algn=\"ctr\"/>" "") (content-xml (para-content b) #f))))))
          0 (words-source its)))
  ;; usual?: whether the layout's own place is this area
  (define (put! all area holder usual?)
    (define pieces
      (for*/list ([p (in-list all)]
                  [its (in-value (if (shown? p) (or (photo-of (shown-ref p) (shown-words p) (shown-step p) (shown-source p)) (instead p)) p))] #:when its)
        its))
    (define photos (filter photo? pieces))
    (define others (filter (lambda (p) (not (photo? p))) pieces))
    (cond
      [(null? pieces) (void)]
      [(and (= (length photos) 1) (pair? others) (andmap (lambda (p) (or (words? p) (program? p))) others) (> (rect-w area) 300.0) (small-below? (car photos) others area))
       (define half (/ (- (rect-w area) 24.0) 2.0))
       (define-values (left right) (values (struct-copy rect area [w half]) (struct-copy rect area [x (+ (rect-x area) half 24.0)] [w half])))
       (define first? (photo? (car pieces)))
       (stack! others (if first? right left) holder #f)
       (stack! photos (if first? left right) #f #f)]
      [else (stack! pieces area holder usual?)]))
  (define (instead p) (let ([its (plain-words (shown-words p))]) (words (list (para 0 (let ([its (hasheq 'instead (shown-source p))]) (if (zero? (shown-step p)) its (hash-set its 'step (shown-step p)))) 'body (list (run (format "[Picture: ~a]" (if (string=? its "") (shown-ref p) its)) (hasheq 'italic #t))))))))
  (define (small-below? p others area)
    (define rest (- (rect-h area) (for/sum ([o (in-list others)]) (+ gap (piece-height o (rect-w area) 1.0)))))
    (define-values (_w high) (photo-size p (/ (- (rect-w area) 24.0) 2.0) (rect-h area)))
    (and (not (said-length (photo-words p) "height")) (< rest (* 0.8 high))))

  (define (stack! pieces area holder usual?)
    (match-define (rect x y w h) area)
    (define room (- h (* gap (sub1 (length pieces)))))
    (define photos (filter photo? pieces))
    ;; what a picture has at the least
    (define (least p) (let-values ([(_w high) (photo-size p w h)]) (min high (/ (* 0.5 room) (max 1 (length photos))))))
    (define least-all (for/sum ([p (in-list photos)]) (least p)))
    (define (others scale) (for/sum ([p (in-list pieces)] #:unless (photo? p)) (piece-height p w scale)))
    (define scale (let on ([s 1.0]) (if (or (<= s 0.3) (<= (+ (others s) least-all) room)) s (on (- s 0.05)))))
    (define left (- room (others scale)))
    (define-values (heights spare)                                   ; the pictures share what is left
      (for/fold ([heights '()] [left left] [n (length photos)] #:result (values (reverse heights) (max 0.0 left))) ([p (in-list pieces)])
        (cond [(photo? p)
               (define-values (_w high) (photo-size p w (max (min (least p) (max 1.0 left)) (/ (max 1.0 left) n))))
               (values (cons high heights) (- left high) (sub1 n))]
              [else (values (cons (min room (piece-height p w scale)) heights) left n)])))
    (define alone? (= (length pieces) 1))
    ;; the last of the words have what is left, so that they can be added to
    (define grows (and (not centered?) (words? (last pieces)) (last pieces)))
    (for/fold ([y (if centered? (+ y (/ spare 2.0)) y)] [holder holder] #:result (void)) ([p (in-list pieces)] [its (in-list heights)])
      (define high (if (eq? p grows) (+ its spare) its))
      (match p
        [(words blocks)
         (words! blocks (if (and alone? usual?) #f (rect x (if alone? (rect-y area) y) w (if alone? h high))) holder scale (and alone? middle) #:name (if holder "Content" "Text"))]
        [(program b) (code! b (rect x y w high) scale)]
        [(grid t) (table! t (rect x y w high) scale)]
        [(? photo?)
         (define-values (pw ph) (photo-size p w high))
         (picture! p (rect (+ x (/ (- w pw) 2.0)) (if alone? (+ y (if centered? 0.0 (/ spare 2.0))) y) pw ph))])
      (values (+ y high gap) (if (words? p) #f holder))))

  (when title
    (define its (blocks-of title))
    (define box
      (cond [whole? #f]
            [first-page? (rect inner-x (* 0.24 height) inner-w (* 0.26 height))]
            [section? (rect inner-x (* 0.35 height) inner-w (* 0.3 height))]
            [else (rect inner-x title-top inner-w title-high)]))
    (heading! its box (if first-page? " type=\"ctrTitle\"" " type=\"title\"")))
  (when (and first-page? subtitle)
    (words! (blocks-of subtitle) (if whole? #f (rect inner-x (* 0.53 height) inner-w (* 0.25 height))) " type=\"subTitle\" idx=\"1\"" 1.0 #f #:name "Subtitle"))

  (define count (length bodies))
  (for ([f (in-list bodies)] [i (in-naturals)])
    (define wide (/ (- inner-w (* 24.0 (sub1 count))) count))
    (define area (rect (+ inner-x (* i (+ wide 24.0))) top wide (- bottom top)))
    (put! (pieces-of (blocks-of f)) area (and (< i 2) (format " idx=\"~a\"" (add1 i))) (and whole? (<= count 2) (not header?) (not (or footer? numbered?)))))

  ;; ---- what stands on every slide
  (define (small! holder name content box align)
    (add! (lambda (id)
            (format "<p:sp><p:nvSpPr><p:cNvPr id=\"~a\" name=\"~a ~a\"/><p:cNvSpPr~a/><p:nvPr>~a</p:nvPr></p:nvSpPr><p:spPr>~a</p:spPr><p:txBody><a:bodyPr~a/><a:lstStyle/><a:p>~a~a</a:p></p:txBody></p:sp>"
                    id name (sub1 id) (if holder "" " txBox=\"1\"") (if holder (format "<p:ph ~a/>" holder) "")
                    (if box (string-append (place-xml box) "<a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom>") "") (if box " anchor=\"ctr\"" "") align content))
          0))
  (when header? (small! #f "Header" (run-xml (plain-markdown (said 'header)) no-marks 12.0 #:quiet? #t) (rect inner-x 10.0 inner-w 24.0) ""))
  (when footer? (small! "type=\"ftr\" sz=\"quarter\" idx=\"11\"" "Footer" (run-xml (plain-markdown (said 'footer)) no-marks #f) (and side (rect inner-x (- height 38.0) (* 0.75 inner-w) 26.0)) ""))
  (when numbered?
    (small! "type=\"sldNum\" sz=\"quarter\" idx=\"12\"" "Slide Number"
            (format "<a:fld id=\"{B6F15528-21DE-4FAA-801E-634DDDAF4B2B}\" type=\"slidenum\"><a:rPr lang=\"en-US\">~a</a:rPr><a:t>~a</a:t></a:fld>" (if ink (solid ink) "") number)
            (and side (rect (+ inner-x (* 0.8 inner-w)) (- height 38.0) (* 0.2 inner-w) 26.0)) ""))

  (values
   (format "<p:sld ~a><p:cSld>~a<p:spTree>~a~a</p:spTree></p:cSld><p:clrMapOvr><a:masterClrMapping/></p:clrMapOvr></p:sld>" spaces ground-xml group-start (joined (reverse shapes)))
   (cons (list "rId1" "slideLayout" (format "../slideLayouts/slideLayout~a.xml" (layout-number layout))) (reverse links))
   (reverse steps) (reverse missing) (reverse sources)))
(define (plain-markdown s) (regexp-replace* #px"[*_`]" (regexp-replace* #px"!?\\[([^]]*)\\]\\([^)]*\\)" s "\\1") ""))
(define color-map
  (string-append "bg1=\"lt1\" tx1=\"dk1\" bg2=\"lt2\" tx2=\"dk2\""
                 (joined (for/list ([i (in-range 1 7)]) (format " accent~a=\"accent~a\"" i i))) " hlink=\"hlink\" folHlink=\"folHlink\""))

;; ---- the parts every deck has -------------------------------------------------------------------------

(define title-top 30.0)
(define title-high 78.0)

;; bg2 is what code and the head of a table lie on, and tx2 what is said quietly.
(define (mixed a b part)
  (string-append* (for/list ([i (in-list '(0 2 4))])
                    (define (channel s) (string->number (substring s i (+ i 2)) 16))
                    (hex (exact-round (+ (* (- 1.0 part) (channel a)) (* part (channel b))))))))
(define (theme-xml t)
  (match-define (theme (cons light ink) _ accent _) t)
  (define (color name value) (format "<a:~a><a:srgbClr val=\"~a\"/></a:~a>" name value name))
  (define fill "<a:solidFill><a:schemeClr val=\"phClr\"/></a:solidFill>")
  (format "<a:theme xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\" name=\"Slides from Markdown\"><a:themeElements><a:clrScheme name=\"Slides from Markdown\">~a</a:clrScheme><a:fontScheme name=\"Slides from Markdown\"><a:majorFont><a:latin typeface=\"Calibri\"/><a:ea typeface=\"\"/><a:cs typeface=\"\"/></a:majorFont><a:minorFont><a:latin typeface=\"Calibri\"/><a:ea typeface=\"\"/><a:cs typeface=\"\"/></a:minorFont></a:fontScheme><a:fmtScheme name=\"Office\"><a:fillStyleLst>~a</a:fillStyleLst><a:lnStyleLst>~a</a:lnStyleLst><a:effectStyleLst>~a</a:effectStyleLst><a:bgFillStyleLst>~a</a:bgFillStyleLst></a:fmtScheme></a:themeElements></a:theme>"
          (joined (for/list ([c (in-list `(("dk1" . ,ink) ("lt1" . ,light) ("dk2" . ,(mixed ink light 0.15)) ("lt2" . ,(mixed light ink 0.07))
                                           ("accent1" . ,accent) ("accent2" . "E8710A") ("accent3" . "1A7F37") ("accent4" . "8250DF") ("accent5" . "BF3989") ("accent6" . "9A6700")
                                           ("hlink" . ,accent) ("folHlink" . ,accent)))]) (color (car c) (cdr c))))
          (joined (list fill fill fill)) (joined (for/list ([w (in-list '(6350 12700 19050))]) (format "<a:ln w=\"~a\">~a</a:ln>" w fill)))
          (joined (for/list ([_ (in-range 3)]) "<a:effectStyle><a:effectLst/></a:effectStyle>")) (joined (list fill fill fill))))

(define (holder id name attributes box words #:body [body "<a:bodyPr/>"] #:styles [styles ""])
  (format "<p:sp><p:nvSpPr><p:cNvPr id=\"~a\" name=\"~a\"/><p:cNvSpPr><a:spLocks noGrp=\"1\"/></p:cNvSpPr><p:nvPr><p:ph ~a/></p:nvPr></p:nvSpPr><p:spPr>~a</p:spPr><p:txBody>~a<a:lstStyle>~a</a:lstStyle><a:p>~a</a:p></p:txBody></p:sp>"
          id name attributes (if box (string-append (place-xml box) "<a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom>") "") body styles words))
(define (said-words s) (format "<a:r><a:rPr lang=\"en-US\"/><a:t>~a</a:t></a:r>" s))
(define number-words "<a:fld id=\"{B6F15528-21DE-4FAA-801E-634DDDAF4B2B}\" type=\"slidenum\"><a:rPr lang=\"en-US\"/><a:t>\u2039#\u203A</a:t></a:fld>")
(define (title-box w _h) (rect (* 0.05 w) title-top (* 0.9 w) title-high))
(define (body-box w h) (rect (* 0.05 w) (+ title-top title-high 10.0) (* 0.9 w) (- h 32.0 (+ title-top title-high 10.0))))
(define (footer-box w h) (rect (* 0.05 w) (- h 38.0) (* 0.7 w) 26.0))
(define (number-box w h) (rect (* 0.8 w) (- h 38.0) (* 0.15 w) 26.0))
(define (sheet-xml kind attributes shapes more)
  (format "<p:~a ~a~a><p:cSld~a><p:spTree>~a~a</p:spTree></p:cSld>~a</p:~a>" kind spaces (if (pair? attributes) (car attributes) "") (if (pair? attributes) (cadr attributes) "") group-start (joined shapes) more kind))
(define (small-style align) (format "<a:lvl1pPr algn=\"~a\"><a:defRPr sz=\"1200\">~a</a:defRPr></a:lvl1pPr>" align (themed "tx2")))
(define (master-xml w h centered?)
  (define align (if centered? "ctr" "l"))
  (define (levels one) (joined (for/list ([i (in-range 9)]) (one i))))
  (string-replace
   (sheet-xml "sldMaster" '()
              (list (holder 2 "Title Placeholder 1" "type=\"title\"" (title-box w h) (said-words "Click to edit the title") #:body "<a:bodyPr anchor=\"ctr\"><a:normAutofit/></a:bodyPr>")
                    (holder 3 "Text Placeholder 2" "type=\"body\" idx=\"1\"" (body-box w h) (said-words "Click to edit the text") #:body "<a:bodyPr><a:normAutofit/></a:bodyPr>")
                    (holder 4 "Footer Placeholder 3" "type=\"ftr\" sz=\"quarter\" idx=\"3\"" (footer-box w h) "<a:endParaRPr lang=\"en-US\"/>" #:body "<a:bodyPr anchor=\"ctr\"/>" #:styles (small-style "l"))
                    (holder 5 "Slide Number Placeholder 4" "type=\"sldNum\" sz=\"quarter\" idx=\"4\"" (number-box w h) number-words #:body "<a:bodyPr anchor=\"ctr\"/>" #:styles (small-style "r")))
              (format "<p:clrMap ~a/><p:sldLayoutIdLst>~a</p:sldLayoutIdLst><p:txStyles><p:titleStyle><a:lvl1pPr algn=\"~a\"><a:lnSpc><a:spcPct val=\"90000\"/></a:lnSpc><a:buNone/><a:defRPr sz=\"3600\" b=\"1\">~a<a:latin typeface=\"+mj-lt\"/></a:defRPr></a:lvl1pPr></p:titleStyle><p:bodyStyle>~a</p:bodyStyle><p:otherStyle>~a</p:otherStyle></p:txStyles>"
                      color-map (joined (for/list ([i (in-range (length layout-names))]) (format "<p:sldLayoutId id=\"~a\" r:id=\"rId~a\"/>" (+ 2147483649 i) (add1 i)))) align (themed "tx1")
                      (levels (lambda (i)
                                (format "<a:lvl~apPr marL=\"~a\" indent=\"~a\" algn=\"~a\"><a:spcBef><a:spcPts val=\"600\"/></a:spcBef><a:buFont typeface=\"Arial\"/><a:buChar char=\"\u2022\"/><a:defRPr sz=\"~a\">~a<a:latin typeface=\"+mn-lt\"/></a:defRPr></a:lvl~apPr>"
                                        (add1 i) (emu (* 24 (add1 i))) (emu -24) align (exact-round (* 100 (level-size i))) (themed "tx1") (add1 i))))
                      (levels (lambda (i) (format "<a:lvl~apPr marL=\"0\" algn=\"l\"><a:defRPr sz=\"1800\">~a<a:latin typeface=\"+mn-lt\"/></a:defRPr></a:lvl~apPr>" (add1 i) (themed "tx1") (add1 i))))))
   "<p:cSld>" "<p:cSld><p:bg><p:bgPr><a:solidFill><a:schemeClr val=\"bg1\"/></a:solidFill><a:effectLst/></p:bgPr></p:bg>"))

(define (layout-xml name w h)
  (define title (holder 2 "Title 1" "type=\"title\"" #f (said-words "Click to edit the title")))
  (define (body id number box) (holder id (format "Content Placeholder ~a" (sub1 id)) (format "idx=\"~a\"" number) box (said-words "Click to edit the text")))
  (define foot
    (list (holder 8 "Footer Placeholder 7" "type=\"ftr\" sz=\"quarter\" idx=\"11\"" (footer-box w h) "<a:endParaRPr lang=\"en-US\"/>")
          (holder 9 "Slide Number Placeholder 8" "type=\"sldNum\" sz=\"quarter\" idx=\"12\"" (number-box w h) number-words)))
  (define all (body-box w h))
  (define half (/ (- (rect-w all) 24.0) 2.0))
  (define middle "<a:lvl1pPr marL=\"0\" indent=\"0\" algn=\"ctr\"><a:buNone/><a:defRPr sz=\"~a\"/></a:lvl1pPr>")
  (define-values (type said shapes)
    (case name
      [(title) (values "title" "Title Slide"
                       (list (holder 2 "Title 1" "type=\"ctrTitle\"" (rect (* 0.08 w) (* 0.24 h) (* 0.84 w) (* 0.26 h)) (said-words "Click to edit the title")
                                     #:body "<a:bodyPr anchor=\"b\"><a:normAutofit/></a:bodyPr>" #:styles "<a:lvl1pPr algn=\"ctr\"><a:defRPr sz=\"4800\"/></a:lvl1pPr>")
                             (holder 3 "Subtitle 2" "type=\"subTitle\" idx=\"1\"" (rect (* 0.08 w) (* 0.53 h) (* 0.84 w) (* 0.25 h)) (said-words "Click to edit the subtitle") #:styles (format middle 2400))))]
      [(title-content) (values "obj" "Title and Content" (list title (body 3 1 #f)))]
      [(section) (values "secHead" "Section Header"
                         (list (holder 2 "Title 1" "type=\"title\"" (rect (* 0.05 w) (* 0.35 h) (* 0.9 w) (* 0.3 h)) (said-words "Click to edit the title")
                                       #:body "<a:bodyPr anchor=\"ctr\"><a:normAutofit/></a:bodyPr>" #:styles "<a:lvl1pPr><a:defRPr sz=\"4400\"/></a:lvl1pPr>")))]
      [(two-content) (values "twoObj" "Two Content" (list title (body 3 1 (struct-copy rect all [w half])) (body 4 2 (struct-copy rect all [x (+ (rect-x all) half 24.0)] [w half]))))]
      [(title-only) (values "titleOnly" "Title Only" (list title))]
      [(body-only) (values #f "Content Only" (list (body 3 1 (rect (rect-x all) 36.0 (rect-w all) (- h 68.0)))))]
      [else (values "blank" "Blank" '())]))
  (sheet-xml "sldLayout" (list (if type (format " type=\"~a\" preserve=\"1\"" type) " preserve=\"1\" userDrawn=\"1\"") (format " name=\"~a\"" said)) (append shapes foot) "<p:clrMapOvr><a:masterClrMapping/></p:clrMapOvr>"))

;; ---- notes ------------------------------------------------------------------------------------------

(define notes-picture "<p:sp><p:nvSpPr><p:cNvPr id=\"2\" name=\"Slide Image Placeholder 1\"/><p:cNvSpPr><a:spLocks noGrp=\"1\" noRot=\"1\" noChangeAspect=\"1\"/></p:cNvSpPr><p:nvPr><p:ph type=\"sldImg\"~a/></p:nvPr></p:nvSpPr><p:spPr>~a</p:spPr></p:sp>")
(define notes-master-xml
  (sheet-xml "notesMaster" '()
             (list (format notes-picture " idx=\"2\"" "<a:xfrm><a:off x=\"685800\" y=\"1143000\"/><a:ext cx=\"5486400\" cy=\"3086100\"/></a:xfrm><a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom>")
                   (holder 3 "Notes Placeholder 2" "type=\"body\" sz=\"quarter\" idx=\"3\"" (rect 54.0 346.5 432.0 283.5) (said-words "Click to edit the notes")))
             (format "<p:clrMap ~a/>" color-map)))
(define (notes-xml lines)
  (sheet-xml "notes" '()
             (list (format notes-picture "" "")
                   (format "<p:sp><p:nvSpPr><p:cNvPr id=\"3\" name=\"Notes Placeholder 2\"/><p:cNvSpPr><a:spLocks noGrp=\"1\"/></p:cNvSpPr><p:nvPr><p:ph type=\"body\" idx=\"1\"/></p:nvPr></p:nvSpPr><p:spPr/><p:txBody><a:bodyPr/><a:lstStyle/>~a</p:txBody></p:sp>"
                           (joined (for/list ([l (in-list lines)]) (if (string=? l "") "<a:p/>" (format "<a:p><a:r><a:rPr lang=\"en-US\"/><a:t>~a</a:t></a:r></a:p>" (escaped l)))))))
             "<p:clrMapOvr><a:masterClrMapping/></p:clrMapOvr>"))
(define (notes-lines s) (let ([t (flow-text (slide-notes s))]) (if (string=? (string-trim t) "") '() (string-split t "\n" #:trim? #f))))

(define (deck-picture-refs d)
  (define (of-blocks blocks)
    (append-map (lambda (b)
                  (match b
                    [(? blockquote?) (of-blocks (blockquote-children b))]
                    [(or (? para?) (? item?) (? image?)) (filter values (for/list ([p (in-list (pieces-of (list b)))]) (and (shown? p) (shown-ref p))))]
                    [_ '()]))
                blocks))
  (remove-duplicates
   (for*/list ([s (in-list (deck-slides d))]
               [ref (in-list (append (let ([ref (hash-ref (slide-attrs s) 'background-image #f)]) (if ref (list ref) '()))
                                     (append-map (lambda (f) (of-blocks (flow-doc-blocks (frame-content f)))) (slide-frames s))))])
     ref)))

;; ---- the file ---------------------------------------------------------------------------------------

(define (deck->pptx v #:picture [picture (lambda (_ref) #f)])
  (define d (slides-view-deck v))
  (define slides (deck-slides d))
  (define look (theme-named (deck-theme d)))
  (define media (make-hash))               ; the bytes of a picture -> its name
  (define (media! bytes) (hash-ref! media bytes (lambda () (format "image~a.~a" (add1 (hash-count media)) (extension bytes)))))
  (define asked (make-hash))
  (define (picture-once ref) (hash-ref! asked ref (lambda () (picture ref))))
  (define made
    (for/list ([s (in-list slides)] [n (in-naturals 1)])
      (define-values (xml links steps missing sources) (slide->xml s d media! picture-once n))
      (define lines (notes-lines s))
      (define said (for/list ([l (in-list (slides-view-losses v))] #:when (and (flow-loss-node l) (= (flow-loss-node l) (slide-id s)))) (flow-loss-detail l)))
      (list n xml (if (null? lines) links (append links (list (list (format "rId~a" (+ 1 (length links))) "notesSlide" (format "../notesSlides/notesSlide~a.xml" n))))) lines steps (append said missing) sources)))
  (define notes (filter (lambda (m) (pair? (fourth m))) made))
  (define layouts (length layout-names))
  (define title (hash-ref (deck-meta d) 'title #f))
  (define (type part kind) (format "<Override PartName=\"/~a\" ContentType=\"application/vnd.openxmlformats-officedocument.~a+xml\"/>" part kind))
  (define w (deck-width d))
  (define h (deck-height d))
  (define parts
    (append
     (list (cons "[Content_Types].xml"
                 (format "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"xml\" ContentType=\"application/xml\"/><Default Extension=\"png\" ContentType=\"image/png\"/><Default Extension=\"jpeg\" ContentType=\"image/jpeg\"/><Default Extension=\"gif\" ContentType=\"image/gif\"/><Default Extension=\"bmp\" ContentType=\"image/bmp\"/>~a<Override PartName=\"/docProps/core.xml\" ContentType=\"application/vnd.openxmlformats-package.core-properties+xml\"/></Types>"
                         (joined
                          (append (list (type "ppt/presentation.xml" "presentationml.presentation.main") (type "ppt/slideMasters/slideMaster1.xml" "presentationml.slideMaster") (type "ppt/theme/theme1.xml" "theme"))
                                  (for/list ([i (in-range 1 (add1 layouts))]) (type (format "ppt/slideLayouts/slideLayout~a.xml" i) "presentationml.slideLayout"))
                                  (for/list ([m (in-list made)]) (type (format "ppt/slides/slide~a.xml" (first m)) "presentationml.slide"))
                                  (if (null? notes) '() (list (type "ppt/notesMasters/notesMaster1.xml" "presentationml.notesMaster") (type "ppt/theme/theme2.xml" "theme")))
                                  (for/list ([m (in-list notes)]) (type (format "ppt/notesSlides/notesSlide~a.xml" (first m)) "presentationml.notesSlide"))))))
           (cons "_rels/.rels"
                 (string-replace (relations '(("rId1" "officeDocument" "ppt/presentation.xml"))) "</Relationships>"
                                 "<Relationship Id=\"rId2\" Type=\"http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties\" Target=\"docProps/core.xml\"/></Relationships>"))
           (cons "docProps/core.xml"
                 (format "<cp:coreProperties xmlns:cp=\"http://schemas.openxmlformats.org/package/2006/metadata/core-properties\" xmlns:dc=\"http://purl.org/dc/elements/1.1/\">~a</cp:coreProperties>"
                         (if (string? title) (format "<dc:title>~a</dc:title>" (escaped title)) "")))
           (cons "ppt/presentation.xml"
                 (format "<p:presentation ~a><p:sldMasterIdLst><p:sldMasterId id=\"2147483648\" r:id=\"rId1\"/></p:sldMasterIdLst>~a~a<p:sldSz cx=\"~a\" cy=\"~a\"/><p:notesSz cx=\"6858000\" cy=\"9144000\"/></p:presentation>" spaces
                         (if (null? notes) "" "<p:notesMasterIdLst><p:notesMasterId r:id=\"rId2\"/></p:notesMasterIdLst>")
                         (if (null? made) "" (format "<p:sldIdLst>~a</p:sldIdLst>" (joined (for/list ([m (in-list made)]) (format "<p:sldId id=\"~a\" r:id=\"rId~a\"/>" (+ 255 (first m)) (+ 3 (first m)))))))
                         (emu w) (emu h)))
           (cons "ppt/_rels/presentation.xml.rels"
                 (relations (append (list (list "rId1" "slideMaster" "slideMasters/slideMaster1.xml")) (if (null? notes) '() (list (list "rId2" "notesMaster" "notesMasters/notesMaster1.xml")))
                                    (list (list "rId3" "theme" "theme/theme1.xml"))
                                    (for/list ([m (in-list made)]) (list (format "rId~a" (+ 3 (first m))) "slide" (format "slides/slide~a.xml" (first m)))))))
           (cons "ppt/theme/theme1.xml" (theme-xml look))
           (cons "ppt/slideMasters/slideMaster1.xml" (master-xml w h (theme-centered? look)))
           (cons "ppt/slideMasters/_rels/slideMaster1.xml.rels"
                 (relations (append (for/list ([i (in-range 1 (add1 layouts))]) (list (format "rId~a" i) "slideLayout" (format "../slideLayouts/slideLayout~a.xml" i)))
                                    (list (list (format "rId~a" (add1 layouts)) "theme" "../theme/theme1.xml"))))))
     (append* (for/list ([name (in-list layout-names)] [i (in-naturals 1)])
                (list (cons (format "ppt/slideLayouts/slideLayout~a.xml" i) (layout-xml name w h))
                      (cons (format "ppt/slideLayouts/_rels/slideLayout~a.xml.rels" i) (relations '(("rId1" "slideMaster" "../slideMasters/slideMaster1.xml")))))))
     (append* (for/list ([m (in-list made)])
                (list (cons (format "ppt/slides/slide~a.xml" (first m)) (second m)) (cons (format "ppt/slides/_rels/slide~a.xml.rels" (first m)) (relations (third m))))))
     (if (null? notes) '()
         (list (cons "ppt/theme/theme2.xml" (theme-xml look)) (cons "ppt/notesMasters/notesMaster1.xml" notes-master-xml)
               (cons "ppt/notesMasters/_rels/notesMaster1.xml.rels" (relations '(("rId1" "theme" "../theme/theme2.xml"))))))
     (append* (for/list ([m (in-list notes)])
                (list (cons (format "ppt/notesSlides/notesSlide~a.xml" (first m)) (notes-xml (fourth m)))
                      (cons (format "ppt/notesSlides/_rels/notesSlide~a.xml.rels" (first m))
                            (relations (list (list "rId1" "notesMaster" "../notesMasters/notesMaster1.xml") (list "rId2" "slide" (format "../slides/slide~a.xml" (first m)))))))))))
  (define out (open-output-bytes))
  (define files
    (append (for/list ([p (in-list parts)]) (cons (car p) (string->bytes/utf-8 (string-append "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n" (cdr p)))))
            (sort (for/list ([(bytes name) (in-hash media)]) (cons (string-append "ppt/media/" name) bytes)) string<? #:key car)))
  (zip->output (for/list ([f (in-list files)]) (make-zip-entry 'file (car f) (cdr f) (bytes-length (cdr f)) (hash) 6)) out #:timestamp 1577880000 #:utc-timestamps? #t)
  (made-pptx (get-output-bytes out) (map fifth made) (map sixth made) (map seventh made)))
