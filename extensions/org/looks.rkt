#lang rackmac/part
;; How an Org file shows. The marks of a word that is bold, of a link and of a heading are hidden; those that the caret is at show, so
;; that they can be changed. Names of styles are the theme's, so that an Org file looks as a note does.
(require racket/list rackmac/characters rackmac/editor rackmac/elements "parser.rkt")
(provide look without-hiding-at)

(define heading-styles (for/vector ([size (in-list '(1.6 1.4 1.2 1.1 1 1))]) (text-style #:weight 'bold #:size size)))
(define struck (text-style #:strike 'line))
(define underlined (text-style #:underline 'line))
(define reference (text-style #:color 'accent))
(define title-style (text-style #:weight 'bold #:size 1.6))
(define code-line (text-style #:family 'code #:background 'window))

;; The box of an item, drawn as in notes: the system shows the character of a ticked one as an emoji.
(define grey "#808080")
(define (box-picture description . lines)
  (inline-image #:width 14 #:height 13 #:description description
                (render-picture 14 13 #:scale 4
                                (lambda (g)
                                  (stroke-rounded-rect! g grey 1.2 1.5 1.2 11 11 2)
                                  (for ([l (in-list lines)]) (apply stroke-line! g grey 1.5 l))))))
(define pictures (box #f))             ; made when a file first has a box: before that there is nothing to draw with
(define (picture-of state)
  (unless (unbox pictures)
    (set-box! pictures (hasheq 'off (box-picture "to do") 'on (box-picture "done" '(4 7.2 6.2 9.4) '(6.2 9.4 10.2 4.8)) 'trans (box-picture "in progress" '(4.4 7 9.6 7)))))
  (hash-ref (unbox pictures) state))

;; -> a set of decorations for the text s, whose reading is tree.
(define (look s tree settings)
  (define n (string-length s))
  (define made '())
  (define (add! d) (set! made (cons d made)))
  (define (style! from to style) (when (< from to) (add! (style-range from to style))))
  (define (hide! from to) (when (< from to) (add! (hide-range from to))))
  (define (blank-after i) (if (and (< i n) (memv (string-ref s i) '(#\space #\tab))) (blank-after (add1 i)) i))
  (define (end-of-line i) (line-end s i n))
  (define (start-of-line i) (if (or (= i 0) (char=? (string-ref s (sub1 i)) #\newline)) i (start-of-line (sub1 i))))
  (define (text-end i from) (if (and (> i from) (char-whitespace? (string-ref s (sub1 i)))) (text-end (sub1 i) from) i))
  (define (for-lines from to proc)
    (let loop ([i from]) (when (< i to) (proc i (min to (end-of-line i))) (loop (add1 (end-of-line i))))))
  (define done (settings-done settings))

  (define (children! x) (for-each show! (node-children x)))
  (define in-table? (make-parameter #f))         ; the marks of words show there, since the columns were lined up with them
  (define around (make-parameter #f))            ; the style of the innermost words: a sign that is shown for its name has none by itself
  ;; An object without the spaces after it.
  (define (stop x) (- (node-end x) (node-blank x)))
  ;; A word between marks. The style covers the marks too: without-hiding-at finds them by that.
  (define (marked! x style #:hide? [hide? #t] [inside (node-inside x)] [inside-end (node-inside-end x)])
    (style! (node-begin x) (stop x) style)
    (when (and hide? (< inside inside-end)) (hide! (node-begin x) inside) (hide! inside-end (stop x)))
    (parameterize ([around style]) (children! x)))
  ;; A sign written by name, as \alpha or \alpha{}. One that nobody would see, such as a soft hyphen, shows as it is written.
  (define (sign! x)
    (define from (node-begin x))
    (define name (regexp-match #px"^\\\\([A-Za-z]+[0-9]*)" s from (stop x)))
    (define sign (and name (named-character (second name))))
    (when (and sign (not (in-table?)) (for/and ([c (in-string sign)]) (or (char-graphic? c) (char-blank? c))))
      (style! from (stop x) 'dim)
      (add! (replace-range from (stop x) sign #:style (around)))))
  ;; A block's first and last line are dimmed, and what is in it goes on.
  (define (frame! x)
    (define to (text-end (node-end x) (node-begin x)))
    (define from (node-begin x))
    (style! from (or (node-inside x) (end-of-line from)) 'dim)
    (style! (max from (or (node-inside-end x) (start-of-line to))) to 'dim))
  (define (code-lines! from to) (for-lines from to (lambda (i _end) (add! (line-decoration i #:style code-line)))))

  (define (heading! x)
    (define facts (node-facts x))
    (define from (node-begin x))
    (define to (end-of-line from))
    (define level (car facts))
    (define state (cadr facts))
    (define words (blank-after (+ from level)))
    (style! from to (vector-ref heading-styles (min 5 (sub1 level))))
    (if (< words to) (hide! from words) (style! from to 'dim))
    (when state
      (define state-end (+ words (string-length state)))
      (define done? (and (member state done) #t))
      (style! words state-end (if done? 'dim 'keyword))
      (when done? (style! state-end to 'dim)))
    (when (pair? (cadddr facts))
      (define tags (regexp-match-positions #px":[^ \t]+:[ \t]*\r?$" s from to))
      (when tags (style! (caar tags) (cdar tags) 'dim)))
    (parameterize ([around (vector-ref heading-styles (min 5 (sub1 level)))]) (children! x)))

  (define (item! x)
    (define state (cadr (node-facts x)))
    (define from (node-begin x))
    (define bullet (blank-after from))
    (define mark (regexp-match-positions #px"^(?:[-+*]|[0-9A-Za-z]+[.)])(?:[ \t]+|$)" s bullet (end-of-line bullet)))
    (when mark
      (define after (cdar mark))
      (define box (and state (regexp-match-positions #px"^(?:\\[@[^\\]]*\\][ \t]*)?(\\[[ Xx-]\\])" s after (end-of-line after))))
      (define dash? (memv (string-ref s bullet) '(#\- #\+ #\*)))
      (define text-start (if box (blank-after (cdr (second box))) after))
      (cond
        [box (add! (replace-range (if dash? bullet (car (second box))) (cdr (second box)) (picture-of state) #:style 'dim))
             (when (eq? state 'on) (style! text-start (end-of-line text-start) 'dim))]
        [dash? (add! (replace-range bullet (add1 bullet) "\u2022" #:style 'dim))])
      (add! (line-decoration (start-of-line from) #:wrap-prefix (make-string (max 1 (- text-start (start-of-line from))) #\u2002))))
    (children! x))

  (define (show! x)
    (define from (node-begin x))
    (case (node-type x)
      [(headline) (heading! x)]
      [(item) (item! x)]
      [(bold) (marked! x 'strong #:hide? (not (in-table?)))]
      [(italic) (marked! x 'emphasis #:hide? (not (in-table?)))]
      [(underline) (marked! x underlined #:hide? (not (in-table?)))]
      [(strike-through) (marked! x struck #:hide? (not (in-table?)))]
      [(code verbatim) (marked! x 'code (add1 from) (sub1 (stop x)) #:hide? (not (in-table?)))]
      [(link)
       (define inside (node-inside x))
       (cond [(and inside (< inside (node-inside-end x))) (marked! x 'link)]
             [(memq 'bracket (node-facts x)) (marked! x 'link (+ from 2) (- (stop x) 2))]
             [else (style! from (stop x) 'link)])]
      [(entity) (sign! x)]
      [(timestamp footnote-reference citation) (style! from (stop x) reference) (children! x)]
      [(statistics-cookie target radio-target macro export-snippet line-break) (style! from (stop x) 'dim) (children! x)]
      [(latex-fragment inline-src-block inline-babel-call) (style! from (stop x) 'code)]
      [(planning) (style! from (text-end (node-end x) from) 'dim) (children! x)]
      [(comment comment-block) (style! from (text-end (node-end x) from) 'comment)]
      [(keyword)
       (define title (and (equal? (car (node-facts x)) "TITLE") (regexp-match-positions #px"^[ \t]*#\\+[^:\n]*:[ \t]*" s from (end-of-line from))))
       (cond [title (style! from (cdar title) 'dim) (style! (cdar title) (end-of-line from) title-style)]
             [else (style! from (text-end (node-end x) from) 'dim)])]
      [(babel-call clock diary-sexp node-property) (style! from (text-end (node-end x) from) 'dim) (children! x)]
      [(property-drawer drawer) (frame! x) (children! x)]
      [(src-block example-block export-block latex-environment fixed-width)
       (define to (text-end (node-end x) from))
       (style! from to 'code)
       (unless (memq (node-type x) '(fixed-width latex-environment)) (frame! x))
       (code-lines! (start-of-line from) to)]
      [(quote-block center-block verse-block special-block dynamic-block) (frame! x) (children! x)]
      [(table) (style! from (text-end (node-end x) from) 'code) (parameterize ([in-table? #t]) (children! x))]      ; its columns line up as they are typed
      [(horizontal-rule) (add! (replace-range from (end-of-line from) (make-string 24 #\u2500) #:style 'dim))]
      [(footnote-definition) (style! from (or (node-inside x) (end-of-line from)) reference) (children! x)]
      [else (children! x)]))
  (show! tree)
  (decoration-set made))

;; The same without the hiding of the marks around a place: those at an end of a style that the place is in or at an end of. A heading's
;; stars stay hidden, as a note's marks do, and the commands change its level. A sign that is written by name shows its name there.
(define (without-hiding-at all from to s-length)
  (define near (decorations-in all (max 0 (sub1 from)) (min s-length (add1 to))))
  (define around
    (for/list ([d (in-list near)]
               #:when (and (eq? (decoration-kind d) 'mark) (styled? (decoration-spec d)) (<= (decoration-from d) to) (>= (decoration-to d) from)
                           (not (member (styled-style (decoration-spec d)) heading-list))))
      d))
  (define shown
    (for*/list ([a (in-list around)]
                [d (in-list (decorations-in all (decoration-from a) (decoration-to a)))]
                #:when (or (and (hiding? d) (or (= (decoration-from d) (decoration-from a)) (= (decoration-to d) (decoration-to a))))
                           (and (eq? (decoration-kind d) 'replace) (= (decoration-from d) (decoration-from a)) (= (decoration-to d) (decoration-to a)))))      ; a sign, written by name
      d))
  (if (null? shown) all (decoration-set-filter all (lambda (d) (not (member d shown))))))
(define heading-list (for/list ([s (in-vector heading-styles)]) s))
;; Hidden, with nothing in its place.
(define (hiding? d) (and (eq? (decoration-kind d) 'replace) (not (decoration-spec d))))
