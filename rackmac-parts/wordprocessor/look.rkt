#lang rackmac/part
;; How a .docx document looks in the editor. What its properties say in Rally's own names, the text view shows without help: bold and
;; italic, links, alignment, indents, tables (docs/WORD-PROCESSOR.md, section 3). The rest is here, as decorations.
(require racket/list racket/string rackmac/docx rackmac/editor rackmac/text "comment-data.rkt" "page-breaks.rkt" "table-changes.rkt")
(provide wordprocessor-look comment-marks edge-pictures break-marks break-marks-on-pages label-style wordprocessor-pictures headings notes note-numbers notes-for-paper feet noted link-of heading-of-entry shows-picture? picture-words title-of commented small)

;; ---- sizes and colours ------------------------------------------------------------------------------

(define usual-size 13)      ; pixels: the size that the editor's text has, whatever it is zoomed to, stands for this one
(define (size-factor points) (/ (* points 4/3) usual-size))

;; 0 for black to 1 for white.
(define (lightness hex)
  (define (part i) (/ (string->number (substring hex i (+ i 2)) 16) 255))
  (+ (* 0.3 (part 1)) (* 0.59 (part 3)) (* 0.11 (part 5))))
;; Word's black, and what is nearly black, is the theme's own text colour, or it could not be read on a dark one. A dark blue or red is a colour.
(define (ink hex) (and (for/or ([i (in-list '(1 3 5))]) (> (string->number (substring hex i (+ i 2)) 16) 48)) hex))
;; What is on a colour of the document's is dark or light as that colour asks, whatever the theme.
(define (on-ground hex) (text-style #:background hex #:color (ink-on hex)))
(define (ink-on hex) (if (> (lightness hex) 0.45) "#000000" "#ffffff"))

(define plain-weight (text-style #:weight 'normal))
(define bold (text-style #:weight 'bold))
;; Seen on a light and on a dark ground.
(define added (text-style #:color 'success #:underline 'line))
(define removed (text-style #:color 'error #:strike 'line))
(define commented (text-style #:underline 'wavy))
(define small 0.65)         ; of its size, for what is raised or lowered: a text view has no way to move it up or down

;; All that the properties of one place say of its letters.
(define (letter-style said scale #:lines? [lines? #t])
  (define (its key) (hash-ref said key #f))
  (define ground (its 'word-highlight))
  (define link? (and (its 'link) #t))
  (text-style #:family (its 'word-font) #:size (* (size-factor (or (its 'word-size) 10)) scale)
              #:weight (if (its 'bold) 'bold 'normal) #:slant (and (its 'italic) 'italic)
              #:color (cond [(its 'deleted) (text-style-color removed)] [(its 'inserted) (text-style-color added)] [link? 'accent]
                            [ground (text-style-color (on-ground ground))] [(its 'word-color) => ink] [else #f])
              #:background ground
              #:underline (and lines? (or (its 'underline) (its 'inserted) link?) 'line)
              #:strike (and lines? (or (its 'strike) (its 'deleted)) 'line)))

;; A paragraph's number or bullet looks as its break does, and not as what is said of the words: a link, a highlight or a line through them.
(define (label-style said)
  (letter-style (for/hasheq ([key (in-list '(bold italic word-font word-size word-color inserted deleted))] #:when (hash-ref said key #f)) (values key (hash-ref said key))) 1
                #:lines? #f))

;; ---- paragraphs -------------------------------------------------------------------------------------

;; How many times its letters' height a line is, never less than once. "auto" is in 240ths of a line, the others in twips, where a line of letters without more
;; space takes about 1.2 of their size.
(define (spacing-of value points)
  (max 1 (if (equal? (second value) "auto") (/ (first value) 240) (/ (first value) 20 (* 6/5 points)))))
;; Its stops for tabs, as Rally has them: a place in pixels, what of the text stands there and what the tab shows.
(define (stops-of value)
  (for*/list ([stop (in-list value)]
              [at (in-value (second stop))] #:when (and at (positive? at))
              [align (in-value (case (first stop) [("left" "start" "num") 'start] [("center") 'center] [("right" "end") 'end] [("decimal") 'decimal] [else #f]))] #:when align)
    (list (/ at 15) align (case (third stop) [("dot" "middleDot") 'dots] [("hyphen" "underscore" "heavy") 'line] [else #f]))))
;; Its lines above, at the end, below and at the start, all of them plain ones. Word has their widths in eighths of a point.
(define (borders-of value)
  (define (border . names)
    (define its (for/or ([name (in-list names)]) (hash-ref value name #f)))
    (define colour (and its (string? (third its)) (regexp-match? #px"^[0-9a-fA-F]{6}$" (third its)) (ink (string-append "#" (third its)))))
    (define width (and its (max 1 (/ (or (second its) 4) 6))))
    (if colour (list width colour) width))
  (define all (list (border 'top) (border 'right 'end) (border 'bottom) (border 'left 'start)))
  (and (ormap values all) all))

;; ---- the look ---------------------------------------------------------------------------------------

;; close?: whether a paragraph that does not say how far apart its lines are has them close, also where no other says it.
(define (wordprocessor-look document #:close? [close? #f])
  (define text (document-text document))
  (define properties (document-properties document))
  (define words (rope->string text))
  (define numbers (note-numbers document))
  (define (at place key) (hash-ref (property-set-at properties place) key #f))

  (define (style from to s [priority 0]) (list (style-range from to s #:priority priority)))
  ;; the characters of a range that `shown` gives other text for, one by one, so that the caret goes through them as through any. Such
  ;; text has none of the styles round it, so it is given all that its place has; scale: how large it is beside that
  (define (each from to shown scale)
    (for*/list ([i (in-range from to)]
                [other (in-value (shown (string-ref words i)))]
                #:when other)
      (replace-range i (add1 i) other #:style (letter-style (property-set-at properties i) scale))))
  ;; the parts of a range that have no break in them, for a break is never hidden
  (define (within-lines from to make)
    (let loop ([from from] [i from] [made '()])
      (cond [(= i to) (if (< from i) (cons (make from i) made) made)]
            [(char=? (string-ref words i) #\newline) (loop (add1 i) (add1 i) (if (< from i) (cons (make from i) made) made))]
            [else (loop from (add1 i) made)])))

  (define (look-of from to key value)
    (case key
      [(heading) (style from to plain-weight)]       ; Word says itself how its headings look, and Rally's look for them stands back
      [(bold) (style from to bold 1)]
      [(word-font) (style from to (text-style #:family value))]
      [(word-size) (style from to (text-style #:size (size-factor value)))]
      [(word-position) (style from to (text-style #:size (* (size-factor (or (at from 'word-size) 10)) small)) 1)]
      [(word-color) (if (and (ink value) (not (at from 'link))) (style from to (text-style #:color value)) '())]
      [(word-highlight) (style from to (on-ground value) 1)]
      [(word-caps) (each from to (lambda (c) (and (char-lower-case? c) (string-upcase (string c)))) (if (eq? value 'small) 0.8 1))]
      [(word-hidden) (within-lines from to hide-range)]
      [(inserted) (if (break-only? from to) '() (style from to added 2))]
      [(deleted) (if (break-only? from to) '() (style from to removed 2))]
      [(word-object) (if (shows? value) '() (append* (for/list ([at (in-range from to)]) (object at value))))]     ; wordprocessor-pictures shows it
      [(word-borders) (on-lines from to (lambda (at) (boxed at (borders-of value) (its-ground at))))]
      [(word-shading) (on-lines from to (lambda (at) (and (not (at-borders at)) (boxed at #f value))))]
      [(word-tabs) (let ([stops (stops-of value)]) (if (null? stops) '() (on-lines from to (lambda (at) (line-decoration (line-of at) #:tab-stops stops)))))]
      [(word-line-spacing) (on-lines from to (lambda (at) (line-decoration (line-of at) #:line-spacing (spacing-of value (or (at-size at) 10)))))]
      [else '()]))
  (define (break-only? from to) (and (= (add1 from) to) (char=? (string-ref words from) #\newline)))
  ;; It is asked for each paragraph of a document, by the place of its break. What a rope says of a line takes much longer than looking back through the paragraph.
  (define (line-of place) (if (or (zero? place) (char=? (string-ref words (sub1 place)) #\newline)) place (line-of (sub1 place))))

  (define (on-lines from to make) (for*/list ([at (in-range from to)] #:when (char=? (string-ref words at) #\newline) [made (in-value (make at))] #:when made) made))
  ;; Rally takes a paragraph's lines and what is behind it from one decoration.
  (define (boxed at borders ground)
    (line-decoration (line-of at) #:borders borders #:background ground #:style (and ground (text-style #:color (ink-on ground)))))
  (define (its-ground place) (at place 'word-shading))
  (define (at-borders place) (let ([its (at place 'word-borders)]) (and its (borders-of its))))
  ;; Where a paragraph says how far apart its lines are, one that does not has them close, whatever the window has for other texts.
  (define (close-lines said)
    (for/fold ([line 0] [made '()] #:result made) ([c (in-string words)] [i (in-naturals)] #:when (char=? c #\newline))
      (values (add1 i) (if (or (hash-ref said i #f) (memq (at i 'ends) '(row table))) made (cons (line-decoration line #:line-spacing 1) made)))))

  (define (object at value)
    (define what (first value))
    (define detail (third value))
    (define said
      (case what
        [(footnote endnote) (hash-ref numbers at)]
        [(note-mark) (or detail "")]
        [(image) (picture-words value detail)]
        [(form-checkbox) (if (eq? detail 'checked) "\u2612" "\u2610")]
        [(equation ruby) (if (and (string? detail) (not (string=? detail ""))) detail (bracketed (second value)))]
        [else (bracketed (second value))]))
    (define note? (memq what '(footnote endnote note-mark)))
    (list (replace-range at (add1 at) (one-line said) #:style (if note? (text-style #:color 'accent #:size (* small (size-factor (or (at-size at) 10)))) 'dim))))
  (define (at-size place) (at place 'word-size))

  (define all (property-set->list properties))
  (define spaced (for*/hash ([p (in-list all)] #:when (eq? (third p) 'word-line-spacing) [at (in-range (first p) (second p))]) (values at #t)))
  (decoration-set
   (append* (if (and (hash-empty? spaced) (not close?)) '() (close-lines spaced))
            (for/list ([p (in-list all)])
              (look-of (first p) (second p) (third p) (fourth p))))))

;; Under the words of a comment that is not dealt with. Apart from the look, as it is not for paper.
(define (comment-marks document)
  (decoration-set (for/list ([p (in-list (property-set->list (document-properties document)))] #:when (and (pair? (third p)) (not (resolved? (fourth p))))) (style-range (first p) (second p) commented #:priority 2))))

;; Page breaks and section breaks, which show as words where there are no pages to see them by.
(define (break-marks document) (marks-of-breaks document (lambda (_at _section) #f)))
;; On pages the page that starts there says it, and the letter of a page break shows as nothing. One that starts no page, such as one in the middle of a
;; line, keeps its words, or nobody would know of it.
(define (break-marks-on-pages document) (marks-of-breaks document (lambda (at section) (or (and section (not (new-page? section))) (page-starts-at-break? document at)))))
;; seen?: whether something else shows the break at this place; section is how the section after it begins, #f for a page break.
(define (marks-of-breaks document seen?)
  (decoration-set
   (for*/list ([p (in-list (property-set->list (document-properties document)))]
               [section (in-value (and (eq? (third p) 'word-section) (fourth p)))]
               #:when (or section (and (eq? (third p) 'word-break) (eq? (fourth p) 'page)))
               [at (in-range (first p) (second p))]
               [seen (in-value (seen? at section))] #:unless (and section seen))
     (cond [section (virtual-text at (section-break-words section) #:style 'dim)]
           ;; a step for the caret without a width, and not hidden, since Backspace leaves what is hidden where it is
           [seen (replace-range at (add1 at) "\u200B")]
           [else (replace-range at (add1 at) "\u2014\u2009page break\u2009\u2014" #:style 'dim)]))))
(define (section-break-words start)
  (string-append "\u2014\u2009section break" (case start [(continuous) ", same page"] [(even-page) ", even page"] [(odd-page) ", odd page"] [(column) ", next column"] [else ", next page"]) "\u2009\u2014"))
(define (bracketed s) (string-append "[" s "]"))
(define (picture-words value detail)
  (define about (and (shows? value) (fourth detail)))
  (bracketed (if (and (string? about) (not (string=? about ""))) (string-append (second value) ": " about) (second value))))
(define (one-line s) (regexp-replace* #px"[\r\n\u2028\u2029]+" s " "))

;; ---- pictures ---------------------------------------------------------------------------------------

;; Apart from the look, as reading them takes longer. Each is shown as large as the document says, and no wider than a page's text.
(define widest 640)
(define tallest 800)                     ; of a drawing, which is to stay on one page
(define usual-width 320)
(define most-kept (* 48 1024 1024))      ; bytes of the pictures of one document; past it they are coarser, and then only named

(define (shows-picture? value) (and (eq? (first value) 'image) (list? (third value)) (= (length (third value)) 5)))
;; A chart has the first five of a picture's too. That of a .pages document has none, and only its name shows.
(define (shows-chart? value) (and (eq? (first value) 'chart) (list? (third value)) (= (length (third value)) 7)))
;; Shapes, text boxes and embedded objects that can be drawn. It has a picture's first five too, the fifth being the drawing.
(define (shows-drawing? value) (and (list? (third value)) (= (length (third value)) 6) (eq? (last (third value)) 'drawing)))
(define (shows? value) (or (shows-picture? value) (shows-chart? value) (shows-drawing? value)))
;; Its size, and what of the document's own that is.
(define (size-of detail)
  (define wide (or (second detail) usual-width))
  (define high (or (third detail) (* 3/4 wide)))
  (define factor (min 1 (/ widest (max 1 wide))))        ; a line that goes straight down has no width
  (values (max 1 (* factor wide)) (max 1 (* factor high)) factor))
(define (room-for detail scale) (let-values ([(w h _factor) (size-of detail)]) (* 4 w h scale scale)))

;; The pictures and charts of the last document that was looked at, so that an edit reads none again, and those of headers: a picture's bytes -> (list size shown words).
;; words: what a chart or a drawing says, or #f. A drawing's has its own width and height after them, as one that is only text boxes is as high as its words.
(define read-before (hasheq))
(define read-for-edges (hasheq))
(define (shown-at value w h scale factor read-before)
  (define detail (third value))
  (define size (list w h scale))
  (define before (hash-ref read-before (fifth detail) #f))
  (cond [(and before (equal? (first before) size)) before]
        [(shows-chart? value)
         (define made (chart-shown (fifth detail) (sixth detail) (seventh detail) w h scale (* 4/3 factor)))
         (list size (car made) (cdr made))]
        [(shows-drawing? value)
         (define made (drawing-shown (fifth detail) widest tallest scale))
         (if made
             (list size (first made) (if (string=? (fourth made) "") #f (string-append (second value) ": " (fourth made))) (second made) (third made))
             (list size #f #f))]
        [else (list size (picture-shown (fifth detail) w h scale) #f)]))

(define (wordprocessor-pictures document)
  (define-values (made pictures) (pictures-of document read-before))
  (set! read-before pictures)
  made)
;; Those of a header or footer. It is asked for page after page, as each has another number, and each document has other ones.
(define most-for-edges 20)
(define (edge-pictures document)
  (define-values (made pictures) (pictures-of document read-for-edges))
  (set! read-for-edges
        (for/fold ([all (if (> (hash-count read-for-edges) most-for-edges) (hasheq) read-for-edges)]) ([(bytes it) (in-hash pictures)]) (hash-set all bytes it)))
  made)
;; -> their decorations, and what was read
(define (pictures-of document read-before)
  (define found
    ;; two of the same beside each other are one range
    (for*/list ([p (in-list (property-set->list (document-properties document)))] #:when (and (eq? (third p) 'word-object) (shows? (fourth p)))
                [at (in-range (first p) (second p))])
      (list at (add1 at) 'word-object (fourth p))))
  (define fine? (<= (for/sum ([p (in-list found)]) (room-for (third (fourth p)) 2)) most-kept))
  (define scale (if fine? 2 1))
  (define-values (made _room pictures)
    (for/fold ([made '()] [room most-kept] [pictures (hasheq)]) ([p (in-list found)])
      (define value (fourth p))
      (define detail (third value))
      (define needs (room-for detail scale))
      (define-values (w h factor) (size-of detail))
      (define it (if (<= needs room) (shown-at value w h scale factor read-before) (list #f #f #f)))
      (define shown (second it))
      (define label (if (third it) (bracketed (third it)) (picture-words value detail)))
      (values (cons (replace-range (first p) (second p)
                                   (if shown (let-values ([(w h) (if (shows-drawing? value) (values (fourth it) (fifth it)) (values w h))]) (inline-image shown #:width w #:height h #:description label)) (one-line label)) #:style 'dim)
                    made)
              (if shown (- room needs) room)
              (if (first it) (hash-set pictures (fifth detail) it) pictures))))
  (values (decoration-set made) pictures))

;; ---- the headings -----------------------------------------------------------------------------------

;; (list level title place) for each, in order. One without words is left out.
(define (headings document)
  (define text (document-text document))
  (for*/list ([p (in-list (property-set->list (document-properties document)))]
              #:when (eq? (third p) 'heading)
              [title (in-list (string-split (rope-ref-string text (first p) (second p)) "\n"))]
              [shown (in-value (string-trim (string-replace title "\uFFFC" "")))]
              #:unless (string=? shown ""))
    (list (fourth p) shown (first p))))

(define (link-of document place)
  (and (< place (rope-length (document-text document)))
       (findf (lambda (p) (eq? (third p) 'link)) (property-set-in (document-properties document) place (add1 place)))))
;; Of an entry in a table of contents its heading, as `headings` gives it; #f for any other place. The entry is the number, the words and the page, of which the
;; first and the last can be missing. Of headings with the same words it is the one that is as far down as the entry is among such entries.
(define (heading-of-entry document place)
  (define (entry? p) (and (eq? (third p) 'link) (string-prefix? (fourth p) "#_Toc")))
  (define p (link-of document place))
  (define (titles p)
    (define pieces (map string-normalize-spaces (string-split (rope-ref-string (document-text document) (first p) (second p)) "\t" #:trim? #f)))
    (define (joined l) (string-normalize-spaces (string-join l " ")))
    (define paged? (and (pair? (rest pieces)) (regexp-match? #px"^(?:[0-9]+|[ivxlcdm]+)$" (last pieces))))
    (define without-page (if paged? (drop-right pieces 1) pieces))
    (remove-duplicates (append (list (joined without-page)) (if (pair? (rest without-page)) (list (joined (rest without-page))) '()) (list (joined pieces)))))
  (define all (if (and p (entry? p)) (headings document) '()))
  (for/or ([title (in-list (if (null? all) '() (titles p)))])
    (define its (filter (lambda (h) (string=? title (string-normalize-spaces (second h)))) all))
    (define before (for/sum ([o (in-list (property-set->list (document-properties document)))] #:when (and (entry? o) (< (first o) (first p)) (member title (titles o)))) 1))
    (and (pair? its) (list-ref its (min before (sub1 (length its)))))))

;; The number of each footnote and endnote, by its place. They are counted, as one that was read with the file is another when a note before it is gone.
(define (note-numbers document)
  (for*/fold ([numbers (hasheqv)] [counts (hasheq 'footnote 0 'endnote 0)] #:result numbers)
             ([p (in-list (sort (property-set->list (document-properties document)) < #:key first))]
              #:when (and (eq? (third p) 'word-object) (hash-has-key? counts (first (fourth p)))))
    (define kind (first (fourth p)))
    (define n (add1 (hash-ref counts kind)))
    (values (hash-set numbers (first p) (note-label kind n)) (hash-set counts kind n))))

;; ---- beside the text --------------------------------------------------------------------------------

;; (list title words place name) for each comment, footnote, endnote and tracked change, in the order of their places; what answers a comment is
;; right after it. name: the id of a comment, else #f.
(define (notes document)
  (define all (comments-of document))
  (define numbers (note-numbers document))
  (define comments (append* (for/list ([c (in-list (sort all < #:key comment-from))] #:unless (comment-parent c)) (thread-of all c))))
  (define notes
    (for*/list ([p (in-list (property-set->list (document-properties document)))]
                #:when (and (eq? (third p) 'word-object) (memq (first (fourth p)) '(footnote endnote))))
      (define detail (third (fourth p)))
      (list (string-append (if (eq? (first (fourth p)) 'footnote) "Footnote " "Endnote ") (hash-ref numbers (first p))) (second detail) (first p) #f)))
  (define changes
    (for*/list ([p (in-list (property-set->list (document-properties document)))]
                #:when (memq (third p) '(inserted deleted))
                [words (in-value (change-words (document-text document) (first p) (second p)))]
                #:unless (string=? words ""))
      (list (string-append (if (eq? (third p) 'inserted) "Inserted: " "Deleted: ") (by (first (fourth p)) (second (fourth p)) "Unknown")) words (first p) #f)))
  (define (of-key key) (sort (filter (lambda (p) (eq? (third p) key)) (property-set->list (document-properties document))) < #:key first))
  (define (change-title what said) (string-append what (by (first said) (second said) "Unknown")))
  ;; one change can be of words that looked different before, and then stands there in pieces
  (define formatted
    (for*/list ([p (in-list (for/fold ([joined '()] #:result (reverse joined)) ([p (in-list (of-key 'word-was))])
                              (define q (and (pair? joined) (first joined)))
                              (if (and q (= (second q) (first p)) (equal? (take (fourth q) 2) (take (fourth p) 2)))
                                  (cons (list (first q) (second p) (third q) (fourth q)) (rest joined))
                                  (cons p joined))))]
                [words (in-value (change-words (document-text document) (first p) (second p)))]
                #:unless (string=? words ""))
      (list (change-title "Formatted: " (fourth p)) words (first p) #f)))
  (define reformatted
    (for*/list ([p (in-list (of-key 'word-paragraph-was))] [at (in-range (first p) (second p))])
      (define text (document-text document))
      (list (change-title "Paragraph formatted: " (fourth p)) (change-words text (rope-line->offset text (rope-offset->line text at)) at) at #f)))
  (define rows
    (for*/list ([key (in-list '(inserted deleted))] [p (in-list (of-key key))] [at (in-range (first p) (second p))]
                #:when (eq? (hash-ref (property-set-at (document-properties document) at) 'ends #f) 'row)
                [t (in-value (text-table-at document at))] #:when t
                [r (in-list (text-table-rows t))] #:when (eqv? (text-table-row-break r) at))
      (list (change-title (if (eq? key 'inserted) "Inserted row: " "Deleted row: ") (fourth p))
            (change-words (document-text document) (text-table-row-from r) (text-table-row-to r)) at #f)))
  (define columns
    (for*/list ([t (in-list (remove-duplicates (for*/list ([key (in-list '(cell-inserted cell-deleted))] [p (in-list (of-key key))] [t (in-value (text-table-at document (first p)))] #:when t) t)
                                               #:key text-table-from))]
                [column (in-list (tracked-columns t))])
      (define cells (third column))
      (list (change-title (if (eq? (second column) 'cell-inserted) "Inserted column: " "Deleted column: ") (hash-ref (text-table-cell-properties (first cells)) (second column)))
            (string-normalize-spaces (string-join (for/list ([cell (in-list cells)]) (change-words (document-text document) (text-table-cell-from cell) (text-table-cell-break cell))) " "))
            (text-table-cell-break (first cells)) #f)))
  ;; headers and footers where their section begins; with several sections also what the pages of each are
  (define sections (sections-in document))
  (define starts (cons 0 (for*/list ([p (in-list (of-key 'word-section))] [at (in-range (first p) (second p))]) (add1 at))))
  (define pages
    (for/list ([(s i) (in-indexed sections)] [at (in-list starts)])
      (define of-section (if (null? (rest sections)) "" (format ", section ~a" (add1 i))))
      (append (if (null? (rest sections)) '() (list (list (format "Section ~a" (add1 i)) (string-append (page-words (word-section-page s)) (if (word-section-starts-at s) (format ", pages from ~a" (word-section-starts-at s)) "")) at #f)))
              (for/list ([o (in-list (word-section-stories s))] #:when (and (story-here? o) (not (string=? (story-words o) ""))))
                (list (string-append (if (eq? (story-kind o) 'header) "Header" "Footer") (case (story-type o) [(first) " of the first page"] [(even) " of even pages"] [else ""]) of-section)
                      (string-normalize-spaces (regexp-replace* #rx"({line}|{cell})+" (regexp-replace* #rx"{bold}|{plain}" (regexp-replace* #rx"{tab}" (story-words o) " ") "") " / ")) at #f)))))
  ;; an answer has the place of its comment, and the sort leaves it after that
  (define places (for/hash ([c (in-list comments)]) (values (comment-id c) (comment-from c))))
  (sort (append (for/list ([c (in-list comments)])
                  (list (title-of c) (comment-words c) (hash-ref places (or (comment-parent c) (comment-id c))) (comment-id c)))
                (append* pages) notes changes formatted reformatted rows columns)
        < #:key third))
;; The footnotes that stand at the foot of the page with their mark: what the mark has as 'foot -> the document of the note, which shows the number that it has now. One that
;; is as it was is the same document again, so that it is not laid out anew.
(define feet-before (hasheq))         ; the text of a note, as 'word-note has it -> (cons label document), of the last document that was looked at
(define (noted text label file)
  (define before (hash-ref feet-before text #f))
  (define made (if (and before (equal? (car before) label)) before (cons label (note-document text label file))))
  (set! feet-before (hash-set feet-before text made))
  (cdr made))
(define (feet document)
  (define properties (document-properties document))
  (define marks (sort (filter (lambda (p) (eq? (third p) 'word-note)) (property-set->list properties)) < #:key first))
  (define numbers (if (null? marks) (hasheqv) (note-numbers document)))
  (define file (and (pair? marks) (hash-ref (property-set-at properties (first (first marks))) 'word-file #f)))
  (define-values (its kept)
    (for*/fold ([its (hash)] [kept (hasheq)]) ([p (in-list marks)] [name (in-value (hash-ref (property-set-at properties (first p)) 'foot #f))] #:when (and name (not (hash-has-key? its name))))
      (define-values (text label) (values (fourth p) (hash-ref numbers (first p) "")))
      (define document (noted text label file))
      (values (hash-set its name document) (hash-set kept text (cons label document)))))
  (set! feet-before kept)
  its)
(define (note-document text label file)
  (make-document (string->rope (car text))
                 (append (if file (list (list 0 (string-length (car text)) 'word-file file)) '())
                         (for/list ([s (in-list (cdr text))])
                           (if (and (eq? (third s) 'word-object) (eq? (first (fourth s)) 'note-mark)) (list (first s) (second s) 'word-object (list 'note-mark (second (fourth s)) label)) s)))))

;; The mark and the words of each footnote and endnote that is not at the foot of a page, in the order of the text.
(define (notes-for-paper document)
  (define numbers (note-numbers document))
  (for*/list ([p (in-list (sort (property-set->list (document-properties document)) < #:key first))] #:when (and (eq? (third p) 'word-object) (memq (first (fourth p)) '(footnote endnote))
                                                                                                                  (not (hash-ref (property-set-at (document-properties document) (first p)) 'foot #f))))
    (cons (hash-ref numbers (first p)) (second (third (fourth p))))))

;; Such as "A4, landscape".
(define (page-words p)
  (define-values (short long) (values (min (page-width p) (page-height p)) (max (page-width p) (page-height p))))
  (define its (findf (lambda (o) (and (< (abs (- (paper-short o) short)) 20) (< (abs (- (paper-long o) long)) 20))) papers))
  (string-append (if its (paper-name its) "Other paper") (if (> (page-width p) (page-height p)) ", landscape" ", portrait")))
(define most-words 120)        ; characters of a change that are shown
(define (change-words text from to)
  (define s (rope-ref-string text from (min to (+ from most-words))))
  (define shown (string-trim (regexp-replace* #px"[\\s\uFFFC]+" s " ")))
  (if (and (< (+ from most-words) to) (not (string=? shown ""))) (string-append shown "\u2026") shown))
(define (by who time otherwise)
  (string-append (or who otherwise) (if (and (string? time) (>= (string-length time) 10)) (string-append ", " (substring time 0 10)) "")))
(define (title-of c)
  (string-append (if (comment-parent c) "Reply: " "") (by (comment-author c) (comment-time c) "Comment")
                 (if (and (comment-done? c) (not (comment-parent c))) " (resolved)" "")))
