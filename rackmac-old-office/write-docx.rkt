#lang racket/base
;; What was read of an old Word file, as a .docx.
(require racket/list racket/string "../rackmac-docx/package.rkt" "../rackmac-docx/xml.rkt" "doc-parts.rkt" (only-in "settings.rkt" column column? column-from column-to column-across column-down dttm))
(provide write-document)

(define word-space "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
(define relation-space "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(define content-space "application/vnd.openxmlformats-officedocument.wordprocessingml.")

;; An element. kids: elements, strings and #f for what is not there.
(define (e name #:at [attributes '()] . kids) (x name (for/list ([a (in-list attributes)]) (cons (car a) (if (number? (cdr a)) (number->string (cdr a)) (cdr a)))) (filter values (flatten kids))))
(define (val name v) (e name #:at (list (cons 'w:val v))))
(define (writable s) (list->string (for/list ([c (in-string s)] #:unless (or (char<? c #\space) (memv c '(#\uFFFE #\uFFFF #\rubout)))) c)))

(define (write-document parts)
  (define styles (document-parts-styles parts))
  (define styles-at (list->vector styles))
  (define fonts (list->vector (document-parts-fonts parts)))
  (define targets (make-hash))      ; address -> id
  (define (id-of address) (hash-ref! targets address (lambda () (format "rLink~a" (hash-count targets)))))
  (define changes 0)
  (define (next-change!) (set! changes (add1 changes)) changes)
  (define (style-at i) (and i (< i (vector-length styles-at)) (vector-ref styles-at i)))
  (define (style-id i) (define s (style-at i))
    (and s (case (style-built-in s) [(0) "Normal"] [(1 2 3 4 5 6 7 8 9) (format "Heading~a" (style-built-in s))] [else (format "Style~a" i)])))
  ;; What a style says of a switch, itself or by one that it is based on.
  (define (style-switch i key)
    (let loop ([i i] [left 20])
      (define s (style-at i))
      (cond [(or (not s) (zero? left)) #f]
            [(hash-has-key? (style-letters s) key) (memq (hash-ref (style-letters s) key) '(#t against-style)) ]
            [else (loop (style-base s) (sub1 left))])))

  (define (font-of h) (let ([n (hash-ref h 'font #f)]) (and n (< n (vector-length fonts)) (writable (vector-ref fonts n)))))
  (define (letters->xml h i)
    (define (switch key name)
      (case (hash-ref h key 'none)
        [(none as-style) #f] [(#t) (e name)] [(#f) (val name "0")]
        [else (if (style-switch i key) (val name "0") (e name))]))
    (define font (font-of h))
    (define kids
      (list (let ([id (style-id (hash-ref h 'style #f))]) (and id (style-at (hash-ref h 'style)) (eq? 'letters (style-kind (style-at (hash-ref h 'style)))) (val 'w:rStyle id)))
            (and font (not (string=? font "")) (e 'w:rFonts #:at (list (cons 'w:ascii font) (cons 'w:hAnsi font))))
            (switch 'bold 'w:b) (switch 'italic 'w:i) (switch 'caps 'w:caps) (switch 'small-caps 'w:smallCaps) (switch 'strike 'w:strike) (switch 'hidden 'w:vanish)
            (and (hash-has-key? h 'color) (val 'w:color (or (hash-ref h 'color) "auto")))
            (and (hash-has-key? h 'size) (<= 2 (hash-ref h 'size) 3276) (val 'w:sz (hash-ref h 'size)))
            (and (hash-ref h 'highlight #f) (val 'w:highlight (hash-ref h 'highlight)))
            (and (hash-has-key? h 'underline) (val 'w:u (case (hash-ref h 'underline) [(0) "none"] [(3) "double"] [else "single"])))
            (and (hash-ref h 'behind #f) (e 'w:shd #:at (list '(w:val . "clear") '(w:color . "auto") (cons 'w:fill (hash-ref h 'behind)))))
            (case (hash-ref h 'position 0) [(1) (val 'w:vertAlign "superscript")] [(2) (val 'w:vertAlign "subscript")] [else #f])))
    (define its (filter values kids))
    (and (pair? its) (e 'w:rPr its)))
  (define overrides (document-parts-overrides parts))
  (define most-lists (length overrides))
  (define (number-xml h)
    (define n (hash-ref h 'list #f))
    (and n (<= 0 n most-lists) (e 'w:numPr (and (> n 0) (val 'w:ilvl (min 8 (hash-ref h 'level 0)))) (val 'w:numId n))))
  (define (paragraph-xml h #:style [i #f] #:mark [mark #f] #:outline [outline #f])
    (define (at key name) (let ([v (hash-ref h key #f)]) (and v (cons name v))))
    (define indents
      (filter values (list (at 'left 'w:left) (at 'right 'w:right)
                           (let ([v (hash-ref h 'first #f)]) (and v (if (< v 0) (cons 'w:hanging (- v)) (cons 'w:firstLine v)))))))
    (define space
      (append (filter values (list (at 'before 'w:before) (at 'after 'w:after)))
              (let ([l (hash-ref h 'line #f)])
                (if (and l (not (zero? (car l)))) (list (cons 'w:line (abs (car l))) (cons 'w:lineRule (cond [(cdr l) "auto"] [(< (car l) 0) "exact"] [else "atLeast"]))) '()))))
    (define level (or outline (let ([o (hash-ref h 'outline #f)]) (and o (< o 9) o))))
    (define kids
      (filter values
              (list (let ([id (style-id i)]) (and id (val 'w:pStyle id))) (and (hash-ref h 'new-page #f) (e 'w:pageBreakBefore)) (number-xml h)
                    (and (pair? space) (e 'w:spacing #:at space)) (and (pair? indents) (e 'w:ind #:at indents))
                    (and (hash-ref h 'align #f) (val 'w:jc (hash-ref h 'align))) (and level (val 'w:outlineLvl level)) mark)))
    (and (pair? kids) (e 'w:pPr kids)))

  ;; ---- runs
  (define fields '())      ; those that are open, the innermost first: (vector code port, in its code?, address or #f, said in the file?)
  ;; What the comments are about, in the order of the text: (list place 'start or 'end comment-number).
  (define comments (document-parts-comments parts))
  (define events
    (sort (append* (for/list ([c (in-list comments)] [i (in-naturals)] #:when (comment-from c)) (list (list (comment-from c) 'start i) (list (max (comment-from c) (comment-to c)) 'end i)))) < #:key car))
  (define ranged (for/hasheqv ([c (in-list comments)] [i (in-naturals)]) (values i (and (comment-from c) #t))))
  (define comment-signs (for/hasheqv ([c (in-list comments)] [i (in-naturals)]) (values (comment-at c) i)))
  (define (address-in code)
    (define m (regexp-match #px"^\\s*HYPERLINK\\s+(?:\"([^\"]*)\"|([^\\s\\\\]\\S*))" code))
    (and m (let ([to (or (cadr m) (caddr m))]) (and (not (string=? to "")) (writable to)))))
  (define foot-ids (for/hasheqv ([at (in-list (document-parts-footnote-places parts))] [i (in-naturals 1)]) (values at i)))
  (define end-ids (for/hasheqv ([at (in-list (document-parts-endnote-places parts))] [i (in-naturals 1)]) (values at i)))
  (define (change-attributes h who when)
    (list (cons 'w:id (next-change!)) (cons 'w:author (writable (or (hash-ref h who #f) "Unknown"))) (cons 'w:date (or (dttm (hash-ref h when #f)) "2000-01-01T00:00:00Z"))))
  ;; note: #f in the text itself, or the sign that stands before a note's words.
  (define (runs->xml runs i note)
    (define out '())           ; (cons address element), the newest first
    (define after '())         ; comments about the rest of the paragraph
    (define (mark! name id) (set! out (cons (cons #f (e name #:at (list (cons 'w:id id)))) out)))
    (define (events-to! at)
      (unless note
        (let loop ()
          (when (and (pair? events) (<= (car (car events)) at))
            (mark! (if (eq? 'start (cadr (car events))) 'w:commentRangeStart 'w:commentRangeEnd) (caddr (car events)))
            (set! events (cdr events))
            (loop)))))
    ;; One that has only a sign is about what stands before it; where nothing does, about the rest of the paragraph.
    (define (comment-sign! id r)
      (when (and (null? out) (not (hash-ref ranged id #f)))
        (mark! 'w:commentRangeStart id)
        (set! after (cons id after)))
      (put! r (list (e 'w:commentReference #:at (list (cons 'w:id id))))))
    (define (field-sign! type) (e 'w:fldChar #:at (list (cons 'w:fldCharType type))))
    (define (put! r content)
      (unless (null? content)
        (define h (run-looks r))
        (define its (e 'w:r (letters->xml h i) content))
        (define inserted (if (hash-ref h 'inserted #f) (e 'w:ins #:at (change-attributes h 'inserted-by 'inserted-at) its) its))
        (define whole (if (hash-ref h 'deleted #f) (e 'w:del #:at (change-attributes h 'deleted-by 'deleted-at) inserted) inserted))
        (set! out (cons (cons (for/or ([f (in-list fields)]) (vector-ref f 2)) (if (and (hash-ref h 'deleted #f) (hash-ref h 'inserted #f)) (turned whole) whole)) out))))
    ;; an insertion holds a deletion, never the other way
    (define (turned del) (let ([ins (car (x-kids del))]) (x (x-name ins) (x-attrs ins) (list (x (x-name del) (x-attrs del) (x-kids ins))))))
    (for ([r (in-list runs)])
      (define s (run-text r))
      (define h (run-looks r))
      (define text-name (if (hash-ref h 'deleted #f) 'w:delText 'w:t))
      (define held '())        ; of this run, the newest first
      (define words (open-output-string))
      (define (end-words!) (let ([w (get-output-string words)]) (unless (string=? w "") (set! held (cons (e text-name #:at '((xml:space . "preserve")) w) held)) (set! words (open-output-string)))))
      (define (sign! element) (end-words!) (set! held (cons element held)))
      (define (end-run!) (end-words!) (put! r (reverse held)) (set! held '()))
      (define (code-now) (findf (lambda (f) (vector-ref f 1)) fields))
      (define (say-code! f) (unless (vector-ref f 3)
                              (vector-set! f 3 #t)
                              (put! r (list (field-sign! "begin") (e 'w:instrText #:at '((xml:space . "preserve")) (writable (get-output-string (vector-ref f 0))))))))
      (for ([ch (in-string s)] [k (in-naturals)])
        (when (and (pair? events) (not note) (<= (car (car events)) (+ (run-at r) k))) (end-run!) (events-to! (+ (run-at r) k)))
        (case ch
          [(#\u13) (end-run!) (set! fields (cons (vector (open-output-string) #t #f #f) (if (> (length fields) 50) (take fields 50) fields)))]
          [(#\u14) (when (pair? fields)
                     (define f (car fields))
                     (vector-set! f 1 #f)
                     (vector-set! f 2 (address-in (get-output-string (vector-ref f 0))))
                     ;; a link is said in another way, and what stands in the code of another is a part of that
                     (unless (or (vector-ref f 2) (code-now)) (say-code! f) (put! r (list (field-sign! "separate")))))]
          [(#\u15) (end-run!)
                   (when (pair? fields)
                     (define f (car fields))
                     (set! fields (cdr fields))
                     (unless (or (code-now) (vector-ref f 2)) (say-code! f) (put! r (list (field-sign! "end")))))]
          [else
           (cond
             [(code-now) => (lambda (f) (write-char ch (vector-ref f 0)))]
             [else
              (case ch
                [(#\tab) (sign! (e 'w:tab))] [(#\vtab #\uE) (sign! (e 'w:br))] [(#\page) (sign! (e 'w:br #:at '((w:type . "page"))))] [(#\u1E) (sign! (e 'w:noBreakHyphen))]
                [(#\u5) (define id (and (not note) (hash-ref comment-signs (+ (run-at r) k) #f))) (when id (end-run!) (comment-sign! id r))]
                [(#\u1) (write-string "[Picture]" words)] [(#\u8) (write-string "[Drawing]" words)]
                [(#\u2) (define at (+ (run-at r) k))
                        (cond [note (sign! (e note))]
                              [(hash-ref foot-ids at #f) => (lambda (id) (sign! (e 'w:footnoteReference #:at (list (cons 'w:id id)))))]
                              [(hash-ref end-ids at #f) => (lambda (id) (sign! (e 'w:endnoteReference #:at (list (cons 'w:id id)))))])]
                [(#\() (define symbol (and (hash-ref h 'special #f) (hash-ref h 'symbol #f)))
                       (if symbol (write-string (symbol-text symbol (font-of h)) words) (write-char ch words))]
                [else (when (char<=? #\uF020 ch #\uF0FF) (write-string (symbol-text (char->integer ch) (font-of h)) words))
                      (unless (or (char<=? #\uF020 ch #\uF0FF) (char<? ch #\space) (memv ch '(#\uFFFE #\uFFFF #\rubout))) (write-char ch words))])])]))
      (end-run!)
      (events-to! (+ (run-at r) (string-length s))))
    (for ([id (in-list after)]) (mark! 'w:commentRangeEnd id))
    ;; those that go to one address are one link
    (let loop ([left (reverse out)])
      (cond [(null? left) '()]
            [(car (car left)) => (lambda (to)
                                   (define-values (same others) (splitf-at left (lambda (o) (equal? (car o) to))))
                                   (cons (e 'w:hyperlink #:at (list (cons 'r:id (id-of to))) (map cdr same)) (loop others)))]
            [else (cons (cdr (car left)) (loop (cdr left)))])))
  (define (paragraph->xml p #:note [note #f])
    (define h (paragraph-mark-looks p))
    (define mark
      (cond [(or (hash-ref h 'inserted #f) (hash-ref h 'deleted #f))
             (e 'w:rPr (and (hash-ref h 'inserted #f) (e 'w:ins #:at (change-attributes h 'inserted-by 'inserted-at)))
                (and (hash-ref h 'deleted #f) (e 'w:del #:at (change-attributes h 'deleted-by 'deleted-at))))]
            [else #f]))
    (e 'w:p (paragraph-xml (paragraph-settings p) #:style (paragraph-style p) #:mark mark) (runs->xml (paragraph-runs p) (paragraph-style p) note)))

  ;; ---- tables
  (define (blocks->xml paragraphs)
    (let loop ([left paragraphs])
      (cond
        [(null? left) '()]
        [(in-table? (car left))
         (define-values (its others) (splitf-at left in-table?))
         (append (table->xml its) (loop others))]
        [else (cons (paragraph->xml (car left)) (loop (cdr left)))])))
  (define (table->xml paragraphs)
    ;; rows: (cons cells columns), each cell a list of paragraphs
    (define-values (rows cells open)
      (for/fold ([rows '()] [cells '()] [open '()] #:result (values (reverse rows) cells open)) ([p (in-list paragraphs)])
        (define h (paragraph-settings p))
        (cond
          [(hash-ref h 'inner-row-end #f) (values rows cells open)]
          [(hash-ref h 'row-end #f) (values (cons (cons (reverse (if (null? open) cells (cons (reverse open) cells))) (paragraph-columns p)) rows) '() '())]
          [(eqv? (paragraph-end p) #\u7) (values rows (cons (reverse (cons p open)) cells) '())]
          [else (values rows cells (cons p open))])))
    (define whole (filter (lambda (r) (pair? (car r))) rows))
    (define rest-ones (append (append* (reverse cells)) (reverse open)))      ; of a row that never ends
    (append
     (if (null? whole) '()
         (let* ([placed (for/list ([r (in-list whole)]) (place-cells (car r) (cdr r)))]
                [edges (unify (sort (remove-duplicates (append* (for*/list ([r (in-list placed)] [c (in-list r)]) (list (column-from (cdr c)) (column-to (cdr c)))))) <))])
           (define widths (for/list ([a (in-list edges)] [b (in-list (append (cdr edges) (list #f)))] #:when b) (- b a)))
           (list (e 'w:tbl
                    (e 'w:tblPr (e 'w:tblW #:at '((w:w . "0") (w:type . "auto")))
                       (e 'w:tblBorders (for/list ([side '(w:top w:left w:bottom w:right w:insideH w:insideV)]) (e side #:at '((w:val . "single") (w:sz . "4") (w:space . "0") (w:color . "auto"))))))
                    (e 'w:tblGrid (for/list ([w (in-list widths)]) (e 'w:gridCol #:at (list (cons 'w:w w)))))
                    (for/list ([r (in-list placed)])
                      (e 'w:tr
                         (for/list ([c (in-list r)])
                           (define its (cdr c))
                           (define span (max 1 (- (nearest edges (column-to its)) (nearest edges (column-from its)))))
                           (e 'w:tc
                              (e 'w:tcPr (e 'w:tcW #:at (list (cons 'w:w (max 0 (- (column-to its) (column-from its)))) '(w:type . "dxa"))) (and (> span 1) (val 'w:gridSpan span))
                                 (case (column-down its) [(first) (val 'w:vMerge "restart")] [(more) (e 'w:vMerge)] [else #f]))
                              (map paragraph->xml (car c))))))))))
     (map paragraph->xml rest-ones)))

  ;; ---- the parts
  (define (styles-xml)
    (e 'w:styles #:at (list (cons 'xmlns:w word-space))
       (e 'w:docDefaults (e 'w:rPrDefault (e 'w:rPr (e 'w:rFonts #:at '((w:ascii . "Times New Roman") (w:hAnsi . "Times New Roman"))) (val 'w:sz "20"))) (e 'w:pPrDefault))
       (if (for/or ([s (in-list styles)]) (and s (eqv? (style-built-in s) 0))) #f (e 'w:style #:at '((w:type . "paragraph") (w:default . "1") (w:styleId . "Normal")) (val 'w:name "Normal")))
       (for/fold ([out '()] [seen '()] #:result (reverse out)) ([s (in-list styles)] [i (in-naturals)] #:when s)
         (define id (style-id i))
         (define n (style-built-in s))
         (cond
           [(member id seen) (values out seen)]
           [else
            (values (cons (e 'w:style #:at (append (list (cons 'w:type (if (eq? (style-kind s) 'paragraph) "paragraph" "character"))) (if (eqv? n 0) '((w:default . "1")) '()) (list (cons 'w:styleId id)))
                             (val 'w:name (cond [(<= 1 n 9) (format "heading ~a" n)] [(eqv? n 0) "Normal"] [else (writable (style-name s))]))
                             (let ([base (style-id (style-base s))]) (and base (not (equal? base id)) (val 'w:basedOn base)))
                             (and (eq? (style-kind s) 'paragraph) (paragraph-xml (style-paragraph s) #:outline (and (<= 1 n 9) (sub1 n))))
                             (letters->xml (style-letters s) #f))
                          out)
                    (cons id seen))]))))
  (define lists (document-parts-lists parts))
  (define list-ids (for/hasheqv ([k (in-list (sort (hash-keys lists) <))] [i (in-naturals)]) (values k i)))
  (define (numbering-xml)
    (e 'w:numbering #:at (list (cons 'xmlns:w word-space))
       (for/list ([k (in-list (sort (hash-keys lists) <))])
         (e 'w:abstractNum #:at (list (cons 'w:abstractNumId (hash-ref list-ids k)))
            (for/list ([l (in-list (hash-ref lists k))] [i (in-naturals)])
              (define bullet? (eqv? (level-kind l) 23))
              (e 'w:lvl #:at (list (cons 'w:ilvl i))
                 (val 'w:start (max 0 (level-start l))) (val 'w:numFmt (number-kind (level-kind l)))
                 (case (level-suffix l) [(space) (val 'w:suff "space")] [(nothing) (val 'w:suff "nothing")] [else #f])
                 (val 'w:lvlText (string-append* (for/list ([t (in-list (level-text l))]) (cond [(number? t) (format "%~a" (add1 t))] [bullet? (bullet-text t)] [else (writable t)]))))
                 (paragraph-xml (hash-remove (hash-remove (level-paragraph l) 'list) 'level)) (and (not bullet?) (letters->xml (level-letters l) #f))))))
       (for/list ([o (in-list overrides)] [i (in-naturals 1)] #:when (hash-ref list-ids (car o) #f))
         (e 'w:num #:at (list (cons 'w:numId i)) (val 'w:abstractNumId (hash-ref list-ids (car o)))
            (for/list ([(level start) (in-hash (cdr o))] #:when (< level 9)) (e 'w:lvlOverride #:at (list (cons 'w:ilvl level)) (val 'w:startOverride (max 0 start))))))))
  (define (notes-xml root one sign notes)
    (e root #:at (list (cons 'xmlns:w word-space) (cons 'xmlns:r relation-space))
       (for/list ([n (in-list notes)] [i (in-naturals 1)])
         (set! fields '())
         (e one #:at (list (cons 'w:id i)) (if (null? n) (e 'w:p) (map (lambda (p) (paragraph->xml p #:note sign)) n))))))

  (define body (blocks->xml (document-parts-body parts)))
  (define body-targets (hash-copy targets))
  (hash-clear! targets)
  (define said-comments
    (e 'w:comments #:at (list (cons 'xmlns:w word-space) (cons 'xmlns:r relation-space))
       (for/list ([c (in-list comments)] [i (in-naturals)])
         (set! fields '())
         (define date (dttm (comment-date c)))
         (e 'w:comment #:at (append (list (cons 'w:id i) (cons 'w:author (writable (comment-author c))) (cons 'w:initials (writable (comment-initials c)))) (if date (list (cons 'w:date date)) '()))
            (if (null? (comment-paragraphs c)) (e 'w:p) (map (lambda (p) (paragraph->xml p #:note 'w:annotationRef)) (comment-paragraphs c)))))))
  (define comment-targets (hash-copy targets))
  (hash-clear! targets)
  (define (edge name its)
    (set! fields '())
    (e name #:at (list (cons 'xmlns:w word-space) (cons 'xmlns:r relation-space)) (map (lambda (p) (paragraph->xml p #:note 'w:annotationRef)) its)))
  (define header (edge 'w:hdr (document-parts-header parts)))
  (define header-targets (hash-copy targets))
  (hash-clear! targets)
  (define footer (edge 'w:ftr (document-parts-footer parts)))
  (define footer-targets (hash-copy targets))
  (hash-clear! targets)
  (define foot (notes-xml 'w:footnotes 'w:footnote 'w:footnoteRef (document-parts-footnotes parts)))
  (define foot-targets (hash-copy targets))
  (hash-clear! targets)
  (define end (notes-xml 'w:endnotes 'w:endnote 'w:endnoteRef (document-parts-endnotes parts)))
  (define end-targets (hash-copy targets))
  (define document
    (e 'w:document #:at (list (cons 'xmlns:w word-space) (cons 'xmlns:r relation-space)) (e 'w:body (if (null? body) (e 'w:p) body) (if (and (pair? body) (eq? (x-name (last body)) 'w:tbl)) (e 'w:p) #f) 
             (e 'w:sectPr (and (pair? (x-kids header)) (e 'w:headerReference #:at '((w:type . "default") (r:id . "rId6")))) (and (pair? (x-kids footer)) (e 'w:footerReference #:at '((w:type . "default") (r:id . "rId7"))))))))
  ;; name, root, links. The header and the footer are the sixth and the seventh, for the page names them.
  (define others
    (append (list (list "styles" (styles-xml) #f) (list "numbering" (numbering-xml) #f) (list "footnotes" foot foot-targets) (list "endnotes" end end-targets) (list "comments" said-comments comment-targets))
            (list (list "header" header header-targets) (list "footer" footer footer-targets))))
  (define (bytes-of root) (xdoc->bytes (struct-copy xdoc empty-part [root root])))
  (define (relations rows) (e 'Relationships #:at '((xmlns . "http://schemas.openxmlformats.org/package/2006/relationships")) rows))
  (define (relation id type target #:outside? [outside? #f])
    (e 'Relationship #:at (append (list (cons 'Id id) (cons 'Type (string-append relation-space "/" type)) (cons 'Target target)) (if outside? '((TargetMode . "External")) '()))))
  (define (links h) (for/list ([(to id) (in-hash h)]) (relation id "hyperlink" to #:outside? #t)))
  (package->bytes
   (pkg (list* (part "[Content_Types].xml"
                    (bytes-of (e 'Types #:at '((xmlns . "http://schemas.openxmlformats.org/package/2006/content-types"))
                                 (e 'Default #:at '((Extension . "rels") (ContentType . "application/vnd.openxmlformats-package.relationships+xml")))
                                 (e 'Default #:at '((Extension . "xml") (ContentType . "application/xml")))
                                 (e 'Override #:at (list '(PartName . "/word/document.xml") (cons 'ContentType (string-append content-space "document.main+xml"))))
                                 (for/list ([o (in-list (map car others))]) (e 'Override #:at (list (cons 'PartName (format "/word/~a.xml" o)) (cons 'ContentType (string-append content-space o "+xml"))))))))
              (part "_rels/.rels" (bytes-of (relations (list (relation "rId1" "officeDocument" "word/document.xml")))))
              (part "word/_rels/document.xml.rels" (bytes-of (relations (append (for/list ([o (in-list (map car others))] [i (in-naturals 1)]) (relation (format "rId~a" i) o (string-append o ".xml"))) (links body-targets)))))
              (part "word/document.xml" (bytes-of document))
              (append* (for/list ([o (in-list others)])
                         (define its (part (format "word/~a.xml" (first o)) (bytes-of (second o))))
                         (if (third o) (list (part (format "word/_rels/~a.xml.rels" (first o)) (bytes-of (relations (links (third o))))) its) (list its))))))))
(define empty-part (bytes->xdoc #"<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n<a/>"))

(define (in-table? p) (let ([h (paragraph-settings p)]) (or (hash-ref h 'in-table #f) (> (hash-ref h 'depth 0) 0))))

;; The cells of a row with where they stand. Where the file does not say it of each, they stand side by side.
(define (place-cells cells columns)
  (define its (if (and columns (= (length columns) (length cells)) (for/and ([c (in-list columns)]) (< (column-from c) (column-to c)))) columns
                  (for/list ([_ (in-list cells)] [i (in-naturals)]) (column (* i 2000) (* (add1 i) 2000) #f #f))))
  ;; one that goes on across takes the places of those after it
  (let loop ([left (map cons cells its)])
    (cond
      [(null? left) '()]
      [(eq? (column-across (cdr (car left))) 'first)
       (define-values (more others) (splitf-at (cdr left) (lambda (c) (eq? (column-across (cdr c)) 'more))))
       (define c (cdr (car left)))
       (cons (cons (car (car left)) (struct-copy column c [to (if (null? more) (column-to c) (column-to (cdr (last more))))])) (loop others))]
      [else (cons (car left) (loop (cdr left)))])))
;; Places that are all but one are one.
(define (unify places) (reverse (for/fold ([out '()]) ([p (in-list places)]) (if (and (pair? out) (< (- p (car out)) 15)) out (cons p out)))))
(define (nearest edges at) (for/last ([p (in-list edges)] [i (in-naturals)] #:when (<= p at)) i))

(define (number-kind n)
  (case n [(0) "decimal"] [(1) "upperRoman"] [(2) "lowerRoman"] [(3) "upperLetter"] [(4) "lowerLetter"] [(5) "ordinal"] [(22) "decimalZero"] [(23) "bullet"] [(255) "none"] [else "decimal"]))
;; A sign of the fonts Symbol and Wingdings, whose own numbers mean nothing in any other font.
(define (bullet-text s)
  (define c (char->integer (string-ref s 0)))
  (cond [(<= #xF000 c #xF0FF) (case (- c #xF000) [(#xA7) "\u25AA"] [(#xD8) "\u27A2"] [(#xFC) "\u2713"] [(#x76) "\u2756"] [(#x71) "\u2751"] [(#x2D) "\u2013"] [else "\u2022"])]
        [else (writable s)]))
;; One in a text: a sign that is known, or the letter that has it in that font, which is kept.
(define (symbol-text n font)
  (cond [(<= #xD800 n #xDFFF) "\uFFFD"]
        [(not (<= #xF020 n #xF0FF)) (writable (string (integer->char n)))]
        [(and font (regexp-match? #rx"^Wingdings$" font))
         (case (- n #xF000) [(#x4A) "\u263A"] [(#x4C) "\u2639"] [(#xE0) "\u2192"] [(#xDF) "\u2190"] [(#xA8) "\u25FB"] [(#xFE) "\u2611"] [(#x6F) "\u25A1"] [(#xA7 #xD8 #xFC #x76 #x71) (bullet-text (string (integer->char n)))] [else (string (integer->char (- n #xF000)))])]
        [else (writable (string (integer->char (- n #xF000))))]))
