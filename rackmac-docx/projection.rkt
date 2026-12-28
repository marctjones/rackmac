#lang racket/base
;; The read view's projection (docs/RICH-DOCUMENTS-DESIGN.md §4.2, rd-view-read): what the view
;; shows, as plain data, so the Cocoa side only turns spans into text attributes and the
;; annotation provider only wraps comments and suggestions. Nothing here touches the model.
;;
;; A paragraph projects to its text as the All Markup view shows it -- deleted text included --
;; with spans of resolved formatting and revision status, its numbering label (drawn, not text),
;; and its paragraph properties. Offsets everywhere (spans, comment anchors, suggestions) count
;; the characters of that text, where every run item that is not text is exactly one character:
;; a tab "\t", a line break U+2028, a page or column break U+000C, and U+FFFC for an object (a
;; drawing, a note reference, an equation). Field codes are not shown; field results are.
;; Zero-width markers (bookmarks, comment ranges) take no characters.
;;
;; Suggestions are the tracked changes as the shared panel lists them (foundations item 6): one
;; per stretch of consecutive changed text by one author at one time, anchored on the whole
;; stretch as shown, with the text it reads as once accepted. Paragraph-mark, paragraph-format
;; and table-row revisions are suggestions of their own.
(require racket/list racket/string "xml.rkt" "package.rkt" "model.rkt" "styles.rkt" "numbering.rkt" "comments.rkt" "objects.rkt")
(provide (struct-out para-view) (struct-out table-view) (struct-out cell-view) (struct-out island-view) (struct-out span)
         (struct-out projection) (struct-out anchored-comment) (struct-out suggestion)
         (struct-out story-view) (struct-out note-view)
         docx-projection make-projection-cache projection-paragraphs object-char line-break-char page-break-char
         marker-names island-text)   ; ops.rkt counts offsets with the same rules

(struct para-view (id label props text spans mark) #:transparent)    ; mark: #f or (list kind author date)
(struct table-view (rows) #:transparent)                             ; rows: (listof (listof cell-view))
;; grid-span: columns the cell spans (w:gridSpan); v-merge: #f, 'restart or 'continue (w:vMerge).
(struct cell-view (blocks grid-span v-merge) #:transparent)
;; A block the model keeps verbatim: its element name, (cons what detail) from objects.rkt, and the
;; text it shows (only when its status is 'read-only; "" for a placeholder or nothing shown).
(struct island-view (name what text) #:transparent)
;; status: 'normal 'ins 'del 'moveFrom 'moveTo; author/date of that revision or #f; change: #f or
;; (cons author date) of a w:rPrChange; kind: 'text 'tab 'break 'page 'object; link: #f or the
;; hyperlink's r:id / anchor; object: #f, or (cons what detail) from objects.rkt for a placeholder or a
;; read-only stretch (what names it, detail is a snippet, a ProgID, a note id or an element name).
(struct span (start end props status author date change kind link object) #:transparent)
(struct anchored-comment (comment start end) #:transparent)          ; start/end: (block-id . offset) or #f
(struct suggestion (id start end author date replacement detail) #:transparent)
;; Headers, footers and notes are separate stories, shown read-only: their paragraphs are never the
;; body's, and nothing edits them yet. kind: 'header or 'footer; type: "default" "first" "even".
(struct story-view (kind type part blocks read-only?) #:transparent)
;; kind: 'footnote or 'endnote; label: its number as shown ("1", "ii").
(struct note-view (kind id label blocks read-only?) #:transparent)
(struct projection (blocks comments suggestions stories notes) #:transparent)

(define object-char (string (integer->char #xFFFC)))
(define line-break-char (string (integer->char #x2028)))
(define page-break-char (string (integer->char #x0C)))

(define marker-names '(w:bookmarkStart w:bookmarkEnd w:proofErr w:permStart w:permEnd w:moveFromRangeStart
                       w:moveFromRangeEnd w:moveToRangeStart w:moveToRangeEnd w:customXmlInsRangeStart
                       w:customXmlInsRangeEnd w:customXmlDelRangeStart w:customXmlDelRangeEnd w:smartTagPr w:customXmlPr))

(define (rev-info r) (list (rev-kind r) (rev-author r) (rev-date r)))

;; ---- one paragraph ---------------------------------------------------------------------------

;; Walks a paragraph's inlines. Comment markers are reported to `on-comment` with the offset.
(define (project-para f p label on-comment)
  (define out (open-output-string))
  (define pos 0)
  (define spans '())
  (define field-stack '())                ; 'code or 'result per open field, innermost first
  (define (hidden?) (and (pair? field-stack) (eq? (car field-stack) 'code)))
  (define (emit! s props rev change kind link [object #f])
    (unless (or (string=? s "") (hidden?))
      (write-string s out)
      (define n (string-length s))
      (set! spans (cons (span pos (+ pos n) props (if rev (car rev) 'normal) (and rev (cadr rev)) (and rev (caddr rev))
                              change kind link object)
                        spans))
      (set! pos (+ pos n))))
  (define (item! it props rev change link)
    (case (x-name it)
      [(w:t w:delText) (emit! (x-text it) props rev change 'text link)]
      [(w:tab w:ptab) (emit! "\t" props rev change 'tab link)]
      [(w:br) (emit! (if (member (x-attr it 'w:type) '("page" "column")) page-break-char line-break-char)
                     props rev change (if (member (x-attr it 'w:type) '("page" "column")) 'page 'break) link)]
      [(w:cr) (emit! line-break-char props rev change 'break link)]
      [(w:noBreakHyphen w:softHyphen w:sym) (emit! (item-text it) props rev change 'text link)]
      [(w:fldChar)
       (case (x-attr it 'w:fldCharType)
         [("begin")
          ;; A legacy check-box form field has no text of its own: show a labelled placeholder.
          (define ff (x-kid it 'w:ffData))
          (when (and ff (x-kid ff 'w:checkBox)) (emit! object-char props rev change 'object link (cons 'form-checkbox #f)))
          (set! field-stack (cons 'code field-stack))]
         [("separate") (when (pair? field-stack) (set! field-stack (cons 'result (cdr field-stack))))]
         [("end") (when (pair? field-stack) (set! field-stack (cdr field-stack)))])]
      [(w:commentReference) (on-comment 'reference (x-attr it 'w:id) pos)]
      [(w:footnoteRef w:endnoteRef) (emit! object-char props rev change 'object link (cons 'note-mark #f))]
      [else
       ;; Everything else that shows is one labelled character; nothing is dropped silently.
       (define c (classify-run-item it))
       (when c (emit! object-char props rev change 'object link c))]))
  (let walk ([kids (para-kids p)] [rev #f] [link #f])
    (for ([i (in-list kids)])
      (cond
        [(run? i)
         (define props (run-format f p i))
         (define rpr (run-rpr i))
         (define ch (and rpr (x-kid rpr 'w:rPrChange)))
         (define change (and ch (cons (x-attr ch 'w:author) (x-attr ch 'w:date))))
         (for ([it (in-list (run-items i))] #:when (x? it)) (item! it props rev change link))]
        [(rev? i) (walk (rev-kids i) (rev-info i) link)]
        [(wrap? i)
         (define l (and (eq? (wrap-name i) 'w:hyperlink)
                        (let ([a (assq 'r:id (wrap-attrs i))] [b (assq 'w:anchor (wrap-attrs i))]) (cond [a (cdr a)] [b (string-append "#" (cdr b))] [else #f]))))
         (walk (wrap-kids i) rev (or l link))]
        [(and (x? i) (memq (x-name i) '(w:commentRangeStart w:commentRangeEnd)))
         (on-comment (if (eq? (x-name i) 'w:commentRangeStart) 'start 'end) (x-attr i 'w:id) pos)]
        [(and (x? i) (memq (x-name i) marker-names)) (void)]
        [(and (x? i) (eq? (x-name i) 'w:sdt))
         ;; An inline content control is preserve-only: its text shows, read-only, or a placeholder
         ;; when it has none.
         (define t (island-text i))
         (if (string=? t "")
             (emit! object-char (hasheq) rev #f 'object link (classify-inline i))
             (emit! t (hasheq) rev #f 'text link (classify-inline i)))]
        [(x? i) (emit! object-char (hasheq) rev #f 'object link (classify-inline i))]   ; equations and the like
        [else (void)])))
  (define ppr (para-ppr p))
  (define mark-el (let ([rpr (and ppr (x-kid ppr 'w:rPr))])
                    (and rpr (for/first ([k (in-list (x-kids rpr))] #:when (and (x? k) (memq (x-name k) '(w:ins w:del w:moveFrom w:moveTo)))) k))))
  (para-view (para-id p) label (paragraph-format f p) (get-output-string out) (reverse spans)
             (and mark-el (list (string->symbol (substring (symbol->string (x-name mark-el)) 2)) (x-attr mark-el 'w:author) (x-attr mark-el 'w:date)))))

(define (island-text e)
  (cond [(and (x? e) (memq (x-name e) '(w:t w:delText))) (x-text e)]
        [(x? e) (string-append* (map island-text (x-kids e)))]
        [else ""]))

;; ---- suggestions within a paragraph ----------------------------------------------------------

(define (span-change-key s)
  (cond [(not (eq? (span-status s) 'normal)) (cons (span-author s) (span-date s))]
        [(span-change s) (span-change s)]
        [else #f]))

(define (paragraph-suggestions pv next-id!)
  (define id (para-view-id pv))
  (define text (para-view-text pv))
  (define groups
    (let loop ([ss (para-view-spans pv)] [cur #f] [acc '()])
      (cond
        [(null? ss) (reverse (if cur (cons (reverse cur) acc) acc))]
        [else
         (define s (car ss))
         (define k (span-change-key s))
         (cond
           [(not k) (loop (cdr ss) #f (if cur (cons (reverse cur) acc) acc))]
           [(and cur (equal? k (span-change-key (car cur))) (= (span-end (car cur)) (span-start s))) (loop (cdr ss) (cons s cur) acc)]
           [else (loop (cdr ss) (list s) (if cur (cons (reverse cur) acc) acc))])])))
  (define runs
    (for/list ([g (in-list groups)])
      (define kinds (remove-duplicates (for/list ([s g]) (if (eq? (span-status s) 'normal) 'formatting (span-status s)))))
      (define replacement (string-append* (for/list ([s g] #:unless (memq (span-status s) '(del moveFrom)))
                                            (substring text (span-start s) (span-end s)))))
      (define detail
        (cond [(equal? kinds '(formatting)) "Formatting"]
              [(and (memq 'ins kinds) (memq 'del kinds)) "Replacement"]
              [(memq 'moveTo kinds) "Moved here"] [(memq 'moveFrom kinds) "Moved from here"]
              [(memq 'ins kinds) "Insertion"] [(memq 'del kinds) "Deletion"]
              [else "Change"]))
      (define k (span-change-key (car g)))
      (suggestion (next-id!) (cons id (span-start (car g))) (cons id (span-end (last g))) (car k) (cdr k) replacement detail)))
  (append runs
          (let ([m (para-view-mark pv)])
            (if m
                (list (suggestion (next-id!) (cons id (string-length text)) (cons id (string-length text)) (cadr m) (caddr m) ""
                                  (case (car m) [(ins moveTo) "Paragraph break inserted"] [else "Paragraph break deleted"])))
                '()))))

;; ---- the document ----------------------------------------------------------------------------


;; A memo for projecting one document again after each edit (rd-view-edit): its formatting, kept while
;; the package (styles, numbering, theme and settings) is the same object, and each paragraph's view and
;; comment markers, keyed by the paragraph itself. An edit replaces only the paragraphs it changes and
;; the model shares the rest, so a keystroke projects one paragraph; the result is the same as without
;; the memo.
(struct projection-cache ([parts #:mutable] [formatting #:mutable] [styles-root #:mutable] paras))
(define (make-projection-cache) (projection-cache #f #f #f (make-weak-hasheq)))

(define (docx-projection d #:cache [cache #f])
  (define parts (docx-pkg d))
  (define f
    (cond
      [(and cache (projection-cache-formatting cache) (eq? parts (projection-cache-parts cache)))
       (projection-cache-formatting cache)]
      [else
       (define f (docx-formatting d))
       (when cache
         (hash-clear! (projection-cache-paras cache))
         (set-projection-cache-parts! cache parts)
         (set-projection-cache-formatting! cache f)
         (set-projection-cache-styles-root! cache (part-root d "styles")))
       f]))
  (define memo (and cache (projection-cache-paras cache)))
  (define styles-root (if cache (projection-cache-styles-root cache) (part-root d "styles")))
  (define labels (numbering-labels (docx-body d) (formatting-numbering f) styles-root))
  (define starts (make-hash))
  (define ends (make-hash))
  (define refs (make-hash))
  (define counter 0)
  (define (next-id!) (set! counter (add1 counter)) (format "s~a" counter))
  (define suggestions '())                ; in reverse
  (define (add-suggestions! ss) (set! suggestions (append (reverse ss) suggestions)))
  ;; A paragraph's view and its comment markers, from the memo when it holds the paragraph. The label
  ;; is attached afterwards (project-para only stores it), so renumbering keeps each view's text and
  ;; spans the same objects, which is what the view's line diff compares.
  (define (para-view-of b label)
    (define hit (and memo (hash-ref memo b #f)))
    (define on-comment
      (lambda (what cid off)
        (define h (case what [(start) starts] [(end) ends] [else refs]))
        (unless (hash-has-key? h cid) (hash-set! h cid (cons (para-id b) off)))))
    (define pv
      (cond
        [hit
         (for ([ev (in-list (cdr hit))]) (apply on-comment ev))
         (car hit)]
        [else
         (define events '())
         (define pv (project-para f b #f (lambda ev (set! events (cons ev events)) (apply on-comment ev))))
         (when memo (hash-set! memo b (cons pv (reverse events))))
         pv]))
    (if label (struct-copy para-view pv [label label]) pv))
  (define (project-blocks bs)
    (filter values
            (for/list ([b (in-list bs)])
              (cond
                [(para? b)
                 (define id (para-id b))
                 (define pv (para-view-of b (hash-ref labels id #f)))
                 (add-suggestions! (paragraph-suggestions pv next-id!))
                 (let ([pc (and (para-ppr b) (x-kid (para-ppr b) 'w:pPrChange))])
                   (when pc
                     (add-suggestions! (list (suggestion (next-id!) (cons id 0) (cons id (string-length (para-view-text pv)))
                                                         (x-attr pc 'w:author) (x-attr pc 'w:date) (para-view-text pv) "Paragraph formatting")))))
                 pv]
                [(tbl? b)
                 (table-view
                  (for/list ([r (in-list (tbl-kids b))] #:when (row? r))
                    (define cells
                      (for/list ([c (in-list (row-kids r))] #:when (cell? c))
                        (define tcpr (for/first ([k (in-list (cell-kids c))] #:when (and (x? k) (eq? (x-name k) 'w:tcPr))) k))
                        (define gs (and tcpr (x-kid tcpr 'w:gridSpan)))
                        (define vm (and tcpr (x-kid tcpr 'w:vMerge)))
                        (cell-view (project-blocks (cell-kids c))
                                   (or (and gs (string->number (or (x-attr gs 'w:val) "1"))) 1)
                                   (and vm (if (equal? (x-attr vm 'w:val) "restart") 'restart 'continue)))))
                    (define trpr (for/first ([k (in-list (row-kids r))] #:when (and (x? k) (eq? (x-name k) 'w:trPr))) k))
                    (define m (and trpr (for/first ([k (in-list (x-kids trpr))] #:when (and (x? k) (memq (x-name k) '(w:ins w:del)))) k)))
                    (when m
                      (define ps (append* (for/list ([c cells]) (filter para-view? (cell-view-blocks c)))))
                      (when (pair? ps)
                        (add-suggestions! (list (suggestion (next-id!) (cons (para-view-id (first ps)) 0)
                                                            (cons (para-view-id (last ps)) (string-length (para-view-text (last ps))))
                                                            (x-attr m 'w:author) (x-attr m 'w:date) ""
                                                            (if (eq? (x-name m) 'w:ins) "Row inserted" "Row deleted"))))))
                    cells))]
                [(and (x? b) (classify-block b))
                 => (lambda (c) (island-view (x-name b) c (if (eq? (what-status (car c)) 'read-only) (island-text b) "")))]
                [else #f]))))
  (define blocks (project-blocks (docx-body d)))
  (define comments
    (for/list ([c (in-list (docx-comments d))])
      (define id (comment-id c))
      (define s (hash-ref starts id #f))
      (define e (hash-ref ends id #f))
      (define r (hash-ref refs id #f))
      (anchored-comment c (or s r) (or e s r))))
  (define-values (stories notes) (project-stories d f project-blocks))
  (projection blocks comments (reverse suggestions) stories notes))

;; ---- headers, footers, notes ---------------------------------------------------------------

(define (roman n) (let loop ([n n] [ps '((1000 . "m") (900 . "cm") (500 . "d") (400 . "cd") (100 . "c") (90 . "xc") (50 . "l") (40 . "xl") (10 . "x") (9 . "ix") (5 . "v") (4 . "iv") (1 . "i"))] [acc ""])
                    (cond [(null? ps) acc] [(>= n (caar ps)) (loop (- n (caar ps)) ps (string-append acc (cdar ps)))] [else (loop n (cdr ps) acc)])))
(define (note-number n fmt)
  (case fmt
    [("lowerRoman") (roman n)] [("upperRoman") (string-upcase (roman n))]
    [("lowerLetter") (string (integer->char (+ 96 (add1 (modulo (sub1 n) 26)))))]
    [("upperLetter") (string (integer->char (+ 64 (add1 (modulo (sub1 n) 26)))))]
    [else (number->string n)]))

(define (project-stories d f project-blocks)
  (define pk (docx-pkg d))
  (define main (docx-main d))
  (define rels (part-rels pk main))
  (define (target id) (let ([r (for/first ([r (in-list rels)] #:when (equal? (rel-id r) id)) r)]) (and r (resolve-target main (rel-target r)))))
  (define sects (append (for*/list ([p (in-list (all-paragraphs (docx-body d)))] [ppr (in-value (para-ppr p))] #:when (and ppr (x-kid ppr 'w:sectPr)))
                          (x-kid ppr 'w:sectPr))
                        (for/list ([b (in-list (docx-body d))] #:when (and (x? b) (eq? (x-name b) 'w:sectPr))) b)))
  (define seen (make-hash))
  (define stories
    (for*/list ([s (in-list sects)] [ref (in-list (x-elements s))]
                #:when (memq (x-name ref) '(w:headerReference w:footerReference))
                [name (in-value (target (x-attr ref 'r:id)))]
                #:when (and name (not (hash-ref seen name #f)) (package-ref pk name)))
      (hash-set! seen name #t)
      (define root (xdoc-root (package-xdoc pk name)))
      (story-view (if (eq? (x-name ref) 'w:headerReference) 'header 'footer) (or (x-attr ref 'w:type) "default") name
                  (project-blocks (read-story-blocks (x-kids root) (format "~a:" name))) #t)))
  ;; Notes, numbered in the order the body first refers to them, in the settings' format.
  (define settings (let ([r (for/first ([r (in-list rels)] #:when (regexp-match? #rx"/settings$" (or (rel-type r) ""))) r)])
                     (and r (package-xdoc pk (resolve-target main (rel-target r))))))
  (define (note-format kind default)
    (define pr (and settings (x-kid (xdoc-root settings) (if (eq? kind 'footnote) 'w:footnotePr 'w:endnotePr))))
    (define nf (and pr (x-kid pr 'w:numFmt)))
    (or (and nf (x-attr nf 'w:val)) default))
  (define order (make-hash))
  (let walk ([e (xdoc-root (docx-xdoc d))])
    (when (x? e)
      (when (memq (x-name e) '(w:footnoteReference w:endnoteReference))
        (define k (cons (if (eq? (x-name e) 'w:footnoteReference) 'footnote 'endnote) (x-attr e 'w:id)))
        (unless (hash-ref order k #f)
          (hash-set! order k (add1 (for/sum ([(kk v) (in-hash order)]) (if (eq? (car kk) (car k)) 1 0))))))
      (for-each walk (x-kids e))))
  (define notes
    (append*
     (for/list ([kind '(footnote endnote)] [suffix '("footnotes" "endnotes")] [default '("decimal" "lowerRoman")])
       (define r (for/first ([r (in-list rels)] #:when (regexp-match? (pregexp (string-append "/" suffix "$")) (or (rel-type r) ""))) r))
       (define xd (and r (package-xdoc pk (resolve-target main (rel-target r)))))
       (define fmt (note-format kind default))
       (sort
        (for/list ([n (in-list (if xd (x-elements (xdoc-root xd)) '()))]
                   #:when (memq (x-name n) '(w:footnote w:endnote))
                   #:unless (member (x-attr n 'w:type) '("separator" "continuationSeparator" "continuationNotice"))
                   #:when (hash-ref order (cons kind (x-attr n 'w:id)) #f))
          (define num (hash-ref order (cons kind (x-attr n 'w:id))))
          (note-view kind (x-attr n 'w:id) (note-number num fmt)
                     (project-blocks (read-story-blocks (x-kids n) (format "~a~a:" kind (x-attr n 'w:id)))) #t))
        < #:key (lambda (nv) (hash-ref order (cons kind (note-view-id nv))))))))
  (values stories notes))

(define (projection-paragraphs bs)
  (append* (for/list ([b (in-list bs)])
             (cond [(para-view? b) (list b)]
                   [(table-view? b) (append* (for*/list ([row (table-view-rows b)] [cell row]) (projection-paragraphs (cell-view-blocks cell))))]
                   [else '()]))))
