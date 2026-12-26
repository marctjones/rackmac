#lang racket/base
;; Compare (docs/RICH-DOCUMENTS-DESIGN.md §1): an original and a revised document make a redline,
;; a new .docx holding the revised document's package with tracked changes from the original to
;; it. Accepting every change gives the revised document; rejecting every change gives the
;; original. Both inputs are taken with their own tracked changes accepted first, as Word's
;; compare does by default.
;;
;; How:
;; - Blocks are aligned by a shortest edit script over their text (diff.rkt). Within each changed
;;   stretch, paragraphs at least half alike (by words) are paired as edited; tables are paired
;;   with tables. The rest are deleted or inserted whole.
;; - An edited paragraph is diffed word by word. Words are keyed by text only, so a formatting
;;   change is an equal word with different run properties: written with the revised properties
;;   and a w:rPrChange holding the original ones. Paragraph properties that differ get a
;;   w:pPrChange.
;; - Paragraph marks: in a stretch of consecutive paragraphs (between tables, or the ends), a
;;   mark survives Accept All exactly when its paragraph is kept or inserted, and Reject All when
;;   it is kept or deleted -- except that the stretch's last mark must survive both, so the last
;;   surviving choice of the view it would miss moves onto it. A mark surviving both is plain; one
;;   surviving one view is a tracked insertion or deletion; one surviving neither is not written
;;   (its paragraph shares the next one's). Each written mark carries the properties of the
;;   paragraph it ends in the view(s) it survives: the revised side, plus a w:pPrChange with the
;;   original side when it survives both and they differ. revisions.rkt's join rule (a removed
;;   mark joins the following paragraph, which keeps its properties) is what makes this exact.
;; - What comes from the original but refers to its own parts is not carried over: comment
;;   ranges and references, bookmarks, note references, drawings and anything else with a
;;   relationship id, hyperlink wrappers (the text stays), section properties, and numbering the
;;   revised document does not define. Complex fields (w:fldChar begin...end), simple fields and
;;   inline content controls are compared as one token each, so a field is never split.
;; - Revision ids start above every w:id already in the revised document.
(require racket/list racket/string racket/date racket/match
         "xml.rkt" "package.rkt" "model.rkt" "revisions.rkt" "diff.rkt")
(provide compare-docx compare-files compare-blocks)

;; ---- the compare session -------------------------------------------------------------------

(struct session (author date counter nums))      ; counter: box; nums: set of defined numIds or #f
(define current-session (make-parameter #f))

(define (rev-attrs)
  (define s (current-session))
  (define b (session-counter s))
  (set-box! b (add1 (unbox b)))
  `((w:id . ,(number->string (unbox b))) (w:author . ,(session-author s)) (w:date . ,(session-date s))))

(define (iso-now)
  (define d (seconds->date (current-seconds) #f))
  (format "~a-~a-~aT~a:~a:~aZ" (date-year d) (pad (date-month d)) (pad (date-day d))
          (pad (date-hour d)) (pad (date-minute d)) (pad (date-second d))))
(define (pad n) (if (< n 10) (format "0~a" n) (number->string n)))

(define (max-id e)
  (cond
    [(x? e) (apply max (let ([v (string->number (x-attr e 'w:id "") 10)]) (if (exact-integer? v) v 0))
                   (map max-id (x-kids e)))]
    [else 0]))

(define (defined-num-ids d)
  (define r (for/first ([r (in-list (part-rels (docx-pkg d) (docx-main d)))]
                        #:when (regexp-match? #rx"/numbering$" (or (rel-type r) "")))
              r))
  (define xd (and r (package-xdoc (docx-pkg d) (resolve-target (docx-main d) (rel-target r)))))
  (if xd
      (for/list ([e (in-list (x-elements (xdoc-root xd)))] #:when (regexp-match? #rx":num$" (symbol->string (x-name e))))
        (x-attr e 'w:numId))
      '()))

;; ---- tokens --------------------------------------------------------------------------------
;; kind: 'text (a word, a space run or one punctuation character), 'obj (one run item: a tab, a
;; break, a symbol, a drawing...), 'field (a complex field's items, each with its run properties),
;; 'inline (a simple field or an inline content control, whole). wraps: the containers it sits in
;; (hyperlinks, smart tags), outermost first. markers: zero-width items just before it.
(struct tok (key kind text rpr wraps payload markers) #:transparent)

(define marker-names '(w:bookmarkStart w:bookmarkEnd w:commentRangeStart w:commentRangeEnd w:proofErr
                       w:permStart w:permEnd w:moveFromRangeStart w:moveFromRangeEnd w:moveToRangeStart
                       w:moveToRangeEnd w:customXmlInsRangeStart w:customXmlInsRangeEnd
                       w:customXmlDelRangeStart w:customXmlDelRangeEnd))
(define marker-items '(w:commentReference w:annotationRef))
(define dropped-items '(w:lastRenderedPageBreak))
(define relational-items '(w:drawing w:pict w:object w:footnoteReference w:endnoteReference w:embedded))

(define word-rx
  (pregexp (string-append "(?:\\p{L}|\\p{N})+(?:['" (string (integer->char #x2019)) "](?:\\p{L}|\\p{N})+)*|\\s+|(?s:.)")))
(define (split-words s) (regexp-match* word-rx s))

(define (strip-rel-attrs e)
  (cond
    [(x? e) (x (x-name e)
               (filter (lambda (a) (not (regexp-match? #rx"^(r:|w14:paraId|w14:textId|w:rsid)" (symbol->string (car a))))) (x-attrs e))
               (map strip-rel-attrs (x-kids e)))]
    [else e]))

(define (object-key it)
  (case (x-name it)
    [(w:footnoteReference w:endnoteReference) (list (x-name it))]
    [else (canonical (strip-rel-attrs it))]))

(define (clean-rpr rpr)
  (and rpr (let ([kids (filter (lambda (k) (not (and (x? k) (memq (x-name k) '(w:rPrChange w:ins w:del w:moveFrom w:moveTo))))) (x-kids rpr))])
             (struct-copy x rpr [kids kids]))))
(define (rpr-key rpr) (if rpr (map canonical (x-elements rpr)) '()))

(define (inline-island-text e)
  (string-append* (for/list ([k (in-list (if (x? e) (x-kids e) '()))])
                    (cond [(and (x? k) (memq (x-name k) '(w:t w:delText))) (x-text k)]
                          [(x? k) (inline-island-text k)]
                          [else ""]))))

(define (tokenize kids)
  (define toks '())
  (define pending '())
  (define field #f)
  (define field-wraps '())
  (define depth 0)
  (define (push! t) (set! toks (cons (struct-copy tok t [markers (reverse pending)]) toks)) (set! pending '()))
  (define (marker! m) (set! pending (cons m pending)))
  (define (finish-field!)
    (define items (reverse field))
    (define key (list 'field (string-append* (for/list ([p (in-list items)])
                                                (if (memq (x-name (cdr p)) '(w:t w:instrText w:delText w:delInstrText)) (x-text (cdr p)) "")))))
    (push! (tok key 'field #f #f field-wraps items '()))
    (set! field #f)
    (set! depth 0))
  (define (item! it rpr wraps)
    (define name (x-name it))
    (define fct (and (eq? name 'w:fldChar) (x-attr it 'w:fldCharType)))
    (cond
      [(> depth 0)
       (set! field (cons (cons rpr it) field))
       (cond [(equal? fct "begin") (set! depth (add1 depth))]
             [(equal? fct "end") (set! depth (sub1 depth)) (when (zero? depth) (set! depth 1) (finish-field!))])]
      [(equal? fct "begin") (set! depth 1) (set! field (list (cons rpr it))) (set! field-wraps wraps)]
      [(memq name '(w:t w:delText))
       (for ([w (in-list (split-words (x-text it)))]) (push! (tok (cons 'w w) 'text w rpr wraps #f '())))]
      [(memq name dropped-items) (void)]
      [(memq name marker-items) (marker! (run '() rpr (list it)))]
      [else (push! (tok (cons 'o (object-key it)) 'obj #f rpr wraps it '()))]))
  (let walk ([kids kids] [wraps '()])
    (for ([i (in-list kids)])
      (cond
        [(run? i)
         (define rpr (clean-rpr (run-rpr i)))
         (for ([it (in-list (run-items i))] #:when (x? it)) (item! it rpr wraps))]
        [(and (wrap? i) (eq? (wrap-name i) 'w:fldSimple))
         (push! (tok (list 'simple (x-attr (x 'w:fldSimple (wrap-attrs i) '()) 'w:instr) (para-text (para #f '() #f (list i))))
                     'inline #f #f wraps i '()))]
        [(wrap? i) (walk (wrap-kids i) (append wraps (list (struct-copy wrap i [kids '()]))))]
        [(rev? i) (walk (rev-kids i) wraps)]
        [(and (x? i) (memq (x-name i) marker-names)) (marker! i)]
        [(x? i) (push! (tok (list 'island (canonical (strip-rel-attrs i))) 'inline #f #f wraps i '()))]
        [else (void)])))
  (when field (finish-field!))
  (values (reverse toks) (reverse pending)))

;; ---- pieces: tokens with a status ----------------------------------------------------------

(struct piece (status tok rpr change wraps) #:transparent) ; status: 'eq 'ins 'del 'marker

(define (marker-pieces t) (for/list ([m (in-list (tok-markers t))]) (piece 'marker m #f #f (tok-wraps t))))
(define (trailing-pieces ms wraps) (for/list ([m (in-list ms)]) (piece 'marker m #f #f wraps)))

(define (pieces-kept ta-list tb-list b-trailing)
  (define va (list->vector ta-list))
  (define vb (list->vector tb-list))
  (append
   (append*
    (for/list ([op (in-list (diff ta-list tb-list #:key tok-key))])
      (match op
        [(list 'equal i j)
         (define ta (vector-ref va i))
         (define tb (vector-ref vb j))
         (define change (and (memq (tok-kind tb) '(text obj))
                             (not (equal? (rpr-key (tok-rpr ta)) (rpr-key (tok-rpr tb))))
                             (or (tok-rpr ta) (x 'w:rPr '() '()))))
         (append (marker-pieces tb) (list (piece 'eq tb (tok-rpr tb) change (tok-wraps tb))))]
        [(list 'delete i) (list (piece 'del (vector-ref va i) (tok-rpr (vector-ref va i)) #f '()))]
        [(list 'insert j)
         (define tb (vector-ref vb j))
         (append (marker-pieces tb) (list (piece 'ins tb (tok-rpr tb) #f (tok-wraps tb))))])))
   (trailing-pieces b-trailing (if (pair? tb-list) (tok-wraps (last tb-list)) '()))))

(define (pieces-deleted toks) (for/list ([t (in-list toks)]) (piece 'del t (tok-rpr t) #f '())))
(define (pieces-inserted toks trailing)
  (append (append* (for/list ([t (in-list toks)]) (append (marker-pieces t) (list (piece 'ins t (tok-rpr t) #f (tok-wraps t))))))
          (trailing-pieces trailing (if (pair? toks) (tok-wraps (last toks)) '()))))

;; ---- pieces back to inlines ----------------------------------------------------------------

(define (to-deleted e)
  (cond
    [(x? e) (x (case (x-name e) [(w:t) 'w:delText] [(w:instrText) 'w:delInstrText] [else (x-name e)])
               (x-attrs e) (map to-deleted (x-kids e)))]
    [else e]))

(define (make-rpr rpr change)
  (cond
    [change
     (define base (or rpr (x 'w:rPr '() '())))
     (struct-copy x base [kids (append (x-kids base)
                                       (list (x 'w:rPrChange (rev-attrs) (list (x 'w:rPr '() (x-elements change))))))])]
    [else rpr]))

(define (text-run status rpr change text)
  (run '() (make-rpr rpr change)
       (list (x (if (eq? status 'del) 'w:delText 'w:t) '((xml:space . "preserve")) (list text)))))

;; Runs for consecutive pieces of one status (no markers among them).
(define (status-runs ps status)
  (define out '())
  (define (emit! i) (set! out (cons i out)))
  (define cur #f)          ; (vector rpr change items-rev text-port)
  (define (flush!)
    (when cur
      (define items (reverse (vector-ref cur 2)))
      (unless (null? items)
        (emit! (run '() (make-rpr (vector-ref cur 0) (vector-ref cur 1)) items)))
      (set! cur #f)))
  (define (add-item! rpr change item)
    (unless (and cur (eq? (vector-ref cur 0) rpr) (eq? (vector-ref cur 1) change))
      (flush!)
      (set! cur (vector rpr change '())))
    (define items (vector-ref cur 2))
    (cond
      [(and (string? item) (pair? items) (string? (car items)))
       (vector-set! cur 2 (cons (string-append (car items) item) (cdr items)))]
      [else (vector-set! cur 2 (cons item items))]))
  (for ([p (in-list ps)])
    (define t (piece-tok p))
    (case (tok-kind t)
      [(text) (add-item! (piece-rpr p) (piece-change p) (tok-text t))]
      [(obj)
       (define it (tok-payload t))
       (unless (and (eq? status 'del) (memq (x-name it) relational-items))
         (add-item! (piece-rpr p) (piece-change p) (if (eq? status 'del) (to-deleted it) it)))]
      [(field)
       (flush!)
       (for ([pr (in-list (tok-payload t))])
         (define it (if (eq? status 'del) (to-deleted (cdr pr)) (cdr pr)))
         (unless (and (eq? status 'del) (memq (x-name it) relational-items))
           (emit! (run '() (if (eq? status 'del) (clean-rpr (car pr)) (car pr)) (list it)))))]
      [(inline)
       (flush!)
       (define i (tok-payload t))
       (cond
         [(eq? status 'del)
          ;; The original's simple field or content control: only its text comes over, deleted.
          (define text (if (wrap? i) (para-text (para #f '() #f (list i))) (inline-island-text i)))
          (unless (string=? text "") (emit! (text-run 'del #f #f text)))]
         [else (emit! (list 'whole i))])]))
  (flush!)
  ;; Text items were accumulated as strings; turn them into w:t / w:delText elements.
  (for/list ([i (in-list (reverse out))])
    (cond
      [(run? i) (struct-copy run i [items (for/list ([it (in-list (run-items i))])
                                            (if (string? it)
                                                (x (if (eq? status 'del) 'w:delText 'w:t) '((xml:space . "preserve")) (list it))
                                                it))])]
      [else i])))

(define (wrap-status status inlines)
  ;; Whole inline tokens (simple fields, content controls) sit outside or inside the wrapper as
  ;; the schema allows: w:fldSimple cannot be inside w:ins, so the w:ins goes inside it.
  (define (wrap-runs rs) (if (null? rs) '() (if (eq? status 'eq) rs (list (rev status (rev-attrs) rs)))))
  (let loop ([is inlines] [acc '()] [out '()])
    (cond
      [(null? is) (append out (wrap-runs (reverse acc)))]
      [(and (pair? (car is)) (eq? (car (car is)) 'whole))
       (define w (cadr (car is)))
       (define placed
         (cond
           [(eq? status 'eq) (list w)]
           [(wrap? w) (list (struct-copy wrap w [kids (list (rev status (rev-attrs) (wrap-kids w)))]))]
           [else (list (rev status (rev-attrs) (list w)))]))
       (loop (cdr is) '() (append out (wrap-runs (reverse acc)) placed))]
      [else (loop (cdr is) (cons (car is) acc) out)])))

(define (wraps-key ws) (for/list ([w (in-list ws)]) (cons (wrap-name w) (wrap-attrs w))))

(define (pieces->inlines ps)
  (define (by-status ps)
    (let loop ([ps ps] [out '()])
      (cond
        [(null? ps) out]
        [(eq? (piece-status (car ps)) 'marker) (loop (cdr ps) (append out (list (piece-tok (car ps)))))]
        [else
         (define st (piece-status (car ps)))
         (define-values (same rest) (splitf-at ps (lambda (p) (eq? (piece-status p) st))))
         (loop rest (append out (wrap-status st (status-runs same st))))])))
  (let loop ([ps ps] [out '()])
    (cond
      [(null? ps) out]
      [else
       (define ws (piece-wraps (car ps)))
       (define k (wraps-key ws))
       (define-values (same rest) (splitf-at ps (lambda (p) (equal? (wraps-key (piece-wraps p)) k))))
       (define inner (by-status same))
       (loop rest (append out (foldr (lambda (w kids) (list (struct-copy wrap w [kids kids]))) inner ws)))])))

;; ---- paragraph properties ------------------------------------------------------------------

(define (ppr-key ppr)
  (if ppr (map canonical (filter (lambda (k) (and (x? k) (not (memq (x-name k) '(w:rPr w:sectPr w:pPrChange))))) (x-kids ppr))) '()))

;; The original's paragraph properties, without what refers to its own parts.
(define (clean-original-ppr ppr)
  (and ppr
       (let* ([nums (session-nums (current-session))]
              [kids (for/list ([k (in-list (x-kids ppr))]
                               #:unless (and (x? k) (memq (x-name k) '(w:sectPr w:pPrChange)))
                               #:unless (and (x? k) (eq? (x-name k) 'w:numPr)
                                             (let ([id (let ([e (x-kid k 'w:numId)]) (and e (x-attr e 'w:val)))])
                                               (and id (not (member id nums)) (not (equal? id "0"))))))
                      (if (and (x? k) (eq? (x-name k) 'w:rPr)) (clean-rpr k) k))])
         (struct-copy x ppr [kids kids]))))

(define (insert-before-tail kids new tail-names)
  (define-values (head tail) (splitf-at kids (lambda (k) (not (and (x? k) (memq (x-name k) tail-names))))))
  (append head (list new) tail))

(define (with-mark ppr kind)
  (define base (or ppr (x 'w:pPr '() '())))
  (define marker (x kind (rev-attrs) '()))
  (define rpr (x-kid base 'w:rPr))
  (struct-copy x base
               [kids (if rpr
                         (for/list ([k (in-list (x-kids base))])
                           (if (eq? k rpr) (struct-copy x rpr [kids (cons marker (x-kids rpr))]) k))
                         (insert-before-tail (x-kids base) (x 'w:rPr '() (list marker)) '(w:sectPr w:pPrChange)))]))

(define (with-ppr-change ppr original)
  (define base (or ppr (x 'w:pPr '() '())))
  (define old (filter (lambda (k) (and (x? k) (not (memq (x-name k) '(w:rPr w:sectPr w:pPrChange)))))
                      (if original (x-kids original) '())))
  (struct-copy x base [kids (append (x-kids base) (list (x 'w:pPrChange (rev-attrs) (list (x 'w:pPr '() old)))))]))

;; ---- blocks --------------------------------------------------------------------------------

(define (block-key b)
  (cond
    [(para? b) (list 'p (string-normalize-spaces (para-text b)))]
    [(tbl? b) (list 't (blocks-text (list b)))]
    [(and (x? b) (eq? (x-name b) 'w:sectPr)) (list 'x 'w:sectPr)]
    [(x? b) (list 'x (canonical (strip-rel-attrs b)))]
    [else (list 'other b)]))

(define (word-bag s)
  (for/fold ([h (hash)]) ([w (in-list (regexp-match* #px"(?:\\p{L}|\\p{N})+" (string-downcase s)))])
    (hash-update h w add1 0)))
(define (similarity a b)
  (define ha (word-bag a))
  (define hb (word-bag b))
  (define keys (remove-duplicates (append (hash-keys ha) (hash-keys hb))))
  (if (null? keys)
      1.0
      (/ (for/sum ([k (in-list keys)]) (min (hash-ref ha k 0) (hash-ref hb k 0)))
         (exact->inexact (for/sum ([k (in-list keys)]) (max (hash-ref ha k 0) (hash-ref hb k 0)))))))
(define (similar? a b)
  (cond [(and (para? a) (para? b)) (>= (similarity (para-text a) (para-text b)) 0.5)]
        [(and (tbl? a) (tbl? b)) #t]
        [else #f]))

;; Pairs within a changed stretch: an LCS over `similar?`. -> items in order.
(define (align-stretch as bs)
  (define p (length as))
  (define q (length bs))
  (cond
    [(or (zero? p) (zero? q) (> (* p q) 40000))
     (append (map (lambda (a) (list 'D a #f)) as) (map (lambda (b) (list 'I #f b)) bs))]
    [else
     (define va (list->vector as))
     (define vb (list->vector bs))
     (define t (for/vector ([i (in-range (add1 p))]) (make-vector (add1 q) 0)))
     (for* ([i (in-range (sub1 p) -1 -1)] [j (in-range (sub1 q) -1 -1)])
       (vector-set! (vector-ref t i) j
                    (if (similar? (vector-ref va i) (vector-ref vb j))
                        (add1 (vector-ref (vector-ref t (add1 i)) (add1 j)))
                        (max (vector-ref (vector-ref t (add1 i)) j) (vector-ref (vector-ref t i) (add1 j))))))
     (let loop ([i 0] [j 0] [pend-a '()] [pend-b '()] [out '()])
       (define (flush) (append out (map (lambda (a) (list 'D a #f)) (reverse pend-a)) (map (lambda (b) (list 'I #f b)) (reverse pend-b))))
       (cond
         [(or (= i p) (= j q))
          (append (flush) (for/list ([k (in-range i p)]) (list 'D (vector-ref va k) #f))
                  (for/list ([k (in-range j q)]) (list 'I #f (vector-ref vb k))))]
         [(and (similar? (vector-ref va i) (vector-ref vb j))
               (= (vector-ref (vector-ref t i) j) (add1 (vector-ref (vector-ref t (add1 i)) (add1 j)))))
          (loop (add1 i) (add1 j) '() '() (append (flush) (list (list 'K (vector-ref va i) (vector-ref vb j)))))]
         [(>= (vector-ref (vector-ref t (add1 i)) j) (vector-ref (vector-ref t i) (add1 j)))
          (loop (add1 i) j (cons (vector-ref va i) pend-a) pend-b out)]
         [else (loop i (add1 j) pend-a (cons (vector-ref vb j) pend-b) out)]))]))

(define (align as bs)
  (define va (list->vector as))
  (define vb (list->vector bs))
  (let loop ([ops (diff as bs #:key block-key)] [out '()])
    (cond
      [(null? ops) out]
      [(eq? (car (car ops)) 'equal)
       (match-define (list _ i j) (car ops))
       (loop (cdr ops) (append out (list (list 'K (vector-ref va i) (vector-ref vb j)))))]
      [else
       (define-values (stretch rest) (splitf-at ops (lambda (o) (not (eq? (car o) 'equal)))))
       (define as* (for/list ([o (in-list stretch)] #:when (eq? (car o) 'delete)) (vector-ref va (cadr o))))
       (define bs* (for/list ([o (in-list stretch)] #:when (eq? (car o) 'insert)) (vector-ref vb (cadr o))))
       (loop rest (append out (align-stretch as* bs*)))])))

(define pass-over '(w:bookmarkStart w:bookmarkEnd w:commentRangeStart w:commentRangeEnd w:proofErr
                    w:permStart w:permEnd))

(define (para-pieces type a b)
  (case type
    [(K) (let-values ([(ta _) (tokenize (para-kids a))] [(tb trail) (tokenize (para-kids b))]) (pieces-kept ta tb trail))]
    [(D) (let-values ([(ta _) (tokenize (para-kids a))]) (pieces-deleted ta))]
    [(I) (let-values ([(tb trail) (tokenize (para-kids b))]) (pieces-inserted tb trail))]))

;; Entries, in order: K / I / D paragraph items (list type original revised); TK / TI / TD
;; tables; XB islands (in both views, kept as the revised document has them); XP pass-over
;; islands (bookmarks and the like, the revised document's). -> blocks.
;;
;; Marks are decided per view. In the accepted view the paragraphs present are K and I, and a
;; table that stays (TK, TI) or an island separates them; in the rejected view the present ones
;; are K and D, separated by TK, TD and islands. Within each view's segment a present paragraph's
;; mark survives that view; if the segment ends with a paragraph absent from the view, the last
;; present one's survival moves onto it, because a paragraph must be closed before what follows.
(define (boundary? e view)
  (case (car e)
    [(TK XB) #t]
    [(TI) (eq? view 'acc)]
    [(TD) (eq? view 'rej)]
    [else #f]))
(define (para-entry? e) (memq (car e) '(K I D)))
(define (present? e view) (memq (car e) (if (eq? view 'acc) '(K I) '(K D))))

(define (emit-entries entries)
  (define v (list->vector entries))
  (define n (vector-length v))
  (define (survival view)
    (define s (make-vector n #f))
    (define (close! seg)
      (define idxs (reverse seg))
      (unless (null? idxs)
        (for ([k (in-list idxs)]) (vector-set! s k (and (present? (vector-ref v k) view) #t)))
        (define last-k (last idxs))
        (unless (present? (vector-ref v last-k) view)
          (define lp (for/last ([k (in-list idxs)] #:when (present? (vector-ref v k) view)) k))
          (when lp (vector-set! s lp #f) (vector-set! s last-k #t)))))
    (let loop ([i 0] [seg '()])
      (cond
        [(= i n) (close! seg)]
        [(boundary? (vector-ref v i) view) (close! seg) (loop (add1 i) '())]
        [(para-entry? (vector-ref v i)) (loop (add1 i) (cons i seg))]
        [else (loop (add1 i) seg)]))
    s)
  ;; For each index: #f, or (box ppr) of the last paragraph present in the view at or before it,
  ;; within its segment -- the paragraph a surviving mark there ends, in that view.
  (define (ending view side)
    (define out (make-vector n #f))
    (let loop ([i 0] [cur #f])
      (when (< i n)
        (define e (vector-ref v i))
        (cond
          [(boundary? e view) (loop (add1 i) #f)]
          [(para-entry? e)
           (define cur2 (if (present? e view) (box (para-ppr (if (eq? side 'b) (caddr e) (cadr e)))) cur))
           (vector-set! out i cur2)
           (loop (add1 i) cur2)]
          [else (loop (add1 i) cur)])))
    out)
  (define acc (survival 'acc))
  (define rej (survival 'rej))
  (define b-end (ending 'acc 'b))
  (define a-end (ending 'rej 'a))
  (define out '())
  (define (emit! b) (set! out (cons b out)))
  (define group '())
  (for ([i (in-range n)])
    (define e (vector-ref v i))
    (case (car e)
      [(K I D)
       (set! group (cons e group))
       (define a? (vector-ref acc i))
       (define r? (vector-ref rej i))
       (when (or a? r?)
         (define bb (vector-ref b-end i))
         (define ab (vector-ref a-end i))
         (define bp (and bb (unbox bb)))
         (define ap (and ab (clean-original-ppr (unbox ab))))
         (define ppr
           (cond
             [(and a? r?)
              (define base (if bb bp ap))
              (if (and bb ab (not (equal? (ppr-key bp) (ppr-key ap)))) (with-ppr-change base ap) base)]
             [a? (with-mark bp 'w:ins)]
             [else (with-mark ap 'w:del)]))
         (define items (reverse group))
         (define b-item (for/last ([g (in-list items)] #:when (memq (car g) '(K I))) (caddr g)))
         (define kids (pieces->inlines (append* (for/list ([g (in-list items)]) (para-pieces (car g) (cadr g) (caddr g))))))
         (emit! (para (and b-item (para-id b-item)) (if b-item (para-attrs b-item) '()) ppr kids))
         (set! group '()))]
      [(XB XP) (emit! (cadr e))]
      [(TK) (for-each emit! (compare-tables (cadr e) (caddr e)))]
      [(TD) (emit! (table-deleted (cadr e)))]
      [(TI) (emit! (table-inserted (cadr e)))]))
  (unless (null? group)                   ; not reached: the last paragraph always closes
    (emit! (para #f '() #f (pieces->inlines (append* (for/list ([g (in-list (reverse group))]) (para-pieces (car g) (cadr g) (caddr g))))))))
  (reverse out))

;; ---- tables --------------------------------------------------------------------------------

(define (row-cells r) (filter cell? (row-kids r)))
(define (table-rows t) (filter row? (tbl-kids t)))
(define (cell-blocks c) (filter (lambda (k) (not (and (x? k) (eq? (x-name k) 'w:tcPr)))) (cell-kids c)))
(define (cell-props c) (filter (lambda (k) (and (x? k) (eq? (x-name k) 'w:tcPr))) (cell-kids c)))

(define (with-cells r cells) (struct-copy row r [kids (append (filter (lambda (k) (not (cell? k))) (row-kids r)) cells)]))

(define (mark-row r kind)
  (define trpr (for/first ([k (in-list (row-kids r))] #:when (and (x? k) (eq? (x-name k) 'w:trPr))) k))
  (define marker (x kind (rev-attrs) '()))
  (struct-copy row r
               [kids (if trpr
                         (for/list ([k (in-list (row-kids r))])
                           (if (eq? k trpr) (struct-copy x trpr [kids (insert-before-tail (x-kids trpr) marker '(w:trPrChange))]) k))
                         (let-values ([(head tail) (splitf-at (row-kids r) (lambda (k) (and (x? k) (eq? (x-name k) 'w:tblPrEx))))])
                           (append head (list (x 'w:trPr '() (list marker))) tail)))]))

(define (row-deleted r) (mark-row (with-cells r (for/list ([c (in-list (row-cells r))])
                                                  (struct-copy cell c [kids (append (cell-props c) (compare-blocks (cell-blocks c) '()))])))
                                  'w:del))
(define (row-inserted r) (mark-row (with-cells r (for/list ([c (in-list (row-cells r))])
                                                   (struct-copy cell c [kids (append (cell-props c) (compare-blocks '() (cell-blocks c)))])))
                                   'w:ins))
(define (row-kept ra rb)
  (with-cells rb (for/list ([ca (in-list (row-cells ra))] [cb (in-list (row-cells rb))])
                   (struct-copy cell cb [kids (append (cell-props cb) (compare-blocks (cell-blocks ca) (cell-blocks cb)))]))))

(define (table-deleted t) (struct-copy tbl t [kids (for/list ([k (in-list (tbl-kids t))]) (if (row? k) (row-deleted k) k))]))
(define (table-inserted t) (struct-copy tbl t [kids (for/list ([k (in-list (tbl-kids t))]) (if (row? k) (row-inserted k) k))]))

(define (row-width r) (length (row-cells r)))

(define (compare-tables ta tb)
  (define ra (table-rows ta))
  (define rb (table-rows tb))
  (cond
    [(not (equal? (remove-duplicates (append (map row-width ra) (map row-width rb))) (list (row-width (car rb)))))
     (list (table-deleted ta) (table-inserted tb))]
    [else
     (define va (list->vector ra))
     (define vb (list->vector rb))
     (define new-rows
       (append*
        (for/list ([op (in-list (diff ra rb #:key (lambda (r) (blocks-text (list (tbl '() (list r)))))))])
          (match op
            [(list 'equal i j) (list (row-kept (vector-ref va i) (vector-ref vb j)))]
            [(list 'delete i) (list (row-deleted (vector-ref va i)))]
            [(list 'insert j) (list (row-inserted (vector-ref vb j)))]))))
     (list (struct-copy tbl tb [kids (append (filter (lambda (k) (not (row? k))) (tbl-kids tb)) new-rows)]))]))

;; ---- the whole body ------------------------------------------------------------------------

(define (compare-blocks as bs)
  (emit-entries
   (filter values
           (for/list ([it (in-list (align as bs))])
             (match it
               [(list (and t (or 'K 'D 'I)) (? para?) _) it]
               [(list (and t (or 'K 'D 'I)) _ (? para?)) it]
               [(list 'K (? tbl? a) b) (list 'TK a b)]
               [(list 'D (? tbl? a) _) (list 'TD a)]
               [(list 'I _ (? tbl? b)) (list 'TI b)]
               ;; Islands: the revised document's are kept; the original's go.
               [(list (or 'K 'I) _ b) (if (and (x? b) (memq (x-name b) pass-over)) (list 'XP b) (list 'XB b))]
               [(list 'D _ _) #f])))))

;; -> a docx: the revised document's package with the redline as its body.
(define (compare-docx original revised #:author [author "Compare"] #:date [date (iso-now)])
  (define a (if (docx? original) original (open-docx original)))
  (define b (if (docx? revised) revised (open-docx revised)))
  (define start (max-id (xdoc-root (docx-xdoc b))))
  (parameterize ([current-session (session author date (box start) (defined-num-ids b))])
    ;; what comes from the original can have prefixes that only its root declares
    (define xd (docx-xdoc b))
    (define with-both (struct-copy docx b [xdoc (struct-copy xdoc xd [root (with-root-declarations (xdoc-root xd) (xdoc-root (docx-xdoc a)))])]))
    (docx-with-body with-both (compare-blocks (accept-all (docx-body a)) (accept-all (docx-body b))))))

(define (compare-files original revised out #:author [author "Compare"])
  (save-docx! (compare-docx original revised #:author author) out #:force? #t))

(module+ main
  (require racket/cmdline racket/system racket/port)
  (define (default-author)
    (define id (find-executable-path "id"))
    (define name (and id (string-trim (with-output-to-string (lambda () (system* id "-F"))))))
    (if (and name (not (string=? name ""))) name "Compare"))
  (define author (make-parameter #f))
  (command-line
   #:program "rackmac-docx/compare"
   #:once-each
   [("--author") name "Author of the tracked changes (default: your full name)" (author name)]
   #:args (original revised redline)
   (compare-files original revised redline #:author (or (author) (default-author)))
   (printf "wrote ~a\n" redline)))
