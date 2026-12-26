#lang racket/base
;; Editing operations with an undo log (docs/RICH-DOCUMENTS-DESIGN.md §2.1, rd-ops). The view sends
;; operations and the core applies them; the core's model is the document's one owner,
;; so undo lives here and the view's text storage is only derived from it.
;;
;; An `edit-state` is immutable: the document (`docx`), an anchor version counter, and two stacks of
;; earlier documents. Every operation is `state args -> (values state changes)`: the new state, and the
;; paragraphs the view must re-project (`changes`: ids that now exist and differ, ids that are gone).
;; Undo is a snapshot: each operation pushes the previous docx (parts and body, so a comment added to
;; word/comments.xml is undone too), which costs a pointer because the model shares structure. An
;; operation that changes nothing returns the same state, bumps no version and logs nothing. Undo and
;; redo bump the version too: anchors made before them are stale.
;;
;; Places are `(para-id . offset)` locators and ranges `(start-locator . end-locator)`, in the text the
;; view shows (projection.rkt: All Markup, a tab, break or object one character, field codes hidden,
;; zero-width markers none): `item-width` below counts exactly as `project-para` does. A paragraph's
;; mark is not a character; a range from the end of one paragraph to the start of the next joins them.
;;
;; Rules, in the order they bite:
;; - A position at a boundary between runs goes to the earliest slot after the preceding text, so text
;;   typed continues the previous character's run, hyperlink and comment range; it is never put inside a
;;   field (a position strictly inside one, or a range cutting through one, is refused; a range that
;;   holds a whole field deletes it, code and result).
;; - Text inserted inside a w:ins splits it (the new text is not part of someone's revision); inside a
;;   w:del it goes to the nearest edge (§3.3, rule 7); inside a hyperlink it stays inside.
;; - delete-range removes whatever text is in the range, revisions included, keeps zero-width markers
;;   (bookmarks, comment ranges, comment references) where they were, and drops wrappers left empty.
;; - When paragraphs join (join-paragraphs, or a delete-range across paragraphs) the surviving paragraph
;;   is the later one, as for an accepted deleted paragraph mark in revisions.rkt: it keeps its id, its
;;   attributes and its properties, and takes the earlier one's content in front.
;; - split-paragraph: the first half keeps the id and attributes; the new paragraph after it gets a fresh
;;   w14:paraId (so the id survives a save and a reload) or, in a document that does not declare w14, an
;;   "rdN" id; the original paragraph properties, section break included, stay with the second half and
;;   the first half gets a copy without them.
;; - Properties are primitives, not policy: set-run-property and set-paragraph-property take an element
;;   name and a value (#f removes it, '() or #t adds a bare one, a string is its w:val, an alist its
;;   attributes) and put new children in schema order; toggling against the effective formatting is the
;;   editing commands' job (#449). apply-style and set-list-level are the same, for w:rStyle, w:pStyle and
;;   w:numPr; defining numbering is out of scope.
;; - Not covered: fields and drawings are kept and counted but never edited inside. Track mode is the other
;;   branch of `run-op`: a handler per operation, installed with `set-tracking`; track.rkt builds them
;;   (rd-view-edit, #448) from the helpers in the `internals` submodule below. This module writes no w:ins
;;   or w:del of its own.
(require racket/list racket/string racket/date
         "xml.rkt" "package.rkt" "model.rkt" "revisions.rkt" "objects.rkt"
         (only-in "projection.rkt" marker-names island-text))
(provide (struct-out edit-state) (struct-out changes) (struct-out exn:fail:docx-op)
         make-edit-state edit-state-can-undo? edit-state-can-redo?
         insert-text delete-range split-paragraph join-paragraphs
         set-run-property set-paragraph-property apply-style set-list-level
         add-comment accept reject
         undo redo edit-group merge-last-undo merge-changes no-changes
         set-tracking commit-docx call-with-id-source paragraph-length
         edit-state->package edit-state->bytes)

(struct exn:fail:docx-op exn:fail ())
(define (refuse fmt . args)
  (raise (exn:fail:docx-op (string-append "Rackmac cannot do that edit: " (apply format fmt args))
                           (current-continuation-marks))))

;; changed: ids of paragraphs that exist now and differ from before, in document order; removed: ids
;; of paragraphs that are gone.
(struct changes (changed removed) #:transparent)
(define no-changes (changes '() '()))
(define (merge-changes a b)
  (define removed (remove-duplicates (append (changes-removed a) (changes-removed b))))
  (changes (remove-duplicates (filter (lambda (i) (not (member i removed))) (append (changes-changed a) (changes-changed b))))
           removed))

;; docx: the document; version: the anchor counter; undo, redo: earlier and later docx values;
;; track: #f, or a hash from operation name to a handler (see `run-op`).
(struct edit-state (docx version undo redo track) #:transparent)
(define (make-edit-state d) (edit-state d 0 '() '() #f))
(define (edit-state-can-undo? st) (pair? (edit-state-undo st)))
(define (edit-state-can-redo? st) (pair? (edit-state-redo st)))
(define (edit-state->package st) (docx->package (edit-state-docx st)))
(define (edit-state->bytes st) (docx->bytes (edit-state-docx st)))
(define (set-tracking st handlers) (struct-copy edit-state st [track handlers]))

;; ---- ids -------------------------------------------------------------------------------------

;; A thunk giving unused w:id numbers: one more than the largest in the body and the comments part.
(define current-ids (make-parameter #f))

(define (max-annot-id d)
  (define best 0)
  (define (scan e)
    (when (x? e)
      (define n (let ([v (x-attr e 'w:id)]) (and v (string->number v))))
      (when (and n (exact-integer? n) (> n best)) (set! best n))
      (for-each scan (x-kids e))))
  (for ([b (in-list (docx-body d))]) (scan (block->x b)))
  (for ([name (in-list (package-names (docx-pkg d)))] #:when (regexp-match? #rx"/comments[.]xml$" name))
    (define xd (package-xdoc (docx-pkg d) name))
    (when xd (scan (xdoc-root xd))))
  best)

(define (make-id-source d)
  (define n #f)
  (lambda ()
    (unless n (set! n (add1 (max-annot-id d))))
    (begin0 n (set! n (add1 n)))))

(define (call-with-id-source d thunk) (parameterize ([current-ids (make-id-source d)]) (thunk)))
(define (next-id!) ((current-ids)))

(define (w14-declared? d)
  (for/or ([a (in-list (x-attrs (xdoc-root (docx-xdoc d))))]) (eq? (car a) 'xmlns:w14)))

(define (used-paragraph-ids d)
  (define used (make-hash))
  (for ([p (in-list (all-paragraphs (docx-body d)))])
    (when (para-id p) (hash-set! used (para-id p) #t))
    (let ([a (assq 'w14:paraId (para-attrs p))]) (when a (hash-set! used (cdr a) #t))))
  (for ([name (in-list (package-names (docx-pkg d)))] #:when (regexp-match? #rx"^word/.*[.]xml$" name))
    (define xd (package-xdoc (docx-pkg d) name))
    (when xd
      (let scan ([e (xdoc-root xd)])
        (when (x? e)
          (let ([v (x-attr e 'w14:paraId)]) (when v (hash-set! used v #t)))
          (for-each scan (x-kids e))))))
  used)

;; A fresh w14:paraId: eight hex digits below 0x80000000, unused in the document or its parts.
(define (fresh-hex-id! used)
  (define top (for/fold ([m 0]) ([k (in-hash-keys used)])
                (define n (and (regexp-match? #px"^[0-9A-Fa-f]{8}$" k) (string->number k 16)))
                (if (and n (< n #x7FFFFFFF)) (max m n) m)))
  (let loop ([n (add1 top)])
    (define cand (if (>= n #x7FFFFFFF) 1 n))
    (define h (string-upcase (number->string cand 16)))
    (define s (string-append (make-string (- 8 (string-length h)) #\0) h))
    (cond [(hash-ref used s #f) (loop (add1 cand))]
          [else (hash-set! used s #t) s])))

;; A fresh paragraph id: -> (values id paraId-or-#f). A w14:paraId when the document declares w14, so the
;; id is the same after a save and a reload; otherwise "rdN".
(define (fresh-paragraph-id d used)
  (cond
    [(w14-declared? d) (let ([s (fresh-hex-id! used)]) (values s s))]
    [else
     (define top (for/fold ([m 0]) ([k (in-hash-keys used)])
                   (define mt (regexp-match #px"^rd([0-9]+)$" k))
                   (if mt (max m (string->number (cadr mt))) m)))
     (define s (format "rd~a" (add1 top)))
     (hash-set! used s #t)
     (values s #f)]))

;; ---- widths: offsets count exactly as projection.rkt's project-para does ----------------------

;; A field in progress is a stack of (state . begin-item), state 'code (hidden) or 'result; every entry
;; names the begin item of the outermost field it is in.
(define (hidden? stack) (and (pair? stack) (eq? (caar stack) 'code)))

(define (item-width it stack)                     ; run item -> (values width stack)
  (define (vis n) (if (hidden? stack) 0 n))
  (case (x-name it)
    [(w:t w:delText) (values (vis (string-length (x-text it))) stack)]
    [(w:tab w:ptab w:br w:cr w:noBreakHyphen w:softHyphen) (values (vis 1) stack)]
    [(w:sym) (values (vis (string-length (item-text it))) stack)]
    [(w:fldChar)
     (case (x-attr it 'w:fldCharType)
       [("begin")
        (define ff (x-kid it 'w:ffData))
        (values (if (and ff (x-kid ff 'w:checkBox)) (vis 1) 0)
                (cons (cons 'code (if (pair? stack) (cdar stack) it)) stack))]
       [("separate") (values 0 (if (pair? stack) (cons (cons 'result (cdar stack)) (cdr stack)) stack))]
       [("end") (values 0 (if (pair? stack) (cdr stack) stack))]
       [else (values 0 stack)])]
    [(w:commentReference) (values 0 stack)]
    [(w:footnoteRef w:endnoteRef) (values (vis 1) stack)]
    [else (values (if (classify-run-item it) (vis 1) 0) stack)]))

(define (inline-width i stack)                    ; inline -> (values width stack)
  (define (vis n) (if (hidden? stack) 0 n))
  (cond
    [(run? i) (for/fold ([w 0] [st stack]) ([it (in-list (run-items i))] #:when (x? it))
                (define-values (n st2) (item-width it st))
                (values (+ w n) st2))]
    [(rev? i) (kids-width (rev-kids i) stack)]
    [(wrap? i) (kids-width (wrap-kids i) stack)]
    [(not (x? i)) (values 0 stack)]
    [(memq (x-name i) '(w:commentRangeStart w:commentRangeEnd)) (values 0 stack)]
    [(memq (x-name i) marker-names) (values 0 stack)]
    [(eq? (x-name i) 'w:sdt) (let ([t (island-text i)]) (values (vis (if (string=? t "") 1 (string-length t))) stack))]
    [else (values (vis 1) stack)]))

(define (kids-width kids stack)
  (for/fold ([w 0] [st stack]) ([k (in-list kids)])
    (define-values (n st2) (inline-width k st))
    (values (+ w n) st2)))

(define (paragraph-length p)
  (define-values (w st) (kids-width (para-kids p) '()))
  w)

;; A unit is a kid (or run item) with its width and the field stack before and after it.
(struct unit (v w before after))
(define (measure vs stack width-of)
  (let loop ([vs vs] [st stack] [acc '()])
    (if (null? vs)
        (reverse acc)
        (let-values ([(w st2) (width-of (car vs) st)])
          (loop (cdr vs) st2 (cons (unit (car vs) w st st2) acc))))))
(define (measure-kids kids stack) (measure kids stack inline-width))
(define (measure-items items stack)
  (measure items stack (lambda (it st) (if (x? it) (item-width it st) (values 0 st)))))

;; Where offset o falls among units: (values 'inside i k), strictly inside unit i at its local offset k;
;; or (values 'gap candidates #f), the slots (indexes to insert before) from just after the last text that
;; ends at o to just before the next text, earliest first.
(define (locate us o)
  (define v (list->vector us))
  (define n (vector-length v))
  (let loop ([i 0] [s 0] [after-last 0])
    (cond
      [(= i n) (values 'gap (range after-last (add1 n)) #f)]
      [else
       (define w (unit-w (vector-ref v i)))
       (cond
         [(and (> w 0) (< s o) (< o (+ s w))) (values 'inside i (- o s))]
         [(and (> w 0) (>= s o)) (values 'gap (range after-last (add1 i)) #f)]
         [(> w 0) (loop (add1 i) (+ s w) (add1 i))]
         [else (loop (add1 i) s after-last)])])))

;; The first candidate slot outside every field (any one with `any-depth?`).
(define (choose-slot us cands stack any-depth?)
  (define v (list->vector us))
  (define (stack-at j)
    (cond [(< j (vector-length v)) (unit-before (vector-ref v j))]
          [(zero? (vector-length v)) stack]
          [else (unit-after (vector-ref v (sub1 (vector-length v))))]))
  (or (for/first ([j (in-list cands)] #:when (or any-depth? (null? (stack-at j)))) j)
      (refuse "that position is inside a field")))

;; ---- text items -------------------------------------------------------------------------------

(define (mk-t s [name 'w:t]) (x name '((xml:space . "preserve")) (list s)))
(define (t-item? it) (and (x? it) (memq (x-name it) '(w:t w:delText)) #t))
(define (plain-t? it) (and (t-item? it) (andmap (lambda (a) (eq? (car a) 'xml:space)) (x-attrs it))))

;; Adjacent plain w:t (or w:delText) items become one, with xml:space="preserve" as Word needs.
(define (merge-text-items items)
  (let loop ([items items] [acc '()])
    (cond
      [(null? items) (reverse acc)]
      [(and (pair? acc) (plain-t? (car items)) (plain-t? (car acc)) (eq? (x-name (car items)) (x-name (car acc))))
       (loop (cdr items) (cons (mk-t (string-append (x-text (car acc)) (x-text (car items))) (x-name (car acc))) (cdr acc)))]
      [(and (plain-t? (car items)) (not (assq 'xml:space (x-attrs (car items)))))
       (loop (cdr items) (cons (mk-t (x-text (car items)) (x-name (car items))) acc))]
      [else (loop (cdr items) (cons (car items) acc))])))

(define (text->items text)
  (when (regexp-match? #px"[\u0000-\u0008\u000A-\u001F￾￿]" text)
    (refuse "text with a line break or a control character (use split-paragraph for a new paragraph)"))
  (for/list ([seg (in-list (regexp-match* #px"\t|[^\t]+" text))])
    (if (string=? seg "\t") (x 'w:tab '() '()) (mk-t seg))))

(define (strip-rpr-change rpr)
  (and rpr
       (let ([kids (filter (lambda (k) (not (and (x? k) (eq? (x-name k) 'w:rPrChange)))) (x-kids rpr))])
         (if (null? kids) #f (struct-copy x rpr [kids kids])))))

;; The nearest run that new letters can look like. One with the mark of a note or a comment is not: its style is the mark's own, small and raised.
(define marks '(w:footnoteReference w:endnoteReference w:commentReference w:footnoteRef w:endnoteRef w:annotationRef))
(define (mark-run? r) (for/or ([it (in-list (run-items r))]) (and (x? it) (memq (x-name it) marks) #t)))
(define (deep-last-run kids)
  (for/or ([k (in-list (reverse kids))])
    (cond [(run? k) (and (not (mark-run? k)) k)] [(rev? k) (deep-last-run (rev-kids k))] [(wrap? k) (deep-last-run (wrap-kids k))] [else #f])))
(define (deep-first-run kids)
  (for/or ([k (in-list kids)])
    (cond [(run? k) (and (not (mark-run? k)) k)] [(rev? k) (deep-first-run (rev-kids k))] [(wrap? k) (deep-first-run (wrap-kids k))] [else #f])))

;; ---- cutting ----------------------------------------------------------------------------------

;; Splits run items at local offset k: (values left right).
(define (cut-items items stack k #:any-depth? [any? #f])
  (define us (measure-items items stack))
  (define-values (kind a b) (locate us k))
  (cond
    [(eq? kind 'inside)
     (define u (list-ref us a))
     (define it (unit-v u))
     (unless (and (t-item? it) (or any? (null? (unit-before u)))) (refuse "that position is inside a field or an object"))
     (define s (x-text it))
     (values (append (take items a) (list (mk-t (substring s 0 b) (x-name it))))
             (cons (mk-t (substring s b) (x-name it)) (drop items (add1 a))))]
    [else
     (define j (choose-slot us a stack any?))
     (values (take items j) (drop items j))]))

(define (items-stack-after items stack)
  (for/fold ([st stack]) ([it (in-list items)] #:when (x? it))
    (define-values (w st2) (item-width it st))
    st2))

(define (reid attrs)
  (if (assq 'w:id attrs)
      (for/list ([a (in-list attrs)]) (if (eq? (car a) 'w:id) (cons 'w:id (number->string (next-id!))) a))
      attrs))

;; Splits a kid list at offset o: (values left right split-run?). A w:ins or hyperlink that straddles o
;; becomes two (the second with a fresh w:id); a w:del goes whole to the nearest edge; split-run? says a
;; run of this level was split, so its halves are the last of left and the first of right.
(define (cut-kids kids stack o #:any-depth? [any? #f])
  (define us (measure-kids kids stack))
  (define-values (kind a b) (locate us o))
  (cond
    [(eq? kind 'inside)
     (define u (list-ref us a))
     (define k (unit-v u))
     (unless (or any? (null? (unit-before u))) (refuse "that position is inside a field"))
     (define pre (take kids a))
     (define post (drop kids (add1 a)))
     (cond
       [(run? k)
        (define-values (li ri) (cut-items (run-items k) (unit-before u) b #:any-depth? any?))
        (values (append pre (list (struct-copy run k [items li]))) (cons (struct-copy run k [items ri]) post) #t)]
       [(and (rev? k) (memq (rev-kind k) '(del moveFrom)))
        (define j (if (< (* 2 b) (unit-w u)) a (add1 a)))
        (values (take kids j) (drop kids j) #f)]
       [(rev? k)
        (define-values (li ri sp) (cut-kids (rev-kids k) (unit-before u) b #:any-depth? any?))
        (values (append pre (list (struct-copy rev k [kids li])))
                (cons (struct-copy rev k [attrs (reid (rev-attrs k))] [kids ri]) post)
                #f)]
       [(wrap? k)
        (define-values (li ri sp) (cut-kids (wrap-kids k) (unit-before u) b #:any-depth? any?))
        (values (append pre (list (struct-copy wrap k [kids li]))) (cons (struct-copy wrap k [kids ri]) post) #f)]
       [else (refuse "that position is inside an object")])]
    [else
     (define j (choose-slot us a stack any?))
     (values (take kids j) (drop kids j) #f)]))

;; ---- insert-text ------------------------------------------------------------------------------

;; A run that holds a field's structure is left as it is: text goes in a run of its own.
(define (extendable? r)
  (for/and ([it (in-list (run-items r))])
    (not (and (x? it) (memq (x-name it) '(w:fldChar w:instrText w:delInstrText))))))

(define (insert-into-kids kids o items)
  (define us (measure-kids kids '()))
  (define-values (kind at inner) (locate us o))
  (define inside (and (eq? kind 'inside) (unit-v (list-ref us at))))
  (if (and (wrap? inside) (null? (unit-before (list-ref us at))))
      ;; in the words of a link, which stays one
      (append (take kids at) (list (struct-copy wrap inside [kids (insert-into-kids (wrap-kids inside) inner items)])) (drop kids (add1 at)))
      (insert-between-kids kids o items)))
(define (insert-between-kids kids o items)
  (define-values (L R split?) (cut-kids kids '() o))
  (cond
    [(and split? (pair? L) (run? (last L)) (pair? R) (run? (car R)))
     (define l (last L))
     (append (drop-right L 1)
             (list (struct-copy run l [items (merge-text-items (append (run-items l) items (run-items (car R))))]))
             (cdr R))]
    [(and (pair? L) (run? (last L)) (extendable? (last L)) (not (mark-run? (last L))))
     (define l (last L))
     (append (drop-right L 1) (list (struct-copy run l [items (merge-text-items (append (run-items l) items))])) R)]
    [else
     (define ref (or (and (pair? L) (deep-last-run L)) (deep-first-run R)))
     (append L (list (run '() (and ref (strip-rpr-change (run-rpr ref))) (merge-text-items items))) R)]))

;; ---- delete-range -----------------------------------------------------------------------------

;; Outermost fields as (begin-item start end), in visible offsets.
(define (field-extents kids)
  (define out '())
  (define cur-start 0)
  (let walk ([kids kids] [stack '()] [pos 0])
    (for/fold ([st stack] [p pos]) ([k (in-list kids)])
      (cond
        [(run? k)
         (for/fold ([st st] [p p]) ([it (in-list (run-items k))] #:when (x? it))
           (define-values (w st2) (item-width it st))
           (when (and (null? st) (pair? st2)) (set! cur-start p))
           (when (and (pair? st) (null? st2)) (set! out (cons (list (cdar st) cur-start (+ p w)) out)))
           (values st2 (+ p w)))]
        [(rev? k) (walk (rev-kids k) st p)]
        [(wrap? k) (walk (wrap-kids k) st p)]
        [else (define-values (w st2) (inline-width k st)) (values st2 (+ p w))])))
  out)

;; The fields a range [s,e) deletes whole; refuses a range that cuts through one.
(define (covered-fields kids s e)
  (define covered (make-hasheq))
  (for ([ex (in-list (field-extents kids))])
    (define fs (cadr ex))
    (define fe (caddr ex))
    (cond [(or (<= e fs) (>= s fe)) (void)]
          [(and (<= s fs) (<= fe e)) (hash-set! covered (car ex) #t)]
          [else (refuse "the range cuts through a field")]))
  covered)

(define (region-of before after)
  (cond [(pair? before) (cdar before)] [(pair? after) (cdar after)] [else #f]))

(define (outside? a w b s e) (if (> w 0) (or (<= b s) (>= a e)) (or (< a s) (> a e))))

(define (delete-items items stack s e covered)
  (define us (measure-items items stack))
  (let loop ([us us] [pos 0] [acc '()])
    (cond
      [(null? us) (reverse acc)]
      [else
       (define u (car us))
       (define w (unit-w u))
       (define a pos)
       (define b (+ pos w))
       (define region (region-of (unit-before u) (unit-after u)))
       (define keep?
         (cond [(and region (hash-ref covered region #f)) #f]
               [(outside? a w b s e) #t]
               [(= w 0) #t]
               [(and (<= s a) (<= b e)) #f]
               [else 'partial]))
       (cond
         [(eq? keep? 'partial)
          (define it (unit-v u))
          (unless (t-item? it) (refuse "the range cuts through an object"))
          (define str (x-text it))
          (define ls (max 0 (- s a)))
          (define le (min w (- e a)))
          (define pieces (filter (lambda (p) (not (string=? (x-text p) "")))
                                 (list (mk-t (substring str 0 ls) (x-name it)) (mk-t (substring str le) (x-name it)))))
          (loop (cdr us) b (append (reverse pieces) acc))]
         [keep? (loop (cdr us) b (cons (unit-v u) acc))]
         [else (loop (cdr us) b acc)])])))

(define (delete-in-kids kids stack s e covered)
  (define us (measure-kids kids stack))
  (let loop ([us us] [pos 0] [acc '()])
    (cond
      [(null? us) (reverse acc)]
      [else
       (define u (car us))
       (define k (unit-v u))
       (define w (unit-w u))
       (define a pos)
       (define b (+ pos w))
       (define out? (outside? a w b s e))
       (cond
         [(and out? (not (run? k)) (not (rev? k)) (not (wrap? k))) (loop (cdr us) b (cons k acc))]
         [(run? k)
          (cond
            [out? (loop (cdr us) b (cons k acc))]
            [else
             (define items (delete-items (run-items k) (unit-before u) (- s a) (- e a) covered))
             (loop (cdr us) b (if (null? items) acc (cons (struct-copy run k [items items]) acc)))])]
         [(or (rev? k) (wrap? k))
          (cond
            [out? (loop (cdr us) b (cons k acc))]
            [else
             (define inner (delete-in-kids (if (rev? k) (rev-kids k) (wrap-kids k)) (unit-before u) (- s a) (- e a) covered))
             (loop (cdr us) b (if (null? inner)
                                  acc
                                  (cons (if (rev? k) (struct-copy rev k [kids inner]) (struct-copy wrap k [kids inner])) acc)))])]
         [(and (> w 0) (<= s a) (<= b e)) (loop (cdr us) b acc)]
         [(= w 0) (loop (cdr us) b (cons k acc))]
         [else (refuse "the range cuts through an object")])])))

;; ---- run formatting ---------------------------------------------------------------------------

(define (map-runs-in-kids kids stack s e f)
  (define us (measure-kids kids stack))
  (let loop ([us us] [pos 0] [acc '()])
    (cond
      [(null? us) (reverse acc)]
      [else
       (define u (car us))
       (define k (unit-v u))
       (define w (unit-w u))
       (define a pos)
       (define b (+ pos w))
       (define (next new) (loop (cdr us) b (append (reverse new) acc)))
       (cond
         [(run? k)
          (cond
            [(> w 0)
             (cond
               [(or (<= b s) (>= a e)) (next (list k))]
               [(and (<= s a) (<= b e)) (next (list (f k)))]
               [else
                (define before (unit-before u))
                (define-values (l1 rest) (cut-items (run-items k) before (max 0 (- s a)) #:any-depth? #t))
                (define-values (m r) (cut-items rest (items-stack-after l1 before) (- (min w (- e a)) (max 0 (- s a))) #:any-depth? #t))
                (define (piece items) (if (null? items) '() (list (struct-copy run k [items items]))))
                (next (append (piece l1) (map f (piece m)) (piece r)))])]
            [else (next (list (if (and (< s a) (< a e)) (f k) k)))])]
         [(or (rev? k) (wrap? k))
          (if (outside? a w b s e)
              (next (list k))
              (let ([inner (map-runs-in-kids (if (rev? k) (rev-kids k) (wrap-kids k)) (unit-before u) (- s a) (- e a) f)])
                (next (list (if (rev? k) (struct-copy rev k [kids inner]) (struct-copy wrap k [kids inner]))))))]
         [else (next (list k))])])))

;; Children of w:rPr and w:pPr in schema order (ECMA-376 CT_RPr, CT_PPr); a child not named here goes
;; after the last known one, before the change record.
(define rpr-order
  '(w:rStyle w:rFonts w:b w:bCs w:i w:iCs w:caps w:smallCaps w:strike w:dstrike w:outline w:shadow w:emboss
    w:imprint w:noProof w:snapToGrid w:vanish w:webHidden w:color w:spacing w:w w:kern w:position w:sz w:szCs
    w:highlight w:u w:effect w:bdr w:shd w:fitText w:vertAlign w:rtl w:cs w:em w:lang w:eastAsianLayout
    w:specVanish w:oMath))
(define ppr-order
  '(w:pStyle w:keepNext w:keepLines w:pageBreakBefore w:framePr w:widowControl w:numPr w:suppressLineNumbers
    w:pBdr w:shd w:tabs w:suppressAutoHyphens w:kinsoku w:wordWrap w:overflowPunct w:topLinePunct w:autoSpaceDE
    w:autoSpaceDN w:bidi w:adjustRightInd w:snapToGrid w:spacing w:ind w:contextualSpacing w:mirrorIndents
    w:suppressOverlap w:jc w:textDirection w:textAlignment w:textboxTightWrap w:outlineLvl w:divId w:cnfStyle
    w:rPr w:sectPr w:pPrChange))

(define (rank name order)
  (cond [(memq name '(w:rPrChange w:pPrChange)) (+ (length order) 1)]
        [(index-of order name) => values]
        [else (length order)]))
(define (ordered-insert kids el order)
  (define r (rank (x-name el) order))
  (define last-le (for/last ([k (in-list kids)] [i (in-naturals)]
                             #:when (and (x? k) (<= (rank (x-name k) order) r)))
                    i))
  (define at (if last-le (add1 last-le) 0))
  (append (take kids at) (list el) (drop kids at)))

(define (prop-element name value)
  (cond [(x? value) value]
        [(or (eq? value #t) (null? value)) (x name '() '())]
        [(string? value) (x name (list (cons 'w:val value)) '())]
        [(and (pair? value) (pair? (car value))) (x name value '())]
        [else (refuse "a property value must be #f, #t, '(), a string or an attribute list")]))

(define (set-child kids name value order)
  (define existing (filter (lambda (k) (and (x? k) (eq? (x-name k) name))) kids))
  (cond
    [(not value) (if (null? existing) kids (filter (lambda (k) (not (memq k existing))) kids))]
    [else
     (define el (prop-element name value))
     (cond
       [(null? existing) (ordered-insert kids el order)]
       [else
        (define first-existing (car existing))
        (for/list ([k (in-list kids)] #:unless (and (memq k (cdr existing)) #t))
          (if (eq? k first-existing) el k))])]))

(define (set-rpr-property rpr name value)
  (define kids (if rpr (x-kids rpr) '()))
  (define kids2 (set-child kids name value rpr-order))
  (cond [(equal? kids kids2) rpr]
        [(null? kids2) #f]
        [else (if rpr (struct-copy x rpr [kids kids2]) (x 'w:rPr '() kids2))]))

(define (set-ppr-property ppr name value)
  (define kids (if ppr (x-kids ppr) '()))
  (define kids2 (set-child kids name value ppr-order))
  (cond [(equal? kids kids2) ppr]
        [(and (null? kids2) (or (not ppr) (null? (x-attrs ppr)))) #f]
        [else (if ppr (struct-copy x ppr [kids kids2]) (x 'w:pPr '() kids2))]))

;; ---- locating paragraphs ----------------------------------------------------------------------

(define (loc? v) (and (pair? v) (string? (car v)) (exact-nonnegative-integer? (cdr v))))

(define (paragraph-index d)
  (define ps (all-paragraphs (docx-body d)))
  (values ps (for/hash ([p (in-list ps)] [i (in-naturals)] #:when (para-id p)) (values (para-id p) i))))

;; A locator -> (values index paragraph offset), refusing an unknown id or an offset past the end.
(define (resolve-loc d loc)
  (define-values (ps idx) (paragraph-index d))
  (define i (hash-ref idx (car loc) #f))
  (unless i (refuse "there is no paragraph ~a" (car loc)))
  (define p (list-ref ps i))
  (when (> (cdr loc) (paragraph-length p)) (refuse "offset ~a is past the end of paragraph ~a" (cdr loc) (car loc)))
  (values i p (cdr loc)))

;; A range -> the paragraphs it touches, in document order, each with its start and end offsets.
(define (range-pieces d range)
  (define-values (ia pa oa) (resolve-loc d (car range)))
  (define-values (ib pb ob) (resolve-loc d (cdr range)))
  (when (or (> ia ib) (and (= ia ib) (> oa ob))) (refuse "the range runs backwards"))
  (define-values (ps idx) (paragraph-index d))
  (for/list ([p (in-list (take (drop ps ia) (add1 (- ib ia))))] [i (in-naturals ia)])
    (list p (if (= i ia) oa 0) (if (= i ib) ob (paragraph-length p)))))

(define (replace-paragraphs body table)            ; table: id -> (para -> para)
  (map-paragraphs (lambda (p) (list (let ([f (hash-ref table (para-id p) #f)]) (if f (f p) p)))) body))

;; Applies f to the block list holding the paragraph `id` (the body, or a cell's), and to no other.
(define (edit-lists f bs)
  (define bs2 (f bs))
  (for/list ([b (in-list bs2)])
    (if (tbl? b)
        (struct-copy tbl b [kids (for/list ([r (in-list (tbl-kids b))])
                                   (if (row? r)
                                       (struct-copy row r [kids (for/list ([c (in-list (row-kids r))])
                                                                  (if (cell? c) (struct-copy cell c [kids (edit-lists f (cell-kids c))]) c))])
                                       r))])
        b)))

(define (with-body d body) (docx-with-body d body))

;; ---- the plain (untracked) operations ---------------------------------------------------------

(define (commit-docx st new)
  (define old (edit-state-docx st))
  (cond
    [(equal? old new) (values st no-changes)]
    [else (values (struct-copy edit-state st [docx new] [version (add1 (edit-state-version st))]
                               [undo (cons old (edit-state-undo st))] [redo '()])
                  (diff-documents old new))]))

(define (diff-documents old new)
  (define ops (all-paragraphs (docx-body old)))
  (define nps (all-paragraphs (docx-body new)))
  (cond
    ;; The usual case, an edit inside paragraphs: the same paragraphs in the same order, so compare them
    ;; pairwise (eq? first: an untouched paragraph is the same object), without indexing either document.
    [(and (= (length ops) (length nps)) (for/and ([a (in-list ops)] [b (in-list nps)]) (equal? (para-id a) (para-id b))))
     (changes (for/list ([a (in-list ops)] [b (in-list nps)]
                         #:when (and (para-id b) (not (or (eq? a b) (equal? a b)))))
                (para-id b))
              '())]
    [else
     (define (index ps) (for/hash ([p (in-list ps)] #:when (para-id p)) (values (para-id p) p)))
     (define o (index ops))
     (define n (index nps))
     (changes (for/list ([p (in-list nps)]
                         #:when (and (para-id p) (let ([q (hash-ref o (para-id p) #f)]) (not (and q (equal? q p))))))
                (para-id p))
              (for/list ([p (in-list ops)]
                         #:when (and (para-id p) (not (hash-has-key? n (para-id p)))))
                (para-id p)))]))

(define (plain-insert-text st loc text)
  (unless (loc? loc) (refuse "a place is (paragraph-id . offset)"))
  (define d (edit-state-docx st))
  (define-values (i p off) (resolve-loc d loc))
  (cond
    [(string=? text "") (values st no-changes)]
    [else
     (define items (text->items text))
     (define table (hash (para-id p) (lambda (p) (struct-copy para p [kids (insert-into-kids (para-kids p) off items)]))))
     (commit-docx st (with-body d (replace-paragraphs (docx-body d) table)))]))

(define (plain-delete-range st range)
  (define d (edit-state-docx st))
  (define pieces (range-pieces d range))
  (define first-piece (car pieces))
  (define last-piece (last pieces))
  (cond
    [(null? (cdr pieces))
     (define p (car first-piece))
     (define s (cadr first-piece))
     (define e (caddr first-piece))
     (cond
       [(= s e) (values st no-changes)]
       [else
        (define covered (covered-fields (para-kids p) s e))
        (define table (hash (para-id p) (lambda (p) (struct-copy para p [kids (delete-in-kids (para-kids p) '() s e covered)]))))
        (commit-docx st (with-body d (replace-paragraphs (docx-body d) table)))])]
    [else
     ;; Across paragraphs: the first one's tail, whole paragraphs between, the last one's head; the last
     ;; paragraph survives with the first one's remaining content in front of its own.
     (define pa (car first-piece))
     (define pb (car last-piece))
     (define a-kids (let ([w (paragraph-length pa)] [s (cadr first-piece)])
                      (delete-in-kids (para-kids pa) '() s w (covered-fields (para-kids pa) s w))))
     (define b-kids (let ([e (caddr last-piece)])
                      (delete-in-kids (para-kids pb) '() 0 e (covered-fields (para-kids pb) 0 e))))
     (define doomed (for/list ([pc (in-list pieces)] #:unless (eq? (car pc) pb)) (para-id (car pc))))
     (define merged (struct-copy para pb [kids (append a-kids b-kids)]))
     (define done? #f)
     (define new-body
       (edit-lists
        (lambda (bs)
          (cond
            [(memq pa bs)
             (define ia (index-of bs pa eq?))
             (define ib (index-of bs pb eq?))
             (unless ib (refuse "the range crosses a table boundary"))
             (for ([b (in-list (take (drop bs ia) (- ib ia)))]) (unless (para? b) (refuse "the range crosses a table")))
             (set! done? #t)
             (append (take bs ia) (list merged) (drop bs (add1 ib)))]
            [else bs]))
        (docx-body d)))
     (unless done? (refuse "the range crosses a table boundary"))
     (commit-docx st (with-body d new-body))]))

;; What another paragraph takes over from these properties: all but the section break, the change record and the mark's revision.
(define (copied-ppr ppr)
  (and ppr
       (let* ([kids (filter (lambda (k) (not (and (x? k) (memq (x-name k) '(w:sectPr w:pPrChange))))) (x-kids ppr))]
              [kids (for/list ([k (in-list kids)])
                      (if (and (x? k) (eq? (x-name k) 'w:rPr))
                          (struct-copy x k [kids (filter (lambda (m) (not (and (x? m) (memq (x-name m) '(w:ins w:del w:moveFrom w:moveTo))))) (x-kids k))])
                          k))])
         (struct-copy x ppr [kids kids]))))

;; A paragraph as two at this offset. The second keeps the id and the first gets the new one, when keep is 'second; else the other way round.
(define (split-para p off new-id new-pid #:keep [keep 'first])
  (define-values (L R split?) (cut-kids (para-kids p) '() off))
  (define ppr (para-ppr p))
  (define ppr1 (copied-ppr ppr))
  (define new-attrs (let ([base (filter (lambda (a) (not (memq (car a) '(w14:paraId w14:textId)))) (para-attrs p))])
                      (if new-pid (cons (cons 'w14:paraId new-pid) base) base)))
  (if (eq? keep 'first)
      (values (struct-copy para p [ppr ppr1] [kids L]) (para new-id new-attrs ppr R))
      (values (para new-id new-attrs ppr1 L) (struct-copy para p [kids R]))))

(define (plain-split-paragraph st loc)
  (define d (edit-state-docx st))
  (define-values (i p off) (resolve-loc d loc))
  (define-values (new-id new-pid) (fresh-paragraph-id d (used-paragraph-ids d)))
  (define-values (p1 p2) (split-para p off new-id new-pid))
  (define done? #f)
  (define new-body
    (edit-lists (lambda (bs)
                  (define k (index-of bs p eq?))
                  (cond [k (set! done? #t) (append (take bs k) (list p1 p2) (drop bs (add1 k)))] [else bs]))
                (docx-body d)))
  (unless done? (refuse "paragraph ~a is not in the document" (para-id p)))
  (commit-docx st (with-body d new-body)))

(define (plain-join-paragraphs st id)
  (define d (edit-state-docx st))
  (define-values (i p off) (resolve-loc d (cons id 0)))
  (define done? #f)
  (define new-body
    (edit-lists
     (lambda (bs)
       (define k (index-of bs p eq?))
       (cond
         [k
          (define next (and (< (add1 k) (length bs)) (list-ref bs (add1 k))))
          (unless (para? next) (refuse "paragraph ~a has no paragraph after it to join" id))
          (when (and (para-ppr p) (x-kid (para-ppr p) 'w:sectPr)) (refuse "paragraph ~a ends a section" id))
          (set! done? #t)
          (append (take bs k) (list (struct-copy para next [kids (append (para-kids p) (para-kids next))])) (drop bs (+ k 2)))]
         [else bs]))
     (docx-body d)))
  (unless done? (refuse "paragraph ~a is not in the document" id))
  (commit-docx st (with-body d new-body)))

(define (plain-set-run-property st range name value)
  (define d (edit-state-docx st))
  (define pieces (range-pieces d range))
  (define table
    (for/hash ([pc (in-list pieces)])
      (define s (cadr pc))
      (define e (caddr pc))
      (values (para-id (car pc))
              (lambda (p)
                (if (< s e)
                    (struct-copy para p [kids (map-runs-in-kids (para-kids p) '() s e
                                                                (lambda (r) (struct-copy run r [rpr (set-rpr-property (run-rpr r) name value)])))])
                    p)))))
  (commit-docx st (with-body d (replace-paragraphs (docx-body d) table))))

;; target: a paragraph id, a list of ids, or a range (every paragraph it touches).
(define (target-ids d target)
  (cond [(string? target) (list target)]
        [(and (pair? target) (string? (car target)) (not (exact-integer? (cdr target)))) target]
        [(and (pair? target) (loc? (car target))) (for/list ([pc (in-list (range-pieces d target))]) (para-id (car pc)))]
        [(null? target) '()]
        [else (refuse "a target is a paragraph id, a list of ids or a range")]))

(define (plain-set-paragraph-property st target name value)
  (define d (edit-state-docx st))
  (define ids (target-ids d target))
  (for ([id (in-list ids)]) (resolve-loc d (cons id 0)))
  (define table (for/hash ([id (in-list ids)])
                  (values id (lambda (p) (struct-copy para p [ppr (set-ppr-property (para-ppr p) name value)])))))
  (commit-docx st (with-body d (replace-paragraphs (docx-body d) table))))

(define (plain-apply-style st target style-id)
  (if (and (pair? target) (loc? (car target)))
      (plain-set-run-property st target 'w:rStyle style-id)
      (plain-set-paragraph-property st target 'w:pStyle style-id)))

(define (plain-set-list-level st target num-id level)
  (define d (edit-state-docx st))
  (define ids (target-ids d target))
  (for ([id (in-list ids)]) (resolve-loc d (cons id 0)))
  (define (numpr-for p)
    (cond
      [(not level) #f]
      [else
       (define old (and (para-ppr p) (x-kid (para-ppr p) 'w:numPr)))
       (define old-id (and old (x-kid old 'w:numId)))
       (define id-el (cond [num-id (x 'w:numId (list (cons 'w:val (number->string num-id))) '())] [else old-id]))
       (x 'w:numPr '() (append (list (x 'w:ilvl (list (cons 'w:val (number->string level))) '())) (if id-el (list id-el) '())))]))
  (define table (for/hash ([id (in-list ids)])
                  (values id (lambda (p) (struct-copy para p [ppr (set-ppr-property (para-ppr p) 'w:numPr (numpr-for p))])))))
  (commit-docx st (with-body d (replace-paragraphs (docx-body d) table))))

;; ---- comments ---------------------------------------------------------------------------------

(define comments-type "http://schemas.openxmlformats.org/officeDocument/2006/relationships/comments")
(define comments-content-type "application/vnd.openxmlformats-officedocument.wordprocessingml.comments+xml")
(define w-ns "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
(define w14-ns "http://schemas.microsoft.com/office/word/2010/wordml")
(define mc-ns "http://schemas.openxmlformats.org/markup-compatibility/2006")

(define (put-markers kids stack o ms)
  (define us (measure-kids kids stack))
  (define-values (kind a b) (locate us o))
  (cond
    [(eq? kind 'inside)
     (define u (list-ref us a))
     (define k (unit-v u))
     (unless (null? (unit-before u)) (refuse "that position is inside a field"))
     (define pre (take kids a))
     (define post (drop kids (add1 a)))
     (cond
       [(run? k)
        (define-values (li ri) (cut-items (run-items k) (unit-before u) b))
        (append pre (list (struct-copy run k [items li])) ms (list (struct-copy run k [items ri])) post)]
       [(rev? k) (append pre (list (struct-copy rev k [kids (put-markers (rev-kids k) (unit-before u) b ms)])) post)]
       [(wrap? k) (append pre (list (struct-copy wrap k [kids (put-markers (wrap-kids k) (unit-before u) b ms)])) post)]
       [else (refuse "that position is inside an object")])]
    [else
     (define j (choose-slot us a stack #f))
     (append (take kids j) ms (drop kids j))]))

(define (initials-of author)
  (define words (string-split author))
  (string-upcase (string-append* (for/list ([w (in-list (if (> (length words) 3) (take words 3) words))])
                                   (string (string-ref w 0))))))

(define (now-string)
  (define dt (seconds->date (current-seconds) #f))
  (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
  (format "~a-~a-~aT~a:~a:~aZ" (date-year dt) (two (date-month dt)) (two (date-day dt))
          (two (date-hour dt)) (two (date-minute dt)) (two (date-second dt))))

(define (xml-declaration) "version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"")
(define (new-xdoc root) (xdoc 'utf-8 (xml-declaration) "\r\n" '() root '()))

(define (ensure-w14 root)
  (define attrs (x-attrs root))
  (define with-w14 (if (assq 'xmlns:w14 attrs) attrs (append attrs (list (cons 'xmlns:w14 w14-ns)))))
  (define ign (assq 'mc:Ignorable with-w14))
  (define with-mc
    (cond
      [(not ign) (append (if (assq 'xmlns:mc with-w14) with-w14 (append with-w14 (list (cons 'xmlns:mc mc-ns))))
                         (list (cons 'mc:Ignorable "w14")))]
      [(member "w14" (string-split (cdr ign))) with-w14]
      [else (for/list ([a (in-list with-w14)]) (if (eq? (car a) 'mc:Ignorable) (cons 'mc:Ignorable (string-append (cdr a) " w14")) a))]))
  (struct-copy x root [attrs with-mc]))

(define (comment-element id author initials date text used)
  (define lines (string-split text "\n" #:trim? #f))
  (x 'w:comment (list (cons 'w:id id) (cons 'w:author author) (cons 'w:date date) (cons 'w:initials initials))
     (for/list ([line (in-list (if (null? lines) (list "") lines))] [i (in-naturals)])
       (x 'w:p (list (cons 'w14:paraId (fresh-hex-id! used)))
          (append (if (zero? i) (list (x 'w:r '() (list (x 'w:annotationRef '() '())))) '())
                  (if (string=? line "") '() (list (x 'w:r '() (list (mk-t line))))))))))

(define (add-comment-parts d id author initials date text)
  (define pk (docx-pkg d))
  (define main (docx-main d))
  (define rel (for/first ([r (in-list (part-rels pk main))] #:when (equal? (rel-type r) comments-type)) r))
  (define dir (let ([m (regexp-match #rx"^(.*/)[^/]*$" main)]) (if m (cadr m) "")))
  (define name (if rel (resolve-target main (rel-target rel)) (string-append dir "comments.xml")))
  (define xd (package-xdoc pk name))
  (define used (used-paragraph-ids d))
  (define el (comment-element id author initials date text used))
  (define new-comments
    (cond
      [xd
       (define root (xdoc-root xd))
       (unless (eq? (x-name root) 'w:comments) (refuse "the comments part uses an unusual namespace prefix"))
       (struct-copy xdoc xd [root (struct-copy x (ensure-w14 root) [kids (append (x-kids root) (list el))])])]
      [else
       (new-xdoc (x 'w:comments (list (cons 'xmlns:w w-ns) (cons 'xmlns:w14 w14-ns) (cons 'xmlns:mc mc-ns) (cons 'mc:Ignorable "w14"))
                    (list el)))]))
  (define pk1 (package-set pk name new-comments))
  (define pk2
    (cond
      [(package-xdoc pk1 "[Content_Types].xml")
       => (lambda (ct)
            (define root (xdoc-root ct))
            (define declared? (for/or ([k (in-list (x-elements root))])
                                (and (regexp-match? #rx"Override$" (symbol->string (x-name k)))
                                     (string-ci=? (string-trim (or (x-attr k 'PartName) "") "/" #:right? #f) name))))
            (if declared?
                pk1
                (package-set pk1 "[Content_Types].xml"
                             (struct-copy xdoc ct [root (struct-copy x root [kids (append (x-kids root)
                                                                                         (list (x 'Override (list (cons 'PartName (string-append "/" name))
                                                                                                                  (cons 'ContentType comments-content-type)) '())))])]))))]
      [else pk1]))
  (cond
    [rel pk2]
    [else
     (define rels-part (rels-name main))
     (define rx (package-xdoc pk2 rels-part))
     (define next-n (add1 (for/fold ([m 0]) ([r (in-list (part-rels pk2 main))])
                            (define n (let ([mt (regexp-match #px"^rId([0-9]+)$" (or (rel-id r) ""))]) (and mt (string->number (cadr mt)))))
                            (if n (max m n) m))))
     (define new-rel (x 'Relationship (list (cons 'Id (format "rId~a" next-n)) (cons 'Type comments-type)
                                            (cons 'Target (substring name (string-length dir)))) '()))
     (package-set pk2 rels-part
                  (if rx
                      (struct-copy xdoc rx [root (struct-copy x (xdoc-root rx) [kids (append (x-kids (xdoc-root rx)) (list new-rel))])])
                      (new-xdoc (x 'Relationships (list (cons 'xmlns "http://schemas.openxmlformats.org/package/2006/relationships")) (list new-rel)))))]))

(define (plain-add-comment st range text author initials date)
  (define d (edit-state-docx st))
  (define pieces (range-pieces d range))
  (define id (number->string (next-id!)))
  (define start (x 'w:commentRangeStart (list (cons 'w:id id)) '()))
  (define end (x 'w:commentRangeEnd (list (cons 'w:id id)) '()))
  (define ref (run '() #f (list (x 'w:commentReference (list (cons 'w:id id)) '()))))
  (define pa (car (car pieces)))
  (define pb (car (last pieces)))
  (define sa (cadr (car pieces)))
  (define eb (caddr (last pieces)))
  (define table
    (cond
      [(eq? pa pb)
       (hash (para-id pa)
             (lambda (p)
               (if (= sa eb)
                   (struct-copy para p [kids (put-markers (para-kids p) '() sa (list start end ref))])
                   (let ([k1 (put-markers (para-kids p) '() sa (list start))])
                     (struct-copy para p [kids (put-markers k1 '() eb (list end ref))])))))]
      [else
       (hash (para-id pa) (lambda (p) (struct-copy para p [kids (put-markers (para-kids p) '() sa (list start))]))
             (para-id pb) (lambda (p) (struct-copy para p [kids (put-markers (para-kids p) '() eb (list end ref))])))]))
  (define body (replace-paragraphs (docx-body d) table))
  (define with-parts (struct-copy docx d [pkg (add-comment-parts d id author initials date text)]))
  (commit-docx st (with-body with-parts body)))

;; ---- accept and reject ------------------------------------------------------------------------

;; The attribute lists (by identity) of the revisions in a paragraph that touch [s,e): resolve-revisions
;; asks `decide` about exactly these lists, so identity names a revision where w:id cannot.
(define (touching-revisions! table p s e)
  (define (mark! attrs) (hash-set! table attrs #t))
  (define (scan-props el)
    (when (x? el)
      (for ([k (in-list (x-kids el))] #:when (and (x? k) (regexp-match? #rx"Change$" (symbol->string (x-name k))))) (mark! (x-attrs k)))))
  (define (touches? a b) (if (= s e) (and (<= a s) (<= s b)) (and (< a e) (> b s))))
  (let walk ([kids (para-kids p)] [stack '()] [pos 0])
    (for/fold ([st stack] [q pos]) ([k (in-list kids)])
      (define-values (w st2) (inline-width k st))
      (cond
        [(run? k) (when (touches? q (+ q w)) (scan-props (run-rpr k)))]
        [(rev? k) (when (touches? q (+ q w)) (mark! (rev-attrs k)))])
      (when (or (rev? k) (wrap? k)) (walk (if (rev? k) (rev-kids k) (wrap-kids k)) st q))
      (values st2 (+ q w))))
  (define len (paragraph-length p))
  (when (and (<= s len) (<= len e))
    (define ppr (para-ppr p))
    (when ppr
      (scan-props ppr)
      (let ([rpr (x-kid ppr 'w:rPr)])
        (when rpr
          (scan-props rpr)
          (for ([k (in-list (x-kids rpr))] #:when (and (x? k) (memq (x-name k) '(w:ins w:del w:moveFrom w:moveTo)))) (mark! (x-attrs k))))))))

(define (plain-resolve st target mode)
  (define d (edit-state-docx st))
  (define body (docx-body d))
  (define new-body
    (cond
      [(eq? target 'all) (if (eq? mode 'accept) (accept-all body) (reject-all body))]
      [(and (pair? target) (eq? (car target) 'author) (string? (cdr target)))
       (if (eq? mode 'accept) (accept-by-author body (cdr target)) (reject-by-author body (cdr target)))]
      [(and (pair? target) (loc? (car target)))
       (define table (make-hasheq))
       (for ([pc (in-list (range-pieces d target))]) (touching-revisions! table (car pc) (cadr pc) (caddr pc)))
       (define-values (r skipped) (resolve-revisions body (lambda (kind attrs) (and (hash-ref table attrs #f) mode))))
       r]
      [else (refuse "accept and reject take 'all, (cons 'author name) or a range")]))
  (commit-docx st (with-body d new-body)))

;; ---- the log: undo, redo, groups, the track hook ----------------------------------------------

(define (plain-undo st)
  (cond
    [(null? (edit-state-undo st)) (values st no-changes)]
    [else
     (define old (edit-state-docx st))
     (define prev (car (edit-state-undo st)))
     (values (struct-copy edit-state st [docx prev] [version (add1 (edit-state-version st))]
                          [undo (cdr (edit-state-undo st))] [redo (cons old (edit-state-redo st))])
             (diff-documents old prev))]))

(define (plain-redo st)
  (cond
    [(null? (edit-state-redo st)) (values st no-changes)]
    [else
     (define old (edit-state-docx st))
     (define next (car (edit-state-redo st)))
     (values (struct-copy edit-state st [docx next] [version (add1 (edit-state-version st))]
                          [undo (cons old (edit-state-undo st))] [redo (cdr (edit-state-redo st))])
             (diff-documents old next))]))

;; Runs `proc : state -> (values state changes)` and logs its result as one undo step.
(define (edit-group st proc)
  (define-values (st2 ch) (proc st))
  (define old (edit-state-docx st))
  (define new (edit-state-docx st2))
  (cond
    [(equal? old new) (values st no-changes)]
    [else (values (struct-copy edit-state st2 [version (add1 (edit-state-version st))]
                               [undo (cons old (edit-state-undo st))] [redo '()])
                  (diff-documents old new))]))

;; The last operation and the one before it become one undo step (the view coalesces typing this way, as
;; Word undoes a typed word at once): the snapshot between them is dropped. A state with fewer than two
;; steps to undo is returned as it is.
(define (merge-last-undo st)
  (define u (edit-state-undo st))
  (if (and (pair? u) (pair? (cdr u)))
      (struct-copy edit-state st [undo (cdr u)])
      st))

;; Track mode (rd-track, #497) is the other branch here: `set-tracking` installs a hash from operation
;; name ('insert-text 'delete-range 'split-paragraph 'join-paragraphs 'set-run-property
;; 'set-paragraph-property 'apply-style 'set-list-level 'add-comment 'accept 'reject) to a handler taking
;; the state and the operation's arguments and returning (values state changes), built on `commit-docx`.
;; An operation with no handler is refused in track mode rather than written untracked.
(define (run-op st name plain . args)
  (define tr (edit-state-track st))
  (define h (and tr (hash-ref tr name #f)))
  (cond
    [h (call-with-id-source (edit-state-docx st) (lambda () (apply h st args)))]
    [tr (refuse "~a is not available in track mode yet (rd-track)" name)]
    [else (call-with-id-source (edit-state-docx st) (lambda () (apply plain st args)))]))

(define (insert-text st loc text) (run-op st 'insert-text plain-insert-text loc text))
(define (delete-range st range) (run-op st 'delete-range plain-delete-range range))
(define (split-paragraph st loc) (run-op st 'split-paragraph plain-split-paragraph loc))
(define (join-paragraphs st id) (run-op st 'join-paragraphs plain-join-paragraphs id))
(define (set-run-property st range name value) (run-op st 'set-run-property plain-set-run-property range name value))
(define (set-paragraph-property st target name value) (run-op st 'set-paragraph-property plain-set-paragraph-property target name value))
(define (apply-style st target style-id) (run-op st 'apply-style plain-apply-style target style-id))
(define (set-list-level st target num-id level) (run-op st 'set-list-level plain-set-list-level target num-id level))
(define (add-comment st range text #:author author #:initials [initials (initials-of author)] #:date [date (now-string)])
  (run-op st 'add-comment plain-add-comment range text author initials date))
(define (accept st target) (run-op st 'accept (lambda (st t) (plain-resolve st t 'accept)) target))
(define (reject st target) (run-op st 'reject (lambda (st t) (plain-resolve st t 'reject)) target))
(define (undo st) (plain-undo st))
(define (redo st) (plain-redo st))

;; For track.rkt, which builds track mode's handlers out of the same pieces, and for write.rkt.
(module+ internals
  (provide refuse loc? resolve-loc range-pieces replace-paragraphs edit-lists with-body commit-docx
           split-para copied-ppr covered-fields fresh-paragraph-id
           measure-kids inline-width locate unit-v unit-w unit-before unit-after outside? field-extents
           insert-into-kids cut-kids cut-items items-stack-after delete-in-kids
           deep-last-run deep-first-run strip-rpr-change merge-text-items text->items mk-t
           next-id! now-string ppr-order ordered-insert set-rpr-property set-ppr-property map-runs-in-kids extendable?
           plain-insert-text plain-delete-range plain-split-paragraph plain-join-paragraphs
           plain-add-comment plain-resolve plain-set-paragraph-property plain-set-list-level
           run-op initials-of w14-ns mc-ns new-xdoc ensure-w14 comment-element used-paragraph-ids fresh-hex-id!))
