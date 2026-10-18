#lang racket/base
;; The save half's model (docs/DOCLING-MODE-DESIGN.md §3, §4): given the Docling document as it
;; was loaded and the blocks the editor now holds (docling/model.rkt `block`s, whose runs carry
;; the edited text, formatting and links), it writes the edits back into the document's JSON and
;; changes nothing else. Pure (no GUI); the editor's text and its item-head snips are the owner
;; of the edits (docling-edit.rkt builds the blocks from them), and this derives the file.
;;
;; Everything is compared with the document as loaded, never with a previous save, so a block
;; that the person edited and then edited back writes exactly the item it was read as, and an
;; untouched document is returned as it is (`eq?`), byte for byte.
;;
;;  - A run whose text changed gets `text` and `orig` set to the new text (decision 4; `orig` only
;;    where the item has one). A changed formatting flag or link sets just that field.
;;  - A paragraph of one item that becomes several runs becomes an `inline` group of text items,
;;    one per run (Docling's own shape for mixed formatting): a plain `text` item is replaced in
;;    its parent by the group; any other item (a heading, a list item, or an item with children)
;;    keeps its place, holds no text, and has the group as its first child, which is the shape
;;    Docling's Word reader writes for list items. Each new run's `prov` is a copy of the item's
;;    with its character span recomputed by offset. Several runs that become one are merged back
;;    into one item and the group goes.
;;  - New items are appended to their array, as Docling's `add_*` methods do; removed items are
;;    deleted and every reference after them is renumbered, as Docling's `_delete_items` does.
;;    `#/…` references are positions, so they are rewritten only when something was added or
;;    removed, and then only the ones that moved (`$ref` and `self_ref` values, not text).
;;
;; Not done here: moving, adding or removing whole blocks (dl-structure), tables (dl-table-edit),
;; comments (dl-comments-edit).
(require racket/list racket/string "json.rkt" "model.rkt")
(provide blocks->jdoc delete-items array-keys tree-problems)

(define array-keys '("texts" "groups" "tables" "pictures" "key_value_items" "form_items" "field_regions" "field_items"))
(define ref-rx #px"^#/([a-z_]+)/([0-9]+)$")

(define (ref-array ref) (let ([m (regexp-match ref-rx ref)]) (and m (cadr m))))
(define (ref-index ref) (let ([m (regexp-match ref-rx ref)]) (and m (string->number (caddr m)))))
(define (ref-obj ref) (jobj (list (cons "$ref" ref))))
(define (ref-of x) (and (jobj? x) (jref x "$ref")))
(define (group-ref? ref) (and (ref-array ref) (equal? (ref-array ref) "groups")))
(define (children-refs it) (filter values (map ref-of (jref it "children" '()))))

;; ---- the workspace: the document with pending changes -----------------------------------------

;; items: ref -> item changed or added; vecs: array key -> the original array as a vector;
;; added: array key -> how many items were appended; deleted: set of refs.
(struct ws (doc vecs items added deleted))

(define (make-ws doc)
  (define v (jdoc-value doc))
  (ws doc
      (for/hash ([k (in-list array-keys)]) (values k (list->vector (let ([a (jref v k '())]) (if (list? a) a '())))))
      (make-hash) (make-hash) (make-hash)))

(define (get W ref)
  (or (hash-ref (ws-items W) ref #f)
      (let ([a (ref-array ref)])
        (cond
          [a (let ([vec (hash-ref (ws-vecs W) a #f)] [i (ref-index ref)])
               (and vec (< i (vector-length vec)) (vector-ref vec i)))]
          [else (let ([x (jref (jdoc-value (ws-doc W)) (substring ref 2))]) (and (jobj? x) x))]))))   ; "#/body"

(define (put! W ref it) (hash-set! (ws-items W) ref it))
(define (update! W ref f) (put! W ref (f (get W ref))))
(define (delete! W ref) (hash-set! (ws-deleted W) ref #t))

;; A new item in `array`: its provisional reference is the next position, past the originals.
(define (add! W array make)
  (define n (+ (vector-length (hash-ref (ws-vecs W) array)) (hash-ref (ws-added W) array 0)))
  (hash-set! (ws-added W) array (add1 (hash-ref (ws-added W) array 0)))
  (define ref (format "#/~a/~a" array n))
  (put! W ref (make ref))
  ref)

;; ---- small JSON edits ---------------------------------------------------------------------------

(define (jremove obj key) (jobj (filter (lambda (f) (not (equal? (car f) key))) (jobj-fields obj))))
(define (jhas? obj key) (and (assoc key (jobj-fields obj)) #t))

(define (set-children it refs) (jset it "children" (map ref-obj refs)))
(define (replace-child it old new)
  (set-children it (for/list ([r (in-list (children-refs it))]) (if (equal? r old) new r))))

;; ---- items as runs ------------------------------------------------------------------------------

(define (item->run it ref)
  (define fm (let ([f (jref it "formatting" #f)]) (if (jobj? f) f (jobj '()))))
  (define (flag k) (eq? (jref fm k #f) #t))
  (define link (jref it "hyperlink" #f))
  (run (jref it "text" "") (flag "bold") (flag "italic") (flag "underline") (flag "strikethrough")
       (let ([s (jref fm "script" "baseline")]) (if (member s '("sub" "super")) (string->symbol s) 'baseline))
       (and (string? link) link) ref))

(define (same-run-content? a b)
  (and (equal? (run-text a) (run-text b)) (same-format? a b) (equal? (run-link a) (run-link b))))
(define (same-format? a b)
  (and (eq? (run-bold a) (run-bold b)) (eq? (run-italic a) (run-italic b))
       (eq? (run-underline a) (run-underline b)) (eq? (run-strike a) (run-strike b))
       (eq? (run-script a) (run-script b))))

(define (set-text it text)
  (let* ([it (jset it "text" text)]) (if (jhas? it "orig") (jset it "orig" text) it)))

;; `it` made to say what `to` says, given that it said `from`: only the fields that differ.
(define (update-item it from to)
  (let* ([it (if (equal? (run-text from) (run-text to)) it (set-text it (run-text to)))]
         [it (if (same-format? from to) it (set-format it from to))]
         [it (if (equal? (run-link from) (run-link to)) it
                 (if (run-link to) (jset it "hyperlink" (run-link to)) (jremove it "hyperlink")))])
    it))

(define (format-fields r)
  (list (cons "bold" (run-bold r)) (cons "italic" (run-italic r)) (cons "underline" (run-underline r))
        (cons "strikethrough" (run-strike r)) (cons "script" (symbol->string (run-script r)))))

(define (set-format it from to)
  (define fm (jref it "formatting" #f))
  (cond
    [(jobj? fm)
     (jset it "formatting"
           (for/fold ([fm fm]) ([old (in-list (format-fields from))] [new (in-list (format-fields to))])
             (if (equal? (cdr old) (cdr new)) fm (jset fm (car new) (cdr new)))))]
    [else (jset it "formatting" (jobj (format-fields to)))]))

;; ---- the edit -----------------------------------------------------------------------------------

;; `base`: the loaded jdoc. `edited`: the blocks the editor holds, in order, each a block of
;; `base` (matched by `block-ref`) with the runs as edited. Returns the new jdoc, or `base`
;; itself when nothing differs.
(define (blocks->jdoc base edited)
  (define originals (original-blocks base))
  (define W (make-ws base))
  (define changed? #f)
  (for ([e (in-list edited)] #:when (eq? (block-kind e) 'text))
    (define o (hash-ref originals (block-ref e) #f))
    (when (and o (not (equal? e o)))
      (set! changed? #t)
      (patch-block! W o e)))
  (if changed? (finish W) base))

;; Every block of the loaded document by reference, walked once per document (saving is asked for
;; often: backups).
(define original-cache (make-weak-hasheq))
(define (original-blocks base)
  (hash-ref! original-cache base
             (lambda ()
               (for/hash ([b (in-list (docling-blocks base #:furniture? #t #:invisible? #t))])
                 (values (block-ref b) b)))))

(define (patch-block! W o e)
  (define O (block-runs o))
  (define E (block-runs e))
  (unless (group-ref? (block-ref o)) (patch-fields! W o e))
  (cond
    [(and (= (length O) (length E)) (andmap (lambda (a b) (equal? (run-ref a) (run-ref b))) O E))
     (for ([a (in-list O)] [b (in-list E)])
       (unless (same-run-content? a b) (update! W (run-ref a) (lambda (it) (update-item it a b)))))]
    [else (restructure! W o O E)]))

;; The block's own fields, on its item: label, heading level, list marker and numbering, layer.
(define (patch-fields! W o e)
  (define ref (block-ref o))
  (define (change! key old new)
    (unless (equal? old new) (update! W ref (lambda (it) (if new (jset it key new) (jremove it key))))))
  (change! "label" (block-label o) (block-label e))
  (change! "level" (block-level o) (block-level e))
  (change! "marker" (block-marker o) (block-marker e))
  (unless (eq? (block-enumerated o) (block-enumerated e)) (update! W ref (lambda (it) (jset it "enumerated" (block-enumerated e)))))
  (change! "content_layer" (block-layer o) (block-layer e)))

;; How the original block was stored: 'single (one text item), 'group (an inline group, whose
;; reference the block has), or 'absorbed (a text item with no text whose first child is an
;; inline group). Second value: the group's reference, or #f.
(define (shape-of W o)
  (define ref (block-ref o))
  (cond
    [(group-ref? ref) (values 'group ref)]
    [else
     (define it (get W ref))
     (define kids (children-refs it))
     (define g (and (equal? (jref it "text" "") "") (pair? kids) (group-ref? (car kids))
                    (let ([x (get W (car kids))]) (and x (equal? (jref x "label" "") "inline")))
                    (car kids)))
     (if g (values 'absorbed g) (values 'single #f))]))

(define (restructure! W o O E)
  (define-values (shape gref) (shape-of W o))
  (define n (length E))
  (define m (length O))
  (case shape
    [(single)
     (cond
       [(< n 2)                      ; the one run, whatever its reference
        (when (pair? E) (update! W (block-ref o) (lambda (it) (update-item it (car O) (car E)))))]
       [else (split! W o (car O) E)])]
    [else
     (if (and (= n 1) (>= m 2))
         (merge! W shape gref O (car E))
         (rebuild-group! W gref O E))]))

;; Offsets of each run in the paragraph, runs joined by one space.
(define (offsets E)
  (let loop ([E E] [at 0])
    (if (null? E) '() (cons at (loop (cdr E) (+ at (string-length (run-text (car E))) 1))))))

(define (with-charspan it start end)
  (define prov (jref it "prov" #f))
  (if (and (list? prov) (pair? prov))
      (jset it "prov" (for/list ([p (in-list prov)])
                        (if (and (jobj? p) (jhas? p "charspan")) (jset p "charspan" (list start end)) p)))
      it))

;; A text item for a run of the paragraph `template` is an item of: its fields, with the
;; reference and parent of the new item, no children or comments of its own, no heading, list
;; or code fields, and the run's text, formatting and link.
(define (run-item template run ref parent-ref start)
  (define base
    (for/fold ([it template]) ([k (in-list '("children" "comments" "level" "marker" "enumerated" "code_language" "hyperlink"))])
      (if (equal? k "children") (jset it k '()) (jremove it k))))
  (define it (let* ([it (jset base "self_ref" ref)]
                    [it (jset it "parent" (ref-obj parent-ref))]
                    [it (jset it "label" "text")]
                    [it (set-text it (run-text run))]
                    [it (jset it "formatting" (jobj (format-fields run)))])
               (if (run-link run) (jset it "hyperlink" (run-link run)) it)))
  (with-charspan it start (+ start (string-length (run-text run)))))

(define default-text
  (jobj (list (cons "label" "text") (cons "prov" '()) (cons "orig" "") (cons "text" ""))))

(define (new-inline-group! W layer parent-ref children)
  (add! W "groups"
        (lambda (ref)
          (jobj (list (cons "self_ref" ref) (cons "parent" (ref-obj parent-ref))
                      (cons "children" (map ref-obj children))
                      (cons "content_layer" layer) (cons "name" "group") (cons "label" "inline"))))))

;; One item that becomes several runs.
(define (split! W o run0 E)
  (define host-ref (block-ref o))
  (define host (get W host-ref))
  (define at (offsets E))
  (define plain? (and (equal? (jref host "label" "") "text") (null? (children-refs host))))
  (cond
    [plain?
     ;; the group takes the item's place in its parent; the item is the first run
     (define parent-ref (or (ref-of (jref host "parent" #f)) "#/body"))
     (define gref (new-inline-group! W (jref host "content_layer" "body") parent-ref '()))
     (define rest-refs
       (for/list ([r (in-list (cdr E))] [s (in-list (cdr at))])
         (add! W "texts" (lambda (ref) (run-item host r ref gref s)))))
     (put! W gref (set-children (get W gref) (cons host-ref rest-refs)))
     (update! W host-ref
              (lambda (it)
                (let* ([it (update-item it run0 (car E))]
                       [it (jset it "parent" (ref-obj gref))])
                  (with-charspan it 0 (string-length (run-text (car E)))))))
     (update! W parent-ref (lambda (p) (replace-child p host-ref gref)))]
    [else
     ;; the item keeps its place and gives its text to a group that is its first child
     (define gref (new-inline-group! W (jref host "content_layer" "body") host-ref '()))
     (define run-refs
       (for/list ([r (in-list E)] [s (in-list at)])
         (add! W "texts" (lambda (ref) (run-item host r ref gref s)))))
     (put! W gref (set-children (get W gref) run-refs))
     (update! W host-ref
              (lambda (it) (set-children (set-text it "") (cons gref (children-refs it)))))]))

;; An inline group (or the host's absorbed one) whose runs changed: runs that kept their item
;; keep it, new runs are new items copied from a neighbour, dropped runs are deleted.
(define (rebuild-group! W gref O E)
  (define at (offsets E))
  (define kept (for/hash ([a (in-list O)]) (values (run-ref a) a)))
  (define used (make-hash))
  (define template
    (cond [(pair? O) (get W (run-ref (car O)))]
          [else (jset default-text "content_layer" (jref (get W gref) "content_layer" "body"))]))
  (define refs
    (for/list ([r (in-list E)] [s (in-list at)])
      (define ref (run-ref r))
      (cond
        [(and ref (hash-ref kept ref #f) (not (hash-ref used ref #f)))
         (hash-set! used ref #t)
         (define old (hash-ref kept ref))
         (unless (same-run-content? old r) (update! W ref (lambda (it) (update-item it old r))))
         ref]
        [else (add! W "texts" (lambda (new-ref) (run-item template r new-ref gref s)))])))
  (for ([a (in-list O)] #:unless (hash-ref used (run-ref a) #f)) (delete! W (run-ref a)))
  (update! W gref (lambda (g) (set-children g refs))))

;; Several runs that became one: back to a single item, and the group goes.
(define (merge! W shape gref O r)
  (define keep (if (and (run-ref r) (findf (lambda (a) (equal? (run-ref a) (run-ref r))) O)) (run-ref r) (run-ref (car O))))
  (define keep-run (findf (lambda (a) (equal? (run-ref a) keep)) O))
  (case shape
    [(group)
     (define g (get W gref))
     (define parent-ref (or (ref-of (jref g "parent" #f)) "#/body"))
     (update! W keep (lambda (it) (jset (update-item it keep-run r) "parent" (ref-obj parent-ref))))
     (update! W parent-ref (lambda (p) (replace-child p gref keep)))
     (for ([a (in-list O)] #:unless (equal? (run-ref a) keep)) (delete! W (run-ref a)))
     (delete! W gref)]
    [else   ; absorbed: the host item takes the text back
     (define g (get W gref))
     (define host-ref (ref-of (jref g "parent" #f)))
     (update! W host-ref
              (lambda (it)
                (let* ([it (item-says it r)]
                       [it (set-children it (remove gref (children-refs it)))])
                  it)))
     (for ([a (in-list O)]) (delete! W (run-ref a)))
     (delete! W gref)]))

;; The host item says exactly what run `r` says (it said nothing).
(define (item-says it r)
  (let* ([it (set-text it (run-text r))]
         [it (set-format it (item->run it #f) r)]
         [it (if (run-link r) (jset it "hyperlink" (run-link r)) it)])
    it))

;; ---- finishing: arrays, deletions, references ----------------------------------------------------

(define (finish W)
  (define doc (ws-doc W))
  (define v (jdoc-value doc))
  (define deleted? (positive? (hash-count (ws-deleted W))))
  ;; array key -> (old-or-provisional index -> new index), only where something was deleted
  (define moves
    (for/hash ([k (in-list array-keys)])
      (define total (+ (vector-length (hash-ref (ws-vecs W) k)) (hash-ref (ws-added W) k 0)))
      (define table (make-vector total #f))
      (for/fold ([next 0]) ([i (in-range total)])
        (cond [(hash-ref (ws-deleted W) (format "#/~a/~a" k i) #f) next]
              [else (vector-set! table i next) (add1 next)]))
      (values k table)))
  (define (move ref)
    (define a (ref-array ref))
    (cond
      [(and a (hash-ref moves a #f))
       => (lambda (table) (let ([i (ref-index ref)])
                            (if (< i (vector-length table))
                                (let ([j (vector-ref table i)]) (if (and j (not (= i j))) (format "#/~a/~a" a j) ref))
                                ref)))]
      [else ref]))
  (define (fix x)
    (cond
      [(jobj? x)
       (jobj (for/list ([f (in-list (jobj-fields x))])
               (define k (car f))
               (define val (cdr f))
               (cond [(and (member k '("$ref" "self_ref")) (string? val)) (let ([r (move val)]) (cons k (if (eq? r val) val r)))]
                     [else (cons k (fix val))])))]
      [(list? x) (map fix x)]
      [else x]))
  (define new-arrays
    (for/list ([k (in-list array-keys)] #:when (or (jhas? v k) (positive? (hash-ref (ws-added W) k 0))))
      (define vec (hash-ref (ws-vecs W) k))
      (define total (+ (vector-length vec) (hash-ref (ws-added W) k 0)))
      (cons k (for/list ([i (in-range total)]
                         #:unless (hash-ref (ws-deleted W) (format "#/~a/~a" k i) #f))
                (define ref (format "#/~a/~a" k i))
                (hash-ref (ws-items W) ref (lambda () (vector-ref vec i)))))))
  (define tops   ; "body" and "furniture", when changed
    (for/list ([k (in-list '("body" "furniture"))] #:when (hash-ref (ws-items W) (string-append "#/" k) #f))
      (cons k (hash-ref (ws-items W) (string-append "#/" k)))))
  (define replaced
    (for/fold ([o v]) ([p (in-list (append new-arrays tops))]) (jset o (car p) (cdr p))))
  (define fixed (if deleted? (fix replaced) replaced))
  (struct-copy jdoc doc [value fixed]))

;; Docling's `_delete_items` on its own: the items at `refs` (and nothing else) removed, every
;; later reference renumbered, and the removed items dropped from their parents' children.
(define (delete-items base refs)
  (define W (make-ws base))
  (for ([r (in-list refs)])
    (define it (get W r))
    (define parent (and it (ref-of (jref it "parent" #f))))
    (when parent (update! W parent (lambda (p) (set-children p (remove r (children-refs p))))))
    (delete! W r))
  (finish W))

;; ---- checking the tree --------------------------------------------------------------------------

;; Problems in the document's references, as strings (empty when it is sound): a reference to
;; nothing, an item whose `self_ref` is not its position, a child that does not name its
;; parent, an item its parent does not list. What Docling's own loader would reject.
(define (tree-problems doc)
  (define v (jdoc-value doc))
  (define problems '())
  (define (problem! fmt . args) (set! problems (cons (apply format fmt args) problems)))
  (define vecs (for/hash ([k (in-list array-keys)]) (values k (list->vector (let ([a (jref v k '())]) (if (list? a) a '()))))))
  (define (lookup ref)
    (define a (ref-array ref))
    (cond [a (let ([vec (hash-ref vecs a #f)] [i (ref-index ref)])
               (and vec (< i (vector-length vec)) (vector-ref vec i)))]
          [(regexp-match #rx"^#/(body|furniture)$" ref) (let ([x (jref v (substring ref 2))]) (and (jobj? x) x))]
          [else #f]))
  (let walk ([x v] [path "#"])
    (cond
      [(jobj? x)
       (for ([f (in-list (jobj-fields x))])
         (if (and (equal? (car f) "$ref") (string? (cdr f)))
             (unless (lookup (cdr f)) (problem! "~a: ~a refers to nothing" path (cdr f)))
             (walk (cdr f) (string-append path "/" (car f)))))]
      [(list? x) (for ([y (in-list x)] [i (in-naturals)]) (walk y (format "~a/~a" path i)))]
      [else (void)]))
  (for* ([k (in-list array-keys)] [(it i) (in-indexed (hash-ref vecs k))])
    (define ref (format "#/~a/~a" k i))
    (unless (equal? (jref it "self_ref" #f) ref) (problem! "~a has self_ref ~s" ref (jref it "self_ref" #f)))
    (define parent (ref-of (jref it "parent" #f)))
    (define p (and parent (lookup parent)))
    (when (and p (not (member ref (children-refs p)))) (problem! "~a is not among the children of its parent ~a" ref parent))
    (for ([c (in-list (children-refs it))])
      (define ci (lookup c))
      (when (and ci (not (equal? (ref-of (jref ci "parent" #f)) ref)))
        (problem! "~a, a child of ~a, names ~s as its parent" c ref (ref-of (jref ci "parent" #f))))))
  (reverse problems))
