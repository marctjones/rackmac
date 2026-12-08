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
;;  - Structure (dl-structure). The blocks are a flat sequence; the tree is written back from it and from
;;    a `place` that the editor keeps on the blocks whose tree position it changed:
;;      * a block whose reference is not in the document is **new** (Enter). Its item is appended to
;;        the array; it is a child of `place-parent`, and takes over the children of the items in
;;        `place-inherits` (the item it was split from), so reading order is the page's order.
;;      * a block the page was rendered with (`#:shown`) that is no longer on the page is **gone**
;;        (Backspace merged it): its items are deleted, its comments go to the block that took
;;        its children (`place-inherits`), and any children nobody took are promoted into its parent.
;;      * the order of the sequence is the order of siblings (Move Up and Down): each parent's
;;        `children` is rewritten in the order its shown children first appear, hidden ones (page
;;        headers with furniture off) staying after the sibling they followed.
;;    A parent's `children` is touched only when its list differs, so a document with no structural
;;    edit is returned as it is.
;;  - A changed label sets the fields the new label carries and drops the old label's (`label-fields`).
;;
;;  - Comments (dl-comments-edit). A text block's `comments` are compared with the block as loaded, by the
;;    reference of each comment's text item. A comment whose reference is `new:comment:…` is added: a
;;    `comment_section` group (`notes` layer, last in the body's children, named `comment-N`) holding one
;;    text item with the "[author: …, time: …]: " prefix, and a reference to the group in the block's item.
;;    A loaded comment that is gone is removed from the item (and its group and text deleted, unless
;;    another item still lists it). A loaded comment whose text differs rewrites its text item's `text` and
;;    `orig`, keeping the prefix as it was read when author, initials and time did not change.
;;
;; Not done here: tables (dl-table-edit).
(require racket/list racket/string "json.rkt" "model.rkt")
(provide blocks->jdoc delete-items array-keys tree-problems (struct-out place))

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
;; entry/host: block key -> the item that stands for the block in its parent's children, and the
;; item that holds its label and children, when patching moved them (a group took an item's place).
(struct ws (doc vecs items added deleted entry host appended))

(define (make-ws doc)
  (define v (jdoc-value doc))
  (ws doc
      (for/hash ([k (in-list array-keys)]) (values k (list->vector (let ([a (jref v k '())]) (if (list? a) a '())))))
      (make-hash) (make-hash) (make-hash) (make-hash) (make-hash) (make-hash)))

(define (get W ref)
  (or (hash-ref (ws-items W) ref #f)
      (let ([a (ref-array ref)])
        (cond
          [a (let ([vec (hash-ref (ws-vecs W) a #f)] [i (ref-index ref)])
               (and vec (< i (vector-length vec)) (vector-ref vec i)))]
          [else (let ([x (jref (jdoc-value (ws-doc W)) (substring ref 2))]) (and (jobj? x) x))]))))   ; "#/body"

;; The item as the document had it, whatever has been changed since.
(define (get-base W ref)
  (define a (ref-array ref))
  (and a (let ([vec (hash-ref (ws-vecs W) a #f)] [i (ref-index ref)])
           (and vec (< i (vector-length vec)) (vector-ref vec i)))))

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

;; `base`: the loaded jdoc. `edited`: the blocks the editor holds, in order, each a block of `base`
;; (matched by `block-ref`) with the runs as edited, or a new block (a reference `base` does not
;; have, whose `places` entry says where it goes). `shown`: the references of the blocks the page
;; was rendered with (#f: all of `edited`, so nothing is gone); one of them missing from `edited`
;; is a block that was merged away. `places`: block reference -> `place`. Returns the new jdoc, or
;; `base` itself when nothing differs.
(define (blocks->jdoc base edited #:shown [shown #f] #:places [places (hash)])
  (define originals (original-blocks base))
  (define W (make-ws base))
  (define changed? #f)
  (define present (for/hash ([e (in-list edited)]) (values (block-ref e) #t)))
  (for ([e (in-list edited)] #:when (eq? (block-kind e) 'text))
    (define o (hash-ref originals (block-ref e) #f))
    (when (and o (not (equal? e o)))
      (set! changed? #t)
      (parameterize ([need-host? (takes-children? W places e)])
        (patch-block! W (block-ref e) o e)
        (patch-comments! W o e))))
  (define new-blocks
    (for/list ([e (in-list edited)] #:when (and (eq? (block-kind e) 'text) (not (hash-ref originals (block-ref e) #f)))) e))
  (define gone
    (if shown
        (for*/list ([r (in-list shown)] #:unless (hash-ref present r #f)
                    [o (in-value (hash-ref originals r #f))] #:when (and o (eq? (block-kind o) 'text)))
          o)
        '()))
  (define inheriting (for/list ([e (in-list edited)] #:when (let ([pl (hash-ref places (block-ref e) #f)])
                                                              (and pl (pair? (place-inherits pl)))))
                       e))
  (define reordered? (not (increasing? (for/list ([e (in-list edited)] #:when (hash-ref originals (block-ref e) #f))
                                         (hash-ref (original-index base) (block-ref e))))))
  (cond
    [(or (pair? new-blocks) (pair? gone) (pair? inheriting) reordered?)
     (restructure-tree! W originals edited places new-blocks gone)
     (protect-empty-hosts! W edited)
     (finish W)]
    [changed? (protect-empty-hosts! W edited) (finish W)]
    [else base]))

(define (increasing? xs) (or (null? xs) (null? (cdr xs)) (and (< (car xs) (cadr xs)) (increasing? (cdr xs)))))

;; Every block of the loaded document by reference, walked once per document (saving is asked for
;; often: backups), and its place in reading order.
(define original-cache (make-weak-hasheq))
(define (original-blocks base) (car (original-info base)))
(define (original-index base) (cdr (original-info base)))
(define (original-info base)
  (hash-ref! original-cache base
             (lambda ()
               (define bs (docling-blocks base #:furniture? #t #:invisible? #t))
               (cons (for/hash ([b (in-list bs)]) (values (block-ref b) b))
                     (for/hash ([b (in-list bs)] [i (in-naturals)]) (values (block-ref b) i))))))

;; Where a new block goes: `parent`, the reference of the item (or group, or "#/body") its item is
;; a child of, as the block it was split from had it; `inherits`, the references of the items whose
;; children it takes over (the block it was split from, and whatever that had taken over); `template`,
;; the reference of an item its fields (provenance, layer) are copied from; `absorbs`, the references
;; of the blocks merged into it, whose comments it takes. For a block that is in the document
;; already, only `inherits` and `absorbs` are read.
(struct place (parent inherits template absorbs) #:transparent)

;; Whether the block being patched takes over other items' children, so its item must be able to
;; hold them: not an inline group in an item's place, and not a plain paragraph made into one.
(define need-host? (make-parameter #f))
(define (takes-children? W places e)
  (define pl (hash-ref places (block-ref e) #f))
  (and pl (for/or ([r (in-list (place-inherits pl))]) (pair? (movable-kids W r)))))

(define (patch-block! W key o e)
  ;; a paragraph that is an inline group gets a host item when it gets a label of its own, or
  ;; children
  (define o* (if (and (group-ref? (block-ref o)) (or (label-differs? o e) (need-host?))) (wrap-group! W key o e) o))
  (define O (block-runs o*))
  (define E (block-runs e))
  (unless (group-ref? (block-ref o*)) (patch-fields! W o* e))
  (when (group-ref? (block-ref o*)) (unless (equal? (block-layer o*) (block-layer e)) (set-layer! W o* (block-layer e))))
  (cond
    [(and (= (length O) (length E)) (andmap (lambda (a b) (equal? (run-ref a) (run-ref b))) O E))
     (for ([a (in-list O)] [b (in-list E)])
       (unless (same-run-content? a b) (update! W (run-ref a) (lambda (it) (update-item it a b)))))]
    [else (restructure! W key o* e O E)]))

(define (label-differs? o e)
  (not (and (equal? (block-label o) (block-label e)) (equal? (block-level o) (block-level e))
            (equal? (block-marker o) (block-marker e)) (eq? (block-enumerated o) (block-enumerated e)))))

;; The fields a label carries beyond text and provenance (docling-core's item classes): a heading's
;; `level`, a list item's `enumerated` and `marker`, a code block's `code_language`. Leaving a
;; label takes its fields away; arriving at one adds them with the defaults docling-core uses.
(define (label-fields it label level marker enumerated)
  (let* ([it (if (equal? label "section_header") (jset it "level" (or level 1)) (jremove it "level"))]
         [it (if (equal? label "list_item")
                 (jset (jset it "enumerated" (and enumerated #t)) "marker" (or marker ""))
                 (jremove (jremove it "enumerated") "marker"))]
         [it (if (equal? label "code")
                 (if (jhas? it "code_language") it (jset it "code_language" "unknown"))
                 (jremove it "code_language"))])
    it))

(define (relabel-item it label level marker enumerated)
  (label-fields (jset it "label" label) label level marker enumerated))

;; The block's own fields, on its item: label (with what the label carries), heading level, list
;; marker and numbering, layer.
(define (patch-fields! W o e)
  (define ref (block-ref o))
  (define (change! key old new)
    (unless (equal? old new) (update! W ref (lambda (it) (if new (jset it key new) (jremove it key))))))
  (cond
    [(not (equal? (block-label o) (block-label e)))
     (update! W ref (lambda (it) (relabel-item it (block-label e) (block-level e) (block-marker e) (block-enumerated e))))]
    [else
     (change! "level" (block-level o) (block-level e))
     (change! "marker" (block-marker o) (block-marker e))
     (unless (eq? (block-enumerated o) (block-enumerated e))
       (update! W ref (lambda (it) (jset it "enumerated" (block-enumerated e)))))])
  (unless (equal? (block-layer o) (block-layer e)) (set-layer! W o (block-layer e))))

;; A layer change reaches the block's item and, when it is a paragraph of runs, its group and
;; their items.
(define (set-layer! W o layer)
  (define-values (shape gref) (shape-of W o))
  (for ([ref (in-list (remove-duplicates (append (list (block-ref o)) (if gref (list gref) '())
                                                 (if (eq? shape 'single) '() (map run-ref (block-runs o))))))]
        #:when (and ref (get W ref)))
    (update! W ref (lambda (it) (jset it "content_layer" layer)))))

;; An inline group that is a paragraph of its own gets a label: a host item takes its place in the
;; parent, holds the label and has the group as its first child (the shape the Word reader writes).
;; Returns the block as it now reads, its reference the host's.
(define (wrap-group! W key o e)
  (define gref (block-ref o))
  (define g (get W gref))
  (define parent-ref (or (ref-of (jref g "parent" #f)) "#/body"))
  (define first-run (and (pair? (block-runs o)) (run-ref (car (block-runs o))) (get W (run-ref (car (block-runs o))))))
  (define host-ref
    (add! W "texts"
          (lambda (ref)
            (relabel-item (jobj (list (cons "self_ref" ref) (cons "parent" (ref-obj parent-ref))
                                      (cons "children" (list (ref-obj gref)))
                                      (cons "content_layer" (jref g "content_layer" "body")) (cons "label" "text")
                                      (cons "prov" (if first-run (jref first-run "prov" '()) '()))
                                      (cons "orig" "") (cons "text" "")))
                          (block-label e) (block-level e) (block-marker e) (block-enumerated e)))))
  (update! W gref (lambda (x) (jset x "parent" (ref-obj host-ref))))
  (update! W parent-ref (lambda (p) (replace-child p gref host-ref)))
  (hash-set! (ws-entry W) key host-ref)
  (hash-set! (ws-host W) key host-ref)
  (struct-copy block o [ref host-ref] [label (block-label e)] [level (block-level e)]
               [marker (block-marker e)] [enumerated (block-enumerated e)]))

;; How the original block was stored: 'single (one text item), 'group (an inline group, whose
;; reference the block has), or 'absorbed (a text item with no text whose first child is an
;; inline group). Second value: the group's reference, or #f.
(define (shape-of W o)
  (define ref (block-ref o))
  (cond
    [(group-ref? ref) (values 'group ref)]
    [else
     (define g (absorbed-group W (get W ref)))
     (if g (values 'absorbed g) (values 'single #f))]))

;; The inline group that holds an item's text (the item says nothing and its first child is the
;; group), or #f.
(define (absorbed-group W it)
  (define kids (children-refs it))
  (and (equal? (jref it "text" "") "") (pair? kids) (group-ref? (car kids))
       (let ([x (get W (car kids))]) (and x (equal? (jref x "label" "") "inline")))
       (car kids)))

(define (restructure! W key o e O E)
  (define-values (shape gref) (shape-of W o))
  (define n (length E))
  (define m (length O))
  (case shape
    [(single)
     (cond
       [(< n 2)                      ; the one run, whatever its reference
        (when (pair? E) (update! W (block-ref o) (lambda (it) (update-item it (car O) (car E)))))]
       [else (split! W key o (car O) E)])]
    [else
     (if (and (= n 1) (>= m 2))
         (merge! W key shape gref O (car E) (block-label e))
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

;; The item a new text item copies its fields (provenance, layer) from: the item at `ref`, or, when that
;; is a group (a paragraph of several runs is an inline group), the group's first text item, since a
;; group's fields (`name`, no `orig` or `prov`) are not a text item's; default-text without either.
(define (text-template W ref)
  (define t (and ref (get W ref)))
  (cond
    [(not t) default-text]
    [(regexp-match? #rx"^#/groups/" ref)
     (or (for/first ([c (in-list (children-refs t))] #:when (regexp-match? #rx"^#/texts/" c)) (get W c))
         default-text)]
    [else t]))

(define default-text
  (jobj (list (cons "label" "text") (cons "prov" '()) (cons "orig" "") (cons "text" ""))))

(define (new-inline-group! W layer parent-ref children)
  (add! W "groups"
        (lambda (ref)
          (jobj (list (cons "self_ref" ref) (cons "parent" (ref-obj parent-ref))
                      (cons "children" (map ref-obj children))
                      (cons "content_layer" layer) (cons "name" "group") (cons "label" "inline"))))))

;; One item that becomes several runs.
(define (split! W key o run0 E)
  (define host-ref (block-ref o))
  (define host (get W host-ref))
  (define at (offsets E))
  (define plain? (and (equal? (jref host "label" "") "text") (null? (children-refs host)) (not (need-host?))))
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
     (update! W parent-ref (lambda (p) (replace-child p host-ref gref)))
     (hash-set! (ws-entry W) key gref)
     (hash-set! (ws-host W) key #f)]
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
(define (merge! W key shape gref O r label)
  (define keep (if (and (run-ref r) (findf (lambda (a) (equal? (run-ref a) (run-ref r))) O)) (run-ref r) (run-ref (car O))))
  (define keep-run (findf (lambda (a) (equal? (run-ref a) keep)) O))
  (case shape
    [(group)
     (define g (get W gref))
     (define parent-ref (or (ref-of (jref g "parent" #f)) "#/body"))
     ;; the paragraph's label was the group's ("text"); the item that stays may have been a run with its own
     (update! W keep (lambda (it) (let ([it (jset (update-item it keep-run r) "parent" (ref-obj parent-ref))])
                                    (if (equal? (jref it "label" "") label) it (jset it "label" label)))))
     (update! W parent-ref (lambda (p) (replace-child p gref keep)))
     (for ([a (in-list O)] #:unless (equal? (run-ref a) keep)) (delete! W (run-ref a)))
     (delete! W gref)
     (hash-set! (ws-entry W) key keep)
     (hash-set! (ws-host W) key keep)]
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

;; ---- structure: new blocks, gone blocks, children, order -----------------------------------------------

(define (entry-of W key) (hash-ref (ws-entry W) key key))
(define (host-of W key)
  (hash-ref (ws-host W) key (lambda () (and (not (group-ref? key)) (get W key) key))))

;; The children an item can give away: all of them but the inline group that holds its text. Whether
;; it holds one is as the document had it (an item whose text was edited to nothing still has its
;; children), and it is still the first child.
(define (movable-kids W r)
  (define it (and (not (group-ref? r)) (get W r)))
  (define was (or (get-base W r) it))
  (define g (and it (absorbed-group W was)))
  (cond [(not it) '()]
        [(and g (pair? (children-refs it)) (equal? g (car (children-refs it)))) (cdr (children-refs it))]
        [else (children-refs it)]))

(define (set-parent it parent-ref) (jset it "parent" (ref-obj parent-ref)))

(define (add-child! W parent-ref child)
  (hash-update! (ws-appended W) parent-ref (lambda (l) (append l (list child))) '())
  (update! W parent-ref (lambda (p) (let ([kids (children-refs p)]) (if (member child kids) p (set-children p (append kids (list child))))))))
(define (remove-child! W parent-ref child)
  (update! W parent-ref (lambda (p) (set-children p (remove child (children-refs p))))))

(define (restructure-tree! W originals edited places new-blocks gone)
  (define heir (make-hash))                       ; inherited reference -> the block key that took its children
  (define absorber (make-hash))                   ; merged-away reference -> the block key that took it in
  (for ([e (in-list edited)])
    (define pl (hash-ref places (block-ref e) #f))
    (when pl
      (for ([r (in-list (place-inherits pl))]) (hash-set! heir r (block-ref e)))
      (for ([r (in-list (place-absorbs pl))]) (hash-set! absorber r (block-ref e)))))
  ;; 1. the items of the new blocks, not yet in any parent
  (for ([e (in-list new-blocks)])
    (create-block! W (block-ref e) e (hash-ref places (block-ref e) (lambda () (place "#/body" '() #f '()))))
    (for ([c (in-list (block-comments e))] #:when (new-comment-ref? (comment-ref c)))
      (add-comment! W (entry-of W (block-ref e)) c)))
  ;; 2. a block that took over others' children
  (for ([e (in-list edited)])
    (define pl (hash-ref places (block-ref e) #f))
    (define h (and pl (host-of W (block-ref e))))
    (when (and h (get W h))
      (for* ([r (in-list (place-inherits pl))] [c (in-list (movable-kids W r))] #:unless (equal? r h))
        (remove-child! W r c)
        (update! W c (lambda (it) (set-parent it h)))
        (add-child! W h c))))
  ;; 3. the new blocks into their parents (a parent whose children were taken is its heir)
  (define (resolve p)
    (cond [(hash-ref heir p #f) => (lambda (key) (or (host-of W key) p))] [else p]))
  (for ([e (in-list new-blocks)])
    (define key (block-ref e))
    (define pl (hash-ref places key (lambda () (place "#/body" '() #f '()))))
    (define parent (let ([p (resolve (place-parent pl))]) (if (get W p) p "#/body")))
    (define en (entry-of W key))
    (update! W en (lambda (it) (set-parent it parent)))
    (add-child! W parent en))
  ;; 4. the blocks that are gone: their comments go with their children, leftover children go up
  (for ([o (in-list gone)])
    (delete-block! W o (hash-ref absorber (block-ref o) #f)))
  ;; 5. siblings in the order the page has them
  (reorder-children! W edited))

(define empty-run (run "" #f #f #f #f 'baseline #f #f))

;; The items for a new block: a host item (or, for a plain paragraph of several runs, an inline
;; group in the host's place) with the block's label, text, formatting and link, copied from the
;; template item for provenance and layer. Parent links are made by the caller.
(define (create-block! W key e pl)
  (define template (text-template W (place-template pl)))
  (define layer (block-layer e))
  (define base (jset template "content_layer" layer))
  (define E (block-runs e))
  (define n (length E))
  (define label (block-label e))
  (define kids? (for/or ([r (in-list (place-inherits pl))]) (pair? (movable-kids W r))))
  (define plain? (and (>= n 2) (equal? label "text") (not kids?)))
  (define (host-item ref run0)
    (define it (run-item base (or run0 empty-run) ref "#/body" 0))
    (define it* (if (and (not (jhas? template "formatting")) (not (run-formatted? (or run0 empty-run))))
                    (jremove it "formatting")
                    it))
    ;; a host of runs says nothing itself
    (relabel-item (if (>= n 2) (jremove (jremove (set-text it* "") "formatting") "hyperlink") it*)
                  label (block-level e) (block-marker e) (block-enumerated e)))
  (cond
    [(< n 2)
     (define ref (add! W "texts" (lambda (ref) (host-item ref (and (pair? E) (car E))))))
     (hash-set! (ws-entry W) key ref)
     (hash-set! (ws-host W) key ref)]
    [plain?
     (define gref (new-inline-group! W layer "#/body" '()))
     (define refs (for/list ([r (in-list E)] [s (in-list (offsets E))])
                    (add! W "texts" (lambda (ref) (run-item base r ref gref s)))))
     (update! W gref (lambda (g) (set-children g refs)))
     (hash-set! (ws-entry W) key gref)
     (hash-set! (ws-host W) key #f)]
    [else
     (define ref (add! W "texts" (lambda (ref) (host-item ref (car E)))))
     (define gref (new-inline-group! W layer ref '()))
     (define refs (for/list ([r (in-list E)] [s (in-list (offsets E))])
                    (add! W "texts" (lambda (rr) (run-item base r rr gref s)))))
     (update! W gref (lambda (g) (set-children g refs)))
     (update! W ref (lambda (it) (set-children it (list gref))))
     (hash-set! (ws-entry W) key ref)
     (hash-set! (ws-host W) key ref)]))

(define (run-formatted? r)
  (or (run-bold r) (run-italic r) (run-underline r) (run-strike r) (not (eq? (run-script r) 'baseline)) (and (run-link r) #t)))

;; ---- comments (dl-comments-edit) -----------------------------------------------------------------

;; The items that stand for block `o` as it was loaded: any of them may list the comments.
(define (block-items W o)
  (define-values (shape gref) (shape-of W o))
  (define ref (block-ref o))
  (case shape
    [(single) (list ref)]
    [(group) (cons gref (map run-ref (block-runs o)))]
    [else (list* ref gref (map run-ref (block-runs o)))]))

;; `o`'s comments set against `e`'s, by the reference of each comment's text item (a block merged
;; into `e` brings comments with references `o` never had; deleting that block moves them, so they
;; are not read here).
(define (patch-comments! W o e)
  (define oc (block-comments o))
  (define ec (block-comments e))
  (unless (equal? oc ec)
    (define key (block-ref o))
    (define old-by (for/hash ([c (in-list oc)]) (values (comment-ref c) c)))
    (define new-by (for/hash ([c (in-list ec)]) (values (comment-ref c) c)))
    (for ([c (in-list oc)] #:unless (hash-ref new-by (comment-ref c) #f))
      (remove-comment! W o c))
    (for ([c (in-list ec)])
      (define old (hash-ref old-by (comment-ref c) #f))
      (cond
        [old (unless (equal? old c) (edit-comment! W old c))]
        [(new-comment-ref? (comment-ref c))
         (add-comment! W (or (host-of W key) (entry-of W key)) c)]))))

(define (comment-item-text c)
  (format-comment-text (comment-author c) (comment-initials c) (comment-time c) (comment-text c)))

(define (add-comment! W host c)
  (define n (for/sum ([k (in-range (+ (vector-length (hash-ref (ws-vecs W) "groups")) (hash-ref (ws-added W) "groups" 0)))])
              (define g (get W (format "#/groups/~a" k)))
              (if (and g (equal? (jref g "label" "") "comment_section")) 1 0)))
  (define text (comment-item-text c))
  (define gref
    (add! W "groups"
          (lambda (ref) (jobj (list (cons "self_ref" ref) (cons "parent" (ref-obj "#/body")) (cons "children" '())
                                    (cons "content_layer" "notes") (cons "name" (format "comment-~a" n))
                                    (cons "label" "comment_section"))))))
  (define tref
    (add! W "texts"
          (lambda (ref) (jobj (list (cons "self_ref" ref) (cons "parent" (ref-obj gref)) (cons "children" '())
                                    (cons "content_layer" "notes") (cons "label" "text") (cons "prov" '())
                                    (cons "orig" text) (cons "text" text))))))
  (update! W gref (lambda (g) (set-children g (list tref))))
  (add-child! W "#/body" gref)
  (update! W host (lambda (it) (jset it "comments" (append (jref it "comments" '()) (list (ref-obj gref)))))))

(define (edit-comment! W old new)
  (define tref (comment-ref old))
  (when (get W tref)
    (update! W tref
             (lambda (it)
               (define cur (jref it "text" ""))
               (define body (comment-text old))
               (define same-head? (and (equal? (comment-author old) (comment-author new))
                                       (equal? (comment-initials old) (comment-initials new))
                                       (equal? (comment-time old) (comment-time new))))
               (define n (string-length cur))
               (define k (string-length body))
               (set-text it (if (and same-head? (>= n k) (string=? (substring cur (- n k)) body))
                                (string-append (substring cur 0 (- n k)) (comment-text new))
                                (comment-item-text new)))))))

;; Takes the comment whose text item is `c`'s out of block `o`'s items. A group of several comments
;; loses just that text; otherwise the reference goes, and the group and its text with it unless some
;; other item still lists it.
(define (remove-comment! W o c)
  (define tref (comment-ref c))
  (for* ([i (in-list (block-items W o))] #:when (get W i)
         [r (in-list (filter values (map ref-of (jref (get W i) "comments" '()))))]
         #:when (get W r))
    (define texts (if (group-ref? r) (children-refs (get W r)) (list r)))
    (when (member tref texts)
      (cond
        [(and (group-ref? r) (pair? (remove tref texts)))
         (remove-child! W r tref)
         (delete! W tref)]
        [else
         (update! W i (lambda (it) (jset it "comments" (filter (lambda (x) (not (equal? (ref-of x) r))) (jref it "comments" '())))))
         (unless (comment-listed? W r)
           (define parent (or (ref-of (jref (get W r) "parent" #f)) "#/body"))
           (when (group-ref? r) (for ([t (in-list texts)]) (when (get W t) (delete! W t))))
           (when (get W parent) (remove-child! W parent r))
           (delete! W r))]))))

;; Whether any item of the document (as it now is) lists `r` among its comments.
(define (comment-listed? W r)
  (for*/or ([k (in-list array-keys)]
            [i (in-range (+ (vector-length (hash-ref (ws-vecs W) k)) (hash-ref (ws-added W) k 0)))]
            [ref (in-value (format "#/~a/~a" k i))]
            #:unless (hash-ref (ws-deleted W) ref #f)
            [it (in-value (get W ref))]
            #:when it)
    (for/or ([x (in-list (jref it "comments" '()))]) (equal? (ref-of x) r))))

;; A block that is gone: its items are deleted. `heir`: the key of the block it was merged into, if
;; any. The comments on its items go to that block's host; children nobody took become children of
;; its parent.
(define (delete-block! W o heir)
  (define-values (shape gref) (shape-of W o))
  (define ref (block-ref o))
  (define items
    (case shape
      [(single) (list ref)]
      [(group) (cons gref (map run-ref (block-runs o)))]
      [else (list* ref gref (map run-ref (block-runs o)))]))
  (define parent (or (ref-of (jref (get W ref) "parent" #f)) "#/body"))
  (define h (and heir (host-of W heir)))
  (define comments
    (append* (for/list ([i (in-list items)] #:when (get W i)) (jref (get W i) "comments" '()))))
  (when (and h (pair? comments) (get W h))
    (update! W h (lambda (it) (jset it "comments" (append (jref it "comments" '()) comments)))))
  (for ([c (in-list (movable-kids W ref))])
    (update! W c (lambda (it) (set-parent it parent)))
    (add-child! W parent c))
  (remove-child! W parent ref)
  (for ([i (in-list items)]) (delete! W i)))

;; An item that says nothing and whose first child is an inline group is read as holding that group's
;; runs (the Word reader's shape). So a block with no text whose first child is a paragraph of its own
;; (an inline group) would be read as that paragraph: it gets a group of its own, with one empty run,
;; first among its children.
(define (protect-empty-hosts! W edited)
  (define blockset (for/hash ([e (in-list edited)]) (values (entry-of W (block-ref e)) #t)))
  (for ([e (in-list edited)] #:when (eq? (block-kind e) 'text))
    (define h (host-of W (block-ref e)))
    (define it (and h (get W h)))
    (when (and it (equal? (jref it "text" "") ""))
      (define kids (children-refs it))
      (when (and (pair? kids) (group-ref? (car kids)) (hash-ref blockset (car kids) #f)
                 (let ([g (get W (car kids))]) (and g (equal? (jref g "label" "") "inline"))))
        (define gref (new-inline-group! W (jref it "content_layer" "body") h '()))
        (define rref (add! W "texts" (lambda (ref) (run-item it (item->run it #f) ref gref 0))))
        (update! W gref (lambda (g) (set-children g (list rref))))
        (update! W h (lambda (x) (set-children x (cons gref kids))))))))

;; Each parent's `children`, in the order its shown children first appear in the sequence. A child
;; with no block under it (hidden furniture, a comment section, an emptied list) stays in front of the
;; sibling it preceded.
(define (reorder-children! W edited)
  (define index (make-hash))                      ; the item standing for a block -> its place in the sequence
  (for ([e (in-list edited)] [i (in-naturals)])
    (hash-set! index (entry-of W (block-ref e)) i))
  (define memo (make-hash))
  (define (first-index u)
    (hash-ref! memo u
               (lambda ()
                 (define own (hash-ref index u #f))
                 (define it (get W u))
                 (define below (if it (filter values (map first-index (children-refs it))) '()))
                 (define all (if own (cons own below) below))
                 (and (pair? all) (apply min all)))))
  ;; every ancestor of a block's item, itself first
  (define parents (make-hash))
  (for ([(en _) (in-hash index)])
    (let loop ([x en])
      (define it (get W x))
      (define p (and it (ref-of (jref it "parent" #f))))
      (when (and p (not (hash-ref parents p #f)))
        (hash-set! parents p #t)
        (loop p))))
  (for ([(k _) (in-hash parents)])
    (define it (get W k))
    (when it
      (define appended (hash-ref (ws-appended W) k '()))
      (define all-kids (children-refs it))
      ;; the inline group that holds an item's own text stays first
      (define own (and (pair? all-kids) (group-ref? (car all-kids)) (not (hash-ref index (car all-kids) #f))
                       (let ([g (get W (car all-kids))]) (and g (equal? (jref g "label" "") "inline")))
                       (car all-kids)))
      (define kids (if own (cdr all-kids) all-kids))
      (define ordered (let ([o (order-units (filter (lambda (c) (not (member c appended))) kids)
                                            (filter (lambda (c) (member c kids)) appended)
                                            first-index)])
                        (if own (cons own o) o)))
      (unless (equal? ordered all-kids)
        (update! W k (lambda (it) (set-children it ordered)))))))

;; `kids` with the ones that have a place in the sequence sorted by it, and `extras` (children that were
;; added, not in the document's list) among them by their place; the other children stay in front of the
;; sibling they preceded (or last, when none came after them). An added child never takes a hidden one
;; with it, so a new item is never put between hidden ones and the sibling they precede.
(define (order-units kids extras first-index)
  (let loop ([ks kids] [hidden '()] [units '()])    ; units: reversed list of lists (hidden... unit)
    (cond
      [(null? ks)
       ;; an added child with nothing of the page under it (an emptied list promoted out of a deleted item)
       ;; has no place to sort by: it goes last
       (define-values (placed unplaced) (partition first-index extras))
       (define all (append (reverse units) (map list placed)))
       (define sorted (sort all < #:key (lambda (u) (first-index (last u))) #:cache-keys? #t))
       (append (append* sorted) (reverse hidden) unplaced)]
      [(first-index (car ks)) (loop (cdr ks) '() (cons (append (reverse hidden) (list (car ks))) units))]
      [else (loop (cdr ks) (cons (car ks) hidden) units)])))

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
      ;; a list entry that names a deleted item (a float's `captions`, `footnotes` or `references`
      ;; once that item was merged away) goes with it, rather than pointing at nothing
      [(list? x) (map fix (filter (lambda (y) (not (deleted-ref? y))) x))]
      [else x]))
  (define (deleted-ref? y)
    (and (jobj? y) (let ([r (jref y "$ref" #f)]) (and (string? r) (hash-ref (ws-deleted W) r #f)))))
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
