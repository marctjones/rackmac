#lang racket/base
;; The flowing-text model's data (rackmac#730; design "Format libraries, shared models, one editor per
;; model", layer 2). A document is immutable: blocks in a tree, inline content in the text blocks, and
;; three layers beside the tree (annotations, revisions, metadata). Every node has an id unique within
;; its document, not globally, so a document can be copied whole into another one (a slide's text
;; frame, #740) without renumbering.
;;
;; Blocks:
;;   text blocks  para (a paragraph whose role is a doc-style.rkt role: body, heading-1 ... heading-6,
;;                caption, footnote ...), item (a list item: role, bullet or ordered, level, task
;;                state), code (an info string such as a language). Their content is inlines.
;;   containers   blockquote and note (a footnote's body) hold blocks; a table holds rows, a row
;;                cells, a cell blocks.
;;   leaves       image (an opaque reference the image component fills in, #746), page-break, and
;;                island: a part of the file the model does not understand, kept whole for put.
;;
;; Inlines are runs (text with marks) and atoms (one position each: a footnote reference, a field, an
;; inline image, a line break). Marks are an immutable hash from a symbol to a value other than #f.
;; Comment and revision ranges are marks too ('comment: the sorted ids of the annotations over the
;; text, 'revision: the id of a revision), so an edit carries them with the text and an inverse puts
;; them back exactly; the records they point at live in the document's layers.
;;
;; Content is kept normal: no empty run, no two neighbouring runs with equal marks. Two documents
;; with the same content are then equal?, which is what the inverse law compares.
(require racket/list racket/match racket/contract/base)

(provide
 (struct-out flow-doc)
 (struct-out para) (struct-out item) (struct-out code)
 (struct-out blockquote) (struct-out note) (struct-out table) (struct-out row) (struct-out cell)
 (struct-out image) (struct-out page-break) (struct-out island)
 (struct-out run) (struct-out atom)
 (struct-out flow-annotation) (struct-out flow-reply) (struct-out flow-revision)
 node-id? marks? inline? block? text-block? flow-node? container?
 (contract-out
  [flow-roles (listof symbol?)]
  [heading-level (-> symbol? (or/c #f (integer-in 1 6)))]
  [empty-flow-doc flow-doc?]
  [make-flow-doc (->* ((listof block?))
                      (#:notes (listof note?) #:annotations (hash/c node-id? flow-annotation? #:immutable #t)
                       #:revisions (hash/c node-id? flow-revision? #:immutable #t)
                       #:meta (hash/c symbol? any/c #:immutable #t))
                      flow-doc?)]
  [flow-doc-problems (-> flow-doc? (listof string?))]
  [no-marks marks?]
  [node-id (-> flow-node? node-id?)]
  [node-attrs (-> flow-node? (hash/c symbol? any/c #:immutable #t))]
  [node-children (-> flow-node? (or/c #f list?))]
  [node-with-children (-> flow-node? list? flow-node?)]
  [text-block-content (-> text-block? (listof inline?))]
  [text-block-with-content (-> text-block? (listof inline?) text-block?)]
  [text-block-shell (-> text-block? node-id? text-block?)]
  [normalize-inlines (-> (listof inline?) (listof inline?))]
  [inlines-normal? (-> (listof inline?) boolean?)]
  [inline-length (-> inline? exact-nonnegative-integer?)]
  [inlines-length (-> (listof inline?) exact-nonnegative-integer?)]
  [inline-marks (-> inline? marks?)]
  [inline-with-marks (-> inline? marks? inline?)]
  [split-inlines (-> (listof inline?) exact-nonnegative-integer? (values (listof inline?) (listof inline?)))]
  [slice-inlines (-> (listof inline?) exact-nonnegative-integer? exact-nonnegative-integer? (listof inline?))]
  [marks-at (-> (listof inline?) exact-nonnegative-integer? marks?)]
  [inlines-plain (-> (listof inline?) string?)]))

;; ---- ids, marks, attrs ------------------------------------------------------------------------------

(define (node-id? v) (exact-nonnegative-integer? v))

(define no-marks (hasheq))
(define (marks? v)
  (and (hash? v) (immutable? v) (hash-eq? v)
       (for/and ([(k x) (in-hash v)]) (and (symbol? k) x #t))))

;; The roles of rackmac/doc-style.rkt a paragraph or item may carry: what a paragraph is, not how the
;; view spaces it (doc-style's under-heading and list are the view's). A format's own style name goes in
;; the block's attrs. The model requires nothing of rackmac/, so a core test checks each role here has
;; an entry in the style sheet.
(define flow-roles
  '(body heading-1 heading-2 heading-3 heading-4 heading-5 heading-6 caption footnote furniture))

(define (heading-level role)
  (case role
    [(heading-1) 1] [(heading-2) 2] [(heading-3) 3] [(heading-4) 4] [(heading-5) 5] [(heading-6) 6]
    [else #f]))

;; ---- inlines ----------------------------------------------------------------------------------------

;; text: a non-empty string in normal content. marks: marks?.
(struct run (text marks) #:transparent)
;; kind: 'footnote-ref (value: the note's id), 'field (value: the field's code, any value), 'image
;; (value: an image reference), 'break (a line break), or a format's own symbol. text: what it shows
;; in flow-text (a field's result, a footnote's label). It takes one position in its block.
(struct atom (kind value text marks) #:transparent)

(define (inline? v) (or (run? v) (atom? v)))
(define (inline-length i) (if (run? i) (string-length (run-text i)) 1))
(define (inlines-length is) (for/sum ([i (in-list is)]) (inline-length i)))
(define (inline-marks i) (if (run? i) (run-marks i) (atom-marks i)))
(define (inline-with-marks i m) (if (run? i) (run (run-text i) m) (struct-copy atom i [marks m])))

;; Merges neighbouring runs with equal marks and drops empty runs.
(define (normalize-inlines is)
  (let loop ([is is] [acc '()])
    (match is
      ['() (reverse acc)]
      [(cons (run "" _) rest) (loop rest acc)]
      [(cons (run t m) rest)
       (match acc
         [(cons (run t0 (== m)) acc*) (loop rest (cons (run (string-append t0 t) m) acc*))]
         [_ (loop rest (cons (run t m) acc))])]
      [(cons a rest) (loop rest (cons a acc))])))

(define (inlines-normal? is) (equal? is (normalize-inlines is)))

;; Splits content at offset n (0 <= n <= length): (values before after), each normal when is was.
(define (split-inlines is n)
  (let loop ([is is] [n n] [acc '()])
    (cond
      [(zero? n) (values (reverse acc) is)]
      [(null? is) (raise-argument-error 'split-inlines "an offset within the content" n)]
      [else
       (define i (car is))
       (define len (inline-length i))
       (cond
         [(<= len n) (loop (cdr is) (- n len) (cons i acc))]
         [else ; inside a run
          (define t (run-text i))
          (values (reverse (cons (run (substring t 0 n) (run-marks i)) acc))
                  (cons (run (substring t n) (run-marks i)) (cdr is)))])])))

(define (slice-inlines is start end)
  (define-values (_ tail) (split-inlines is start))
  (define-values (mid __) (split-inlines tail (- end start)))
  mid)

;; The marks text typed at offset n takes: those of the position before it, else after it, else none.
(define (marks-at is n)
  (define-values (before after) (split-inlines is n))
  (cond [(pair? before) (inline-marks (last before))]
        [(pair? after) (inline-marks (car after))]
        [else no-marks]))

;; Content as plain text: a run's text, an atom as U+FFFC, so offsets match positions.
(define (inlines-plain is)
  (apply string-append (for/list ([i (in-list is)]) (if (run? i) (run-text i) "\uFFFC"))))

;; ---- blocks -----------------------------------------------------------------------------------------

;; Every node: id (node-id?) and attrs, an immutable hasheq of a format's extras the model carries
;; but does not read (a .docx paragraph's property reference, a block-level revision's id).
(struct para (id attrs role content) #:transparent)
;; kind: 'bullet or 'ordered. level: from 0. task: #f (not a task) or a state symbol ('open, 'done ...).
(struct item (id attrs role kind level task content) #:transparent)
;; info: a string, such as a language name, "" for none.
(struct code (id attrs info content) #:transparent)
(struct blockquote (id attrs children) #:transparent)
(struct note (id attrs children) #:transparent)
(struct table (id attrs rows) #:transparent)
(struct row (id attrs cells) #:transparent)
;; colspan, rowspan: from 1.
(struct cell (id attrs colspan rowspan children) #:transparent)
;; ref: an image reference, opaque here (#746 defines it). alt, title: strings.
(struct image (id attrs ref alt title) #:transparent)
;; kind: 'page, 'column or 'section.
(struct page-break (id attrs kind) #:transparent)
;; kind: a symbol naming what it is. summary: a sentence the editor shows in its place. payload: the
;; format's own node, given back to put untouched.
(struct island (id attrs kind summary payload) #:transparent)

(define (text-block? v) (or (para? v) (item? v) (code? v)))
(define (block? v)
  (or (text-block? v) (blockquote? v) (table? v) (image? v) (page-break? v) (island? v)))
(define (flow-node? v) (or (block? v) (note? v) (row? v) (cell? v)))
;; A node whose children are blocks.
(define (container? v) (or (blockquote? v) (note? v) (cell? v)))

(define (node-id n)
  (match n
    [(para id _ _ _) id] [(item id _ _ _ _ _ _) id] [(code id _ _ _) id]
    [(blockquote id _ _) id] [(note id _ _) id] [(table id _ _) id] [(row id _ _) id]
    [(cell id _ _ _ _) id] [(image id _ _ _ _) id] [(page-break id _ _) id] [(island id _ _ _ _) id]))

(define (node-attrs n)
  (match n
    [(para _ a _ _) a] [(item _ a _ _ _ _ _) a] [(code _ a _ _) a]
    [(blockquote _ a _) a] [(note _ a _) a] [(table _ a _) a] [(row _ a _) a]
    [(cell _ a _ _ _) a] [(image _ a _ _ _) a] [(page-break _ a _) a] [(island _ a _ _ _) a]))

;; The node's child nodes (blocks, rows or cells), or #f for a text block or a leaf.
(define (node-children n)
  (match n
    [(blockquote _ _ cs) cs] [(note _ _ cs) cs] [(cell _ _ _ _ cs) cs]
    [(table _ _ rs) rs] [(row _ _ cs) cs]
    [_ #f]))

(define (node-with-children n cs)
  (match n
    [(? blockquote?) (struct-copy blockquote n [children cs])]
    [(? note?) (struct-copy note n [children cs])]
    [(? cell?) (struct-copy cell n [children cs])]
    [(? table?) (struct-copy table n [rows cs])]
    [(? row?) (struct-copy row n [cells cs])]
    [_ (raise-argument-error 'node-with-children "a node with children" n)]))

(define (text-block-content b)
  (match b [(para _ _ _ c) c] [(item _ _ _ _ _ _ c) c] [(code _ _ _ c) c]))

(define (text-block-with-content b c)
  (match b
    [(? para?) (struct-copy para b [content c])]
    [(? item?) (struct-copy item b [content c])]
    [(? code?) (struct-copy code b [content c])]))

;; The block with a new id and no content: what Return makes after it, and what join keeps of the
;; second block so that splitting again gives it back.
(define (text-block-shell b id)
  (match b
    [(? para?) (struct-copy para b [id id] [content '()])]
    [(? item?) (struct-copy item b [id id] [content '()])]
    [(? code?) (struct-copy code b [id id] [content '()])]))

;; ---- layers -----------------------------------------------------------------------------------------

;; The fields of rackmac/annotations.rkt's annotation, without its anchor: the range is the runs whose
;; 'comment mark holds this id. kind: 'comment or 'suggestion. replacement: a suggestion's new text, or
;; #f. state: 'open, 'resolved or 'outdated. time: seconds or #f. detail: a string or #f. outcome: #f,
;; 'accepted or 'rejected.
(struct flow-annotation (id kind author time text replacement state replies detail outcome) #:transparent)
(struct flow-reply (author time text) #:transparent)
;; kind: 'insert, 'delete, 'move-from, 'move-to or 'format. detail: for 'format, what it was before
;; (the old marks or the old block); else #f. The text it covers is the runs whose 'revision mark is
;; this id, or blocks whose attrs' 'revision is.
(struct flow-revision (id kind author time detail) #:transparent)

;; ---- the document -----------------------------------------------------------------------------------

;; blocks: the body. notes: footnote and endnote bodies, referred to by atoms of kind 'footnote-ref.
;; annotations, revisions: immutable hashes from an id to the record. meta: an immutable hasheq.
(struct flow-doc (blocks notes annotations revisions meta) #:transparent)

(define empty-flow-doc (flow-doc '() '() (hash) (hash) (hasheq)))

(define (make-flow-doc blocks #:notes [notes '()] #:annotations [anns (hash)]
                       #:revisions [revs (hash)] #:meta [meta (hasheq)])
  (define d (flow-doc blocks notes anns revs meta))
  (define problems (flow-doc-problems d))
  (unless (null? problems)
    (raise-arguments-error 'make-flow-doc (car problems) "problems" problems))
  d)

;; What is wrong with a document, as sentences: duplicate ids, content that is not normal, marks that
;; are not marks, a table holding something other than rows, a row something other than cells. The
;; empty list for a good document. Operations keep a good document good (the property tests check it).
(define (flow-doc-problems d)
  (define seen (make-hasheqv))
  (define problems '())
  (define (problem! fmt . args) (set! problems (cons (apply format fmt args) problems)))
  (define (walk n)
    (define id (node-id n))
    (when (hash-ref seen id #f) (problem! "id ~a is used twice" id))
    (hash-set! seen id #t)
    (when (and (or (para? n) (item? n)) (not (memq (if (para? n) (para-role n) (item-role n)) flow-roles)))
      (problem! "block ~a's role is not one of flow-roles" id))
    (cond
      [(text-block? n)
       (define c (text-block-content n))
       (unless (inlines-normal? c) (problem! "block ~a's content is not normal" id))
       (for ([i (in-list c)] #:unless (marks? (inline-marks i)))
         (problem! "block ~a has marks that are not a hasheq of symbols to values" id))]
      [(table? n) (for ([r (in-list (table-rows n))] #:unless (row? r)) (problem! "table ~a holds a non-row" id))]
      [(row? n) (for ([c (in-list (row-cells n))] #:unless (cell? c)) (problem! "row ~a holds a non-cell" id))]
      [(container? n) (for ([c (in-list (node-children n))] #:unless (block? c))
                        (problem! "~a holds a non-block" id))])
    (for ([c (in-list (or (node-children n) '()))]) (walk c)))
  (for ([b (in-list (flow-doc-blocks d))])
    (if (block? b) (walk b) (problem! "the body holds a non-block: ~e" b)))
  (for ([n (in-list (flow-doc-notes d))])
    (if (note? n) (walk n) (problem! "the notes hold a non-note: ~e" n)))
  (reverse problems))

(module+ test
  (require rackunit)
  (define bold (hasheq 'bold #t))
  (check-equal? (normalize-inlines (list (run "a" no-marks) (run "" bold) (run "b" no-marks) (run "c" bold)))
                (list (run "ab" no-marks) (run "c" bold)))
  (define-values (l r) (split-inlines (list (run "abc" no-marks) (atom 'break #f "" no-marks) (run "d" bold)) 2))
  (check-equal? l (list (run "ab" no-marks)))
  (check-equal? r (list (run "c" no-marks) (atom 'break #f "" no-marks) (run "d" bold)))
  (check-equal? (marks-at (list (run "ab" bold)) 0) bold)
  (check-equal? (inlines-plain (list (run "a" no-marks) (atom 'break #f "" no-marks))) "a\uFFFC")
  (check-exn #rx"id 1 is used twice"
             (lambda () (make-flow-doc (list (para 1 (hasheq) 'body '()) (para 1 (hasheq) 'body '())))))
  (check-equal? (heading-level 'heading-3) 3)
  (check-false (heading-level 'body)))
