#lang racket/base
;; A document's structure as a state field (docs/TEXT-ENGINE-DESIGN.md §4.5, step S2, #555). Pure: no
;; GUI. The text stays plain characters; its structure (headings, sections, paragraphs, later a CSV's
;; records and fields) is the tree a **structure provider** gives for the tab's Language, held in an
;; immutable field updated in `apply-transaction` with the others. So every state, an undone or redone
;; one included, carries the structure of its own text, and a snapshot can be read from any thread.
;;
;; ---- the provider interface ----------------------------------------------------------------------
;;
;;   (make-structure-provider name #:parse parse #:update update #:root root #:kind kind #:range range
;;                            #:children children [#:outline outline] [#:make-memo make-memo])
;;     parse     (memo text) -> tree                    the initial parse; text is a rackmac-text text
;;     update    (memo old-tree old-text new-text changes) -> (values tree structure-report)
;;               changes: the transaction's change set (old-text -> new-text), several ranges possible.
;;               old-tree is whatever tree the field held for old-text: an older state's (an undo
;;               branch, a second view), never "the provider's last parse".
;;     root      tree -> node                           the whole document's node
;;     kind      node -> symbol                         'document 'paragraph 'heading 'list ...
;;     range     node -> (cons from to)                 its characters in the text the tree describes
;;     children  node -> (listof node)                  in text order, inside the node's range
;;     outline   tree -> (listof structure-heading)     headings, in order; default none
;;     make-memo () -> any                              a cache for one document (one per state lineage:
;;               made when the field starts or the provider changes, shared by every later state of
;;               it). Touched only by parse and update, on the thread that applies transactions.
;;   Trees and nodes must be immutable and root/kind/range/children/outline pure reads of them, so a
;;   worker may call them on a snapshot's structure (Markdown's provider computes its outline in
;;   update, on the owning thread, since a heading's plain text needs its lazy inline parse).
;;
;;   (struct structure-report (ranges structure-changed? detail))
;;     ranges              sorted, disjoint (from . to) in the new text: what may look different now
;;     structure-changed?  #f when the node sequence is the old one shifted (an edit inside a leaf)
;;     detail              the provider's own report (Markdown's change-report), or #f
;;   A report describes ONE transaction; a reader that skips states must treat the change as total.
;;
;; ---- the registry and the field --------------------------------------------------------------------
;;
;;   (register-structure-provider! lang provider)  a Language's provider (as headings.rkt registers
;;               headings providers); undone with the extension that registered it.
;;   (structure-provider-for lang)  the provider of lang or its nearest ancestor: an entry here, else
;;               the Language's own `#:structure` (mode.rkt); paragraphs when none has one (owner,
;;               2026-12-13). #f lang -> paragraphs.
;;   structure-field, registered for every plain-text engine state (D0's registry, priority 100); it
;;               starts with paragraphs. structure-install.rkt switches an engine tab's state to its
;;               Language's provider with `structure-provider-transaction`.
;;   (state-structure s) -> structure: structure-provider, -tree, -last-report, -text (what it describes).
;;   Queries (S3 wraps these with contracts): structure-root, structure-node-kind/-range/-children,
;;   structure-at (the innermost node holding a position, then its parents), structure-outline.
(require racket/list racket/string
         "../text-lib.rkt" "engine-extensions.rkt"
         (only-in "../mode.rkt" mode-chain mode-name mode-structure)
         (only-in "../owner.rkt" register-undo!)
         (prefix-in md: "../markdown-lib.rkt"))
(provide make-structure-provider structure-provider? structure-provider-name
         (struct-out structure-report) (struct-out structure-heading) (struct-out para-node)
         full-structure-report
         register-structure-provider! structure-provider-for
         paragraph-structure-provider markdown-structure-provider
         structure-field structure-extension structure-provider-effect structure-provider-transaction
         structure-reparse-effect structure-reparse-transaction
         state-structure state-has-structure?
         structure? structure-provider structure-tree structure-last-report structure-text
         structure-root structure-node-kind structure-node-range structure-node-children
         structure-at structure-outline
         fresh-structure-tree)

;; ---- providers ------------------------------------------------------------------------------------

(struct provider (name parse update root kind range children outline make-memo))
(define (structure-provider? v) (provider? v))
(define (structure-provider-name p) (provider-name p))

(define (make-structure-provider name #:parse parse #:update update #:root root #:kind kind #:range range
                                 #:children children #:outline [outline (lambda (tree) '())]
                                 #:make-memo [make-memo (lambda () #f)])
  (unless (symbol? name) (raise-argument-error 'make-structure-provider "symbol?" name))
  (for ([p (list parse update root kind range children outline make-memo)])
    (unless (procedure? p) (raise-argument-error 'make-structure-provider "procedure?" p)))
  (provider name parse update root kind range children outline make-memo))

(struct structure-report (ranges structure-changed? detail) #:transparent)
;; level: 1.. ; from/to: the heading's characters; text: its plain text (markup stripped)
(struct structure-heading (level from to text) #:transparent)

(define (full-structure-report len [detail #f])
  (structure-report (if (> len 0) (list (cons 0 len)) '()) #t detail))
(define no-change-report (structure-report '() #f #f))

;; ---- the registry, keyed by Language ----------------------------------------------------------------

(define registry (make-hasheq))   ; Language name -> provider

(define (register-structure-provider! lang p)
  (unless (symbol? lang) (raise-argument-error 'register-structure-provider! "symbol?" lang))
  (unless (provider? p) (raise-argument-error 'register-structure-provider! "structure-provider?" p))
  (define old (hash-ref registry lang #f))
  (hash-set! registry lang p)
  (register-undo! 'structure-provider
                  (lambda () (if old (hash-set! registry lang old) (hash-remove! registry lang)))))

(define (structure-provider-for lang)
  (or (and lang
           (for/or ([m (in-list (mode-chain lang))])
             (or (hash-ref registry (mode-name m) #f)
                 (let ([p (mode-structure m)]) (and (provider? p) p)))))
      paragraph-structure-provider))

;; ---- paragraphs: blank-line blocks ----------------------------------------------------------------
;; A paragraph is a run of lines holding something other than spaces, tabs and carriage returns; its
;; range runs from its first line's start to its last line's end (the line break after it, \r\n or \n,
;; is outside). Lines are split at \n only, as the rope splits them. The root is the
;; whole text. Every Language without a provider of its own gets this.

(struct para-node (kind from to children) #:transparent)

;; The paragraphs of s, as (from . to) in order.
(define (paragraph-spans s)
  (define len (string-length s))
  (let loop ([i 0] [start #f] [last-end #f] [acc '()])
    (cond
      [(>= i len) (reverse (if start (cons (cons start last-end) acc) acc))]
      [else
       (define eol (let find ([j i]) (if (or (= j len) (char=? (string-ref s j) #\newline)) j (find (add1 j)))))
       (define blank? (for/and ([j (in-range i eol)]) (memv (string-ref s j) '(#\space #\tab #\return))))
       ;; a line's end: before its line break, and before a carriage return ending it
       (define end (if (and (> eol i) (char=? (string-ref s (sub1 eol)) #\return)) (sub1 eol) eol))
       (cond
         [blank? (loop (add1 eol) #f #f (if start (cons (cons start last-end) acc) acc))]
         [else (loop (add1 eol) (or start i) end acc)])])))

(define (spans->tree spans len)
  (para-node 'document 0 len (for/list ([sp (in-list spans)]) (para-node 'paragraph (car sp) (cdr sp) '()))))

(define (para-parse memo t)
  (spans->tree (paragraph-spans (text->string t)) (text-length t)))

;; Only the paragraphs near the change are scanned again, from a slice of the new text. A paragraph
;; with a line between its last line and the first change's line keeps its place: the line after a
;; paragraph is blank (paragraphs are maximal) and the change does not reach it. Likewise a paragraph
;; starting more than a line after the last change's line keeps its characters, shifted. The scan
;; runs from the blank line after the last kept paragraph before the change to the blank line before
;; the first kept one after it. Report: the rescanned paragraphs and the inserted text; the structure
;; changed unless the rescanned paragraphs are the old ones, mapped through the change.
(define (para-update memo old-tree old-text new-text cs)
  (define reps (changes-replacements cs))
  (cond
    [(null? reps) (values old-tree no-change-report)]
    [else
     (define es (car (first reps)))
     (define ee (cadr (last reps)))
     (define old-len (text-length old-text))
     (define new-len (text-length new-text))
     (define delta (- new-len old-len))
     (define es-line-start (text-line->offset old-text (text-offset->line old-text es)))
     ;; the start of the line after the last change's line (past the end when there is none); not
     ;; text-line-end, which stops before a \r
     (define ee-line (text-offset->line old-text ee))
     (define ee-next (if (< ee-line (text-line-count old-text)) (text-line->offset old-text (add1 ee-line)) (add1 old-len)))
     (define old (para-node-children old-tree))
     ;; prefix: kept paragraphs before the change, in order; rest: the others
     (define-values (prefix-rev rest)
       (let loop ([o old] [acc '()])
         ;; the next line starts at to + 1 after a \n, at to + 2 after \r\n (to is before the \r)
         (if (and (pair? o)
                  (let ([to (para-node-to (car o))])
                    (or (< (+ 2 to) es-line-start)
                        (and (< (+ 1 to) es-line-start) (char=? (text-char-ref old-text to) #\newline)))))
             (loop (cdr o) (cons (car o) acc))
             (values acc o))))
     ;; mid-old: rescanned; suffix: kept after the change (old offsets)
     (define-values (mid-old suffix)
       (let loop ([o rest] [acc '()])
         (if (and (pair? o) (not (> (para-node-from (car o)) ee-next)))
             (loop (cdr o) (cons (car o) acc))
             (values (reverse acc) o))))
     ;; the start of the (blank) line after the last kept paragraph
     (define scan-from
       (if (null? prefix-rev)
           0
           (text-line->offset old-text (add1 (text-offset->line old-text (para-node-to (car prefix-rev)))))))
     (define scan-to (if (null? suffix) new-len (+ delta (sub1 (para-node-from (car suffix))))))
     (define mid-new
       (for/list ([sp (in-list (paragraph-spans (text-ref-string new-text scan-from scan-to)))])
         (para-node 'paragraph (+ scan-from (car sp)) (+ scan-from (cdr sp)) '())))
     (define shifted
       (for/list ([n (in-list suffix)])
         (para-node 'paragraph (+ delta (para-node-from n)) (+ delta (para-node-to n)) '())))
     (define new-tree (para-node 'document 0 new-len (append (reverse prefix-rev) mid-new shifted)))
     (define ins-from (changes-map-pos cs es #:side 'before))
     (define ins-to (changes-map-pos cs ee #:side 'after))
     (define from (apply min ins-from (map para-node-from mid-new)))
     (define to (apply max ins-to (map para-node-to mid-new)))
     (define same?
       (and (= (length mid-old) (length mid-new))
            (for/and ([o (in-list mid-old)] [n (in-list mid-new)])
              (and (= (changes-map-pos cs (para-node-from o) #:side 'before) (para-node-from n))
                   (= (changes-map-pos cs (para-node-to o) #:side 'after) (para-node-to n))))))
     (values new-tree
             (structure-report (if (< from to) (list (cons from to)) '()) (not same?) #f))]))

(define paragraph-structure-provider
  (make-structure-provider 'paragraphs
                           #:parse para-parse #:update para-update
                           #:root values #:kind para-node-kind
                           #:range (lambda (n) (cons (para-node-from n) (para-node-to n)))
                           #:children para-node-children))

;; ---- Markdown: rackmac-markdown's pure reparse (S1) --------------------------------------------------
;; The tree is the parse and its outline. One memo per document (§4.5 item 3): content-keyed, so a hit
;; is right whichever state asks. The outline is made here, on the thread applying the transaction,
;; because a heading's plain text forces its lazy inline parse, which writes to the memo; a worker then
;; reads only immutable block-level fields and the outline.

(struct md-tree (doc outline))

(define (md-outline doc)
  ;; Top-level headings only, as headings.rkt and the Outline commands see them (#413).
  (for/list ([b (in-list (md:document-children doc))] #:when (md:heading? b))
    (structure-heading (md:heading-level b) (md:block-start b) (md:block-end b)
                       (string-trim (md-inlines->text (md:block-inlines b))))))

;; The visible text of inlines (headings.rkt's inlines->text).
(define (md-inlines->text xs) (apply string-append (map md-inline->text xs)))
(define (md-inline->text x)
  (cond
    [(md:text? x) (md:text-value x)]
    [(md:code-span? x) (md:code-span-value x)]
    [(or (md:soft-break? x) (md:hard-break? x)) " "]
    [(md:emph? x) (md-inlines->text (md:emph-children x))]
    [(md:strong? x) (md-inlines->text (md:strong-children x))]
    [(md:strike? x) (md-inlines->text (md:strike-children x))]
    [(md:link? x) (md-inlines->text (md:link-children x))]
    [(md:image? x) (md-inlines->text (md:image-children x))]
    [(md:wiki-link? x) (or (md:wiki-link-alias x) (md:wiki-link-target x))]
    [(md:tag? x) (string-append "#" (md:tag-name x))]
    ;; a date's span includes its keyword ("due 2026-09-30"), so both are its visible text
    [(md:date-ref? x) (if (md:date-ref-keyword x)
                          (string-append (md:date-ref-keyword x) " " (md:date-ref-date x))
                          (md:date-ref-date x))]
    [else ""]))

(define (md-parse memo t)
  (define s (text->string t))
  (define-values (doc rep) (md:reparse #f "" s (md:edit 0 0 s) memo))
  (md-tree doc (md-outline doc)))

(define (md-update memo old-tree old-text new-text cs)
  (define old-doc (md-tree-doc old-tree))
  (define old-s (md:document-text old-doc))
  (define reps (changes-replacements cs))
  ;; the new string from the old one and the replacements: one copy into a string made at its
  ;; size, much cheaper than reading the rope (F1: half the cost of building it with substring and
  ;; string-append, which copy everything twice)
  (define new-s
    (let ([new-s (make-string (text-length new-text))])
      (let loop ([rs reps] [at 0] [to 0])
        (cond
          [(null? rs) (string-copy! new-s to old-s at) new-s]
          [else
           (define r (car rs))
           (string-copy! new-s to old-s at (car r))
           (define to* (+ to (- (car r) at)))
           (string-copy! new-s to* (caddr r))
           (loop (cdr rs) (cadr r) (+ to* (string-length (caddr r))))]))))
  (define e (md:covering-edit (for/list ([r (in-list reps)]) (md:edit (car r) (cadr r) (caddr r))) new-s))
  (define-values (doc rep) (md:reparse old-doc old-s new-s e memo))
  (values (md-tree doc (md-outline-after (md-tree-outline old-tree) doc rep cs (md:edit-start e) (md:edit-end e)))
          (structure-report (md:change-report-ranges rep) (md:change-report-structure-changed? rep) rep)))

;; The old outline, shifted, when no top-level heading can have changed: the block sequence is the
;; old one, the reference definitions too, no heading's inlines changed, and the change [es, ee]
;; touches no heading. Otherwise made again (a heading's inline parse is a memo hit when unchanged).
(define (md-outline-after old doc rep cs es ee)
  (if (and (not (md:change-report-structure-changed? rep))
           (not (md:change-report-refmap-changed? rep))
           (not (ormap md:heading? (md:change-report-inline-changed rep)))
           (for/and ([h (in-list old)]) (or (< (structure-heading-to h) es) (> (structure-heading-from h) ee))))
      (for/list ([h (in-list old)])
        (if (< (structure-heading-to h) es)
            h
            (struct-copy structure-heading h
                         [from (changes-map-pos cs (structure-heading-from h) #:side 'after)]
                         [to (changes-map-pos cs (structure-heading-to h) #:side 'after)])))
      (md-outline doc)))

(define (md-kind b)
  (cond
    [(md:document? b) 'document] [(md:heading? b) 'heading] [(md:paragraph? b) 'paragraph]
    [(md:list-block? b) 'list] [(md:list-item? b) 'list-item] [(md:block-quote? b) 'block-quote]
    [(md:code-block? b) 'code-block] [(md:html-block? b) 'html-block]
    [(md:thematic-break? b) 'thematic-break] [(md:link-ref-def? b) 'link-reference-definition]
    [(md:table? b) 'table] [(md:table-cell? b) 'table-cell] [(md:front-matter? b) 'front-matter]
    [else 'block]))

(define (md-children b)
  (cond
    [(md:document? b) (md:document-children b)]
    [(md:block-quote? b) (md:block-quote-children b)]
    [(md:list-block? b) (md:list-block-children b)]
    [(md:list-item? b) (md:list-item-children b)]
    [(md:table? b) (append (md:table-head b) (apply append (md:table-rows b)))]
    [else '()]))

(define markdown-structure-provider
  (make-structure-provider 'markdown
                           #:parse md-parse #:update md-update
                           #:root md-tree-doc #:kind md-kind
                           #:range (lambda (b) (cons (md:block-start b) (md:block-end b)))
                           #:children md-children
                           #:outline md-tree-outline
                           #:make-memo (lambda () (md:make-parse-memo #:extensions md:all-extensions))))

(register-structure-provider! 'markdown-mode markdown-structure-provider)

;; ---- the field ------------------------------------------------------------------------------------

;; provider, its memo for this document, the tree, the last update's report, and the text the tree
;; describes (a rope: persistent, so holding it costs nothing; the next update's old text).
(struct structure (provider memo tree last-report text))

(define (build p t)
  (define memo ((provider-make-memo p)))
  (structure p memo ((provider-parse p) memo t) (full-structure-report (text-length t)) t))

;; value: a structure provider. The field parses the text again with it, in a new memo.
(define structure-provider-effect (effect-type 'structure-provider))
;; Parses the text again with the provider it has, in a new memo: what a provider reads at its
;; memo's making changed (Markdown's heading keywords, a setting). The value is ignored.
(define structure-reparse-effect (effect-type 'structure-reparse))

(define structure-field
  (state-field 'structure
               #:init (lambda (s) (build paragraph-structure-provider (editor-state-text s)))
               #:update
               (lambda (v tr s)
                 (define p (for/last ([e (in-list (transaction-effects tr))]
                                      #:when (effect-of? e structure-provider-effect))
                             (effect-value e)))
                 (define t (editor-state-text s))
                 (define reparse? (for/or ([e (in-list (transaction-effects tr))]) (effect-of? e structure-reparse-effect)))
                 (cond
                   [(and p (not (eq? p (structure-provider v)))) (build p t)]
                   [reparse? (build (structure-provider v) t)]
                   [(not (transaction-doc-changed? tr))
                    (if (eq? (structure-last-report v) no-change-report)
                        v
                        (struct-copy structure v [last-report no-change-report]))]
                   [else
                    (define pv (structure-provider v))
                    (define-values (tree rep)
                      ((provider-update pv) (structure-memo v) (structure-tree v) (structure-text v) t
                                            (transaction-changes tr)))
                    (structure pv (structure-memo v) tree rep t)]))))

(define structure-extension structure-field)
(register-engine-extension! 'plain-text 'structure structure-extension #:priority 100)

;; A transaction that switches the state to provider p (no change to the text: no undo step).
(define (structure-provider-transaction s p)
  (make-transaction s #:effects (list (effect structure-provider-effect p))))
;; A transaction that parses s's text again with its provider (no change to the text: no undo step).
(define (structure-reparse-transaction s)
  (make-transaction s #:effects (list (effect structure-reparse-effect #t))))

(define (state-has-structure? s)
  (with-handlers ([exn:fail? (lambda (e) #f)]) (state-field-ref s structure-field) #t))
(define (state-structure s) (state-field-ref s structure-field))

;; A fresh parse of text t with p, for tests and checks: the tree the field must hold for t.
(define (fresh-structure-tree p t) ((provider-parse p) ((provider-make-memo p)) t))

;; ---- queries ----------------------------------------------------------------------------------------

(define (structure-root st) ((provider-root (structure-provider st)) (structure-tree st)))
(define (structure-node-kind st n) ((provider-kind (structure-provider st)) n))
(define (structure-node-range st n) ((provider-range (structure-provider st)) n))
(define (structure-node-children st n) ((provider-children (structure-provider st)) n))
(define (structure-outline st) ((provider-outline (structure-provider st)) (structure-tree st)))

;; The nodes holding position pos, innermost first, the root last. A child holds pos when
;; from <= pos < to, or pos = to (a caret just after a node's last character is in it) when no
;; sibling starts there.
;;
;; A node with many children (a long note's document, a CSV's records) is searched by bisection over
;; a vector of its children's ranges, built once per node and kept while the node lives (trees are
;; immutable, so a node's children never change). The vector is made only when the children are in
;; order and do not overlap; otherwise, and for short lists, the walk is linear. Both give the same
;; node (tests/structure-at-search-test.rkt).
(define (structure-at st pos)
  (define p (structure-provider st))
  (define range (provider-range p))
  (define children (provider-children p))
  (let loop ([n (structure-root st)] [acc '()])
    (define kids (children n))
    (define next
      (if (and (pair? kids) (>= (length-at-least kids bisect-threshold) bisect-threshold))
          (let ([index (child-index n kids range)])
            (if index (bisect-child index pos) (linear-child kids range pos)))
          (linear-child kids range pos)))
    (if next (loop next (cons n acc)) (cons n acc))))

(define (linear-child kids range pos)
  (or (for/first ([k (in-list kids)] #:when (let ([r (range k)]) (and (<= (car r) pos) (< pos (cdr r))))) k)
      (for/first ([k (in-list kids)] #:when (= pos (cdr (range k)))) k)))

(define bisect-threshold 32)

;; how many of lst's first `limit` elements exist (no full length walk for a short check)
(define (length-at-least lst limit)
  (let loop ([l lst] [i 0]) (if (or (null? l) (= i limit)) i (loop (cdr l) (add1 i)))))

;; node -> (vector kids froms tos); 'linear when the children are out of order or overlap; 'seen after
;; the first search. The index is built on a node's second search: a provider that makes its nodes on
;; demand (CSV's) gives a new node each time and keeps the linear walk, which stops at the match,
;; instead of paying for an index of every child on every call.
(define child-indexes (make-ephemeron-hasheq))

(define (child-index n kids range)
  (define v (hash-ref child-indexes n #f))
  (cond
    [(vector? v) v]
    [(eq? v 'seen)
     (define built (build-child-index kids range))
     (hash-set! child-indexes n built)
     (and (vector? built) built)]
    [(not v) (hash-set! child-indexes n 'seen) #f]
    [else #f]))

(define (build-child-index kids range)
  (define count (length kids))
  (define ks (make-vector count))
  (define froms (make-vector count))
  (define tos (make-vector count))
  (let loop ([l kids] [i 0] [last-to -inf.0])
    (cond
      [(null? l) (vector ks froms tos)]
      [else
       (define r (range (car l)))
       (define from (car r))
       (define to (cdr r))
       (cond
         [(or (< from last-to) (< to from)) 'linear]
         [else
          (vector-set! ks i (car l))
          (vector-set! froms i from)
          (vector-set! tos i to)
          (loop (cdr l) (add1 i) to)])])))

;; The linear walk's answer, from the index: the child with from <= pos < to, else the first child
;; whose to is pos. Children are in order and disjoint, so only the last child starting at or before
;; pos can hold pos; the children ending at pos sit just before it.
(define (bisect-child index pos)
  (define ks (vector-ref index 0))
  (define froms (vector-ref index 1))
  (define tos (vector-ref index 2))
  ;; last i with froms[i] <= pos, or -1
  (define i
    (let search ([lo 0] [hi (vector-length froms)])
      (if (= lo hi)
          (sub1 lo)
          (let ([mid (quotient (+ lo hi) 2)])
            (if (<= (vector-ref froms mid) pos) (search (add1 mid) hi) (search lo mid))))))
  (cond
    [(< i 0) #f]
    [(< pos (vector-ref tos i)) (vector-ref ks i)]
    [else
     ;; the first child ending at pos: walk back over the children that end at or after pos
     (let back ([j i] [found #f])
       (cond
         [(or (< j 0) (< (vector-ref tos j) pos)) (and found (vector-ref ks found))]
         [(= (vector-ref tos j) pos) (back (sub1 j) j)]
         [else (back (sub1 j) found)]))]))
