#lang racket/base
;; Structural editing of a Docling page as plain data (docs/DOCLING-MODE-DESIGN.md §3 rules 3, 4, 6;
;; dl-structure): the page is a list of entries, one for each block in reading order, and every
;; command is a function from that list to a new one. The editor (docling-view.rkt) reads the page
;; into entries, applies one of these and writes the changed paragraphs back as one edit; the save
;; half (docling/sync.rkt) turns the entries into the file. Pure (no GUI), so both halves are
;; tested without a window.
;;
;; An entry is a block (docling/model.rkt) and a `place` (docling/sync.rkt) or #f. A block the
;; document has is matched by its reference; a block made here (Enter) has a reference of its own
;; that is not a `#/…` one, and a place saying where it goes. The place also records what a block
;; took over: the children of a block merged into it.
;;
;; Tree rules (§3 rule 7): nothing here re-parents a block by its label. The tree changes only where
;; a command says so: a split gives the new block the old one's parent, and the old one's children;
;; a merge gives the earlier block the later one's children; Move Up and Down swap siblings.
(require racket/list racket/string "json.rkt" "model.rkt" "sync.rkt" "markers.rkt")
(provide (struct-out entry) entries-blocks entries-places
         new-key? split-entry merge-entry mergeable? relabel-entry paragraph-types
         move-entry set-layer-entry entry-extent
         suggest-marker renumber-list list-numbered list-bulleted)

(struct entry (block place) #:transparent)

(define (entries-blocks es) (map entry-block es))
;; block reference -> place, for the entries that have one
(define (entries-places es)
  (for/hash ([e (in-list es)] #:when (entry-place e)) (values (block-ref (entry-block e)) (entry-place e))))

(define counter 0)
(define (fresh-key) (set! counter (add1 counter)) (format "new:~a" counter))
(define (new-key? ref) (and (string? ref) (regexp-match? #rx"^new:" ref)))

(define (ref-of x) (and (jobj? x) (jref x "$ref")))
(define (base-parent base ref)
  (define it (docling-item base ref))
  (or (and it (ref-of (jref it "parent" #f))) "#/body"))

;; ---- Enter -----------------------------------------------------------------------------------

;; The marker a new list item gets after one with `marker` (dl-lists): the next in its pattern when the
;; item is numbered ("3." -> "4.", "(b)" -> "(c)"), the same marker for a bullet. A suggestion only:
;; it is never applied to an item that exists.
(define (suggest-marker marker enumerated)
  (cond [(not (string? marker)) ""]
        [enumerated (next-marker marker)]
        [else marker]))

;; Whether some entry took over the children of the item `ref` (so it no longer has them).
(define (children-taken? es ref)
  (for/or ([x (in-list es)])
    (define pl (entry-place x))
    (and pl (member ref (place-inherits pl)) #t)))

;; Enter in entry `i`, at run `k`, offset `a` of its text. The first half stays the block (so does
;; its item); the second becomes a new block of the same label, the next sibling, which takes over
;; the first's children so the page's order is the tree's. A split at a boundary between runs does
;; not leave an empty run behind; a split at the very end of the last run leaves the new block one
;; empty run with that run's look, so typing goes on in it.
(define (split-entry base es i k a)
  (define e (list-ref es i))
  (define P (entry-block e))
  (define pl (entry-place e))
  (define runs (block-runs P))
  (define n (length runs))
  (define (cut-run r from to) (struct-copy run r [text (substring (run-text r) from to)]))
  (define (orphan r) (struct-copy run r [ref #f]))
  (define-values (head tail)
    (cond
      [(null? runs) (values '() '())]
      [else
       (define r (list-ref runs k))
       (define len (string-length (run-text r)))
       (cond
         [(and (= a len) (< k (sub1 n))) (values (take runs (add1 k)) (drop runs (add1 k)))]
         [(and (= a 0) (> k 0)) (values (take runs k) (drop runs k))]
         [else (values (append (take runs k) (list (cut-run r 0 a)))
                       (cons (cut-run r a len) (drop runs (add1 k))))])]))
  (define key (fresh-key))
  (define new? (new-key? (block-ref P)))
  (define held (if pl (place-inherits pl) '()))
  (define taken (if (or new? (children-taken? es (block-ref P))) held (cons (block-ref P) held)))
  (define template (if new? (and pl (place-template pl)) (block-ref P)))
  (define parent (if new? (if pl (place-parent pl) "#/body") (base-parent base (block-ref P))))
  (define Q (struct-copy block P [ref key] [runs (map orphan tail)] [comments '()]
                         [marker (and (block-marker P) (suggest-marker (block-marker P) (block-enumerated P)))]))
  (define P* (struct-copy block P [runs head]))
  (append (take es i)
          (list (entry P* (cond [(and pl new?) (place (place-parent pl) '() (place-template pl) (place-absorbs pl))]
                                [(and pl (pair? (place-absorbs pl))) (place #f '() #f (place-absorbs pl))]
                                [else #f]))
                (entry Q (place parent taken template '())))
          (drop es (add1 i))))

;; ---- Backspace at the start of a paragraph -----------------------------------------------------

(define text-labels '("text" "paragraph"))

;; May entry `i` be merged into the one before it: both text, in the same layer, with labels that
;; mean the same (equal, or both plain text).
(define (mergeable? es i)
  (and (> i 0)
       (let ([P (entry-block (list-ref es (sub1 i)))] [Q (entry-block (list-ref es i))])
         (and (eq? (block-kind P) 'text) (eq? (block-kind Q) 'text)
              (equal? (block-layer P) (block-layer Q))
              (or (and (equal? (block-label P) (block-label Q)) (equal? (block-level P) (block-level Q)))
                  (and (member (block-label P) text-labels) (member (block-label Q) text-labels)
                       #t))))))

;; Entry `i` merged into the one before it: the text follows without a break (the last run of the
;; first and the first run of the second are one run, in the first's look), the second's other runs
;; follow with their looks, and the first takes the second's children and comments. Returns the new
;; entries and the length of the first block's text before the merge (where the caret goes).
(define (merge-entry es i)
  (define pe (list-ref es (sub1 i)))
  (define qe (list-ref es i))
  (define P (entry-block pe))
  (define Q (entry-block qe))
  (define pruns (block-runs P))
  (define qruns (map (lambda (r) (struct-copy run r [ref #f])) (block-runs Q)))
  (define runs
    (cond [(null? pruns) qruns]
          [(null? qruns) pruns]
          [else (append (drop-right pruns 1)
                        (list (struct-copy run (last pruns) [text (string-append (run-text (last pruns)) (run-text (car qruns)))]))
                        (cdr qruns))]))
  (define before (+ (apply + (map (lambda (r) (string-length (run-text r))) pruns)) (max 0 (sub1 (length pruns)))))
  (define ppl (entry-place pe))
  (define qpl (entry-place qe))
  (define taken (append (if ppl (place-inherits ppl) '())
                        (if (or (new-key? (block-ref Q)) (children-taken? es (block-ref Q))) '() (list (block-ref Q)))
                        (if qpl (place-inherits qpl) '())))
  (define absorbed (append (if ppl (place-absorbs ppl) '())
                           (if (new-key? (block-ref Q)) '() (list (block-ref Q)))
                           (if qpl (place-absorbs qpl) '())))
  (define P* (struct-copy block P [runs runs] [comments (append (block-comments P) (block-comments Q))]))
  (define pl* (if (new-key? (block-ref P))
                  (place (place-parent ppl) taken (place-template ppl) absorbed)
                  (place #f taken #f absorbed)))
  (values (append (take es (sub1 i)) (list (entry P* pl*)) (drop es (add1 i))) before))

;; ---- Paragraph Type ----------------------------------------------------------------------------

;; Office names for the labels Docling has, with the heading level where there is one.
(define paragraph-types
  '(("Title" "title" #f) ("Heading 1" "section_header" 1) ("Heading 2" "section_header" 2)
    ("Heading 3" "section_header" 3) ("Heading 4" "section_header" 4) ("Heading 5" "section_header" 5)
    ("Heading 6" "section_header" 6) ("Text" "text" #f) ("List Item" "list_item" #f) ("Code" "code" #f)
    ("Formula" "formula" #f) ("Caption" "caption" #f) ("Footnote" "footnote" #f)
    ("Checkbox" "checkbox_unselected" #f)))

;; Entry `i` as `label` (and `level`, for a heading): a list item arrives with no marker and not
;; numbered until the list commands say otherwise, and what the old label carried goes.
(define (relabel-entry es i label level)
  (define e (list-ref es i))
  (define b (entry-block e))
  (define b*
    (cond
      [(and (equal? (block-label b) label) (equal? (block-level b) level)) b]
      [else
       (struct-copy block b [label label] [level (and (equal? label "section_header") (or level 1))]
                    [marker (and (equal? label "list_item") (if (equal? (block-label b) "list_item") (block-marker b) ""))]
                    [enumerated (and (equal? label "list_item") (equal? (block-label b) "list_item") (block-enumerated b))])]))
  (list-set es i (entry b* (entry-place e))))

;; ---- layers ------------------------------------------------------------------------------------

(define (set-layer-entry es i layer)
  (define e (list-ref es i))
  (list-set es i (entry (struct-copy block (entry-block e) [layer layer]) (entry-place e))))

;; ---- Move Up and Move Down -----------------------------------------------------------------------

;; The entries' tree: for each entry, the ids from its nearest parent up to the root, where an id
;; is the reference of an item or group of the document or the key of a new block. A parent whose
;; children a block took over (a merge, a split) is that block.
(define (ancestry base es)
  (define heir (make-hash))
  (for ([e (in-list es)] #:when (entry-place e))
    (for ([r (in-list (place-inherits (entry-place e)))]) (hash-set! heir r (block-ref (entry-block e)))))
  (define places (entries-places es))
  (define (resolve p) (hash-ref heir p p))
  (define (parent-id id)
    (cond [(hash-ref places id #f) => (lambda (pl) (if (new-key? id) (resolve (place-parent pl)) (resolve (base-parent base id))))]
          [(equal? id "#/body") #f]
          [(equal? id "#/furniture") #f]
          [else (resolve (base-parent base id))]))
  (define memo (make-hash))
  (define (chain id)
    (hash-ref! memo id (lambda () (let ([p (parent-id id)]) (if p (cons p (chain p)) '())))))
  chain)

;; The entries that make up the subtree of entry `i` (itself and the entries below it): the range
;; `[i, end)`.
(define (entry-extent base es i)
  (define chain (ancestry base es))
  (define key (block-ref (entry-block (list-ref es i))))
  (let loop ([j (add1 i)])
    (if (and (< j (length es)) (member key (chain (block-ref (entry-block (list-ref es j))))))
        (loop (add1 j))
        j)))

;; Entry `i` and its subtree swapped with the sibling before it (dir -1) or after it (dir +1),
;; the sibling's subtree going with it; the same list when there is none. A sibling is a block or
;; a group (a list) under the same parent. Returns the new entries and the new index of entry `i`.
(define (move-entry base es i dir)
  (define chain (ancestry base es))
  (define (key-at j) (block-ref (entry-block (list-ref es j))))
  (define (path j) (cons (key-at j) (chain (key-at j))))
  (define par (car (chain (key-at i))))
  (define end (entry-extent base es i))
  (define (unit-of j)         ; the child of `par` that entry j is in or below, or #f
    (let loop ([p (path j)])
      (cond [(or (null? p) (null? (cdr p))) #f]
            [(equal? (cadr p) par) (car p)]
            [else (loop (cdr p))])))
  (define (extent-of u from step)    ; the entries of unit u next to `from`, in direction step
    (let loop ([j from] [acc '()])
      (if (and (>= j 0) (< j (length es)) (member u (path j)))
          (loop (+ j step) (cons j acc))
          acc)))
  (cond
    [(< dir 0)
     (define u (and (> i 0) (unit-of (sub1 i))))
     (cond
       [(not u) (values es i)]
       [else
        (define js (extent-of u (sub1 i) -1))     ; ascending
        (define start (car js))
        (values (append (take es start) (take (drop es i) (- end i)) (take (drop es start) (- i start)) (drop es end))
                start)])]
    [else
     (define u (and (< end (length es)) (unit-of end)))
     (cond
       [(not u) (values es i)]
       [else
        (define js (reverse (extent-of u end 1)))     ; ascending
        (define stop (add1 (last js)))
        (values (append (take es i) (take (drop es end) (- stop end)) (take (drop es i) (- end i)) (drop es stop))
                (+ i (- stop end)))])]))

;; ---- lists (dl-lists) --------------------------------------------------------------------------------

(define (list-item? e) (let ([b (entry-block e)]) (and (eq? (block-kind b) 'text) (equal? (block-label b) "list_item"))))
(define (key-at es j) (block-ref (entry-block (list-ref es j))))

;; The list entry `i` is in: the indices of the list items under the same parent (a list group,
;; or whatever holds them), in order. Items of a list under one of these items are another list.
(define (list-members base es i)
  (define chain (ancestry base es))
  (define (parent-of j) (let ([c (chain (key-at es j))]) (and (pair? c) (car c))))
  (define par (parent-of i))
  (for/list ([e (in-list es)] [j (in-naturals)] #:when (and (list-item? e) (equal? (parent-of j) par))) j))

(define (set-marker e marker enumerated)
  (entry (struct-copy block (entry-block e) [marker marker] [enumerated enumerated]) (entry-place e)))

;; Renumber List: the numbered items of the list entry `i` is in count again, from the number the
;; first starts at, in its pattern ("1." "(a)" "iv)"); bullets in the same list are left as they are,
;; and so is every other list. The same entries when there is nothing to change.
(define (renumber-list base es i)
  (define members (list-members base es i))
  (define numbered (filter (lambda (j) (block-enumerated (entry-block (list-ref es j)))) members))
  (cond
    [(null? numbered) es]
    [else
     (define firsts (map (lambda (j) (or (block-marker (entry-block (list-ref es j))) "")) numbered))
     (define markers (renumber-markers (car firsts) (length numbered) (ormap roman? firsts)))
     (for/fold ([es es]) ([j (in-list numbered)] [m (in-list markers)])
       (define e (list-ref es j))
       (if (equal? (block-marker (entry-block e)) m) es (list-set es j (set-marker e m #t))))]))

;; Make the item numbered: the next number after the numbered item before it in its list, or 1.
(define (list-numbered base es i)
  (define e (list-ref es i))
  (cond
    [(or (not (list-item? e)) (block-enumerated (entry-block e))) es]
    [else
     (define before (for/last ([j (in-list (list-members base es i))] #:when (and (< j i) (block-enumerated (entry-block (list-ref es j))))) j))
     (list-set es i (set-marker e (if before (next-marker (or (block-marker (entry-block (list-ref es before))) "")) "1.") #t))]))

;; Make the item a bullet: the bullet the list's other bullets use, or none.
(define (list-bulleted base es i)
  (define e (list-ref es i))
  (cond
    [(or (not (list-item? e)) (not (block-enumerated (entry-block e)))) es]
    [else
     (define bullet (for/last ([j (in-list (list-members base es i))]
                               #:when (let ([b (entry-block (list-ref es j))]) (and (not (block-enumerated b)) (block-marker b) (not (equal? (block-marker b) "")))))
                      (block-marker (entry-block (list-ref es j)))))
     (list-set es i (set-marker e (or bullet "") #f))]))
