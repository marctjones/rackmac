#lang racket/base
;; What makes a Docling page editable (docs/DOCLING-MODE-DESIGN.md §3, §4), in the text engine (F5+F5b,
;; PLAN-2026-12-13 "Finishing the engine"): the page is an engine document whose state holds the
;; rendering's text and, in its `docling-page` field (text-engine/docling-page.rkt), the units that
;; text%'s snips used to be:
;;
;;  - an **item head** starts every paragraph: one placeholder character carrying the block as it was
;;    read (its label, level, marker, layer, depth, and the first run's formatting). It draws the list
;;    marker or checkbox, so those are decoration and not text. Changing a label is an edit of the state,
;;    one undo step.
;;  - a **join** stands where Docling's serializers put the space between the runs of an inline group:
;;    a space that carries the run that follows it, so Find and Copy read the words with their space.
;;  - a **break** is a line break inside an item's text (code blocks, poems, Word's soft returns): one
;;    position, drawn as ↵, read as "\n", so a paragraph stays one line of the page and one item.
;;
;; So a paragraph is [head] run-0-text ([join] run-text)* and a run is the text between two of these (a
;; break is part of a run's text). `editor-blocks` reads the state back into `block`s (docling/model.rkt)
;; for the save half (docling/sync.rkt), and the view's styles are derived from the same units, so
;; nothing is kept beside them.
;;
;; The guard (text-engine/docling-page.rkt's filter): typing and deleting stay inside the text of a text
;; paragraph; heads, joins, line breaks and every other kind of paragraph (tables, pictures, page lines)
;; cannot be touched except by the page's own edits (`page-edit!`, `page-reset!`), the structure commands.
;;
;; Paragraphs are numbered from 0, as text%'s were: paragraph p is the state's line p + 1. The page's
;; text ends with a line break, so its last paragraph is the empty one after it, with no head.
(require racket/class racket/list racket/string
         "text-lib.rkt" "docling/model.rkt" "docling/structure.rkt" "docling/floats.rkt"
         "text-engine/docling-page.rkt" "text-engine/docling-kinds.rkt" "text-engine/docling-document.rkt"
         (only-in "text-engine/view.rkt" doc-dispatch! shared-doc-state)
         (only-in "text-engine/document.rkt" engine-document-of))
(provide (struct-out hd) head-glyph marker-text
         paragraph-info paragraph-runs paragraph-has-head?
         editor-blocks editor-entries page-entries docling-shown-in?
         empty-run single-paragraph-text
         ;; the page as positions (the engine document's state)
         page-document page-state last-paragraph paragraph-start paragraph-end position-paragraph
         page-text page-length page-selection page-set-selection! page-units-on
         page-edit! page-reset! page-set-opts! page-opts)

(define empty-run (run "" #f #f #f #f 'baseline #f #f))

;; ---- the page as positions ------------------------------------------------------------------------

(define (page-document b) (let ([d (engine-document-of b)]) (and (is-a? d docling-document%) d)))
(define (page-state b) (let ([d (page-document b)]) (and d (send d get-state))))
(define (state-text b) (editor-state-text (page-state b)))

(define (last-paragraph b) (sub1 (text-line-count (state-text b))))
(define (clamp-line t p) (max 1 (min (add1 p) (text-line-count t))))
(define (paragraph-start b p) (let ([t (state-text b)]) (text-line->offset t (clamp-line t p))))
(define (paragraph-end b p) (let ([t (state-text b)]) (text-line-end t (clamp-line t p))))
(define (position-paragraph b pos)
  (define t (state-text b))
  (sub1 (text-offset->line t (max 0 (min pos (text-length t))))))
(define (page-length b) (text-length (state-text b)))

;; The text from s to e as the item holds it: a break reads as its character.
(define (page-text b s e)
  (define st (page-state b))
  (define t (editor-state-text st))
  (define e* (max 0 (min e (text-length t))))
  (define s* (max 0 (min s e*)))
  (define str (string-copy (text-ref-string t s* e*)))
  (for ([d (in-list (decorations-in (state-page-units st) s* (max e* (add1 s*))))]
        #:when (and (dl-break? (decoration-spec d)) (<= s* (decoration-from d)) (< (decoration-from d) e*)))
    (string-set! str (- (decoration-from d) s*) (dl-break-ch (decoration-spec d))))
  str)

(define (page-selection b)
  (define d (page-document b))
  (values (send d get-start-position) (send d get-end-position)))
(define (page-set-selection! b s [e s]) (send (page-document b) set-position s e))

;; The units on paragraph p, as decorations in text order.
(define (page-units-on b p)
  (units-on-line (state-page-units (page-state b)) (paragraph-start b p) (paragraph-end b p)))

;; ---- the page's own edits ---------------------------------------------------------------------------

;; One transaction, one undo step: `edits` (list from to string) in the state's coordinates now, sorted
;; and apart; `units` (list from to unit) in the new text's coordinates. The selection maps through the
;; edits unless given as (cons s e) in the new text. #t when it applied.
(define (page-edit! b edits #:units [units '()] #:selection [sel #f] #:event [event 'docling])
  (define d (page-document b))
  (define s (send d get-state))
  ;; Units alone (a paragraph's type or look changed, its words not) are an edit too: the history
  ;; records only changed text, so the first unit's character is written over with itself.
  (define edits* (if (and (null? edits) (pair? units))
                     (let ([at (car (car units))])
                       (list (list at (add1 at) (text-ref-string (editor-state-text s) at (add1 at)))))
                     edits))
  (define cs (changes (editor-state-length s) edits*))
  (define m (selection-main (editor-state-selection s)))
  (define (mp p) (changes-map-pos cs p #:side 'after))
  (define tr (make-transaction s #:changes cs
                               #:selection (if sel (selection-single (car sel) (cdr sel))
                                               (selection-single (mp (sel-range-anchor m)) (mp (sel-range-head m))))
                               #:effects (list (effect page-effect (list 'add units)))
                               #:annotations (list (cons user-event-annotation event))))
  (and (doc-dispatch! (send d get-shared-doc) tr) #t))

;; The page rendered again: the whole text replaced by `text`, with `units` and `opts`, outside undo
;; (the history starts again, as text%'s rendering did). The caret at the start.
(define (page-reset! b text units opts)
  (define d (page-document b))
  (define s (send d get-state))
  (doc-dispatch! (send d get-shared-doc)
                 (make-transaction s #:changes (changes (editor-state-length s) (list (list 0 (editor-state-length s) text)))
                                   #:selection (selection-cursor 0)
                                   #:effects (list (effect page-effect (list 'reset units opts)))
                                   #:annotations (list (cons add-to-history-annotation #f))))
  (send d note-saved!)
  (send d set-modified #f))

;; Structure on or off, Check Conversion's marks: what the page draws, no text, no undo step.
(define (page-set-opts! b opts)
  (define d (page-document b))
  (doc-dispatch! (send d get-shared-doc) (make-transaction (send d get-state) #:effects (list (effect page-effect (list 'opts opts))))))
(define (page-opts b) (state-page-opts (page-state b)))

;; ---- reading the page ---------------------------------------------------------------------------------

;; What the head of paragraph `p` says about it, or #f.
(define (head-unit b p)
  (define us (page-units-on b p))
  (and (pair? us) (= (decoration-from (car us)) (paragraph-start b p)) (dl-head? (decoration-spec (car us)))
       (decoration-spec (car us))))
(define (paragraph-info b p) (let ([h (and (<= 0 p (last-paragraph b)) (head-unit b p))]) (and h (dl-head-info h))))
(define (paragraph-has-head? b p) (and (paragraph-info b p) #t))

;; The runs of a text paragraph, in order: for each, `(vector run start end)` where run is the run as
;; read (#f for a first run that had none) and [start, end) its text in the page. #f for a paragraph
;; that is not a text block.
(define (paragraph-runs b p)
  (define i (paragraph-info b p))
  (and i (eq? (hd-kind i) 'text)
       (let ([ps (paragraph-start b p)] [pe (paragraph-end b p)])
         (let loop ([us (for/list ([d (in-list (page-units-on b p))] #:when (dl-join? (decoration-spec d))) d)]
                    [start (add1 ps)] [info (hd-run0 i)] [acc '()])
           (cond
             [(null? us) (reverse (cons (vector info start pe) acc))]
             [else (define j (decoration-from (car us)))
                   (loop (cdr us) (add1 j) (dl-join-run (decoration-spec (car us))) (cons (vector info start j) acc))])))))

;; Whether the page `b` holds is shown as a page (rather than a file that would not parse).
(define (docling-shown-in? b) (and (send b local-ref 'docling-doc #f) (page-document b) #t))

;; The page as entries (docling/structure.rkt), in reading order: for each paragraph that is a block,
;; `(cons p entry)`. A text block has the runs as edited; any other is as read. The entry's place is
;; its head's. The page draws captions with their table or picture (docling/floats.rkt); this puts
;; them back where the document has them, so the save half sees reading order.
(define (page-entries b)
  (define pairs (page-order-entries b))
  (define d (send b local-ref 'docling-doc #f))
  (cond
    [(not d) pairs]
    [else
     (define by-entry (for/hasheq ([x (in-list pairs)]) (values (cdr x) x)))
     (for/list ([e (in-list (float-reading (map cdr pairs) d (base-index d)))]) (hash-ref by-entry e))]))

;; Every block's place in the reading order of the document as loaded, all layers and picture text
;; included (once per document).
(define base-index-cache (make-weak-hasheq))
(define (base-index d)
  (hash-ref! base-index-cache d
             (lambda () (for/hash ([x (in-list (docling-blocks d #:furniture? #t #:invisible? #t #:picture-text? #t))] [k (in-naturals)])
                          (values (block-ref x) k)))))

(define (page-order-entries b)
  (define st (page-state b))
  (define t (editor-state-text st))
  (define heads (for/list ([u (in-list (state-units-list st))] #:when (dl-head? (caddr u))) u))
  (for*/list ([u (in-list heads)]
              [i (in-value (dl-head-info (caddr u)))]
              #:when (hd-block i))
    (define p (sub1 (text-offset->line t (car u))))
    (cons p
          (entry
           (case (hd-kind i)
             [(text)
              (define runs
                (for/list ([part (in-list (paragraph-runs b p))])
                  (struct-copy run (or (vector-ref part 0) empty-run) [text (page-text b (vector-ref part 1) (vector-ref part 2))])))
              ;; a block that had no runs and still has none
              (struct-copy block (hd-block i)
                           [runs (if (and (not (hd-run0 i)) (null? (cdr runs)) (string=? (run-text (car runs)) ""))
                                     '()
                                     runs)])]
             [else (hd-block i)])
           (hd-place i)))))

(define (editor-entries b) (map cdr (page-entries b)))

;; The blocks the page holds now, as the save half reads them (docling/sync.rkt).
(define (editor-blocks b) (entries-blocks (editor-entries b)))

;; A page is single paragraphs until Enter splits items: pasted text loses its line breaks.
(define (single-paragraph-text s)
  (regexp-replace* #px"[\r\n]+" (string-trim s #px"[\r\n]+") " "))
