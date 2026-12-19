#lang racket/base
;; Spell check's misspellings as `mark` decorations in an editor-state field (docs/TEXT-ENGINE-DESIGN.md
;; §4.3, §8 Phase 3, step 4). Pure: no GUI, no checker. The checking happens on a worker thread
;; (spell-worker.rkt) over an immutable snapshot of the text, driven from the GUI thread by
;; rackmac/spell-engine.rkt; this field is where the two meet:
;;
;;   dirty    the ranges still to check: the whole text at first, and every edit's new text (an
;;            empty range where text was only deleted), mapped through each later edit
;;   request  an effect taking regions (whole lines) out of `dirty` and naming the check that will
;;            read them, by a token; the snapshot is the state the request gives
;;   log      the change sets since that request, oldest last, so a result can be mapped forward
;;   result   an effect carrying a batch of the worker's misspellings and the regions it checked, in
;;            the snapshot's coordinates. They are mapped through each logged change in turn (not
;;            composed: §4.2), those an edit touched dropped, and they replace the marks inside the
;;            regions. A result for another token (a check superseded) is ignored.
;;   marks    the misspellings drawn (spec 'spelling, mark-style.rkt: a wavy underline)
;;   held     misspellings withheld because the caret is in the word, still being typed (#397, as
;;            spell.rkt does on text%); drawn once a transaction leaves the caret outside them
;;
;; Every transaction that changes the text drops the marks (and held words) it touches, at an edge
;; too, before mapping the rest: a decoration's own mapping would grow a mark typed into, which is
;; wrong for a word whose spelling the edit changed. The one exception, as on text%, is an
;; insertion of only non-word characters (a space, a period) at a word's edge: the word is
;; unchanged, so its underline stays instead of flickering off until the recheck.
(require racket/list "../text-lib.rkt" "engine-extensions.rkt" "mark-style.rkt" (only-in "style-sources.rkt" register-style-source!))
(provide spell-marks-field spell-marks-extension
         spell-request-effect spell-result-effect spell-drop-word-effect spell-reset-effect
         spell-request-transaction spell-result-transaction spell-drop-word-transaction
         spell-reset-transaction
         state-spell-ranges state-spell-held state-spell-dirty state-spell-in-flight
         state-has-spell-marks? dirty->regions touched-by? spell-word-char?)

;; marks: a decoration set; held, dirty: sorted lists of (from . to); base: the token of the check
;; in flight, or #f; log: the change sets since its request, newest first.
(struct spell-val (marks held dirty base log))

;; value: (cons token regions), regions in the state's coordinates.
(define spell-request-effect (effect-type 'spell-request))
;; value: (vector token regions ranges final? hold?), regions and ranges in the snapshot's coordinates.
(define spell-result-effect (effect-type 'spell-result))
;; value: a word; every mark and held word whose text is that word goes.
(define spell-drop-word-effect (effect-type 'spell-drop-word))
;; value: check-all?: marks, held words and any check in flight are forgotten; the whole text is
;; dirty again (#t) or nothing is (#f).
(define spell-reset-effect (effect-type 'spell-reset))

(define (whole s) (list (cons 0 (editor-state-length s))))

(define spell-marks-field
  (state-field 'spell-marks
               #:init (lambda (s) (spell-val empty-decoration-set '() (whole s) #f '()))
               #:update (lambda (v tr s) (release-held (apply-effects (map-through v (transaction-changes tr)) tr s) s))))

(define spell-marks-extension
  (list spell-marks-field
        (decoration-provider 'spelling (lambda (s) (spell-val-marks (state-field-ref s spell-marks-field))))))
(register-engine-extension! 'plain-text 'spelling spell-marks-extension #:priority 30)
;; marks only: the layout skips the provider when it gathers the other kinds, and the view restyles nothing for it
(register-style-source! 'spelling 'none #:kinds '(mark))
;; The 'spelling mark kind: a wavy underline in `error` (rust ink), as spell.rkt drew on text%; not printed.
(register-mark-kind! 'spelling #:style (make-mark-style #:underline 'wavy #:underline-color 'error) #:print? #f)

;; ---- what an edit does ---------------------------------------------------------------------------

(define (spell-word-char? c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\' #\’ #\_))))

;; Whether change set c touches the range from..to: a replacement meets it or is at either edge,
;; except an insertion of only non-word characters at an edge.
(define (touched-by? c from to)
  (for/or ([r (in-list (changes-replacements c))])
    (define f (car r)) (define t (cadr r)) (define ins (caddr r))
    (and (<= f to) (>= t from)
         (not (and (= f t) (or (= f from) (= f to)) (> (string-length ins) 0)
                   (not (for/or ([ch (in-string ins)]) (spell-word-char? ch))))))))

;; A range as a mark maps (the start 'after, the end 'before: text typed at an edge is outside), or
;; #f when the change touched it or left it empty.
(define (map-range c r)
  (and (not (touched-by? c (car r) (cdr r)))
       (let ([from (changes-map-pos c (car r) #:side 'after)]
             [to (changes-map-pos c (cdr r) #:side 'before)])
         (and (< from to) (cons from to)))))

;; A range still to check, mapped so it grows to hold text typed at its edges.
(define (map-dirty c r)
  (cons (changes-map-pos c (car r) #:side 'before) (changes-map-pos c (cdr r) #:side 'after)))

;; The new text of each replacement in c, in the new document's coordinates.
(define (edited-ranges c)
  (for/list ([r (in-list (changes-replacements c))])
    (define at (changes-map-pos c (car r) #:side 'before))
    (cons at (+ at (string-length (caddr r))))))

;; Sorted, merged (touching ranges join) union.
(define (merge-ranges rs)
  (let loop ([xs (sort rs < #:key car)] [acc '()])
    (cond
      [(null? xs) (reverse acc)]
      [(and (pair? acc) (<= (car (car xs)) (cdr (car acc))))
       (loop (cdr xs) (cons (cons (car (car acc)) (max (cdr (car acc)) (cdr (car xs)))) (cdr acc)))]
      [else (loop (cdr xs) (cons (car xs) acc))])))

;; rs less every range in cut (both sorted lists of (from . to)).
(define (subtract-ranges rs cut)
  (for/fold ([rs rs]) ([c (in-list cut)])
    (append*
     (for/list ([r (in-list rs)])
       (cond
         [(or (<= (cdr r) (car c)) (>= (car r) (cdr c)))
          ;; apart; but an empty dirty range (a deletion) at or inside the cut is covered by it
          (if (and (= (car r) (cdr r)) (<= (car c) (car r) (cdr c))) '() (list r))]
         [else (filter (lambda (x) (< (car x) (cdr x)))
                       (list (cons (car r) (car c)) (cons (cdr c) (cdr r))))])))))

(define (map-through v c)
  (cond
    [(changes-empty? c) v]
    [else
     ;; the marks near each replacement (one that only meets it at an edge included); the whole set
     ;; is filtered only when one of them is touched, so typing away from any misspelling costs no
     ;; pass over every mark
     (define old (spell-val-marks v))
     (define touched?
       (for*/or ([r (in-list (changes-replacements c))]
                 [d (in-list (decorations-in old (max 0 (sub1 (car r))) (add1 (cadr r))))])
         (touched-by? c (decoration-from d) (decoration-to d))))
     (define marks (decoration-set-map
                    (if touched?
                        (decoration-set-filter old (lambda (d) (not (touched-by? c (decoration-from d) (decoration-to d)))))
                        old)
                    c))
     (define held (filter-map (lambda (r) (map-range c r)) (spell-val-held v)))
     (define dirty (merge-ranges (append (map (lambda (r) (map-dirty c r)) (spell-val-dirty v)) (edited-ranges c))))
     (spell-val marks held dirty (spell-val-base v) (if (spell-val-base v) (cons c (spell-val-log v)) '()))]))

;; ---- the effects ---------------------------------------------------------------------------------

(define (apply-effects v tr s)
  (for/fold ([v v]) ([e (in-list (transaction-effects tr))])
    (cond
      [(effect-of? e spell-request-effect)
       (define regions (merge-ranges (cdr (effect-value e))))
       (spell-val (spell-val-marks v) (spell-val-held v) (subtract-ranges (spell-val-dirty v) regions)
                  (car (effect-value e)) '())]
      [(effect-of? e spell-result-effect) (apply-result v (effect-value e) s)]
      [(effect-of? e spell-drop-word-effect)
       (define word (effect-value e))
       (define t (editor-state-text s))
       (define (other? from to) (not (string=? (text-ref-string t from to) word)))
       (spell-val (decoration-set-filter (spell-val-marks v) (lambda (d) (other? (decoration-from d) (decoration-to d))))
                  (filter (lambda (r) (other? (car r) (cdr r))) (spell-val-held v))
                  (spell-val-dirty v) (spell-val-base v) (spell-val-log v))]
      [(effect-of? e spell-reset-effect)
       (spell-val empty-decoration-set '() (if (effect-value e) (whole s) '()) #f '())]
      [else v])))

(define (apply-result v val s)
  (define-values (token regions ranges final? hold?)
    (values (vector-ref val 0) (vector-ref val 1) (vector-ref val 2) (vector-ref val 3) (vector-ref val 4)))
  (cond
    [(not (and token (equal? token (spell-val-base v)))) v]
    [else
     (define len (editor-state-length s))
     (define cs (reverse (spell-val-log v)))
     ;; through each change since the snapshot, in turn
     (define (forward r mapper)
       (for/fold ([r r]) ([c (in-list cs)]) #:break (not r) (mapper c r)))
     (define (in-doc r) (and r (<= 0 (car r)) (< (car r) (cdr r)) (<= (cdr r) len) r))
     (define new-regions (filter-map (lambda (r) (let ([m (forward r map-dirty)]) (and m (cons (max 0 (car m)) (min len (cdr m))))))
                                     regions))
     (define found (filter-map (lambda (r) (in-doc (forward r map-range))) ranges))
     ;; what the regions held before is replaced by what the check found there
     (define (in-regions? from to) (for/or ([g (in-list new-regions)]) (and (< from (cdr g)) (> to (car g)))))
     (define old (spell-val-marks v))
     (define stale? (for/or ([g (in-list new-regions)]) (pair? (decorations-in old (car g) (cdr g)))))
     (define kept (if stale?
                      (decoration-set-filter old (lambda (d) (not (in-regions? (decoration-from d) (decoration-to d)))))
                      old))
     (define kept-held (filter (lambda (r) (not (in-regions? (car r) (cdr r)))) (spell-val-held v)))
     (define caret (caret-pos s))
     (define (at-caret? r) (and hold? caret (<= (car r) caret (cdr r))))
     (define-values (held new) (partition at-caret? found))
     (spell-val (if (null? new) kept (apply decoration-set-add kept (for/list ([r (in-list new)]) (decoration-mark (car r) (cdr r) 'spelling))))
                (sort (append kept-held held) < #:key car)
                (spell-val-dirty v)
                (if final? #f (spell-val-base v))
                (if final? '() (spell-val-log v)))]))

;; The caret, when the selection is a caret (a selection covering a word lets it be flagged).
(define (caret-pos s)
  (define m (selection-main (editor-state-selection s)))
  (and (sel-range-empty? m) (sel-range-head m)))

;; Held words the caret has left are drawn.
(define (release-held v s)
  (cond
    [(null? (spell-val-held v)) v]
    [else
     (define c (caret-pos s))
     (define-values (stay go) (partition (lambda (r) (and c (<= (car r) c (cdr r)))) (spell-val-held v)))
     (if (null? go)
         v
         (spell-val (apply decoration-set-add (spell-val-marks v) (for/list ([r (in-list go)]) (decoration-mark (car r) (cdr r) 'spelling)))
                    stay (spell-val-dirty v) (spell-val-base v) (spell-val-log v)))]))

;; ---- transactions (effects only: no undo step, nothing modified) and readers --------------------

(define (spell-request-transaction s token regions)
  (make-transaction s #:effects (list (effect spell-request-effect (cons token regions)))))
(define (spell-result-transaction s token regions ranges #:final? [final? #t] #:hold? [hold? #t])
  (make-transaction s #:effects (list (effect spell-result-effect (vector token regions ranges final? hold?)))))
(define (spell-drop-word-transaction s word)
  (make-transaction s #:effects (list (effect spell-drop-word-effect word))))
(define (spell-reset-transaction s #:check-all? [check-all? #t])
  (make-transaction s #:effects (list (effect spell-reset-effect check-all?))))

(define (state-has-spell-marks? s)
  (with-handlers ([exn:fail? (lambda (e) #f)]) (state-field-ref s spell-marks-field) #t))
(define (val s) (state-field-ref s spell-marks-field))
;; The misspellings drawn, sorted, as (from . to).
(define (state-spell-ranges s)
  (for/list ([d (in-list (decoration-set->list (spell-val-marks (val s))))]) (cons (decoration-from d) (decoration-to d))))
(define (state-spell-held s) (spell-val-held (val s)))
(define (state-spell-dirty s) (spell-val-dirty (val s)))
(define (state-spell-in-flight s) (spell-val-base (val s)))

;; The whole lines (a line's start to its end, before its line break) that hold every dirty range,
;; merged: what a check reads, so no word is cut.
(define (dirty->regions t dirty)
  (define len (text-length t))
  (merge-ranges
   (for/list ([d (in-list dirty)])
     (define a (max 0 (min len (car d))))
     (define b (max a (min len (cdr d))))
     (cons (text-line->offset t (text-offset->line t a)) (text-line-end t (text-offset->line t b))))))
