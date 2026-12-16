#lang racket/base
;; A decoration field kept line by line (docs/TEXT-ENGINE-DESIGN.md §8, Phase 4, F0): the decorations
;; a feature finds by reading single lines (a checkbox, an image link, a heading), in a state field
;; that a transaction updates by mapping the set through its changes and reading again only the
;; lines it touched. Pure: no GUI. The F0 spike's three features are built on it (md-engine-*.rkt);
;; F1 replaces the heading scan with the structure field's change report, which says the same
;; thing for the whole grammar.
;;
;;   (line-decoration-extension name scan #:priority n)
;;     scan  (text line-start line-end) -> (listof decoration), each inside [line-start, line-end]
;;           (a widget may sit at line-end). Called for every line when a state is made, then for
;;           the lines each transaction touched.
;;   -> (values extension field): the field and its decoration provider, for make-editor-state.
;;
;; The cost of a transaction: the set's map (O((k + 1) log n), rangeset.rkt) plus a filter of the
;; set (O(n) in its decorations: n is a few thousand in a large note) plus the scan of the touched
;; lines. The filter is the part to replace if a note with many more decorations is slow.
(require "../text-lib.rkt")
(provide line-decoration-extension touched-lines)

;; The lines a change set touched, in the new text: a list of (cons line-start line-end) in
;; ascending order, merged.
(define (touched-lines c t)
  (define len (text-length t))
  (define spans
    (for/list ([r (in-list (changes-replacements c))])
      (define from (changes-map-pos c (car r) #:side 'before))
      (define to (min len (+ from (string-length (caddr r)))))
      (define l0 (text-offset->line t (min from len)))
      (define l1 (text-offset->line t to))
      (cons (text-line->offset t l0) (text-line-end t l1))))
  (let loop ([ss (sort spans < #:key car)] [acc '()])
    (cond
      [(null? ss) (reverse acc)]
      [(and (pair? acc) (<= (car (car ss)) (add1 (cdar acc))))
       (loop (cdr ss) (cons (cons (caar acc) (max (cdar acc) (cdr (car ss)))) (cdr acc)))]
      [else (loop (cdr ss) (cons (car ss) acc))])))

(define (scan-all scan t)
  (for/fold ([set (decoration-set)]) ([l (in-range 1 (add1 (text-line-count t)))])
    (for/fold ([set set]) ([d (in-list (scan t (text-line->offset t l) (text-line-end t l)))])
      (decoration-set-add set d))))

(define (line-decoration-extension name scan)
  (define field
    (state-field name
                 #:init (lambda (s) (scan-all scan (editor-state-text s)))
                 #:update (lambda (v tr s)
                            (define c (transaction-changes tr))
                            (cond
                              [(changes-empty? c) v]
                              [else
                               (define t (editor-state-text s))
                               (define lines (touched-lines c t))
                               (define (in-lines? d)
                                 (for/or ([l (in-list lines)])
                                   (and (<= (car l) (decoration-from d)) (<= (decoration-to d) (cdr l)))))
                               (define kept (decoration-set-filter (decoration-set-map v c) (lambda (d) (not (in-lines? d)))))
                               (for*/fold ([set kept]) ([l (in-list lines)]
                                                        [d (in-list (scan t (car l) (cdr l)))])
                                 (decoration-set-add set d))]))))
  (values (list field (decoration-provider name (lambda (s) (state-field-ref s field)))) field))
