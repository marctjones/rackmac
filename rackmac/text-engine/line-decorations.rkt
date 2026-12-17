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
;; The cost of a transaction: the set's map (O((k + 1) log n), rangeset.rkt) plus the scan of the
;; touched lines; when those lines now hold other decorations than before (a heading made, a box
;; ticked), also a filter of the set (O(n) in its decorations: a few thousand in a large note,
;; about 2 ms at 2,000; F0's measurement, TEXT-ENGINE-DESIGN §8 Phase 4, F0).
(require racket/list "../text-lib.rkt" (only-in "view-kinds.rkt" register-style-source!))
(provide line-decoration-extension touched-lines)

;; The lines a change set touched, in the new text: a list of (cons from to), each from a line's
;; start to a line's end (one line or several), ascending, merged.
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

;; Decorations in a fixed order, to compare two lists of them.
(define (sort-decorations ds)
  (sort ds (lambda (a b) (or (< (decoration-from a) (decoration-from b))
                             (and (= (decoration-from a) (decoration-from b))
                                  (or (< (decoration-to a) (decoration-to b))
                                      (and (= (decoration-to a) (decoration-to b))
                                           (string<? (format "~s" (decoration-spec a)) (format "~s" (decoration-spec b))))))))))

(define (scan-all scan t)
  (for/fold ([set (decoration-set)]) ([d (in-list (scan-span scan t 0 (text-length t)))])
    (decoration-set-add set d)))

;; scan over every line from the one holding from to the one holding to.
(define (scan-span scan t from to)
  (for*/list ([l (in-range (text-offset->line t from) (add1 (text-offset->line t to)))]
              [d (in-list (scan t (text-line->offset t l) (text-line-end t l)))])
    d))

(define (line-decoration-extension name scan)
  ;; its marks change only on the lines an edit touched: the view restyles only those (F0b)
  (register-style-source! name 'lines)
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
                               (define mapped (decoration-set-map v c))
                               ;; each line of each span on its own: scan is given one line at a time
                               (define found (for*/list ([l (in-list lines)] [d (in-list (scan-span scan t (car l) (cdr l)))]) d))
                               (define had (for*/list ([l (in-list lines)]
                                                       [d (in-list (decorations-in mapped (car l) (max (cdr l) (add1 (car l)))))]
                                                       #:when (in-lines? d))
                                             d))
                               (cond
                                 ;; the lines read again say what the mapped set already holds (typing in
                                 ;; prose, or inside a heading): no filter, no add
                                 [(equal? (sort-decorations found) (sort-decorations (remove-duplicates had))) mapped]
                                 [else
                                  (define kept (decoration-set-filter mapped (lambda (d) (not (in-lines? d)))))
                                  (for/fold ([set kept]) ([d (in-list found)]) (decoration-set-add set d))])]))))
  (values (list field (decoration-provider name (lambda (s) (state-field-ref s field)))) field))
