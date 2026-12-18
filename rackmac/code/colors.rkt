#lang racket/base
;; Syntax coloring for code files in the engine (E1; docs/TEXT-ENGINE-DESIGN.md §8, Wave E): the
;; colored tokens as `mark` decorations whose spec is a text-style (view-kinds.rkt: the text's own
;; ink, so a decorated view draws them as the text's color), in an editor-state field of documents of
;; kind 'code. Pure: no GUI, no lexer. The lexing happens on a worker thread (code/worker.rkt) over an
;; immutable snapshot of the text, driven from the GUI thread by rackmac/lang-code-engine.rkt; this
;; field is where the two meet, as spell-marks.rkt is for spell check:
;;
;;   dirty    the ranges still to color: the whole text at first, and every edit's new text (an empty
;;            range where text was only deleted), mapped through each later edit
;;   request  an effect taking regions (whole lines) out of `dirty` and naming the job that will read
;;            them, by a token; the snapshot is the state the request gives
;;   log      the change sets since that request, oldest last, so a result can be mapped forward
;;   result   an effect carrying a whole decoration set the WORKER built (the snapshot's marks with the
;;            lexed windows replaced) and those windows, in the snapshot's coordinates. The set is
;;            mapped through each logged change in turn and replaces the marks: the GUI thread never
;;            filters or rebuilds a set (O(n) in the marks: 70 ms at the 108k tokens of a 5 MB file),
;;            only maps one (O((k + 1) log n) per change). A result for another token is ignored.
;;
;; Unlike spell check's marks, a mark an edit touches is mapped, not dropped: typing inside a string
;; keeps it colored until the lexer's result replaces it, so nothing flickers between keystrokes.
;;
;; The view keeps its text-style runs by mapping them through each edit (layout.rkt's
;; text-style-runs-update); this provider tells it where a result restyled (register-style-source!),
;; so a result costs a sweep of those windows, not of every mark.
(require "../text-lib.rkt" "../text-engine/engine-extensions.rkt" "../text-engine/view-kinds.rkt"
         (only-in "../text-engine/spell-marks.rkt" dirty->regions))
(provide code-colors-field code-colors-extension
         code-request-transaction code-result-transaction code-reset-transaction
         state-has-code-colors? state-code-marks state-code-dirty state-code-in-flight
         code-key-style code-style-key code-dirty->regions code-span->mark)

;; marks: a decoration set; dirty: sorted list of (from . to); base: the token of the job in flight, or
;; #f; log: the change sets since its request, newest first; windows: where the last result restyled,
;; in this state's coordinates (for the view), or '().
(struct code-val (marks dirty base log windows))

;; The token keys a lexer gives (highlight.rkt's keys) and the style each is drawn in: one constant
;; per key, so equal runs are eq? and the view compares them cheaply. A ui/tokens.rkt role each.
(define key-styles
  (hasheq 'comment (text-style 1.0 #f #t #f 'comment)
          'string (text-style 1.0 #f #f #f 'string)
          'constant (text-style 1.0 #f #f #f 'constant)
          'keyword (text-style 1.0 #f #f #f 'keyword)
          'error (text-style 1.0 #f #f #f 'error)
          'heading (text-style 1.0 #t #f #f 'heading)
          'code (text-style 1.0 #f #f #f 'string)
          ;; no ink of its own: a token that is not colored but crosses a line (a |-quoted symbol), kept
          ;; so the next coloring knows not to start or stop inside it (code/colorers.rkt)
          'plain (text-style 1.0 #f #f #f #f)))
(define style-keys (for/hasheq ([(k v) (in-hash key-styles)] #:unless (eq? k 'code)) (values v k)))
(define (code-key-style key) (hash-ref key-styles key #f))
(define (code-style-key st) (hash-ref style-keys st #f))
;; A span (start end key) as a mark, or #f for an empty one or an unknown key.
(define (code-span->mark sp)
  (define st (code-key-style (caddr sp)))
  (and st (< (car sp) (cadr sp)) (decoration-mark (car sp) (cadr sp) st)))

(define code-request-effect (effect-type 'code-request))   ; (cons token regions)
(define code-result-effect (effect-type 'code-result))     ; (vector token set windows final?)
(define code-reset-effect (effect-type 'code-reset))       ; forget every mark; #t: all dirty again

(define (whole s) (list (cons 0 (editor-state-length s))))

(define code-colors-field
  (state-field 'code-colors
               #:init (lambda (s) (code-val empty-decoration-set (whole s) #f '() '()))
               #:update (lambda (v tr s) (apply-effects (map-through v (transaction-changes tr)) tr s))))

;; A result restyles its windows; an edit restyles nothing beyond the lines it touched, which the view
;; sweeps anyway (mapped marks are the mapped runs there).
(register-style-source! 'code-colors
                        (lambda (old new tr)
                          (define es (transaction-effects tr))
                          (cond
                            [(for/or ([e (in-list es)]) (effect-of? e code-reset-effect)) 'all]
                            [(for/or ([e (in-list es)]) (effect-of? e code-result-effect))
                             (code-val-windows (state-field-ref new code-colors-field))]
                            [else '()]))
                        #:kinds '(mark))

(define code-colors-extension
  (list code-colors-field
        (decoration-provider 'code-colors (lambda (s) (code-val-marks (state-field-ref s code-colors-field))))))
(register-engine-extension! 'code 'code-colors code-colors-extension #:priority 100)

;; ---- what an edit does ----------------------------------------------------------------------------

;; A range still to color, mapped so it grows to hold text typed at its edges.
(define (map-dirty c r)
  (cons (changes-map-pos c (car r) #:side 'before) (changes-map-pos c (cdr r) #:side 'after)))

(define (edited-ranges c)
  (for/list ([r (in-list (changes-replacements c))])
    (define at (changes-map-pos c (car r) #:side 'before))
    (cons at (+ at (string-length (caddr r))))))

(define (merge-ranges rs)
  (let loop ([xs (sort rs < #:key car)] [acc '()])
    (cond
      [(null? xs) (reverse acc)]
      [(and (pair? acc) (<= (car (car xs)) (cdr (car acc))))
       (loop (cdr xs) (cons (cons (car (car acc)) (max (cdr (car acc)) (cdr (car xs)))) (cdr acc)))]
      [else (loop (cdr xs) (cons (car xs) acc))])))

;; rs less every range in cut (both sorted lists of (from . to)); an empty range inside a cut goes.
(define (subtract-ranges rs cut)
  (for/fold ([rs rs]) ([c (in-list cut)])
    (apply append
           (for/list ([r (in-list rs)])
             (cond
               [(or (<= (cdr r) (car c)) (>= (car r) (cdr c)))
                (if (and (= (car r) (cdr r)) (<= (car c) (car r) (cdr c))) '() (list r))]
               [else (filter (lambda (x) (< (car x) (cdr x)))
                             (list (cons (car r) (car c)) (cons (cdr c) (cdr r))))])))))

(define (map-through v c)
  (cond
    [(changes-empty? c) (if (null? (code-val-windows v)) v (struct-copy code-val v [windows '()]))]
    [else
     (code-val (decoration-set-map (code-val-marks v) c)
               (merge-ranges (append (map (lambda (r) (map-dirty c r)) (code-val-dirty v)) (edited-ranges c)))
               (code-val-base v)
               (if (code-val-base v) (cons c (code-val-log v)) '())
               '())]))

;; ---- the effects ----------------------------------------------------------------------------------

(define (apply-effects v tr s)
  (for/fold ([v v]) ([e (in-list (transaction-effects tr))])
    (cond
      [(effect-of? e code-request-effect)
       (define regions (merge-ranges (cdr (effect-value e))))
       (code-val (code-val-marks v) (subtract-ranges (code-val-dirty v) regions) (car (effect-value e)) '() '())]
      [(effect-of? e code-result-effect) (apply-result v (effect-value e) s)]
      [(effect-of? e code-reset-effect)
       (code-val empty-decoration-set (if (effect-value e) (whole s) '()) #f '() (whole s))]
      [else v])))

(define (apply-result v val s)
  (define token (vector-ref val 0))
  (define set (vector-ref val 1))
  (define windows (vector-ref val 2))
  (define final? (vector-ref val 3))
  (cond
    [(not (and token (equal? token (code-val-base v)))) v]
    [else
     (define len (editor-state-length s))
     (define cs (reverse (code-val-log v)))
     (define marks (for/fold ([m set]) ([c (in-list cs)]) (decoration-set-map m c)))
     (define ws (for/list ([w (in-list windows)])
                  (define m (for/fold ([r w]) ([c (in-list cs)]) (map-dirty c r)))
                  (cons (max 0 (min len (car m))) (max 0 (min len (cdr m))))))
     (code-val marks (code-val-dirty v)
               (if final? #f (code-val-base v))
               (if final? '() (code-val-log v))
               ws)]))

;; ---- transactions (effects only: no undo step, nothing modified) and readers ----------------------

(define (code-request-transaction s token regions)
  (make-transaction s #:effects (list (effect code-request-effect (cons token regions)))))
;; set: the whole decoration set the worker built, in the snapshot's coordinates; windows: where it
;; differs from the snapshot's, (from . to) in the snapshot's coordinates.
(define (code-result-transaction s token set windows #:final? [final? #t])
  (make-transaction s #:effects (list (effect code-result-effect (vector token set windows final?)))))
;; color-all?: the whole text is to color again (#f: a document with no colorer stays uncolored).
(define (code-reset-transaction s #:color-all? [color-all? #t])
  (make-transaction s #:effects (list (effect code-reset-effect color-all?))))

(define (state-has-code-colors? s)
  (with-handlers ([exn:fail? (lambda (e) #f)]) (state-field-ref s code-colors-field) #t))
(define (val s) (state-field-ref s code-colors-field))
(define (state-code-marks s) (code-val-marks (val s)))
(define (state-code-dirty s) (code-val-dirty (val s)))
(define (state-code-in-flight s) (code-val-base (val s)))

;; The whole lines holding every dirty range, merged.
(define (code-dirty->regions t dirty) (dirty->regions t dirty))
