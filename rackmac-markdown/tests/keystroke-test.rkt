#lang racket/base
;; What a keystroke costs (design §3.1, mdlib-parser #321), in a 300 KB, 5,500-line note: `parser-reparse!`,
;; its change report, the inline parse and relocation of the leaves the report names, and `style-runs`
;; over the report's ranges (what `md-restyle-region` asks for next). Measured in CPU time
;; (`current-process-milliseconds`, GC included) because other processes may load the machine; the mean
;; over a run of keystrokes is printed, to compare with earlier ones (studies/redesign/results/), and is no
;; limit. What is tested is that a keystroke does not parse the note again: it costs a small part of that,
;; on a fast machine and on a slow one.
(require racket/list rackunit
         "../main.rkt" "notes-gen.rkt")

(define text (generate-notes 5500 1))
(define keystrokes 100)

;; Types `keystrokes` characters one at a time at `pos`; returns the mean CPU ms per keystroke.
;; Each new text is built before its keystroke's clock starts: getting the text is the editor's
;; cost, not the parser's. (Per-keystroke readings are whole milliseconds; their sum over many
;; keystrokes still averages out.)
(define (type-at pos)
  (define p (make-parser #:extensions all-extensions))
  (define doc0 (parser-parse! p text))
  (for ([b (in-list (document-blocks doc0))]) (force-leaves b))
  (collect-garbage)
  (define-values (_ total)
    (for/fold ([t text] [total 0]) ([i (in-range keystrokes)])
      (define at (+ pos i))
      (define new (string-append (substring t 0 at) "x" (substring t at)))
      (define t0 (current-process-milliseconds))
      (define-values (doc rep) (parser-reparse! p new (edit at at "x")))
      (for ([b (in-list (change-report-inline-changed rep))]) (block-inlines b))
      (for ([r (in-list (change-report-ranges rep))]) (style-runs doc #:start (car r) #:end (cdr r)))
      (values new (+ total (- (current-process-milliseconds) t0)))))
  (/ total keystrokes 1.0))

(define (force-leaves b)
  (cond
    [(leaf-block? b) (block-inlines b)]
    [(block-quote? b) (for-each force-leaves (block-quote-children b))]
    [(list-block? b) (for-each force-leaves (list-block-children b))]
    [(list-item? b) (for-each force-leaves (list-item-children b))]
    [else (void)]))

;; The start of the paragraph after the first `fraction` of the text, a few characters in.
(define (paragraph-position fraction)
  (define doc (parse-document text))
  (define target (quotient (* fraction (string-length text)) 100))
  (define para (for/first ([b (in-list (document-blocks doc))] #:when (and (paragraph? b) (>= (block-start b) target))) b))
  (+ (block-start para) 3))

;; The whole note, as when it is opened: its mean CPU ms, over a few times.
(define (whole-ms)
  (define times 5)
  (collect-garbage)
  (define t0 (current-process-milliseconds))
  (for ([_ (in-range times)])
    (define doc (parser-parse! (make-parser #:extensions all-extensions) text))
    (for ([b (in-list (document-blocks doc))]) (force-leaves b))
    (style-runs doc #:start 0 #:end (string-length text)))
  (/ (- (current-process-milliseconds) t0) times 1.0))
(define most-of-whole 1/3)

(test-case "a keystroke in a 300 KB, 5,500-line note costs a small part of parsing the note"
  (printf "keystroke fixture: ~a characters, ~a lines\n" (string-length text)
          (for/sum ([c (in-string text)]) (if (eqv? c #\newline) 1 0)))
  (define (shown ms) (/ (round (* 10 ms)) 10.0))
  (for ([fraction (in-list '(0 50 95))])
    ;; Other work on the machine can slow one side of a measurement, so a bad one is taken again.
    (define-values (ms whole)
      (let again ([left 4])
        (define-values (ms whole) (values (type-at (paragraph-position fraction)) (whole-ms)))
        (if (or (<= ms (* most-of-whole whole)) (zero? left)) (values ms whole) (again (sub1 left)))))
    (printf "keystroke at ~a% of the note: ~a ms CPU per keystroke (mean of ~a), the whole note ~a ms\n" fraction
            (shown ms) keystrokes (shown whole))
    (check-true (<= ms (* most-of-whole whole)) (format "~a ms per keystroke at ~a%, and ~a ms for the whole note" ms fraction whole))))
