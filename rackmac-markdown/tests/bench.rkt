#lang racket/base
;; Benchmarks (design §5 "Benchmarks (bench.rkt)", mdlib-bench #324): the three §0 fixtures (generated notes at 150 KB and
;; 300 KB/5,500-ish lines, and a CommonMark-spec-derived text), the block/inline split, full-parse time, and a keystroke
;; sample. All are printed, to compare with earlier ones on the same machine (studies/redesign/results/), and none is held
;; to a limit. CPU time, the least of 5 after one warm-up run, with all extensions on:
;;
;;     racket rackmac-markdown/tests/bench.rkt
(require json racket/list racket/port racket/runtime-path
         "../main.rkt")

(define-runtime-path notes-150k-path "fixtures/notes-150k.md")
(define-runtime-path notes-300k-path "fixtures/notes-300k.md")
(define-runtime-path spec-json-path "spec/spec-0.31.2.json")

(define (read-file path) (call-with-input-file path port->string))

(define notes-150k (read-file notes-150k-path))
(define notes-300k (read-file notes-300k-path))

;; "spec.txt-derived": built from the vendored spec examples rather than vendoring spec.txt again
;; (tests/spec/LICENSE.md already covers this data); it is the example bodies only, so it lands
;; far smaller than cmark's own 204 KB spec.txt (design §0) -- about 14-15 KB.
(define spec-derived
  (let ([examples (call-with-input-file spec-json-path read-json)])
    (apply string-append (map (lambda (e) (hash-ref e 'markdown)) examples))))

(define fixtures
  (list (list "notes-150k.md" notes-150k) (list "notes-300k.md" notes-300k)
        (list "spec-derived" spec-derived)))

;; Walks every leaf block, forcing its (lazily memoized, design §1.3) inline tree -- the "inline
;; pass". A fresh, unforced `document` is required for each timing trial, since forcing caches.
(define (force-leaves! b)
  (cond
    [(leaf-block? b) (block-inlines b)]
    [(block-quote? b) (for-each force-leaves! (block-quote-children b))]
    [(list-block? b) (for-each force-leaves! (list-block-children b))]
    [(list-item? b) (for-each force-leaves! (list-item-children b))]
    [(table? b) (for-each force-leaves! (append (table-head b) (apply append (table-rows b))))]
    [else (void)]))

(define (force-all! doc) (for-each force-leaves! (document-blocks doc)))

;; Minimum CPU ms of `trials` runs of `thunk`, after one untimed warm-up call (settles the JIT and
;; any first-touch GC so the timed runs measure the steady-state algorithm, not startup).
(define (min-ms thunk [trials 5])
  (thunk)
  (collect-garbage)
  (apply min (for/list ([_ (in-range trials)])
               (define t0 (current-process-milliseconds))
               (thunk)
               (- (current-process-milliseconds) t0))))

;; The block pass alone: `parse-document` builds the tree, segments and refmap but never touches
;; the per-leaf inline memo (design §1.3's `inline-cell` promises stay unforced).
(define (block-pass-ms text) (min-ms (lambda () (parse-document text #:extensions all-extensions))))

;; The inline pass alone: parsing is untimed (outside the thunk), only forcing every leaf is.
(define (inline-pass-ms text)
  (define trials 5)
  (define docs (for/list ([_ (in-range (add1 trials))]) (parse-document text #:extensions all-extensions)))
  (force-all! (car docs)) ; warm-up, on its own fresh doc
  (collect-garbage)
  (apply min (for/list ([doc (in-list (cdr docs))])
               (define t0 (current-process-milliseconds))
               (force-all! doc)
               (- (current-process-milliseconds) t0))))

;; Full parse: block pass + forcing every leaf's inline tree, timed as one thunk (what a fresh
;; render of a newly opened note costs).
(define (full-parse-ms text)
  (min-ms (lambda () (force-all! (parse-document text #:extensions all-extensions)))))

;; A keystroke sample on the 300 KB fixture (tests/keystroke-test.rkt tests what a keystroke costs beside the whole note).
(define (keystroke-mean-ms text pos keystrokes)
  (define p (make-parser #:extensions all-extensions))
  (force-all! (parser-parse! p text))
  (collect-garbage)
  (define-values (_ total)
    (for/fold ([t text] [total 0]) ([i (in-range keystrokes)])
      (define at (+ pos i))
      (define new (string-append (substring t 0 at) "x" (substring t at)))
      (define t0 (current-process-milliseconds))
      (define-values (doc rep) (parser-reparse! p new (edit at at "x")))
      (for ([b (in-list (change-report-inline-changed rep))]) (block-inlines b))
      (values new (+ total (- (current-process-milliseconds) t0)))))
  (/ total keystrokes 1.0))

(printf "\n== rackmac-markdown benchmarks (design §5/§0, mdlib-bench #324) ==\n")
(printf "CPU ms, min of 5 after warm-up, all-extensions on\n\n")
(for ([f (in-list fixtures)])
  (define-values (name text) (values (car f) (cadr f)))
  (printf "~a (~a chars): block ~a ms, inline ~a ms, full ~a ms\n"
          name (string-length text) (block-pass-ms text) (inline-pass-ms text) (full-parse-ms text)))

(define keystroke-ms (keystroke-mean-ms notes-300k (quotient (string-length notes-300k) 2) 100))
(printf "keystroke on notes-300k.md (mean of 100 at the midpoint): ~a ms\n" (/ (round (* 10 keystroke-ms)) 10.0))
