#lang racket/base
;; Measures of docs/REDESIGN.md section 3.6, without a window: the same work at a key with documents and undo
;; inside the kernel (plain calls, a box) and outside it (each part entered through a nested thread under its own
;; custodian and a custodian for the call, the kernel's kept cell swapped atomically, and the call kept as during a trial).
;; It uses the text library of the pinned Rally by path. Tables are not covered: they come with Rally 0.11.
;; Drawing is not covered: it is the same in both arrangements.
;; Run: racket studies/redesign/m-key.rkt
(require racket/list
         "../../rally/rally-text/rope.rkt" "../../rally/rally-text/changes.rkt" "../../rally/rally-text/change.rkt"
         "../../rally/rally-text/properties.rkt" "../../rally/rally-text/document-changes.rkt"
         "../../rally/rally-text/history.rkt")

;; 200 pages at about 3,000 characters, in paragraphs of about 600, with two properties in each paragraph.
(define paragraph (string-append (apply string-append (for/list ([i (in-range 100)]) "words ")) "\n"))
(define paragraphs 1000)
(define text (string->rope (apply string-append (for/list ([i (in-range paragraphs)]) paragraph))))
(define properties
  (for/fold ([ps empty-property-set]) ([i (in-range paragraphs)])
    (define at (* i (string-length paragraph)))
    (property-set-put (property-set-put ps (+ at 6) (+ at 17) 'bold #t) (+ at 60) (+ at 90) 'link "https://example.org")))
(define start (document text properties))

;; ---- the two ways of calling a piece of the work
(define (plain-call part thunk) (thunk))
(define (enter-part part thunk)
  (define c (make-custodian part))
  (begin0 (parameterize ([current-custodian c]) (call-in-nested-thread thunk))
          (custodian-shutdown-all c)))

;; ---- the work, the same in both
(define (make-typing doc at) (document-change (changes-single (rope-length (document-text doc)) at at "x")))
(define (make-paste doc at str) (document-change (changes-single (rope-length (document-text doc)) at at str)))
(define (filter-passes change) change)

(struct arrangement (name call documents history kind filter cell-swap! keep-call!))

(define (inside)
  (arrangement "inside the kernel" plain-call #f #f #f #f
               (lambda (cell old new) (set-box! cell new) #t)
               void))
(define (outside)
  (define kept (box '()))
  (arrangement "outside, as parts" enter-part (make-custodian) (make-custodian) (make-custodian) (make-custodian)
               ;; box-cas! may fail with nothing changed (it did, on this Mac), so the swap is tried again while the
               ;; cell still holds the old value.
               (lambda (cell old new) (let loop () (or (box-cas! cell old new) (and (eq? (unbox cell) old) (loop)))))
               (lambda (call) (set-box! kept (cons call (unbox kept))))))

(define (ms thunk) (define t0 (current-inexact-milliseconds)) (thunk) (- (current-inexact-milliseconds) t0))
(define (pct xs p) (list-ref (sort xs <) (min (sub1 (length xs)) (inexact->exact (floor (* p (length xs)))))))
(define (r x) (/ (round (* 1000 x)) 1000.0))
(define (row label xs)
  (printf "  ~a median ~a  99th ~a  worst ~a ms\n" (string-append label (make-string (max 0 (- 44 (string-length label))) #\space))
          (r (pct xs 0.5)) (r (pct xs 0.99)) (r (apply max xs))))

(define (run a keys)
  (define call (arrangement-call a))
  (define documents-cell (box start))
  (define history-cell (box (make-history)))
  (define swap! (arrangement-cell-swap! a))
  (define (commit! change)
    (define old (unbox documents-cell))
    (define-values (new inverse) (change-apply change old))
    (unless (swap! documents-cell old new) (error 'commit "another commit came first"))
    old)
  (define (record! change before group)
    (define old (unbox history-cell))
    (swap! history-cell old (history-record old change before #:source 'person #:group group #:time 0)))
  ;; a key: the kind makes the change, a filter sees it, documents commits it, history records it
  (define (key! at group)
    (define change (call (arrangement-kind a) (lambda () (make-typing (unbox documents-cell) at))))
    (define change2 (call (arrangement-filter a) (lambda () (filter-passes change))))
    ((arrangement-keep-call! a) change2)
    (define before (call (arrangement-documents a) (lambda () (commit! change2))))
    (call (arrangement-history a) (lambda () (record! change2 before group))))
  (define (undo!)
    (call (arrangement-history a)
          (lambda ()
            (define h (unbox history-cell)) (define d (unbox documents-cell))
            (define-values (h2 change sel) (history-undo h d))
            (and h2
                 (begin (swap! history-cell h h2)
                        (call (arrangement-documents a)
                              (lambda () (define-values (d2 inv) (change-apply change d)) (swap! documents-cell d d2)))
                        #t)))))
  (define middle (quotient (rope-length text) 2))
  (printf "~a\n" (arrangement-name a))
  (collect-garbage)
  ;; 1. typing in a row, one undo group for each word of five keys
  (define gc-times '())
  (row "a key (4 pieces of work)"
       (for/list ([i (in-range keys)])
         (define gc0 (current-gc-milliseconds))
         (define t (ms (lambda () (key! (+ middle i) (quotient i 5)))))
         (set! gc-times (cons (cons t (- (current-gc-milliseconds) gc0)) gc-times))
         t))
  (let ([slow (filter (lambda (p) (> (car p) 0.4)) gc-times)])
    (printf "    keys over 0.4 ms: ~a of ~a; of those, with a collection during the key: ~a\n"
            (length slow) keys (length (filter (lambda (p) (> (cdr p) 0)) slow))))
  ;; 2. the pieces by themselves
  (define change (make-typing (unbox documents-cell) middle))
  (row "making the change" (for/list ([i (in-range keys)]) (ms (lambda () (call (arrangement-kind a) (lambda () (make-typing (unbox documents-cell) middle)))))))
  (row "applying a change, swapping the cell" (for/list ([i (in-range keys)])
                                              (define c (make-typing (unbox documents-cell) (+ middle i)))
                                              (define before #f)
                                              (begin0 (ms (lambda () (set! before (call (arrangement-documents a) (lambda () (commit! c))))))
                                                      (record! c before (list 'apply i)))))
  ;; 3. undo, a word at a time
  (row "recording a step in the history" (for/list ([i (in-range keys)])
                                           (define c (make-typing (unbox documents-cell) (+ middle i)))
                                           (define before (commit! c))
                                           (ms (lambda () (call (arrangement-history a) (lambda () (record! c before (list 'record i))))))))
  (row "undo of one step" (for/list ([i (in-range 200)]) (ms (lambda () (undo!)))))
  ;; 4. a paste of 10 pages, and its undo
  (define ten-pages (make-string 30000 #\p))
  (row "pasting 10 pages" (for/list ([i (in-range 20)])
                            (define c (make-paste (unbox documents-cell) middle ten-pages))
                            (ms (lambda ()
                                  (define before (call (arrangement-documents a) (lambda () (commit! c))))
                                  (call (arrangement-history a) (lambda () (record! c before (list 'paste i))))))))
  (row "undo of a paste of 10 pages" (for/list ([i (in-range 20)]) (ms (lambda () (undo!)))))
  ;; 5. typing where every key is scattered through the text, as find and replace is
  (row "a key at a random place" (for/list ([i (in-range keys)])
                                   (ms (lambda () (key! (random (rope-length (document-text (unbox documents-cell)))) (list 'r i)))))))

(module+ main
  (define keys 3000)
  (printf "Racket ~a. A text of ~a characters (about 200 pages) in ~a paragraphs, ~a property ranges. ~a keys.\n"
          (version) (rope-length text) paragraphs (property-set-count properties) keys)
  (for ([round (in-range 2)])
    (printf "--- run ~a\n" (add1 round))
    (run (inside) keys)
    (run (outside) keys)))
