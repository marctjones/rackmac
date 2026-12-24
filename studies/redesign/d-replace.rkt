#lang racket/base
;; Study (d) of docs/REDESIGN.md section 11: replacing the documents part and the history part with documents open.
;; The kernel here is the kept cells of section 3.12 and nothing else. Each part is a module declared in a namespace of
;; its own, under a custodian of its own, with Rally's text library attached once for all (the wall itself is study c).
;; No window. Run: racket studies/redesign/d-replace.rkt
(require racket/runtime-path racket/list
         "../../rally/rally-text/rope.rkt" "../../rally/rally-text/changes.rkt" "../../rally/rally-text/change.rkt"
         "../../rally/rally-text/properties.rkt" "../../rally/rally-text/document-changes.rkt"
         "../../rally/rally-text/history.rkt"
         "queues.rkt")

(define-runtime-path rope-path "../../rally/rally-text/rope.rkt")
(define-runtime-path changes-path "../../rally/rally-text/changes.rkt")
(define-runtime-path change-path "../../rally/rally-text/change.rkt")
(define-runtime-path document-changes-path "../../rally/rally-text/document-changes.rkt")
(define-runtime-path history-path "../../rally/rally-text/history.rkt")
(define-runtime-path queues-path "queues.rkt")
(define-namespace-anchor here)
(define kernel-namespace (namespace-anchor->empty-namespace here))
(define shared (list rope-path changes-path change-path document-changes-path history-path queues-path))

;; ---- the kernel's kept cells
(struct cell ([value #:mutable] [before #:mutable] [calls #:mutable]))   ; calls: newest first, kept during a trial
(define (cell-swap! c old new) (and (eq? (cell-value c) old) (begin (set-cell-value! c new) #t)))   ; one thread here
(define (begin-trial! c) (set-cell-before! c (cell-value c)) (set-cell-calls! c '()))
(define (keep-call! c call) (set-cell-calls! c (cons call (cell-calls c))))

;; ---- loading a part: its source is a module body; start receives its cell's two doors
(define (load-part name body #:attach? [attach? #t])
  (define custodian (make-custodian))
  (define ns (make-base-empty-namespace))
  (when attach? (for ([p (in-list shared)]) (namespace-attach-module kernel-namespace p ns)))
  (define requires (for/list ([p (in-list shared)]) `(file ,(path->string p))))
  (parameterize ([current-namespace ns] [current-custodian custodian])
    (eval (datum->syntax #f (list* #'module name 'racket/base `(require ,@requires) body)))
    (values (dynamic-require `',name 'start) custodian)))

;; The shipped documents part: its cell holds one document; commit applies a change and swaps.
(define documents-body
  '((provide start)
    (define (start cell-ref cell-swap!)
      (lambda (change)
        (define old (cell-ref))
        (define-values (new inverse) (change-apply change old))
        (unless (cell-swap! old new) (error 'commit "another commit came first"))
        old))))
;; Two faulty replacements. The first writes a wrong character for every third key, so the text keeps its length and
;; later changes still fit. The second loses every third change, so later changes are made against a damaged text.
(define (faulty-body damage)
  `((provide start)
    (define count 0)
    (define (start cell-ref cell-swap!)
      (lambda (change)
        (define old (cell-ref))
        (set! count (add1 count))
        (define-values (new inverse)
          (if (zero? (remainder count 3))
              ,(if (eq? damage 'wrong-character)
                   '(change-apply (document-change (changes-single (rope-length (document-text old)) 0 0 "?")) old)
                   '(values old #f))
              (change-apply change old)))
        (cell-swap! old new)
        old))))
;; The shipped history part: its cell holds a history whose queue comes from the library that is no part.
(define history-body
  '((provide start)
    (define (start cell-ref cell-swap!)
      (when (not (cell-ref)) (cell-swap! #f (make-history #:queues (list (queue-for 'person)))))
      (values
       (lambda (change before) (define h (cell-ref)) (cell-swap! h (history-record h change before #:source 'person #:group (gensym))))
       (lambda (document) (define h (cell-ref))
         (define-values (h2 change sel) (history-undo h document))
         (and h2 (begin (cell-swap! h h2) change)))
       (lambda () (history? (cell-ref)))))))
;; A history part of another make, which made its queue with a closure of its own.
(define own-queue-history-body
  '((provide start)
    (define (start cell-ref cell-swap!)
      (cell-swap! (cell-ref) (make-history #:queues (list (undo-queue 'person (lambda (source) (eq? source 'person))))))
      (lambda (change before) (define h (cell-ref)) (cell-swap! h (history-record h change before #:source 'person #:group (gensym)))))))

(define (typing doc i) (document-change (changes-single (rope-length (document-text doc)) i i "x")))
(define (text-of c) (rope->string (document-text (cell-value c))))
(define (ms thunk) (define t0 (current-inexact-milliseconds)) (define v (thunk)) (values v (- (current-inexact-milliseconds) t0)))
(define (say ok? what) (printf "~a ~a\n" (if ok? "yes  " "NO   ") what))

(module+ main
  (define first-text (apply string-append (for/list ([i (in-range 100000)]) "words ")))
  (define documents-cell (cell (document (string->rope first-text) empty-property-set) #f '()))
  (define history-cell (cell #f #f '()))
  (define (doors c) (values (lambda () (cell-value c)) (lambda (old new) (cell-swap! c old new))))
  (define (start-part name body c #:attach? [attach? #t])
    (define-values (start custodian) (load-part name body #:attach? attach?))
    (define-values (ref swap!) (doors c))
    (values (call-with-values (lambda () (start ref swap!)) list) custodian))

  ;; 1. the shipped parts, and some typing
  (define-values (docs1 docs1-custodian) (start-part 'documents documents-body documents-cell))
  (define-values (hist1 hist1-custodian) (start-part 'history history-body history-cell))
  (define (type! commit record n from)
    (for ([i (in-range n)])
      (define change (typing (cell-value documents-cell) (+ from i)))
      (define before (commit change))
      (when record (record change before))))
  (type! (car docs1) (car hist1) 500 0)
  (say (= (string-length (text-of documents-cell)) (+ 500 (string-length first-text))) "the shipped parts took 500 keys")

  ;; 2. both parts are ended without being asked for anything, and new instances of the same parts take the cells over
  (custodian-shutdown-all docs1-custodian) (custodian-shutdown-all hist1-custodian)
  (define-values (parts2 t-take) (ms (lambda ()
                                       (define-values (d c1) (start-part 'documents2 documents-body documents-cell))
                                       (define-values (h c2) (start-part 'history2 history-body history-cell))
                                       (list d h))))
  (define docs2 (car parts2)) (define hist2 (cadr parts2))
  (printf "     taking both cells over, parts loaded from source: ~a ms\n" (/ (round (* 10 t-take)) 10.0))
  (say ((caddr hist2)) "the new history part recognises the old history")
  (type! (car docs2) (car hist2) 10 600)
  (define undone
    (for/sum ([i (in-range 510)])
      (define change ((cadr hist2) (cell-value documents-cell)))
      (cond [change ((car docs2) change) 1] [else 0])))
  (say (and (= undone 510) (string=? (text-of documents-cell) first-text))
       (format "the new parts undid all 510 steps, 500 of them made by the old parts (~a undone)" undone))

  ;; 3. a new part that does not share the text library does not recognise what the cell holds
  (define-values (stranger _c) (start-part 'history3 history-body history-cell #:attach? #f))
  (say (not ((caddr stranger))) "a part with its own copy of the text library does NOT recognise the history (so the library is attached once)")

  ;; 4. a history made with a queue that is a closure of a part keeps that part's code alive
  (define-values (own own-custodian) (start-part 'history4 own-queue-history-body history-cell))
  (custodian-shutdown-all own-custodian)
  ;; the part is ended; recording a step for 'person and undoing it asks the queue's procedure, which the ended part made
  (let* ([d (cell-value documents-cell)]
         [h (history-record (cell-value history-cell) (typing d 0) d #:source 'person)])
    (define-values (d2 inv) (change-apply (typing d 0) d))
    (define-values (h2 change sel) (history-undo h d2))
    (say (and h2 change #t) "a history whose queue is a part's closure still records and undoes after that part is ended: its code lives on in the value"))
  (set-cell-value! history-cell (make-history #:queues (list (queue-for 'person))))

  ;; 5. a faulty replacement on trial, and going back
  (define (trial damage)
    (define honest-before (cell-value documents-cell))
    (begin-trial! documents-cell)
    (define-values (faulty faulty-custodian) (start-part (gensym 'faulty) (faulty-body damage) documents-cell))
    ;; each key is made against what the cell holds, as a caller would make it; the kernel keeps the call, then enters the part
    (for ([i (in-range 1000)])
      (define change (typing (cell-value documents-cell) i))
      (keep-call! documents-cell change)
      ((car faulty) change))
    (define damaged (text-of documents-cell))
    (custodian-shutdown-all faulty-custodian)
    (define-values (refused t-back)
      (ms (lambda ()
            (set-cell-value! documents-cell (cell-before documents-cell))
            (define-values (shipped c) (start-part (gensym 'documents) documents-body documents-cell))
            (for/sum ([change (in-list (reverse (cell-calls documents-cell)))])
              (with-handlers ([exn:fail? (lambda (e) 1)]) ((car shipped) change) 0)))))
    (define honest
      (for/fold ([d honest-before]) ([i (in-range 1000)])
        (define-values (d2 inv) (change-apply (typing d i) d)) d2))
    (printf "     ~a: going back and playing 1,000 kept calls again took ~a ms; ~a were refused\n" damage (/ (round (* 10 t-back)) 10.0) refused)
    (say (not (string=? damaged (rope->string (document-text honest)))) "  the faulty part had damaged the document (as meant)")
    (say (string=? (text-of documents-cell) (rope->string (document-text honest)))
         "  after going back the document is exactly what an honest part would have made"))
  (trial 'wrong-character)
  (trial 'lost-changes))
