#lang racket/base
;; What is computed from a document in the background, such as how a note looks when it is formatted:
;;
;;   (register! 'derived 'markdown-look (derived formatted-look 40) #:scope (in-kind 'markdown))
;;
;; The procedure is given the document's value, once nothing has changed it for so many milliseconds. What it gives is in the
;; record's `derived` under the entry's name. It is no part of the document: nobody undoes or saves it. A decoration set there
;; moves with each edit until the next one is computed. What comes out as it stands there already is left, and what is computed after the same pause goes to
;; the window together: each time the looks of a text change, all its pages are laid out again, and a letter that is typed meanwhile waits for that.
(require racket/contract/base racket/list racket/treelist (only-in "../rally/rally/main.rkt" call-after call-soon signal-observe! signal-peek) (only-in "../rally/rally/editor.rkt" decoration-set->list decoration-set?)
         "../rackmac-kernel/main.rkt" (only-in "derive-again.rkt" on-derive-again!) "entries.rkt" "registry-changes.rkt" "workspace.rkt")
(provide derived derived? derived-compute derived-pause derived-of derived-when derived-paper?
         (contract-out
          [pause-after (-> (>=/c 0) (>=/c 0))]        ; how long the text has to rest before what took so long is computed again, in milliseconds
          ;; For what cannot wait until it is there, such as a page to print. done: is given the record with all that is computed from it for paper computed now, on the window's thread.
          [with-derived-for-paper! (-> document-record? workspace? (-> document-record? any) void?)]))

(define-registry-kind derived
  #:key symbol? #:value derived? #:role 'task #:access '(documents read)
  #:doc "Something computed from a document in the background.")

;; What was computed can be slides, which have pages of their own (printing.rkt, which is loaded only when it is wanted).
(define-registry-kind paper-slides
  #:key symbol? #:value (-> document-record? any/c) #:access '(documents read)
  #:doc "Gives the slides of a document, as a reader of presentations gives them, for Print and Export as PDF. #f while there are none.")

;; Of one value of one document. asked: the version it was last wanted for, and entry: by which entry, since another of the same name may give
;; something else. ask: is another each time it is wanted, also of the same version by the same entry (derive-again!). computing?: whether a task is at it; there is never more than one. took: how many
;; milliseconds the last one took, and the next waits for a pause that goes by it (pause-after). Only Rally's interface thread uses these.
(struct job (asked entry ask computing? took) #:transparent)
(define (asked? j version e) (and (eqv? (job-asked j) version) (eq? (job-entry j) e)))
(define jobs (hash))   ; (cons document name) -> job
(define (set-job! key j) (set! jobs (hash-set jobs key j)))

;; What the last look was at: a caret that moved, or a message, asks for nothing.
(define seen (cons #f #f))
(define functions '())      ; and how the functions of parts stood (registry-changes.rkt): when that is other, all is worked out again
(define (look-at! w)
  (define r (current-registry))
  (define now (cons (workspace-documents w) (registry-generation r)))
  (unless (and (eq? (car seen) (car now)) (eqv? (cdr seen) (cdr now)))
    (set! seen now)
    (define functions-then functions)
    (set! functions (functions-now))
    (unless (equal? functions functions-then) (set! jobs (for/hash ([(key j) (in-hash jobs)]) (values key (struct-copy job j [asked #f])))))
    (look-again! w r)))
(define (wanted-of w r number)          ; name -> entry
  (define chain (root-scope-chain w r number))
  (for/hash ([e (in-list (reverse (resolve-every 'derived chain)))]     ; of those with one name the nearest is what is left
             #:when (let ([setting (derived-when (entry-value e))]) (or (not setting) (setting-ref setting chain))))
    (values (entry-key e) e)))
(define (look-again! w r)
  (define wanted
    (for*/hash ([number (in-treelist (workspace-order w))] [(name e) (in-hash (wanted-of w r number))]) (values (cons number name) e)))
  ;; whoever registered it is gone, or it no longer applies here
  (for* ([(number record) (in-hash (workspace-documents w))] [name (in-hash-keys (document-record-derived record))]
         #:unless (hash-has-key? wanted (cons number name)))
    (arrange! (derived-change number (document-record-version record) name #f)))
  (set! jobs (for/hash ([(key j) (in-hash jobs)] #:when (hash-has-key? wanted key)) (values key j)))
  (for ([(key e) (in-hash wanted)])
    (define version (document-record-version (workspace-document w (car key))))
    (define j (hash-ref jobs key (lambda () (job #f #f #f #f 0))))
    (define ask (box #f))
    (unless (asked? j version e)
      (set-job! key (job version e ask (job-computing? j) (job-took j)))
      (unless (job-computing? j) (compute-after-pause! key e ask)))))

;; What a part computes takes turns from the letters that are typed meanwhile. In a long document it is therefore not begun between two keys, which are some 100 to 300 ms apart,
;; but once the person has stopped: after four times as long as it takes, up to half a second, and never sooner than it takes. What shows already moves with the text until then.
(define longest-pause 500)
(define (pause-after took) (max took (min (* 4 took) longest-pause)))

;; Those of a document that have the same pause go together, so that they begin together: by the one that takes longest.
(struct group (document pause) #:transparent)
(define (group-of key e) (group (car key) (derived-pause (entry-value e))))
(define (jobs-of g) (for/list ([(key j) (in-hash jobs)] #:when (and (job-entry j) (equal? (group-of key (job-entry j)) g))) j))
(define (compute-after-pause! key e ask)
  (define last-took (apply max 0 (map job-took (jobs-of (group-of key e)))))
  (void (call-after (max (derived-pause (entry-value e)) (pause-after last-took))
                    (lambda ()
                      (define j (hash-ref jobs key #f))
                      (when (and j (eq? (job-ask j) ask) (not (job-computing? j))) (compute! key e ask))))))

(define (compute! key e ask)
  (define record (workspace-document (signal-peek workspace-signal) (car key)))
  (when record
    (define began (current-inexact-monotonic-milliseconds))
    (set-job! key (struct-copy job (hash-ref jobs key) [asked (document-record-version record)] [entry e] [ask ask] [computing? #t]))
    (spawn-task #:name (cdr key) #:parallel? (eq? (owner-from (entry-owner e)) 'kernel)
                (lambda (_w)
                  (define change #f)
                  ;; whatever becomes of it, the next one may start
                  (dynamic-wind
                   void
                   (lambda ()
                     (define made (made-of e record))
                     (unless (same? made (hash-ref (document-record-derived record) (cdr key) #f))
                       (set! change (derived-change (car key) (document-record-version record) (cdr key) made))))
                   (lambda ()
                     (define took (- (current-inexact-monotonic-milliseconds) began))
                     (call-soon (lambda ()
                                  (ended! key ask took)
                                  (hand-over! (group-of key e) change)))))))))
;; What stands in the record has moved with the edits since, as this one would.
(define (same? made there)
  (or (equal? made there)
      (and (decoration-set? made) (decoration-set? there) (equal? (decoration-set->list made) (decoration-set->list there)))))

;; What was computed and waits for the others of its group that are still being computed, the newest first; but not for one that takes much longer.
(define longest-wait 200)
(define ready (hash))      ; group -> changes
(define (hand-over! g change)
  (define waiting (hash-ref ready g '()))
  (when change
    (set! ready (hash-set ready g (cons change waiting)))
    (when (null? waiting) (void (call-after longest-wait (lambda () (hand-over-now! g))))))
  (unless (ormap job-computing? (jobs-of g)) (hand-over-now! g)))
(define (hand-over-now! g)
  (define changes (reverse (hash-ref ready g '())))
  (set! ready (hash-remove ready g))
  (unless (null? changes) (apply arrange! changes)))
(define (made-of e record) ((derived-compute (entry-value e)) (if (eq? (derived-of (entry-value e)) 'record) record (document-record-value record))))

(define (with-derived-for-paper! record w done)
  (define wanted (filter (lambda (its) (derived-paper? (entry-value (cdr its)))) (hash->list (wanted-of w (current-registry) (document-record-ref record)))))
  (let next ([wanted wanted] [record record])
    (cond
      [(null? wanted) (call-soon (lambda () (done record)))]
      [else
       (define-values (name e) (values (car (first wanted)) (cdr (first wanted))))
       (spawn-task #:name name #:parallel? (eq? (owner-from (entry-owner e)) 'kernel)
                   (lambda (_w)
                     (define now record)       ; without what cannot be computed
                     (dynamic-wind
                      void
                      (lambda ()
                        (define made (made-of e record))
                        (set! now (struct-copy document-record record [derived (hash-set (document-record-derived record) name made)])))
                      (lambda () (call-soon (lambda () (next (rest wanted) now)))))))]))
  (void))
(define (ended! key ask took)
  (define j (hash-ref jobs key #f))
  (when j
    (set-job! key (struct-copy job j [computing? #f] [took took]))
    (unless (eq? (job-ask j) ask) (compute-after-pause! key (job-entry j) (job-ask j)))))

(define (again! name)
  (set! jobs (for/hash ([(key j) (in-hash jobs)]) (values key (if (eq? (cdr key) name) (struct-copy job j [asked #f]) j))))
  (look-again! (signal-peek workspace-signal) (current-registry)))

(void (signal-observe! workspace-signal look-at!)
      (on-derive-again! (lambda (name) (call-soon (lambda () (again! name)))))
      (signal-observe! (registry-signal) (lambda (_) (look-at! (signal-peek workspace-signal)))))
