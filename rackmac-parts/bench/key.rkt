#lang racket/base
;; What documents and undo cost as parts (docs/REDESIGN.md §3.6): the same work on the same text, three ways in one run.
;;   Rally's text alone   applying the change and recording it for undo, called directly: Rally's share
;;   inside the core      the kernel's own store and history, through a command on the loop
;;   as parts             the text, documents and history parts, through a command on the loop
;; What the parts take above Rally's share is Rackmac's. No window: neither layout nor drawing is in it.
;; For each piece of work it gives the median, the 99th percentile and the slowest, and how many of the slow ones had a
;; garbage collection in them. Run:
;;   racket rackmac-parts/bench/key.rkt [KEYS [PROPERTIES]]     PROPERTIES: how many, 2000 when left out
(require racket/file racket/list racket/match racket/runtime-path racket/vector
         "../../rackmac-kernel/main.rkt"
         (only-in "../../rackmac-kernel/part/text.rkt" string->rope make-document document-text rope-length [text-change rally-change] [change-apply rally-apply])
         (only-in "../../rackmac-kernel/part/undo.rkt" empty-history [history-record rally-record] [history-undo rally-undo])
         (only-in "../../rackmac-kernel/part/documents.rkt" snapshot-value snapshot-version)
         (only-in "../../rackmac-kernel/private/text.rkt" empty-property-set property-set-put))
(define-runtime-path parts-dir "..")

(define-values (keys properties)
  (match (vector-map string->number (current-command-line-arguments)) [(vector) (values 3000 2000)] [(vector k) (values k 2000)] [(vector k p) (values k p)]))
(define undos 200)
(define pastes 20)

;; ---- the text: 200 pages of about 3,000 characters, two properties in a paragraph ---------------------

(define paragraph (string-append (apply string-append (for/list ([_ (in-range 100)]) "words ")) "\n"))
(define paragraphs 1000)
(define content (apply string-append (for/list ([_ (in-range paragraphs)]) paragraph)))
(define settings
  (append* (for/list ([i (in-range (quotient properties 2))])
             (define at (* i (string-length paragraph)))
             (list (list (+ at 6) (+ at 17) 'bold #t) (list (+ at 60) (+ at 90) 'link "https://example.org")))))
(define middle (quotient (string-length content) 2))
(define ten-pages (make-string 30000 #\p))

;; ---- the three ways -------------------------------------------------------------------------------

;; type, paste: (place string) -> void. undo: -> void. commit: one change by itself, without a command.
(struct way (name type paste undo commit length))

(define (rally-alone)
  (define d (make-document (string->rope content) settings))
  (define h empty-history)
  (define group 0)
  (define next #f)
  (define (change! at new g)
    (define c (rally-change d (list (list at at new))))
    (define-values (after _inverse) (rally-apply c d))
    (set! h (rally-record h c d #:group g #:time 0))
    (set! d after))
  (way "Rally's text alone"
       ;; as the history part groups it: typing that goes on where it was
       (lambda (at new) (unless (eqv? at next) (set! group (add1 group))) (set! next (add1 at)) (change! at new group))
       (lambda (at new) (change! at new #f))
       (lambda ()
         (define-values (h2 c _s) (rally-undo h d))
         (define-values (after _inverse) (rally-apply c d))
         (set! h h2)
         (set! d after))
       (lambda (at new) (change! at new #f))
       (lambda () (rope-length (document-text d)))))

(define-command (kernel-replace [at number-type] [new string-type] [label string-type])
  #:title "Replace" #:help "Puts a text in."
  (make-transaction (context-document ctx) (text-change (list (list at at new)))
                    #:base (document-record-version (context-record ctx)) #:label label))
(define-command (kernel-undo) #:title "Undo" #:help "Takes the last step back."
  (undo-transaction (current-workspace) (context-document ctx)))
(define (inside)
  (define ref (workspace-next-docref (current-workspace)))
  (define (workspace! c) (void (task-commit! (make-transaction 'workspace c #:base (workspace-version (current-workspace))))))
  (workspace! (open-change 'text (make-text-value content #:properties (for/fold ([ps empty-property-set]) ([s (in-list settings)]) (apply property-set-put ps s))) #f))
  (workspace! (view-change 'main (make-view-state ref)))
  (define (run name . arguments)
    (define outcome (run-command name (make-context (current-workspace) #:view 'main #:source 'key) #:arguments arguments))
    (unless (eq? outcome 'done) (error 'inside "~a: ~s" name outcome)))
  (define (record) (workspace-ref* (current-workspace) ref))
  (way "inside the core"
       (lambda (at new) (run 'kernel-replace at new "Typing"))
       (lambda (at new) (run 'kernel-replace at new "Paste"))
       (lambda () (run 'kernel-undo))
       (lambda (at new) (task-commit! (make-transaction ref (text-change (list (list at at new))) #:base (document-record-version (record)))))
       (lambda () (text-value-length (document-record-value (record))))))
(define (workspace-ref* w ref) (hash-ref (workspace-documents w) ref))

(define (load-shipped! name)
  (define folder (build-path parts-dir name))
  (define-values (manifest hash) (read-part-manifest folder))
  (define wanted (append (for/list ([p (in-list (part-manifest-provides manifest))]) (list 'provide (second p))) (part-manifest-needs manifest)))
  (load-part! folder #:from 'shipped #:approval (make-approval hash (part-manifest-id manifest) wanted)))
(define (as-parts)
  (define documents (load-shipped! "documents"))
  (appoint-provider! (part-owner documents) 'documents #:on-trial? #f)
  (define history (load-shipped! "history"))
  (appoint-provider! (part-owner history) 'history #:on-trial? #f)
  (load-shipped! "text")
  (define (ask service operation . arguments)
    (apply (hash-ref (service-ref service (root-scope-chain (current-workspace) (current-registry) 'workspace)) operation) arguments))
  (define id (ask 'documents 'open 'text (make-document (string->rope content) settings)))
  (define d (ask 'documents 'hand id '(read commit-one commit)))
  (define (run name . arguments)
    (define outcome (run-command name (make-context (current-workspace) #:source 'key) #:arguments (cons d arguments)))
    (unless (eq? outcome 'done) (error 'as-parts "~a: ~s" name outcome)))
  (way "as parts"
       (lambda (at new) (run 'type-text at at new))
       (lambda (at new) (run 'paste-text at at new))
       (lambda () (run 'undo))
       (lambda (at new)
         (define s (ask 'documents 'read id))
         (ask 'documents 'commit-one id (snapshot-version s) (rally-change (snapshot-value s) (list (list at at new))) (hasheq)))
       (lambda () (rope-length (document-text (snapshot-value (ask 'documents 'read id)))))))

;; ---- timing ---------------------------------------------------------------------------------------

(define collections (make-log-receiver (current-logger) 'debug 'GC))
;; When each collection began and ended, since the last time this was asked.
(define (collections-now)
  (let loop ([found '()])
    (match (sync/timeout 0 collections)
      [#f found]
      [(vector _ _ info _)
       (define v (struct->vector info))
       (loop (cons (cons (vector-ref v (- (vector-length v) 2)) (vector-ref v (- (vector-length v) 1))) found))])))

(define (now) (current-inexact-milliseconds))
(define (tidy ms) (real->decimal-string ms 3))
(define (row label n work)
  (void (collections-now))
  (define spans (for/list ([i (in-range n)]) (define start (now)) (work i) (cons start (now))))
  (define gcs (collections-now))
  (define (ms s) (- (cdr s) (car s)))
  (define sorted (sort (map ms spans) <))
  (define (at p) (list-ref sorted (min (sub1 n) (inexact->exact (floor (* p n))))))
  (define slow (filter (lambda (s) (> (ms s) (max 0.5 (* 3 (at 0.5))))) spans))
  (define (collected? s) (for/or ([g (in-list gcs)]) (and (<= (car g) (cdr s)) (<= (car s) (cdr g)))))
  (printf "  ~a median ~a  99% ~a  slowest ~a   slow ones ~a, with a collection ~a\n" (string-append label (make-string (max 0 (- 26 (string-length label))) #\space))
          (tidy (at 0.5)) (tidy (at 0.99)) (tidy (last sorted)) (length slow) (count collected? slow)))

;; What entering a part takes and nothing else, for the slow ones above all.
(define (measure-empty-calls)
  (define folder (make-temporary-directory))
  (define file (build-path folder "empty.rkt"))
  (with-output-to-file file (lambda () (for-each displayln '("#lang rackmac/part" "(provide start)" "(define (start _grants) (lambda () #t))"))))
  (define part (load-part! file))
  (delete-directory/files folder)
  (define nothing (part-started part))
  (printf "an empty part\n")
  (row "a call that does nothing" keys (lambda (_) (nothing)))
  (end-part! part))

(define (measure w)
  (match-define (way name type paste undo commit len) w)
  (printf "~a\n" name)
  (define long-ago (len))
  (for ([i (in-range 200)]) (type middle "w"))   ; warm
  (collect-garbage)
  (row "a key" keys (lambda (i) (type (+ middle i) "x")))
  (row "a key at a random place" keys (lambda (i) (type (random long-ago) "x")))
  (row "one change, no command" keys (lambda (i) (commit (+ middle i) "y")))
  (row "undo of one step" undos (lambda (_) (undo)))
  (row "pasting ten pages" pastes (lambda (_) (paste middle ten-pages)))
  (row "undo of such a paste" pastes (lambda (_) (undo))))

(module+ main
  (printf "Racket ~a, ~a characters (about 200 pages), ~a properties, ~a keys. Milliseconds.\n" (version) (string-length content) (length settings) keys)
  (define ways (list (rally-alone) (inside) (as-parts)))
  (start-kernel!)
  (for ([round (in-range 3)])
    (printf "--- round ~a\n" (add1 round))
    (for-each measure ways)
    (measure-empty-calls))
  (define reports (recent-reports 5))
  (unless (null? reports) (printf "reports: ~s\n" (map (lambda (r) (list (report-level r) (report-subject r) (report-message r))) reports))))
