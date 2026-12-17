#lang racket/base
;; Extensions' transaction filters, listeners and state fields on tabs in the new engine
;; (docs/TEXT-ENGINE-DESIGN.md §4.4 and §7; #547, Wave D's D1). Pure: no GUI. rackmac/api exports
;; these through buffer-api.rkt, with contracts.
;;
;; A state's configuration is fixed when the state is made, and extensions load and unload while tabs
;; are open. So, as ext-marks.rkt does for decorations, ONE filter, ONE listener and ONE field are
;; registered for every plain-text state (engine-extensions.rkt), and each consults the registry
;; below when it runs: a filter an extension adds applies at once to every open engine tab, and
;; unloading the extension removes it from all of them.
;;
;;   filters    (state transaction) -> #f or a string to refuse (the string says why, in the status
;;              bar), a transaction made from the same state to rewrite the edit (#558; the next
;;              filters see the rewrite, and it is what applies), anything else to let it through.
;;              A transaction made from another state is reported and skipped (the edit goes on as
;;              it was). Pure: no side effects (a filter may run for a
;;              transaction that is then refused by another). They see only the edits a person or a
;;              command makes: a transaction that changes the text, not Undo or Redo (refusing those
;;              would leave the history out of step), and not one kept out of undo (a page the app
;;              writes, a file reloaded). The views, the markers and the comment anchors map through
;;              the transaction the filters let through (view.rkt's doc-dispatch!).
;;   listeners  (old-state new-state transaction) -> any, after a transaction that changed the text
;;              commits, Undo and Redo included; the only place side effects belong.
;;   fields     a value in every engine tab's state: #:init (a value, or a procedure of the state) and
;;              #:update (old-value transaction new-state) -> new-value, pure, run for every
;;              transaction. set-field-effect sets one outright (not an edit: no undo step).
;;
;; An extension's procedure that raises is reported and skipped: the keystroke still applies (a
;; filter that raises lets the transaction through; a field that raises keeps its old value; a
;; listener that raises does not undo the commit). A filter, or a listener, that takes longer than the
;; budget is reported by its extension's name. Reports go through `extension-reporter` (buffer-api.rkt
;; sends them to Messages), at most once per extension, item and kind per report interval, so a slow
;; filter does not write a line per keystroke.
(require racket/list "../text-lib.rkt" "engine-extensions.rkt" (only-in "../owner.rkt" register-undo! current-extension extension-name))
(provide ext-transactions-extension ext-filter-names ext-listener-names ext-field-names
         register-ext-filter! unregister-ext-filter! register-ext-listener! unregister-ext-listener!
         register-ext-field! ext-field? ext-field-name state-ext-field-value set-field-effect has-ext-fields?
         set-field-effect-field ext-refusals ext-last-refusal
         transaction-filterable?
         extension-reporter set-extension-reporter! transaction-budget-ms set-transaction-budget-ms!
         report-interval-ms set-report-interval-ms! reset-report-throttle! report-extension-problem!)

;; ---- reporting --------------------------------------------------------------------------------------

;; (kind who item text) -> any. kind: 'error, 'slow, 'refused (a filter's reason, for the status bar)
;; or 'unsupported (a tab that cannot honour them). who: the extension's name; item: the filter's,
;; listener's or field's name.
(define reporter (lambda (kind who item text) (log-warning "rackmac extensions: ~a" text)))
(define (extension-reporter) reporter)
(define (set-extension-reporter! f) (set! reporter f))

;; The time the extensions' filters together, or listeners together, may take for one transaction.
;; A keystroke has about 16 ms to be drawn; the extensions get a few of them.
(define budget-ms 4.0)
(define (transaction-budget-ms) budget-ms)
(define (set-transaction-budget-ms! ms) (set! budget-ms ms))

(define interval-ms 60000.0)
(define (report-interval-ms) interval-ms)
(define (set-report-interval-ms! ms) (set! interval-ms ms))
(define last-reported (make-hash))   ; (list kind who item) -> monotonic ms
(define (reset-report-throttle!) (hash-clear! last-reported))

(define (now) (current-inexact-monotonic-milliseconds))

;; Reports unless the same kind, extension and item was reported within the interval. 'refused is
;; never throttled: it answers what the person just did.
(define (report-extension-problem! kind who item text)
  (define key (list kind who item))
  (define t (now))
  (define last (hash-ref last-reported key #f))
  (when (or (eq? kind 'refused) (not last) (>= (- t last) interval-ms))
    (hash-set! last-reported key t)
    (with-handlers ([exn:fail? (lambda (e) (log-error "rackmac extensions: reporting failed: ~a" (exn-message e)))])
      (reporter kind who item text))))

;; ---- the registry -----------------------------------------------------------------------------------

;; who: the name of the extension loading when the entry was registered, or #f outside loading.
(struct entry (name proc priority seq who))
(define filters '())     ; sorted entries
(define listeners '())
(define fields '())      ; sorted entries whose proc is an ext-field
(define seq 0)

(define (loading-extension-name)
  (define e (current-extension))
  (and e (let ([n (extension-name e)]) (if (string? n) n (format "~a" n)))))
(define (who-of e) (or (entry-who e) (format "~a" (entry-name e))))

(define (insert-entry lst e)
  (sort (cons e (filter (lambda (x) (not (eq? (entry-name x) (entry-name e)))) lst))
        (lambda (a b) (or (< (entry-priority a) (entry-priority b))
                          (and (= (entry-priority a) (entry-priority b)) (< (entry-seq a) (entry-seq b)))))))
(define (remove-entry lst name) (filter (lambda (x) (not (eq? (entry-name x) name))) lst))
(define (find-entry lst name) (for/first ([e (in-list lst)] #:when (eq? (entry-name e) name)) e))

;; Adds (or replaces, keeping its place) the entry `name` in the list `get`/`set` hold, and records the
;; undo with the extension loading now: unloading it puts back what was there before.
(define (register! kind get set name proc priority)
  (define old (find-entry (get) name))
  (set! seq (add1 seq))
  (define e (entry name proc priority (if old (entry-seq old) seq) (loading-extension-name)))
  (set (insert-entry (get) e))
  (register-undo! kind (lambda ()
                         (when (eq? (find-entry (get) name) e)     ; not replaced since
                           (set (if old (insert-entry (get) old) (remove-entry (get) name))))))
  e)

(define (register-ext-filter! name proc #:priority [priority 0])
  (void (register! 'transaction-filter (lambda () filters) (lambda (v) (set! filters v)) name proc priority)))
(define (unregister-ext-filter! name) (set! filters (remove-entry filters name)))
(define (register-ext-listener! name proc #:priority [priority 0])
  (void (register! 'transaction-listener (lambda () listeners) (lambda (v) (set! listeners v)) name proc priority)))
(define (unregister-ext-listener! name) (set! listeners (remove-entry listeners name)))
(define (ext-filter-names) (map entry-name filters))
(define (ext-listener-names) (map entry-name listeners))
(define (ext-field-names) (map entry-name fields))

;; A field: its name, its init and its update. Its value in a state is found by the field itself (eq),
;; so a field registered again under the same name (an extension reloaded) starts from its init.
(struct ext-field (name init update))
(define (register-ext-field! name #:init init #:update update #:priority [priority 0])
  (define f (ext-field name init update))
  (register! 'state-field (lambda () fields) (lambda (v) (set! fields v)) name f priority)
  f)
(define (field-registered? f) (for/or ([e (in-list fields)]) (eq? (entry-proc e) f)))

;; ---- which transactions filters see -------------------------------------------------------------------

(define (transaction-filterable? tr)
  (and (transaction-doc-changed? tr)
       (not (memq (transaction-annotation tr user-event-annotation) '(undo redo)))
       (not (eq? (transaction-annotation tr add-to-history-annotation #t) #f))))

;; Over budget: the slowest is named.
(define (check-budget! kind timings)
  (define total (for/sum ([t (in-list timings)]) (cdr t)))
  (when (and (pair? timings) (> total budget-ms))
    (define slow (argmax cdr timings))
    (define e (car slow))
    (report-extension-problem!
     'slow (who-of e) (entry-name e)
     (format "~a: its ~a ~a took ~a ms of one edit (the budget is ~a ms for every extension's ~as together), so typing is slower."
             (who-of e) kind (entry-name e) (real->decimal-string (cdr slow) 1) (real->decimal-string budget-ms 1) kind))))

(define (report-raise! kind e exn)
  (report-extension-problem! 'error (who-of e) (entry-name e)
                             (format "~a: its ~a ~a failed and was skipped: ~a" (who-of e) kind (entry-name e) (exn-message exn))))

;; ---- the one filter -----------------------------------------------------------------------------------

(define (run-filters s tr)
  (cond
    [(or (null? filters) (not (transaction-filterable? tr))) tr]
    [else
     (let loop ([es filters] [timings '()] [tr tr])
       (cond
         [(null? es) (check-budget! "filter" timings) tr]
         [else
          (define e (car es))
          (define t0 (now))
          (define r (with-handlers ([exn:fail? (lambda (x) (report-raise! "filter" e x) #t)])
                      ((entry-proc e) s tr)))
          (define timings* (cons (cons e (- (now) t0)) timings))
          (cond
            [(or (not r) (string? r))
             (check-budget! "filter" timings*)
             (set! refusals (add1 refusals))
             (set! last-refusal (and (string? r) r))
             (when (string? r) (report-extension-problem! 'refused (who-of e) (entry-name e) r))
             #f]
            ;; a rewrite (#558): the next filters see it, and it is what applies
            [(and (transaction? r) (eq? (transaction-start r) s)) (loop (cdr es) timings* r)]
            [(transaction? r)
             (report-extension-problem!
              'error (who-of e) (entry-name e)
              (format "~a: its filter ~a gave back a transaction made for another state, so it was skipped (a filter's rewrite must be made from the state it is given)."
                      (who-of e) (entry-name e)))
             (loop (cdr es) timings* tr)]
            [else (loop (cdr es) timings* tr)])]))]))

;; Refusals so far, and the last one's reason (#f when the filter gave none): text-engine/document.rkt
;; reads them so a refused edit group can say why (patch.rkt's message), from the filter's own words.
(define refusals 0)
(define last-refusal #f)
(define (ext-refusals) refusals)
(define (ext-last-refusal) last-refusal)

;; ---- the one listener -----------------------------------------------------------------------------------

(define (run-listeners old new tr)
  (when (and (pair? listeners) (transaction-doc-changed? tr))
    (define timings
      (for/list ([e (in-list listeners)])
        (define t0 (now))
        (with-handlers ([exn:fail? (lambda (x) (report-raise! "listener" e x))])
          ((entry-proc e) old new tr))
        (cons e (- (now) t0))))
    (check-budget! "listener" timings)))

;; ---- the one field: an immutable hasheq, ext-field -> value ------------------------------------------

;; value: (cons ext-field value), set outright after the field's update.
(define set-field-type (effect-type 'extension-field-set))
(define (set-field-effect f v) (effect set-field-type (cons f v)))
;; The field an effect sets, or #f when it is not a field's set.
(define (set-field-effect-field e) (and (effect-of? e set-field-type) (car (effect-value e))))

(define (init-value f s)
  (define init (ext-field-init f))
  (if (procedure? init) (init s) init))

(define (update-fields old tr new-state)
  (define start (transaction-start tr))
  (define sets (for/list ([e (in-list (transaction-effects tr))] #:when (effect-of? e set-field-type)) (effect-value e)))
  (for/fold ([h (hasheq)]) ([e (in-list fields)])
    (define f (entry-proc e))
    (define set (assq f sets))
    (define v
      (cond
        [set (cdr set)]
        [else
         (define before (if (hash-has-key? old f)
                            (hash-ref old f)
                            (with-handlers ([exn:fail? (lambda (x) (report-raise! "field's init" e x) (void))])
                              (init-value f start))))
         (with-handlers ([exn:fail? (lambda (x) (report-raise! "field" e x) before)])
           ((ext-field-update f) before tr new-state))]))
    (hash-set h f v)))

(define fields-field (state-field 'extension-fields #:init (hasheq) #:update update-fields))

(define (has-ext-fields? s) (with-handlers ([exn:fail? (lambda (e) #f)]) (state-field-ref s fields-field) #t))

;; A field registered after the state was made reads as its init for that state, made once.
(define inits (make-weak-hasheq))   ; state -> (hasheq field -> value)
(define (state-ext-field-value s f)
  (unless (field-registered? f)
    (raise-arguments-error 'state-field-value "the field is no longer registered (its extension was unloaded or registered it again)"
                           "field" (ext-field-name f)))
  (unless (has-ext-fields? s)
    (raise-arguments-error 'state-field-value "this state has no extension fields (it was not made for a tab in the text engine)"
                           "field" (ext-field-name f)))
  (define h (state-field-ref s fields-field))
  (if (hash-has-key? h f)
      (hash-ref h f)
      (let ([made (hash-ref! inits s hasheq)])
        (cond [(hash-has-key? made f) (hash-ref made f)]
              [else (define v (init-value f s))
                    (hash-set! inits s (hash-set made f v))
                    v]))))

;; ---- registered for every plain-text state ---------------------------------------------------------------

(define ext-transactions-extension
  (list fields-field
        (transaction-filter 'extension-filters run-filters)
        (transaction-listener 'extension-listeners run-listeners)))
;; 100: after every built-in field (they read none of these, and these read none of them).
(register-engine-extension! 'plain-text 'extension-transactions ext-transactions-extension #:priority 110)  ; after structure (100), so extension fields can read it
