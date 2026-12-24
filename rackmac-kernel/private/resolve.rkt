#lang racket/base
;; The one rule that finds an entry (docs/KERNEL.md §8.2 to §8.4), as pure functions over a workspace and a registry. A
;; chain is a snapshot: it is built once for an invocation and everything that invocation resolves is resolved in it, so
;; three lookups in one key event ask the region providers once.
(require racket/contract/base racket/list racket/path
         "value.rkt" "scope.rkt" "registry.rkt" "ambient.rkt" "cell.rkt" "settings.rkt" "service.rkt" "text.rkt" "text-kind.rkt" "errors.rkt" "log.rkt")
(provide (struct-out scope-chain) make-scope-chain root-scope-chain global-scope-chain
         kind-ancestors kind-is-a?
         resolve resolve-all resolve-every setting-ref setting-problems choose-provider)

;; levels: (listof scope?), narrowest first. kinds: the document's kind and its ancestors.
(struct scope-chain (levels kinds workspace registry) #:authentic)

(define (kind-ancestors kind r)
  (let loop ([kind kind] [seen '()])
    (define e (and kind (not (memq kind seen)) (newest-entry r 'document-kind kind)))
    (cond [e (cons kind (loop (document-kind-parent (entry-value e)) (cons kind seen)))]
          [(and kind (not (memq kind seen))) (list kind)]
          [else '()])))
(define (kind-is-a? kind ancestor r) (and (memq ancestor (kind-ancestors kind r)) #t))

(define (global-scope-chain w r) (scope-chain (list everywhere) '() w r))
;; The chain at a document, seen in no view.
(define (root-scope-chain w r root) (build-chain w r (and (docref? root) (workspace-document w root)) #f))
(define (make-scope-chain w r view-id)
  (define view (and view-id (hash-ref (workspace-views w) view-id #f)))
  (build-chain w r (and view (workspace-document w (view-state-ref view))) view))

(define (build-chain w r record view)
  (define kinds (if record (kind-ancestors (document-record-kind record) r) '()))
  (define outer
    (append (if record (list (in-document (document-record-ref record))) '())
            (map in-mode (remove-duplicates (append (if view (view-state-modes view) '()) (if record (document-record-modes record) '())) eq?))
            (map in-kind kinds)
            (if record (folder-levels (document-record-source record) w r) '())
            (list everywhere)))
  (define position (and view (selection-start (view-state-selection view))))
  (define regions (if position (regions-at (document-record-value record) position (scope-chain outer kinds w r)) '()))
  (scope-chain (append (map in-region regions) outer) kinds w r))

(define (selection-start s) (and (selection? s) (sel-range-from (selection-main s))))

;; The source's folder and those above it, deepest first, up to the setting kernel.folder-root when there is one.
(define (folder-levels source w r)
  (cond
    [(not source) '()]
    [else
     (define top (let ([v (and (newest-entry r 'setting 'kernel.folder-root) (setting-ref 'kernel.folder-root (global-scope-chain w r)))])
                   (and v (scope-value (in-folder v)))))
     (let loop ([folder (path-only (simple-form-path source))])
       (define-values (above _name _dir?) (split-path folder))
       (cons (in-folder folder)
             (if (or (not (path? above)) (equal? (path->directory-path folder) top)) '() (loop above))))]))

;; ---- regions (§8.6) -------------------------------------------------------------------------------

;; The names of the regions holding `position`, innermost first; at equal length, a decoration's before a provider's.
(define (regions-at value position chain)
  (define (holds? from to) (<= from position to))
  (define from-decorations
    (if (text-value? value)
        (for*/list ([field (in-hash-values (text-value-fields value))] #:when (decoration-set? field)
                    [d (in-list (decorations-in field (max 0 (sub1 position)) (add1 position)))]
                    [spec (in-value (decoration-spec d))]
                    #:when (and (hash? spec) (hash-ref spec 'region #f) (holds? (decoration-from d) (decoration-to d))))
          (list (hash-ref spec 'region) (- (decoration-to d) (decoration-from d)) 0))
        '()))
  (define from-providers
    (for*/list ([e (in-list (resolve-every 'region-provider chain))]
                [range (in-value (region-range e value position))]
                #:when (and range (holds? (car range) (cdr range))))
      (list (entry-key e) (- (cdr range) (car range)) 1)))
  (remove-duplicates (map first (sort (append from-decorations from-providers)
                                      (lambda (a b) (or (< (second a) (second b)) (and (= (second a) (second b)) (< (third a) (third b)))))))))
;; A provider that fails has been reported by the invoker, and is skipped.
(define (region-range e value position)
  (with-handlers ([exn:fail? (lambda (x) (log-kernel-problem "region ~a: ~a" (entry-key e) (exn-message x)) #f)])
    ((entry-value e) value position)))

;; ---- the rule (§8.4) ------------------------------------------------------------------------------

;; Where the entry's scope is in the chain, from 0, or #f when it does not apply there.
(define (level-of e chain)
  (define s (entry-scope e))
  (and (or (not (scope-kind s)) (memq (scope-kind s) (scope-chain-kinds chain)))
       (index-where (scope-chain-levels chain)
                    (lambda (l) (and (eq? (scope-level l) (scope-level s)) (equal? (scope-value l) (scope-value s)))))))

;; Narrower scope first; at one level, an entry also limited to a document kind, then by where the owner came from, then the
;; newest.
(define (order-key e level)
  (define o (entry-owner e))
  (list level (if (scope-kind (entry-scope e)) 0 1) (- (owner-rank o)) (- (eid-n (entry-id e)))))
(define (key<? a b)
  (cond [(null? a) #f] [(= (car a) (car b)) (key<? (cdr a) (cdr b))] [else (< (car a) (car b))]))
(define (in-order es chain)
  (map cdr (sort (for*/list ([e (in-list es)] [level (in-value (level-of e chain))] #:when level) (cons (order-key e level) e))
                 key<? #:key car)))

(define (resolve-all kind key chain)
  (define es (entries-for (scope-chain-registry chain) kind key))
  (in-order (if (eq? kind 'setting-value) (append (person-lines key chain) es) es) chain))
(define (resolve kind key chain)
  (define es (resolve-all kind key chain))
  (and (pair? es) (car es)))
;; Every entry of a kind that applies here, whatever its key, narrowest first.
(define (resolve-every kind chain) (in-order (entries-of (scope-chain-registry chain) kind) chain))

;; ---- settings -------------------------------------------------------------------------------------

;; The lines of the settings document as entries: the person's, and later than any registered one.
(define (person-lines name chain)
  (define record (workspace-document (scope-chain-workspace chain) settings-docref))
  (define value (and record (document-record-value record)))
  (if (settings? value)
      (for/list ([l (in-list (settings-lines value))] [i (in-naturals)] #:when (eq? (setting-line-name l) name))
        (entry (eid (+ (expt 2 60) i)) 'setting-value name (setting-line-value l) (setting-line-scope l) person-owner
               (srcloc (document-record-source record) (setting-line-line l) #f #f #f) #f))
      '()))

(define (spec-of name chain)
  (define e (newest-entry (scope-chain-registry chain) 'setting name))
  (if e (entry-value e) (raise-unknown "there is no setting named ~a" name)))
(define (acceptable? spec e)
  (and (memq (scope-level (entry-scope e)) (setting-spec-scopes spec))
       ((flat-contract-predicate (setting-spec-contract spec)) (entry-value e))))

(define (setting-ref name chain)
  (define spec (spec-of name chain))
  (define e (findf (lambda (e) (acceptable? spec e)) (resolve-all 'setting-value name chain)))
  (if e (entry-value e) (setting-spec-default spec)))

;; What is wrong in the person's settings, as messages: a name nobody declared, or a value its setting does not accept.
(define (setting-problems value r)
  (for*/list ([l (in-list (settings-lines value))]
              [e (in-value (newest-entry r 'setting (setting-line-name l)))]
              [problem (in-value
                        (cond [(not e) "no such setting"]
                              [(not (memq (scope-level (setting-line-scope l)) (setting-spec-scopes (entry-value e))))
                               (format "it cannot be set for a ~a" (scope-level (setting-line-scope l)))]
                              [(not ((flat-contract-predicate (setting-spec-contract (entry-value e))) (setting-line-value l)))
                               (format "~s is not a value it accepts" (setting-line-value l))]
                              [else #f]))]
              #:when problem)
    (format "~a~a: ~a" (setting-line-name l) (if (setting-line-line l) (format " (line ~a)" (setting-line-line l)) "") problem)))

;; ---- services (§7.6.1) ----------------------------------------------------------------------------

;; (values slot provider-entry-or-#f): the provider the setting services.<name> names here, #f for the slot's default. A
;; service with a cell has the one provider that the kernel appointed.
(define (choose-provider name chain)
  (define r (scope-chain-registry chain))
  (define slot (newest-entry r 'service-slot name))
  (unless slot (raise-unknown "there is no service named ~a" name))
  (define offered (entries-for r 'service name))
  (define cell (service-slot-cell (entry-value slot)))
  (define chosen?
    (cond
      [cell (define appointed (cell-provider cell))
            (lambda (e) (eq? (entry-owner e) appointed))]
      [else (define wanted (resolve 'setting-value (string->symbol (format "services.~a" name)) chain))
            (lambda (e) (and wanted (eq? (provider-name (entry-value e)) (entry-value wanted))))]))
  (values (entry-value slot) (findf chosen? offered)))
