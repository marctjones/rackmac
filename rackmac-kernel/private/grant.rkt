#lang racket/base
;; Grants (docs/REDESIGN.md §3.4): one thing a part may do. A request is plain data, as a manifest writes it; a grant is the
;; value that the kernel makes of it once the person approved it. No grant, no access.
(require racket/list racket/match racket/path "ambient.rkt" "data-reader.rkt" "errors.rkt" "key-chord.rkt")
(provide grant? grant-request grant-live? make-grants known-request? provided->request
         holds? need! name-request
         make-handle handle? handle-service handle-value handle-opens?)

;; custodian: the part's, so that a grant ends with the part it was given to, whoever holds the value then.
(struct grant (request holder custodian) #:authentic #:sealed
  #:property prop:custom-write (lambda (g port mode) (fprintf port "#<grant:~s>" (grant-request g))))
(define (grant-live? g) (not (custodian-shut-down? (grant-custodian g))))

;; ---- requests -------------------------------------------------------------------------------------

(define (full-path? v) (and (string? v) (absolute-path? v) (equal? (path->string (simplify-path v #f)) v)))
;; What can be named: a kind of registry entry, and the entry's key as data.
(define (name? v) (match v [(list (? symbol?) (or (? symbol?) (? string?))) #t] [_ #f]))
(define (known-request? v)
  (match v
    [(list (or 'file 'folder) (? full-path?) (or 'read 'read-write)) #t]
    [(list 'network (? string?) (? exact-positive-integer? port)) (< port 65536)]
    [(list 'program (? full-path?)) #t]
    [(list 'environment (? string?)) #t]
    [(list 'documents (or 'titles 'read 'change)) #t]
    [(list 'provide (? symbol?)) #t]
    [(list (or 'wrap 'replace 'call) (? name?)) #t]
    [(list 'view (or 'data 'elements)) #t]
    [(list (or 'clipboard-read 'open-with-system 'observe-input 'full)) #t]
    [_ #f]))

;; What a manifest's `provides` asks for, or #f.
(define (provided->request v) (match v [(list 'service (? symbol? name)) (list 'provide name)] [_ #f]))

;; The request to do something with a registry entry: (name-request 'call 'command 'save) is (call (command save)). #f when
;; the key has no written form, and then nobody can ask for it.
(define (name-request what kind key)
  (define datum (cond [(key-chord? key) (key-chord->string key)] [(or (symbol? key) (string? key)) key] [else #f]))
  (and datum (list what (list kind datum))))

;; ---- making and asking ----------------------------------------------------------------------------

;; Every part may show a view that it describes as data, so nobody is asked about that.
(define for-everyone '((view data)))

;; What was asked for and approved. An approval gives nothing that the manifest does not ask for.
(define (make-grants asked approved holder custodian)
  (for/hash ([q (in-list (remove-duplicates (append for-everyone (filter (lambda (q) (member q approved)) asked))))])
    (values q (grant q holder custodian))))

;; The requests that each give at least this much.
(define (enough-for q)
  (match q
    ['(documents titles) '((documents titles) (documents read) (documents change))]
    ['(documents read) '((documents read) (documents change))]
    [_ (list q)]))

;; Whether the owner may do what the request says. Who is not held to a list may do anything.
(define (holds? o q)
  (or (not (held? o))
      (and q (for/or ([enough (in-list (enough-for q))]) (hash-has-key? (owner-grants o) enough)))))
;; doing: what it tried, for the message.
(define (need! o q doing)
  (unless (holds? o q)
    (raise-refused "~a may not ~a~a" (owner-id o) doing (if q (format ": it was not given ~s" q) ""))))

;; ---- a handle for one thing of a service's --------------------------------------------------------

;; Such as one document: whoever has the value may use it, for these operations of this service only. Only the part that
;; provides the service can look inside, so to the kernel and to everyone else it says nothing.
(struct handle (service value operations) #:authentic #:sealed
  #:property prop:custom-write (lambda (h port mode) (fprintf port "#<handle:~a>" (handle-service h))))
(define (make-handle service value operations) (handle service value operations))
(define (handle-opens? h service operation)
  (and (eq? (handle-service h) service) (memq operation (handle-operations h)) #t))
