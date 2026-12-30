#lang racket/base
;; Grants (docs/REDESIGN.md §3.4): one thing a part may do. A request is plain data, as a manifest writes it; a grant is the
;; value that the kernel makes of it once the person approved it. No grant, no access.
(require racket/list racket/match racket/path "ambient.rkt" "data-reader.rkt" "errors.rkt" "key-chord.rkt" "presentable.rkt")
(provide grant? grant-request grant-live? grant-holder grant-custodian grant-within grant-program
         make-grants make-grant narrow-grant grant-asks owner-grant permission-of-door implied-by-ownership! its-own? revoke-grant! take-back-grant! known-request? approved-request? request-by-name? asked-for chosen-program found-program provided->request written-path
         holds? need! name-request stand-in-request stands-in?
         make-handle handle? handle-service handle-value handle-opens?)

;; holder: the id of the owner it was made for, for messages; whoever has the value may use it. custodian: the grant's own,
;; below the part's. So a grant ends with the part it was given to, whoever holds the value then; and what a door opened with
;; it ends with the grant. within: the folder that a grant narrowed from a folder's has to stay in, or #f. program: the path of the
;; program that a grant is for, which the person chose when the request has only its name, or #f. asks: when the person is asked at a use of it (permission.rkt), the
;; request to ask about, which is that of the grant that this one was narrowed from; else #f.
(struct grant (request holder custodian within program asks) #:authentic #:sealed
  #:property prop:custom-write (lambda (g port mode) (fprintf port "#<grant:~s>" (grant-request g)))
  ;; As text a file or a folder is its name, which is what a person sees in a list of them.
  #:methods gen:presentable
  [(define (present-text g)
     (match (grant-request g)
       [(list (or 'file 'folder) path _) (let-values ([(_base name _dir?) (split-path path)]) (if (path? name) (path->string name) path))]
       [q (format "~s" q)]))])
(define (grant-live? g) (not (custodian-shut-down? (grant-custodian g))))

;; ---- requests -------------------------------------------------------------------------------------

;; The path that a request writes, or #f: a complete one, or one in the person's own folder as "~/Documents/Invoices", since a
;; part does not know whose computer it is on.
(define (written-path v)
  (cond [(not (and (string? v) (path-string? v))) #f]
        [(regexp-match #rx"^~/(.+)$" v)
         => (lambda (m)
              (and (relative-path? (cadr m)) (andmap path? (explode-path (cadr m)))
                   (build-path (find-system-path 'home-dir) (cadr m))))]
        [else (and (complete-path? v) (equal? (path->string (simplify-path v #f)) v) (string->path v))]))
(define (full-path? v) (and (written-path v) #t))
;; What can be named: a kind of registry entry, and the entry's key as data.
(define (name? v) (match v [(list (? symbol?) (or (? symbol?) (? string?))) #t] [_ #f]))
(define (known-request? v)
  (match v
    [(list (or 'file 'folder) (? full-path?) (or 'read 'read-write)) #t]
    [(list 'network (? string?) (? exact-positive-integer? port)) (< port 65536)]
    [(list 'program (or (? full-path?) (? program-name?))) #t]
    [(list 'environment (? string?)) #t]
    [(list 'documents (or 'titles 'read 'change)) #t]
    [(list 'notes (or 'tasks 'names)) #t]
    [(list 'provide (? symbol?)) #t]
    [(list (or 'wrap 'replace 'call) (? name?)) #t]
    [(list 'view (or 'data 'elements)) #t]
    [(list (or 'clipboard-read 'open-with-system 'observe-input 'full)) #t]
    [_ #f]))

;; A program that a part asks for by name, such as "git", since it is elsewhere on each computer. The person says which one it is, and what they
;; approve is (program "git" "/opt/homebrew/bin/git"). The part's grant still goes by the request as it wrote it.
(define (program-name? v) (and (string? v) (regexp-match? #px"^[A-Za-z0-9][A-Za-z0-9._+-]*$" v)))
(define (approved-request? v) (match v [(list 'program (? program-name?) (? full-path?)) #t] [_ (and (known-request? v) (not (request-by-name? v)))]))
(define (request-by-name? q) (match q [(list 'program (? program-name?)) #t] [_ #f]))
;; The request that an approved one answers.
(define (asked-for a) (match a [(list 'program (? program-name? name) _) (list 'program name)] [_ a]))
;; The program, as a string, that was chosen for a request by name, or #f when none was.
(define (chosen-program q approved)
  (for/or ([a (in-list approved)]) (match a [(list 'program (? program-name?) path) (and (equal? (asked-for a) q) path)] [_ #f])))

;; The program of that name on this computer, as a string, or #f. An application on a Mac is not told of the places where Homebrew and others put theirs.
(define (found-program name)
  (define ending (if (eq? (system-type) 'windows) ".exe" ""))
  (define places (cons name (if (eq? (system-type) 'windows) '() (for/list ([folder (in-list '("/opt/homebrew/bin" "/usr/local/bin"))]) (build-path folder name)))))
  ;; as the kernel, since a door may ask on a part's thread, which may not look for files
  (define p (call-in-kernel (lambda () (for/or ([place (in-list places)]) (find-executable-path (if (path? place) place (string-append place ending)))))))
  (and p (path->string (simplify-path (path->complete-path p) #f))))

;; What a manifest's `provides` asks for, or #f.
(define (provided->request v) (match v [(list 'service (? symbol? name)) (list 'provide name)] [_ #f]))

;; The request to do something with a registry entry: (name-request 'call 'command 'save) is (call (command save)). #f when
;; the key has no written form, and then nobody can ask for it.
(define (name-request what kind key)
  (define datum (cond [(key-chord? key) (key-chord->string key)] [(or (symbol? key) (string? key)) key] [else #f]))
  (and datum (list what (list kind datum))))

;; To take the place of the shipped part with this id, as the person's copy of it does.
(define (stand-in-request id) (list 'replace (list 'part id)))
(define (stands-in? o) (and (held? o) (holds? o (stand-in-request (owner-id o)))))

;; ---- making and asking ----------------------------------------------------------------------------

;; Every part may show a view that it describes as data, so nobody is asked about that.
(define for-everyone '((view data)))

;; A restricted permission is for what reaches outside Rackmac (docs/TRUST.md §17). Which one a door's request falls under, or #f for a request that is not for a door:
;; permission.rkt has the rest.
(define (permission-of-door q)
  (case (car q)
    [(file folder) 'files]
    [(network open-with-system) 'network]
    [(program) 'programs]
    [(environment clipboard-read observe-input) 'secrets]
    [else #f]))

;; What was asked for and approved. An approval gives nothing that the manifest does not ask for, and a program that is asked for by name is
;; given only when it says which one.
;; asks?: whether the person is asked when a door is used. Then which program one is that is asked for by name can be said at that time. own?: the part is the person's own, which
;; has what is not restricted without asking for it.
(define (make-grants asked approved holder custodian #:asks? [asks? #f] #:own? [own? #f])
  (define (approved? q) (or (member q approved) (and (request-by-name? q) (chosen-program q approved))))
  (define (possible? q) (or asks? (not (request-by-name? q)) (chosen-program q approved)))
  (define its
    (for/hash ([q (in-list (remove-duplicates (append for-everyone (filter possible? (filter approved? asked)))))])
      (values q (make-grant q holder custodian #:program (chosen-program q approved) #:asks? asks?))))
  (if own? (hash-set its own-request (grant own-request holder (make-custodian custodian) #f #f #f)) its))
(define (make-grant q holder custodian #:program [chosen #f] #:asks? [asks? #f])
  (define its-program (match q [(list 'program written) (written-path (or chosen written))] [_ #f]))
  (define asks (and asks? (permission-of-door q) q))
  (when (and (request-by-name? q) (not its-program) (not asks)) (raise-refused "it was not said which program ~a is" (cadr q)))
  (grant q holder (make-custodian custodian) #f its-program asks))
;; One that gives less than g does and ends with it.
(define (narrow-grant g q within) (grant q (grant-holder g) (make-custodian (grant-custodian g)) within #f (grant-asks g)))

;; That a part is the person's own is a grant too, so it ends with the part. It is no request: no manifest can ask for it.
(define own-request '(own))
(define (its-own? o) (let ([g (hash-ref (owner-grants o) own-request #f)]) (and g (grant-live? g))))
;; What that gives beside what the part asks for, as permission.rkt says: (request -> boolean).
(define implied (box (lambda (_q) #f)))
(define (implied-by-ownership! f) (set-box! implied f))
;; The owner's grant for the request, or #f.
(define (owner-grant o q) (let ([g (hash-ref (owner-grants o) q #f)]) (and g (grant-live? g) g)))

;; What was opened with the grant is closed, and no door takes it any more.
(define (revoke-grant! g) (custodian-shutdown-all (grant-custodian g)))
;; Whether the owner had it.
(define (take-back-grant! o q)
  (define g (hash-ref (owner-grants o) q #f))
  (and g (grant-live? g) (begin (revoke-grant! g) #t)))

;; The requests that each give at least this much.
(define (enough-for q)
  (match q
    ['(documents titles) '((documents titles) (documents read) (documents change))]
    ['(documents read) '((documents read) (documents change))]
    [_ (list q)]))

;; Whether the owner may do what the request says. Who is not held to a list may do anything.
(define (holds? o q)
  (or (not (held? o))
      (and q (or (for/or ([enough (in-list (enough-for q))]) (and (owner-grant o enough) #t))
                 (and (its-own? o) ((unbox implied) q))))))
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
