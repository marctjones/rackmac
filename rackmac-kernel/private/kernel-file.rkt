#lang racket/base
;; The kernel's own file (docs/REDESIGN.md §3.2, §3.12): what the person approved, and which part provides each service.
;; It is read before any part is loaded, so no part holds it and it has no undo. Plain data, one entry a line:
;;
;;   (rackmac-kernel 1
;;    (approved "<sha-256 of the part, in hex>" notes-picker ((documents titles) (view data)))
;;    (provider picker notes-picker)
;;    (off word-count))
;;
;; Here it is a value; reading and writing take the path. A part on trial is not written as a provider before the person
;; accepts it, so that a start after a crash has the provider from before.
(require racket/file racket/list racket/match "data-reader.rkt")
(provide make-approval approval? approval-hash approval-part approval-grants
         kernel-file? empty-kernel-file kernel-file-approval all-approvals kernel-file-approve kernel-file-withdraw
         kernel-file-provider kernel-file-provide kernel-file-off? kernel-file-turn-off kernel-file-turn-on
         read-kernel-file write-kernel-file!)

;; An approval is for a part's content, not its name: a changed part, or another of the same name, asks again
;; (docs/TRUST.md §5.1). grants: plain data, one list for each grant.
(struct approval (hash part grants) #:authentic #:sealed)
(define (make-approval hash part grants)
  (unless (content-hash? hash) (raise-argument-error 'make-approval "a SHA-256 in lower-case hex" hash))
  (unless (symbol? part) (raise-argument-error 'make-approval "symbol?" part))
  (unless (grants? grants) (raise-argument-error 'make-approval "a list of lists of plain data" grants))
  (approval hash part grants))
(define (content-hash? v) (and (string? v) (regexp-match? #px"^[0-9a-f]{64}$" v)))
(define (grants? v) (and (list? v) (andmap pair? v) (data? v)))

;; approvals: content hash -> approval. providers: service -> part; a service that is not there has its shipped part. off: part ->
;; #t, for those that the person turned off, which keep their approval.
(struct kernel-file (approvals providers off) #:authentic #:sealed)
(define empty-kernel-file (kernel-file (hash) (hasheq) (hasheq)))

(define (kernel-file-approval f hash) (hash-ref (kernel-file-approvals f) hash #f))
(define (all-approvals f) (hash-values (kernel-file-approvals f)))
(define (kernel-file-approve f a)
  (kernel-file (hash-set (kernel-file-approvals f) (approval-hash a) a) (kernel-file-providers f) (kernel-file-off f)))
(define (kernel-file-withdraw f hash)
  (kernel-file (hash-remove (kernel-file-approvals f) hash) (kernel-file-providers f) (kernel-file-off f)))

;; The part the person chose for a service, or #f for the shipped one.
(define (kernel-file-provider f service) (hash-ref (kernel-file-providers f) service #f))
(define (kernel-file-provide f service part)
  (unless (symbol? service) (raise-argument-error 'kernel-file-provide "symbol?" service))
  (unless (or (not part) (symbol? part)) (raise-argument-error 'kernel-file-provide "(or/c symbol? #f)" part))
  (define providers (kernel-file-providers f))
  (kernel-file (kernel-file-approvals f) (if part (hash-set providers service part) (hash-remove providers service)) (kernel-file-off f)))

(define (kernel-file-off? f part) (hash-has-key? (kernel-file-off f) part))
(define (kernel-file-turn-off f part) (kernel-file (kernel-file-approvals f) (kernel-file-providers f) (hash-set (kernel-file-off f) part #t)))
(define (kernel-file-turn-on f part) (kernel-file (kernel-file-approvals f) (kernel-file-providers f) (hash-remove (kernel-file-off f) part)))

;; ---- the file -------------------------------------------------------------------------------------

(define size-limit (* 4 1024 1024))

;; Gives the file's value and #f, or the empty one and what is wrong. A file that is not whole approves nothing and
;; chooses nothing (docs/TRUST.md §10.2), and never stops the start. No file is no problem: nothing was approved yet.
(define (read-kernel-file path)
  (with-handlers ([exn:fail? (lambda (e) (values empty-kernel-file (exn-message e)))])
    (values (if (file-exists? path)
                (datum->kernel-file (call-with-input-file path (lambda (in) (read-data in #:limit size-limit))))
                empty-kernel-file)
            #f)))

;; Written beside it and renamed, so that the file is always the old one or the new one. One that cannot be read is
;; moved aside first and not written over: it may be all that is left of the person's approvals, or of a newer Rackmac.
(define (write-kernel-file! path f)
  (define content (kernel-file->bytes f))
  (when (> (bytes-length content) size-limit)
    (raise-arguments-error 'write-kernel-file! "the file would be too large to read back" "limit in bytes" size-limit))
  (define-values (_now problem) (read-kernel-file path))
  (when problem (rename-file-or-directory path (path-add-extension path #".damaged" #".") #t))
  (make-parent-directory* path)   ; the first start on a machine has no folder yet
  (call-with-atomic-output-file path (lambda (out _temporary) (write-bytes content out)))
  (void))

(define (kernel-file->bytes f)
  (define out (open-output-bytes))
  (write-string "(rackmac-kernel 1" out)
  (define (line datum) (newline out) (write-string " " out) (write datum out))
  (parameterize ([print-graph #f])
    (for ([a (in-list (sort (hash-values (kernel-file-approvals f)) string<? #:key approval-hash))])
      (line (list 'approved (approval-hash a) (approval-part a) (approval-grants a))))
    (for ([(service part) (in-hash (kernel-file-providers f) #t)])
      (line (list 'provider service part)))
    (for ([part (in-hash-keys (kernel-file-off f) #t)]) (line (list 'off part))))
  (write-string ")\n" out)
  (get-output-bytes out))

(define (datum->kernel-file d)
  (match d
    [(list 'rackmac-kernel 1 entries ...)
     (define twice
       (check-duplicates (for/list ([e (in-list entries)]) (match e [(list tag key _ ...) (list tag key)] [_ e]))))
     (when twice (error 'kernel-file "there is more than one entry for ~s" twice))
     (for/fold ([f empty-kernel-file]) ([e (in-list entries)])
       (match e
         [(list 'approved (? content-hash? hash) (? symbol? part) (? grants? grants))
          (kernel-file-approve f (approval hash part grants))]
         [(list 'provider (? symbol? service) (? symbol? part)) (kernel-file-provide f service part)]
         [(list 'off (? symbol? part)) (kernel-file-turn-off f part)]
         [_ (error 'kernel-file "not an approval, a provider or a part that is off: ~s" e)]))]
    [(list 'rackmac-kernel version _ ...) (error 'kernel-file "version ~s of the file is not known here" version)]
    [_ (error 'kernel-file "the file does not start with (rackmac-kernel 1")]))
