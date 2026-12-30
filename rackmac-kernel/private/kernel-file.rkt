#lang racket/base
;; The kernel's own file (docs/REDESIGN.md §3.2, §3.12): what the person approved, and which part provides each service.
;; It is read before any part is loaded, so no part holds it and it has no undo. Plain data, one entry a line:
;;
;;   (rackmac-kernel 1
;;    (approved "<sha-256 of the part, in hex>" notes-picker ((documents titles) (view data)))
;;    (provider picker notes-picker)
;;    (off word-count)
;;    (own capitals "capitals" #f (("main.rkt" "<sha-256>") ("part.rktd" "<sha-256>")))
;;    (level others each)
;;    (allowed capitals (network "example.com" 443) #f))
;;
;; Here it is a value; reading and writing take the path. A part on trial is not written as a provider before the person
;; accepts it, so that a start after a crash has the provider from before.
(require racket/file racket/list racket/match "data-reader.rkt" "whole-file.rkt")
(provide make-approval approval? approval-hash approval-part approval-grants
         kernel-file? empty-kernel-file kernel-file-approval all-approvals kernel-file-approve kernel-file-withdraw
         kernel-file-provider kernel-file-provide kernel-file-off? kernel-file-turn-off kernel-file-turn-on
         (struct-out owned-part) all-owned kernel-file-own kernel-file-owns kernel-file-disown
         levels level-names kernel-file-level kernel-file-set-level
         (struct-out allowed) kernel-file-allowed kernel-file-allow kernel-file-forget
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
;; #t, for those that the person turned off, which keep their approval. own: part -> owned-part. levels: name -> level, for those that are not as at first. allowed: (part . request) -> allowed.
(struct kernel-file (approvals providers off own* levels allowed*) #:authentic #:sealed)
(define empty-kernel-file (kernel-file (hash) (hasheq) (hasheq) (hasheq) (hasheq) (hash)))

(define (kernel-file-approval f hash) (hash-ref (kernel-file-approvals f) hash #f))
(define (all-approvals f) (hash-values (kernel-file-approvals f)))
(define (kernel-file-approve f a) (struct-copy kernel-file f [approvals (hash-set (kernel-file-approvals f) (approval-hash a) a)]))
(define (kernel-file-withdraw f hash) (struct-copy kernel-file f [approvals (hash-remove (kernel-file-approvals f) hash)]))

;; The part the person chose for a service, or #f for the shipped one.
(define (kernel-file-provider f service) (hash-ref (kernel-file-providers f) service #f))
(define (kernel-file-provide f service part)
  (unless (symbol? service) (raise-argument-error 'kernel-file-provide "symbol?" service))
  (unless (or (not part) (symbol? part)) (raise-argument-error 'kernel-file-provide "(or/c symbol? #f)" part))
  (define providers (kernel-file-providers f))
  (struct-copy kernel-file f [providers (if part (hash-set providers service part) (hash-remove providers service))]))

(define (kernel-file-off? f part) (hash-has-key? (kernel-file-off f) part))
(define (kernel-file-turn-off f part) (struct-copy kernel-file f [off (hash-set (kernel-file-off f) part #t)]))
(define (kernel-file-turn-on f part) (struct-copy kernel-file f [off (hash-remove (kernel-file-off f) part)]))

;; ---- the person's own code, and what is asked about (docs/TRUST.md §17) -----------------------------

;; A part that the person wrote, or said is theirs. folder: the name of its folder, so that another folder that takes the part's name is not it. elsewhere?: whether
;; they said that they also change it outside Rackmac. files: ((name sha-256) ...), as Rackmac last wrote or loaded each: another content came from outside.
(struct owned-part (id folder elsewhere? files) #:transparent)
(define (own-files? v)
  (and (list? v) (andmap (lambda (f) (and (list? f) (= 2 (length f)) (string? (car f)) (content-hash? (cadr f)))) v)))
(define (kernel-file-own f part) (hash-ref (kernel-file-own* f) part #f))
(define (all-owned f) (hash-values (kernel-file-own* f)))
(define (kernel-file-owns f o) (struct-copy kernel-file f [own* (hash-set (kernel-file-own* f) (owned-part-id o) o)]))
;; What was allowed goes too: it was allowed to the person's own.
(define (kernel-file-disown f part) (kernel-file-forget (struct-copy kernel-file f [own* (hash-remove (kernel-file-own* f) part)]) part))

;; How a permission is asked for, from the one that asks most to the one that asks least; and what a level can be set for: `all`, one permission, or `others`, the
;; least that holds for the code of others.
(define levels '(each once tell never))
(define level-names '(all files network programs secrets full others))
;; #f: not set, so what holds is `all`'s; that and `others` always have one.
(define (kernel-file-level f name) (hash-ref (kernel-file-levels f) name (lambda () (case name [(all) 'once] [(others) 'each] [else #f]))))
(define (kernel-file-set-level f name level)
  (unless (memq name level-names) (raise-argument-error 'kernel-file-set-level (format "one of ~s" level-names) name))
  (unless (or (not level) (memq level levels)) (raise-argument-error 'kernel-file-set-level (format "#f or one of ~s" levels) level))
  (struct-copy kernel-file f [levels (if level (hash-set (kernel-file-levels f) name level) (hash-remove (kernel-file-levels f) name))]))

;; What the person allowed a part for good. program: the path of the one they chose for a program that is asked for by name, or #f.
(struct allowed (part request program) #:transparent)
(define (kernel-file-allow f a) (struct-copy kernel-file f [allowed* (hash-set (kernel-file-allowed* f) (cons (allowed-part a) (allowed-request a)) a)]))
(define (kernel-file-allowed f part) (sort (filter (lambda (a) (eq? (allowed-part a) part)) (hash-values (kernel-file-allowed* f))) string<? #:key (lambda (a) (format "~s" a))))
(define (kernel-file-forget f part)
  (struct-copy kernel-file f [allowed* (for/hash ([(k a) (in-hash (kernel-file-allowed* f))] #:unless (eq? (car k) part)) (values k a))]))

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

;; The file is always the old one or the new one, also after the power fails (whole-file.rkt). One that cannot be read is
;; moved aside first and not written over: it may be all that is left of the person's approvals, or of a newer Rackmac.
(define (write-kernel-file! path f)
  (define content (kernel-file->bytes f))
  (when (> (bytes-length content) size-limit)
    (raise-arguments-error 'write-kernel-file! "the file would be too large to read back" "limit in bytes" size-limit))
  (define-values (_now problem) (read-kernel-file path))
  (when problem (rename-file-or-directory path (path-add-extension path #".damaged" #".") #t))
  (make-parent-directory* path)   ; the first start on a machine has no folder yet
  (write-whole-file! path content))

(define (kernel-file->bytes f)
  (define out (open-output-bytes))
  (write-string "(rackmac-kernel 1" out)
  (define (line datum) (newline out) (write-string " " out) (write datum out))
  (parameterize ([print-graph #f])
    (for ([a (in-list (sort (hash-values (kernel-file-approvals f)) string<? #:key approval-hash))])
      (line (list 'approved (approval-hash a) (approval-part a) (approval-grants a))))
    (for ([(service part) (in-hash (kernel-file-providers f) #t)])
      (line (list 'provider service part)))
    (for ([part (in-hash-keys (kernel-file-off f) #t)]) (line (list 'off part)))
    (for ([(part o) (in-hash (kernel-file-own* f) #t)]) (line (list 'own part (owned-part-folder o) (owned-part-elsewhere? o) (owned-part-files o))))
    (for ([(name level) (in-hash (kernel-file-levels f) #t)]) (line (list 'level name level)))
    (for ([a (in-list (sort (hash-values (kernel-file-allowed* f)) string<? #:key (lambda (a) (format "~s" a))))])
      (line (list 'allowed (allowed-part a) (allowed-request a) (allowed-program a)))))
  (write-string ")\n" out)
  (get-output-bytes out))

(define (datum->kernel-file d)
  (match d
    [(list 'rackmac-kernel 1 entries ...)
     (define twice
       (check-duplicates (for/list ([e (in-list entries)]) (match e [(list 'allowed part request _) (list 'allowed part request)] [(list tag key _ ...) (list tag key)] [_ e]))))
     (when twice (error 'kernel-file "there is more than one entry for ~s" twice))
     (for/fold ([f empty-kernel-file]) ([e (in-list entries)])
       (match e
         [(list 'approved (? content-hash? hash) (? symbol? part) (? grants? grants))
          (kernel-file-approve f (approval hash part grants))]
         [(list 'provider (? symbol? service) (? symbol? part)) (kernel-file-provide f service part)]
         [(list 'off (? symbol? part)) (kernel-file-turn-off f part)]
         [(list 'own (? symbol? part) (? string? folder) (? boolean? elsewhere?) (? own-files? files)) (kernel-file-owns f (owned-part part folder elsewhere? files))]
         [(list 'level (? (lambda (n) (memq n level-names)) name) (? (lambda (l) (memq l levels)) level)) (kernel-file-set-level f name level)]
         [(list 'allowed (? symbol? part) (? (lambda (q) (grants? (list q))) request) (and program (or #f (? string?)))) (kernel-file-allow f (allowed part request program))]
         [_ (error 'kernel-file "not an entry of this file: ~s" e)]))]
    [(list 'rackmac-kernel version _ ...) (error 'kernel-file "version ~s of the file is not known here" version)]
    [_ (error 'kernel-file "the file does not start with (rackmac-kernel 1")]))
