#lang racket/base
;; Whose code a part is (docs/TRUST.md §17). A part is the person's own when it was made in Rackmac, or when they said that it is; then what it asks for that is not restricted
;; is given unasked, also when it has changed. A file of it that something else than Rackmac wrote makes it someone else's, until they say that it is theirs.
(require racket/file racket/list racket/path
         "grant.rkt" "kernel-file.rkt" "kernel-file-now.rkt" "part.rkt" "unasked.rkt")
(provide own-part-in owned-known? part-standing claim-part! disown-part! own-file-written! all-requests standing-approval)

(define (folder-name path) (path->string (file-name-from-path path)))
;; What the file has of the part, when it is the person's own, or #f.
(define (own-part-in f written path)
  (define its (kernel-file-own f (part-manifest-id (part-source-manifest written))))
  (and its (equal? (owned-part-folder its) (folder-name path)) its))
;; Whether its files are as Rackmac last knew them, but for those that are gone, or the person said that they change them elsewhere too.
(define (owned-known? its written) (known? its (part-source-files written)))
(define (known? its files) (or (owned-part-elsewhere? its) (for/and ([f (in-list files)]) (and (member f (owned-part-files its)) #t))))

;; 'own, 'changed when something else than Rackmac has written the files of what is the person's own, or 'other.
(define (part-standing path)
  (define full (simplify-path (path->complete-path path)))
  (define its (findf (lambda (o) (equal? (owned-part-folder o) (folder-name full))) (all-owned (home-kernel-file))))
  (cond [(not its) 'other] [(known? its (files-now full)) 'own] [else 'changed]))
;; Of the part's folder as they are, also when no part can be read from them.
(define (files-now folder)
  (for/list ([p (in-list (if (directory-exists? folder) (directory-list folder #:build? #t) (list folder)))]
             #:when (and (file-exists? p) (or (path-has-extension? p #".rkt") (equal? (folder-name p) "part.rktd"))))
    (list (folder-name p) (content->hash (file->bytes p)))))

;; Says that the part in the folder is the person's own, with its files as they are now. elsewhere?: they also change it outside Rackmac.
(define (claim-part! path #:elsewhere? [elsewhere? #f] #:written [written (read-part-source path)])
  (only-kernel 'claim-part!)
  (define id (part-manifest-id (part-source-manifest written)))
  (change-file!
   (lambda (f)
     (define before (own-part-in f written path))
     (kernel-file-owns (if before f (kernel-file-disown f id))      ; what another folder's part of that name was allowed is not this one's
                       (owned-part id (folder-name path) (or elsewhere? (and before (owned-part-elsewhere? before))) (part-source-files written))))))
(define (disown-part! id)
  (only-kernel 'disown-part!)
  (change-file! (lambda (f) (if (kernel-file-own f id) (kernel-file-disown f id) f))))

;; Rackmac wrote this file, because the person saved it. folder: the part's. The rest of the part's files stay as they were known.
(define (own-file-written! folder file content)
  (only-kernel 'own-file-written!)
  (define name (path->string (file-name-from-path file)))
  (define hash (content->hash content))
  (change-file!
   (lambda (f)
     (define its (findf (lambda (o) (equal? (owned-part-folder o) (folder-name folder))) (all-owned f)))
     (if its
         (kernel-file-owns f (struct-copy owned-part its [files (sort (cons (list name hash) (filter (lambda (x) (not (equal? (first x) name))) (owned-part-files its))) string<? #:key first)]))
         f))))

;; What the part asks for; and for the person's own also what its program plainly needs, so that nobody has to write it in the manifest.
(define (all-requests written own?)
  (define needed (if own? (with-handlers ([exn:fail? (lambda (_) '())]) (unasked-in written)) '()))    ; loading one that cannot be read says what is wrong
  (remove-duplicates (append (requests-of (part-source-manifest written)) needed)))

;; What stands for this content without asking whose it is: the approval the person gave, or all that it asks for when it is their own. Else #f.
(define (standing-approval f written path)
  (define its (own-part-in f written path))
  (or (kernel-file-approval f (part-source-hash written))
      (and its (owned-known? its written)
           (make-approval (part-source-hash written) (owned-part-id its) (all-requests written #t)))))
