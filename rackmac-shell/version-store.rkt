#lang racket/base
;; Earlier versions of the person's files, in one folder of Rackmac's own (rackmac #847). Each document has a folder there, named by a hash of its path,
;; with a file for each version and an index. Nothing here knows of the window; versions.rkt says when a version is kept and whether.
;;
;; Everything is readable by the person alone. Forgetting a document deletes its folder, so nothing of its text is left here.
;; Any thread may call.
(require racket/contract/base racket/file racket/list racket/match racket/path file/sha1 "flush.rkt")
(provide
 (contract-out
  [store? (-> any/c boolean?)]
  [open-store (-> path? store?)]                 ; makes nothing until something is kept
  [store-folder (-> store? path?)]
  ;; time: seconds. name: what the person called it. original?: what the file was before Rackmac first wrote it.
  [struct version ([id exact-positive-integer?] [time exact-integer?] [size exact-nonnegative-integer?] [name (or/c #f string?)] [original? boolean?])]
  [versions-of (-> store? path? (listof version?))]                       ; the newest first
  [version-bytes (-> store? path? exact-positive-integer? (or/c #f bytes?))]
  ;; Keeps what the file has or had at a time. Nothing is done when that is its newest version. sure?: on the disk when this returns. Whether anything changed.
  [keep-version! (->* (store? path? bytes?) (#:time exact-integer? #:original? boolean? #:sure? boolean?) boolean?)]
  [name-version! (-> store? path? exact-positive-integer? (or/c #f string?) boolean?)]
  [move-versions! (-> store? path? path? void?)]                          ; the file has another path now
  [documents-kept (->* (store?) ((or/c #f path?)) (listof path?))]        ; those that have versions, in this folder or in all
  [damaged-count (-> store? exact-nonnegative-integer?)]                  ; folders that do not say of which file they are
  [forget-versions! (-> store? path? void?)]
  [forget-everything! (-> store? void?)]
  ;; Deletes what is not to stay: see `thinned`, and then the oldest until all of it is no more than so many bytes.
  ;; only: the one file to look at for the first of these, or #f for all.
  [thin-out! (->* (store? #:now exact-integer? #:days exact-positive-integer? #:bytes exact-nonnegative-integer?) (#:only (or/c #f path?)) void?)]
  [thinned (-> (listof version?) exact-integer? exact-positive-integer? (listof version?))]
  [in-folder? (-> path? path? boolean?)]))       ; whether the first is in the second, or is it

(struct version (id time size name original?) #:transparent)
;; histories: hash of a path -> history, as far as they were read. all?: whether that is all there are.
(struct store (folder lock histories [all? #:mutable]) #:authentic)
(struct history (path versions) #:transparent)         ; the newest first
(define (open-store folder) (store folder (make-semaphore 1) (make-hash) #f))
(define-syntax-rule (locked s body ...) (call-with-semaphore (store-lock s) (lambda () body ...)))

(define (key-of path) (substring (bytes->hex-string (sha256-bytes (path->bytes (simple-form-path path)))) 0 32))
(define (folder-of s path) (build-path (store-folder s) (key-of path)))
;; With the ending of the document, so that it can be opened from here even without Rackmac.
(define (version-file s path id)
  (define ending (let ([e (path-get-extension path)]) (if (and e (regexp-match? #px#"^[.][A-Za-z0-9]{1,12}$" e)) (bytes->string/latin-1 e) "")))
  (build-path (folder-of s path) (format "~a~a" id ending)))

;; ---- the files --------------------------------------------------------------------------------------------

(define windows? (eq? (system-type) 'windows))         ; where the rights come from the folder of the person
(define (make-private-folder! folder)
  (make-parent-directory* folder)
  (unless (directory-exists? folder) (make-directory folder #o700)))
(define (write-private! file bytes [sure? #f])
  (define beside (path-add-extension file #".part" #"."))
  (when (file-exists? beside) (delete-file beside))     ; what an earlier run did not finish
  (with-handlers ([(lambda (_) #t) (lambda (e) (when (file-exists? beside) (delete-file beside)) (raise e))])
    (call-with-output-file beside #:permissions #o600 (lambda (out) (write-bytes bytes out) (when sure? (flush-to-disk! out))))
    (rename-file-or-directory beside file #t)
    (when sure? (flush-to-disk! (path-only file)))))

(define index-name "versions.rktd")
(define (index->datum h) `(rackmac-versions 1 ,(path->bytes (history-path h)) ,(for/list ([v (in-list (history-versions h))]) (cdr (vector->list (struct->vector v))))))
(define version/c (list/c exact-positive-integer? exact-integer? exact-nonnegative-integer? (or/c #f string?) boolean?))
(define (datum->index d)
  (match d
    [(list 'rackmac-versions 1 (? bytes? path) (? (flat-contract-predicate (listof version/c)) versions))
     (history (bytes->path path) (for/list ([v (in-list versions)]) (apply version v)))]))
(define (write-index! s h sure?)
  (define out (open-output-bytes))
  (write (index->datum h) out)
  (write-private! (build-path (folder-of s (history-path h)) index-name) (get-output-bytes out) sure?))
(define (read-index folder)
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: the index of ~a was not read: ~a" folder (exn-message e)) #f)])
    (datum->index (call-with-input-file (build-path folder index-name) read))))
;; An index that a failing power cut short is made anew from the files beside it. What versions were called is lost.
(define (index-from-files folder path)
  (define found
    (for*/list ([file (in-list (directory-list folder))]
                [m (in-value (regexp-match #px"^([0-9]+)(?:[.][A-Za-z0-9]+)?$" (path->string file)))] #:when (and m (not (regexp-match? #rx"[.]part$" (path->string file)))))
      (define at (build-path folder file))
      (version (string->number (cadr m)) (file-or-directory-modify-seconds at) (file-size at) #f #f)))
  (history path (sort found > #:key version-id)))

;; ---- what there is ----------------------------------------------------------------------------------------

;; With the lock.
(define (history-of s path)
  (define key (key-of path))
  (hash-ref! (store-histories s) key
             (lambda ()
               (define folder (folder-of s path))
               (or (and (directory-exists? folder) (or (read-index folder) (index-from-files folder path))) (history path '())))))
(define (set-history! s h) (hash-set! (store-histories s) (key-of (history-path h)) h))
(define (folders-in s) (if (directory-exists? (store-folder s)) (filter directory-exists? (directory-list (store-folder s) #:build? #t)) '()))
(define (all-histories s)
  (unless (store-all? s)
    (for ([folder (in-list (folders-in s))])
      (define key (path->string (file-name-from-path folder)))
      (unless (hash-has-key? (store-histories s) key)
        (define h (read-index folder))
        (when h (hash-set! (store-histories s) key h))))
    (set-store-all?! s #t))
  (filter (lambda (h) (pair? (history-versions h))) (hash-values (store-histories s))))

;; Without the lock when it is known, so that the window's thread does not wait for what is being written.
(define (versions-of s path) (history-versions (or (hash-ref (store-histories s) (key-of path) #f) (locked s (history-of s path)))))
(define (version-bytes s path id)
  (define file (version-file s path id))
  (and (file-exists? file) (file->bytes file)))
(define (documents-kept s [folder #f])
  (for/list ([h (in-list (locked s (all-histories s)))] #:when (or (not folder) (in-folder? (history-path h) folder))) (history-path h)))
(define (damaged-count s) (count (lambda (folder) (not (read-index folder))) (folders-in s)))
(define (in-folder? path folder)
  (define-values (a b) (values (explode-path (simple-form-path path)) (explode-path (simple-form-path folder))))
  (and (<= (length b) (length a)) (equal? (take a (length b)) b)))

;; ---- keeping ----------------------------------------------------------------------------------------------

(define (keep-version! s path bytes #:time [time (current-seconds)] #:original? [original? #f] #:sure? [sure? #f])
  (locked s
    (define h (history-of s path))
    (define versions (history-versions h))
    (define new-original? (and original? (not (ormap version-original? versions))))
    (define (same? v) (and (= (version-size v) (bytes-length bytes)) (equal? (version-bytes s path (version-id v)) bytes)))
    (define same (if original? (findf same? versions) (and (pair? versions) (same? (first versions)) (first versions))))
    (cond
      [same
       (define marked (if new-original? (struct-copy version same [original? #t]) same))
       (cond [(eq? marked same) #f]
             [else (change-versions! s h (map (lambda (v) (if (eq? v same) marked v)) versions)) #t])]
      [else
       (make-private-folder! (store-folder s))
       (make-private-folder! (folder-of s path))
       ;; one that is free on the disk too, where another Rackmac that runs may have put a version
       (define id (let next ([id (add1 (apply max 0 (map version-id versions)))]) (if (file-exists? (version-file s path id)) (next (add1 id)) id)))
       (define file (version-file s path id))
       (write-private! file bytes sure?)
       ;; a file whose own time is earlier than what is known of it, such as one from a backup, is still the newer version
       (define at (if (null? versions) time (max time (version-time (first versions)))))
       (change-versions! s h (cons (version id at (bytes-length bytes) #f new-original?) versions) #:sure? sure?)
       #t])))

(define (change-versions! s h versions #:sure? [sure? #f])
  (define new (history (history-path h) versions))
  (write-index! s new sure?)
  (set-history! s new))

(define (name-version! s path id name)
  (locked s
    (define h (history-of s path))
    (define found (findf (lambda (v) (= (version-id v) id)) (history-versions h)))
    (when found
      (change-versions! s h (for/list ([v (in-list (history-versions h))]) (if (eq? v found) (struct-copy version v [name name]) v))))
    (and found #t)))

;; What another file had at the new path before stays below, as older versions of what is there now.
(define (move-versions! s old new)
  (unless (string=? (key-of old) (key-of new))
    (locked s
      (define-values (from to) (values (history-of s old) (history-of s new)))
      (unless (null? (history-versions from))
        (define shift (apply max 0 (map version-id (history-versions to))))
        (make-private-folder! (folder-of s new))
        (define moved
          (for/list ([v (in-list (history-versions from))])
            (define id (+ shift (version-id v)))
            (rename-file-or-directory (version-file s old (version-id v)) (version-file s new id) #t)
            (struct-copy version v [id id])))
        (change-versions! s to (append moved (history-versions to)))
        (delete-history! s old)))))

;; ---- forgetting -------------------------------------------------------------------------------------------

(define (delete-history! s path)
  (delete-directory/files (folder-of s path) #:must-exist? #f)
  (hash-remove! (store-histories s) (key-of path)))
(define (forget-versions! s path) (locked s (delete-history! s path)))
(define (forget-everything! s)
  (locked s
    (hash-clear! (store-histories s))
    (set-store-all?! s #f)
    (for ([folder (in-list (folders-in s))]) (delete-directory/files folder))))

;; ---- thinning out -----------------------------------------------------------------------------------------

(define-values (hour day) (values 3600 86400))
;; Every version of the last hour, the last of each hour for a day, of each day for 30 days, and of each week until they are too old. The newest, those
;; with a name and the original stay.
(define (stays? v newest) (or (eq? v newest) (version-name v) (version-original? v)))
(define (thinned versions now days)
  (define-values (kept _slots)
    (for/fold ([kept '()] [slots (hash)]) ([v (in-list versions)])
      (define age (- now (version-time v)))
      (define (slot-of seconds) (cons seconds (quotient (version-time v) seconds)))
      (define slot
        (cond [(< age hour) (version-id v)] [(< age day) (slot-of hour)] [(< age (* 30 day)) (slot-of day)] [(< age (* days day)) (slot-of (* 7 day))] [else #f]))
      (cond [(or (stays? v (first versions)) (and slot (< age (* days day)) (not (hash-has-key? slots slot)))) (values (cons v kept) (if slot (hash-set slots slot #t) slots))]
            [else (values kept slots)])))
  (reverse kept))

(define (thin-out! s #:now now #:days days #:bytes limit #:only [only #f])
  (locked s
    ;; of a file that is gone, nothing but what has a name stays once all of it is too old
    (define (left h)
      (define versions (history-versions h))
      (if (and only (not (string=? (key-of only) (key-of (history-path h)))))
          versions
          (left-by-age h versions)))
    (define (left-by-age h versions)
      (if (and (> (- now (version-time (first versions))) (* days day)) (not (file-exists? (history-path h))))
          (filter version-name versions)
          (thinned versions now days)))
    (define by-age (for/list ([h (in-list (all-histories s))]) (cons h (left h))))
    (define total (for*/sum ([p (in-list by-age)] [v (in-list (cdr p))]) (version-size v)))
    (define can-go
      (sort (for*/list ([p (in-list by-age)] #:when (pair? (cdr p)) [v (in-list (cdr p))] #:unless (stays? v (first (cdr p)))) v) < #:key version-time))
    (define goes
      (let loop ([over (- total limit)] [left can-go] [goes '()])
        (if (or (<= over 0) (null? left)) goes (loop (- over (version-size (first left))) (rest left) (cons (first left) goes)))))
    (for ([p (in-list by-age)])
      (define h (car p))
      (define kept (filter (lambda (v) (not (memq v goes))) (cdr p)))
      (cond [(null? kept) (delete-history! s (history-path h))]
            [(< (length kept) (length (history-versions h)))
             (change-versions! s h kept)
             (for ([v (in-list (history-versions h))] #:unless (memq v kept)) (delete-file (version-file s (history-path h) (version-id v))))]))))
