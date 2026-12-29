#lang racket/base
;; The zip package of an Office file, for a reader that needs only some of its parts: each is unpacked when it is asked for, up to a limit that
;; the reader gives, whatever the file says of its size (#861). package.rkt reads all parts through it, for a file that is written again. Nothing
;; outside the file is followed. What cannot be opened raises exn:fail:user, in words for the person.
(require racket/contract/base racket/list racket/port racket/promise racket/string file/unzip "xml.rkt" "zipped.rkt")
(define bytes/c exact-nonnegative-integer?)
(provide
 (contract-out
  [office-file? (-> any/c boolean?)]
  ;; not-one: the end of a sentence for a file that is no zip. locked: a sentence for one with a password, or in the format before 2007.
  [open-office-file (-> bytes? #:not-one string? #:locked string? office-file?)]
  [refuse-file (-> string? none/c)]                                            ; "This file cannot be opened: " and why
  ;; The same file with other parts: name -> bytes, or #f for one that is taken out. Later ones go over those of before.
  [office-file-with (-> office-file? (hash/c string? (or/c bytes? #f)) office-file?)]
  [office-part-names (-> office-file? (listof string?))]                            ; of all its parts, in the order of the file and then those that were added
  [part-key (-> string? string?)]                                              ; the same for every way to write one name
  [relations-name (-> string? string?)]                                        ; of the part that says what a part refers to
  [resolve-target (-> string? string? string?)]                                ; what a target in a part's relations names
  [office-part (-> office-file? (or/c #f string?) bytes/c (or/c #f bytes?))]   ; its bytes, or #f when there is no such part
  [office-packed (-> office-file? string? (or/c #f packed?))]                  ; where it stands packed in the file; #f for one that was changed or cannot be taken over
  [office-tree (->* (office-file? (or/c #f string?)) (bytes/c) (or/c #f x?))]  ; its outermost element, with the usual prefixes
  ;; What a part refers to: id -> (cons type target). type: the last word of the address that names it, the same in both of the standard's
  ;; editions. "" for the package itself. What is outside the file is left out, but for links, whose target is given as it is written.
  [office-relations (->* (office-file? string?) (#:links? boolean?) (hash/c string? (cons/c string? string?)))]
  [relation-target (-> hash? string? (or/c #f string?))]                       ; the first of a type
  ;; reading trees without their prefixes, which a file may choose
  [local-name (-> x? string?)]
  [named (-> (or/c #f x?) string? (listof x?))]                                ; the elements in it with this name
  [first-named (-> (or/c #f x?) string? (or/c #f x?))]
  [true? (-> (or/c #f string?) boolean?)]))

(define (refuse-file why) (raise-user-error (string-append "This file cannot be opened: " why)))

(define max-parts 20000)
(define max-tree (* 32 1024 1024))      ; a part that is read as a tree
(define (refuse-damaged) (refuse-file "it is damaged."))

;; The bytes of a zip up to the end of its directory. Some programs leave bytes after it, which no other program minds and the library does.
;; The last record of its kind counts whose comment is there and whose directory stands before it. #f: there is none.
(define end-size 22)
(define (zip-of bytes)
  (define size (bytes-length bytes))
  (define (number at count) (integer-bytes->integer bytes #f #f at (+ at count)))
  (define end
    (for/first ([at (in-range (- size end-size) -1 -1)]
                #:when (and (eqv? (bytes-ref bytes at) 80) (eqv? (bytes-ref bytes (+ at 1)) 75) (eqv? (bytes-ref bytes (+ at 2)) 5) (eqv? (bytes-ref bytes (+ at 3)) 6)
                            (<= (+ at end-size (number (+ at 20) 2)) size)
                            (<= (+ (number (+ at 12) 4) (number (+ at 16) 4)) at)))
      at))
  (cond [(not end) #f] [(= (+ end end-size) size) bytes] [else (bytes-append (subbytes bytes 0 (+ end 20)) #"\0\0")]))

;; order: the keys of the parts, as they stand in the file. entries: key -> the name in the zip; changes: key -> (cons name bytes), or #f for a part that
;; was taken out. packed: a promise of where each part stands packed, by its name in the zip.
(struct office-file (in directory order entries changes packed))
(define (open-office-file bytes #:not-one not-one #:locked locked)
  (when (regexp-match? #rx#"^\320\317\21\340\241\261\32\341" bytes) (raise-user-error locked))
  (define its (or (zip-of bytes) (refuse-file not-one)))
  (define in (open-input-bytes its))
  (define directory (with-handlers ([exn:fail? (lambda (_) (refuse-file not-one))]) (read-zip-directory in)))
  (define all (zip-directory-entries directory))
  (when (> (length all) max-parts) (refuse-file "it has too many parts."))
  (define parts (filter (lambda (e) (not (regexp-match? #rx"/$" (entry-name e)))) all))
  (for ([e (in-list parts)]) (unless (relative-path? (entry-name e)) (refuse-file "one of its parts has a name that no part can have.")))
  (define order (for/list ([e (in-list parts)]) (part-key (entry-name e))))
  (define entries (for/hash ([key (in-list order)] [e (in-list parts)]) (values key e)))
  (unless (= (hash-count entries) (length parts)) (refuse-file "it has two parts of the same name, so programs would not agree on what it says."))
  (office-file in directory order entries (hash) (delay (packed-parts its))))
;; The name of a part as every program would write it: some write a folder with "\\", or a "/" before all.
(define (entry-name entry) (string-trim (string-replace (bytes->string/utf-8 entry #\?) "\\" "/") "/" #:right? #f #:repeat? #t))
(define (office-file-with f parts)
  (struct-copy office-file f [changes (for/fold ([all (office-file-changes f)]) ([(name b) (in-hash parts)]) (hash-set all (part-key name) (and b (cons name b))))]))
(define (office-part-names f)
  (define changes (office-file-changes f))
  (append (for/list ([key (in-list (office-file-order f))] #:unless (hash-has-key? changes key)) (entry-name (hash-ref (office-file-entries f) key)))
          (for/list ([c (in-hash-values changes)] #:when c) (car c))))
(define (part-key name) (string-foldcase (string-trim name "/" #:right? #f)))

(define (office-part f name most)
  (define key (and name (part-key name)))
  (define changed (and key (hash-ref (office-file-changes f) key 'as-it-was)))
  (cond [(pair? changed) (when (> (bytes-length (cdr changed)) most) (refuse-file "it is too large when it is unpacked.")) (cdr changed)]
        [(eq? changed 'as-it-was) (unpacked f (hash-ref (office-file-entries f) key #f) most)]
        [else #f]))
(define (office-packed f name)
  (define key (part-key name))
  (and (not (hash-has-key? (office-file-changes f) key)) (hash-ref (force (office-file-packed f)) (hash-ref (office-file-entries f) key #f) #f)))
(define (unpacked f entry most)
  (define content #f)
  (when entry
    (with-handlers ([exn:fail? (lambda (_) (refuse-damaged))])
      (unzip-entry (office-file-in f) (office-file-directory f) entry
                   (lambda (_name _directory? in) (set! content (port->bytes (make-limited-input-port in (add1 most) #f))))))
    (when (> (bytes-length content) most) (refuse-file "it is too large when it is unpacked."))
    ;; A file that is written again takes it over as it is.
    (define its (hash-ref (force (office-file-packed f)) entry #f))
    (when its (remember-packed! content its)))
  content)
(define (office-tree f name [most max-tree]) (let ([b (office-part f name most)]) (and b (with-usual-prefixes (xdoc-root (bytes->xdoc b))))))

(define (office-relations f name #:links? [links? #f])
  (for*/hash ([e (in-list (named (office-tree f (relations-name name)) "Relationship"))]
              [type (in-value (last (string-split (string-append "/" (x-attr e 'Type "")) "/" #:trim? #f)))]
              [outside? (in-value (equal? (x-attr e 'TargetMode) "External"))]
              #:unless (and outside? (not (and links? (string=? type "hyperlink")))))
    (define target (x-attr e 'Target ""))
    (values (x-attr e 'Id "") (cons type (if outside? target (resolve-target name target))))))
(define (split-name name)
  (define m (regexp-match #rx"^(.*/)?([^/]*)$" name))
  (values (or (cadr m) "") (caddr m)))
(define (relations-name name)
  (define-values (folder file) (split-name name))
  (string-append folder "_rels/" file ".rels"))
(define (resolve-target name target)
  (define-values (folder _file) (split-name name))
  (define steps (string-split (if (string-prefix? target "/") target (string-append folder target)) "/"))
  (string-join (reverse (for/fold ([out '()]) ([s (in-list steps)])
                          (cond [(string=? s "..") (if (pair? out) (cdr out) out)] [(string=? s ".") out] [else (cons s out)])))
               "/"))
(define (relation-target relations type) (for/first ([(_id r) (in-hash relations)] #:when (string=? (car r) type)) (cdr r)))

(define (local-name e) (let ([m (regexp-match #rx"[^:]*$" (symbol->string (x-name e)))]) (car m)))
(define (named e name) (if e (filter (lambda (k) (string=? (local-name k) name)) (x-elements e)) '()))
(define (first-named e name) (and e (for/first ([k (in-list (x-kids e))] #:when (and (x? k) (string=? (local-name k) name))) k)))
(define (true? s) (and s (member s '("1" "true" "on")) #t))
