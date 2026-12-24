#lang racket/base
;; The zip package of an Office file, for a reader that needs only some of its parts: each is unpacked when it is asked for, up to a limit that
;; the reader gives, whatever the file says of its size (#861). package.rkt reads all parts at once, for a file that is written again. Nothing
;; outside the file is followed. What cannot be opened raises exn:fail:user, in words for the person.
(require racket/contract/base racket/list racket/port racket/string file/unzip "xml.rkt")
(define bytes/c exact-nonnegative-integer?)
(provide
 (contract-out
  [office-file? (-> any/c boolean?)]
  ;; not-one: the end of a sentence for a file that is no zip. locked: a sentence for one with a password, or in the format before 2007.
  [open-office-file (-> bytes? #:not-one string? #:locked string? office-file?)]
  ;; The file with other bytes for some of its parts, by their names, and without those that are #f.
  [office-file-with (-> office-file? (hash/c string? (or/c #f bytes?)) office-file?)]
  [office-part-names (-> office-file? (listof string?))]
  [refuse-file (-> string? none/c)]                                            ; "This file cannot be opened: " and why
  [office-part (-> office-file? (or/c #f string?) bytes/c (or/c #f bytes?))]   ; its bytes, or #f when there is no such part
  [office-tree (->* (office-file? (or/c #f string?)) (bytes/c) (or/c #f x?))]  ; its outermost element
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

;; Its parts by name, in one case.
(struct office-file (in directory names others))      ; others: name -> bytes or #f
(define (open-office-file bytes #:not-one not-one #:locked locked)
  (when (regexp-match? #rx#"^\320\317\21\340\241\261\32\341" bytes) (raise-user-error locked))
  (define in (open-input-bytes bytes))
  (define directory (with-handlers ([exn:fail? (lambda (_) (refuse-file not-one))]) (read-zip-directory in)))
  (define entries (zip-directory-entries directory))
  (when (> (length entries) max-parts) (refuse-file "it has too many parts."))
  (define names (for/hash ([e (in-list entries)]) (values (key-of (bytes->string/utf-8 e #\?)) e)))
  (unless (= (hash-count names) (length entries)) (refuse-file "it has two parts of the same name, so programs would not agree on what it says."))
  (office-file in directory names (hash)))
(define (office-file-with f parts)
  (struct-copy office-file f [others (for/fold ([all (office-file-others f)]) ([(name bytes) (in-hash parts)]) (hash-set all (key-of name) bytes))]))
(define (office-part-names f)
  (define its (office-file-others f))
  (append (for/list ([k (in-hash-keys (office-file-names f))] #:when (hash-ref its k #t)) k)
          (for/list ([(k v) (in-hash its)] #:when (and v (not (hash-has-key? (office-file-names f) k)))) k)))
(define (key-of name) (string-foldcase (string-trim name "/" #:right? #f)))

(define (office-part f name most)
  (define other (if name (hash-ref (office-file-others f) (key-of name) 'none) 'none))
  (if (eq? other 'none) (own-part f name most) other))
(define (own-part f name most)
  (define entry (and name (hash-ref (office-file-names f) (key-of name) #f)))
  (define content #f)
  (when entry
    (unzip-entry (office-file-in f) (office-file-directory f) entry
                 (lambda (_name _directory? in)
                   (define all (port->bytes (make-limited-input-port in (add1 most) #f)))
                   (when (> (bytes-length all) most) (refuse-file "it is too large when it is unpacked."))
                   (set! content all))))
  content)
(define (office-tree f name [most max-tree]) (let ([b (office-part f name most)]) (and b (xdoc-root (bytes->xdoc b)))))

(define (office-relations f name #:links? [links? #f])
  (define-values (folder file) (split-name name))
  (for*/hash ([e (in-list (named (office-tree f (string-append folder "_rels/" file ".rels")) "Relationship"))]
              [type (in-value (last (string-split (string-append "/" (x-attr e 'Type "")) "/" #:trim? #f)))]
              [outside? (in-value (equal? (x-attr e 'TargetMode) "External"))]
              #:unless (and outside? (not (and links? (string=? type "hyperlink")))))
    (define target (x-attr e 'Target ""))
    (values (x-attr e 'Id "") (cons type (if outside? target (resolve folder target))))))
(define (split-name name)
  (define m (regexp-match #rx"^(.*/)?([^/]*)$" name))
  (values (or (cadr m) "") (caddr m)))
(define (resolve folder target)
  (define steps (string-split (if (string-prefix? target "/") target (string-append folder target)) "/"))
  (string-join (reverse (for/fold ([out '()]) ([s (in-list steps)])
                          (cond [(string=? s "..") (if (pair? out) (cdr out) out)] [(string=? s ".") out] [else (cons s out)])))
               "/"))
(define (relation-target relations type) (for/first ([(_id r) (in-hash relations)] #:when (string=? (car r) type)) (cdr r)))

(define (local-name e) (let ([m (regexp-match #rx"[^:]*$" (symbol->string (x-name e)))]) (car m)))
(define (named e name) (if e (filter (lambda (k) (string=? (local-name k) name)) (x-elements e)) '()))
(define (first-named e name) (and e (for/first ([k (in-list (x-kids e))] #:when (and (x? k) (string=? (local-name k) name))) k)))
(define (true? s) (and s (member s '("1" "true" "on")) #t))
