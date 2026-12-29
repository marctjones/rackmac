#lang racket/base
;; A .pptx file as a value: its bytes as they were read, and beside them the parts that were changed since. So a change makes a new value and
;; leaves the old one, taking it back is putting back the parts of before, and a file without changes is written as it was read (docs/SLIDES.md).
(require racket/contract/base (only-in "../rackmac-docx/author-marks.rkt" has-password marked-final office-file-final?) "../rackmac-docx/office-file.rkt" (only-in "../rackmac-docx/package.rkt" package->bytes package-names package-set package-without read-package) (only-in "../rackmac-docx/signature.rkt" office-file-signed? package-without-signature)
         "../rackmac-docx/xml.rkt")
(provide
 (contract-out
  [presentation? (-> any/c boolean?)]
  [presentation-count (-> presentation? exact-nonnegative-integer?)]      ; of slides
  [open-presentation (-> bytes? presentation?)]                           ; or exn:fail:user
  [presentation-bytes (-> presentation? bytes?)]                          ; the file; it takes its time when there are changes
  [presentation-asks (-> presentation? (listof string?))]                 ; what its author asks of others, in sentences
  [presentation-signed? (-> presentation? boolean?)]                      ; a changed one is written without its signature
  [same-origin? (-> presentation? presentation? boolean?)]                ; whether both are one file, with changes or without
  [presentation-office (-> presentation? office-file?)]
  ;; -> the package, the root of the presentation's own part, what that refers to, and the names of the slides' parts in their order.
  [presentation-parts (-> presentation? (values office-file? x? hash? (listof string?)))]
  [presentation-name (-> office-file? string?)]                           ; of the presentation's own part
  ;; With other parts: name -> bytes, or #f for one that is taken out.
  [presentation-with (-> presentation? (hash/c string? (or/c bytes? #f)) presentation?)]
  ;; What leads from one to another of the same file, and that done: -> the other, and what leads back.
  [presentation-difference (-> presentation? presentation? difference?)]
  [presentation-apply (-> difference? presentation? (values presentation? difference?))]))

;; changes: key -> (cons name bytes), or #f for a part that was taken out.
(struct presentation (file changes count) #:transparent)
;; parts: key -> as in changes, or 'as-read for one that is as in the file.
(struct difference (count parts) #:transparent)

(define not-one "it is damaged, or it is not a .pptx file.")
(define locked "This file needs a password or is in the old .ppt format. Rackmac opens neither: open it in PowerPoint and save it as .pptx without a password.")
(define most-slides 3000)

(define (presentation-office p)
  (office-file-with (open-office-file (presentation-file p) #:not-one not-one #:locked locked)
                    (for/hash ([(key c) (in-hash (presentation-changes p))]) (values (if c (car c) key) (and c (cdr c))))))
(define (presentation-name f) (or (relation-target (office-relations f "") "officeDocument") "ppt/presentation.xml"))
(define (presentation-parts p)
  (define f (presentation-office p))
  (define name (presentation-name f))
  (define root (office-tree f name))
  (unless (and root (string=? (local-name root) "presentation")) (refuse-file not-one))
  (define relations (office-relations f name))
  (values f root relations
          (for*/list ([e (in-list (named (first-named root "sldIdLst") "sldId"))] [r (in-value (hash-ref relations (x-attr e 'r:id "") #f))] #:when r) (cdr r))))

(define (counted p)
  (define-values (_f _root _relations slides) (presentation-parts p))
  (when (> (length slides) most-slides) (refuse-file "it has too many slides."))
  (struct-copy presentation p [count (length slides)]))
(define (open-presentation bytes) (counted (presentation (bytes->immutable-bytes bytes) (hash) 0)))
(define (presentation-with p parts)
  (counted (struct-copy presentation p
                        [changes (for/fold ([all (presentation-changes p)]) ([(name b) (in-hash parts)]) (hash-set all (part-key name) (and b (cons name (bytes->immutable-bytes b)))))])))

(define (presentation-signed? p) (and (hash-empty? (presentation-changes p)) (office-file-signed? (presentation-office p))))
(define (presentation-asks p)
  (define-values (f root _relations _slides) (presentation-parts p))
  (append (if (office-file-final? f) (list marked-final) '())
          (if (first-named root "modifyVerifier") (list has-password) '())))
(define (same-origin? a b) (eq? (presentation-file a) (presentation-file b)))
(define (presentation-difference from to)
  (define-values (old new) (values (presentation-changes from) (presentation-changes to)))
  (define (in all key) (hash-ref all key 'as-read))
  (difference (presentation-count to)
              (for*/hash ([all (in-list (list old new))] [key (in-hash-keys all)] #:unless (equal? (in old key) (in new key))) (values key (in new key)))))
(define (presentation-apply d p)
  (define next
    (struct-copy presentation p [count (difference-count d)]
                 [changes (for/fold ([all (presentation-changes p)]) ([(key c) (in-hash (difference-parts d))]) (if (eq? c 'as-read) (hash-remove all key) (hash-set all key c)))]))
  (values next (presentation-difference next p)))

(define (presentation-bytes p)
  (define changes (presentation-changes p))
  (cond
    [(hash-empty? changes) (presentation-file p)]
    [else
     (define all
       ;; in one order, so that the same changes always give the same file
       (for/fold ([all (read-package (presentation-file p) #:read-before? #t)]) ([key (in-list (sort (hash-keys changes) string<?))])
         (define c (hash-ref changes key))
         (if c (package-set all (car c) (cdr c)) (package-without all key))))
     (define unsigned (package-without-signature all))
     (package->bytes unsigned #:stored (filter packed? (package-names unsigned)))]))
;; Pictures and films are packed already, and would only take time.
(define (packed? name) (regexp-match? #rx"[.](png|jpe?g|gif|mp4|m4v|m4a|mp3|mov|wmv|docx|xlsx|pptx)$" (string-downcase name)))
