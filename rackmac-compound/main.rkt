#lang racket/base
;; Compound files ([MS-CFB]): what .doc, .xls, .ppt and .msg files are in. One is a small disk in a file, with storages (folders) and streams (files).
;;
;; A file is somebody else's, so any number in it can be wrong on purpose. Every chain of sectors is followed for no longer than the file has sectors,
;; every entry of the directory is visited once, and a stream is read only when it is asked for.
(require racket/contract/base racket/list "parts.rkt")
(provide
 (contract-out
  [compound-file? (-> bytes? boolean?)]                       ; by how it begins
  [open-compound (-> bytes? (or/c compound? string?))]        ; a string says for the person why not
  [compound? (-> any/c boolean?)]
  [compound-root (-> compound? node?)]
  ;; id: its number in the directory, which finds it again in the same file. children: of a storage. size: of a stream, in bytes.
  [struct node ([name string?] [kind (or/c 'storage 'stream)] [size exact-nonnegative-integer?] [id exact-nonnegative-integer?] [start exact-nonnegative-integer?]
                [children (listof node?)])]
  [node-child (-> node? string? (or/c #f node?))]             ; large letters or small
  [node-at (-> compound? (listof string?) (or/c #f node?))]   ; by the names from the root
  [node-with-id (-> compound? exact-nonnegative-integer? (or/c #f node?))]
  [read-stream (->* (compound? node?) (exact-nonnegative-integer?) bytes?)]     ; no more than so many bytes of it. Raises exn:fail:user for one that is damaged
  ;; A file with these: each (cons name content), with bytes for a stream and such a list for a storage.
  [write-compound (-> (listof (cons/c string? (or/c bytes? list?))) bytes?)]))

(struct node (name kind size id start children) #:transparent)
;; table: the sectors that hold the table of which sector follows which. minis: the sectors that small streams are in; mini-table: those of their own table.
(struct compound (bytes sector-size table cutoff root minis mini-table) #:authentic)

(define (compound-file? bs) (and (>= (bytes-length bs) 8) (equal? (subbytes bs 0 8) signature)))
(define (damaged) (raise-user-error "This file is damaged."))
(define most-entries 200000)

(define (open-compound bs)
  (cond
    [(not (compound-file? bs)) "This is not an old Office file, whatever its name says."]
    [else (with-handlers ([exn:fail:user? exn-message]) (open-it bs))]))

(define (open-it bs)
  (when (< (bytes-length bs) header-size) (damaged))
  (define sector-size (case (u16 bs 30) [(9) 512] [(12) 4096] [else (damaged)]))
  (unless (= (u16 bs 32) 6) (damaged))
  (define table (table-sectors bs sector-size))
  (define (chain start) (chain-from bs sector-size table start))
  (define directory (chain (u32 bs 48)))
  (define count (min most-entries (* (vector-length directory) (quotient sector-size entry-size))))
  (when (zero? count) (damaged))
  (define (place id) (+ (sector-place bs sector-size (vector-ref directory (quotient (* id entry-size) sector-size))) (remainder (* id entry-size) sector-size)))
  (define seen (make-vector count #f))
  (define (entry id)
    (define at (place id))
    (when (> (+ at entry-size) (bytes-length bs)) (damaged))
    at)
  ;; What a storage has is a tree by left and right; each entry is taken once, whoever points at it.
  (define (siblings id found)
    (cond
      [(= id nothing) found]
      [(or (>= id count) (vector-ref seen id)) (damaged)]
      [else
       (vector-set! seen id #t)
       (define at (entry id))
       (define its (siblings (u32 bs (+ at 72)) found))
       (define kind (case (bytes-ref bs (+ at 66)) [(1) 'storage] [(2) 'stream] [else #f]))
       (siblings (u32 bs (+ at 68)) (if kind (cons (node-of id at kind) its) its))]))
  (define (node-of id at kind)
    (define long (min 64 (u16 bs (+ at 64))))
    (node (utf-16->string bs at (+ at (max 0 (- long 2)))) kind (if (eq? kind 'stream) (size-at at) 0) id (u32 bs (+ at 116))
          (if (eq? kind 'storage) (siblings (u32 bs (+ at 76)) '()) '())))
  ;; Old programs leave anything in the upper half where sectors are small.
  (define (size-at at) (if (= sector-size 512) (u32 bs (+ at 120)) (+ (u32 bs (+ at 120)) (* 4294967296 (u32 bs (+ at 124))))))
  (vector-set! seen 0 #t)
  (define root-at (entry 0))
  (unless (= (bytes-ref bs (+ root-at 66)) 5) (damaged))
  (define root (node "" 'storage 0 0 0 (siblings (u32 bs (+ root-at 76)) '())))
  (define (or-none start) (if (>= start last-sector) (vector) (chain start)))
  (compound bs sector-size table (u32 bs 56) root (or-none (u32 bs (+ root-at 116))) (or-none (u32 bs 60))))

;; ---- sectors ----------------------------------------------------------------------------------------

(define (sectors-in bs size) (max 0 (sub1 (ceiling (/ (bytes-length bs) size)))))
(define (sector-place bs size n) (if (< n (sectors-in bs size)) (* (add1 n) size) (damaged)))
;; The first 109 sectors of the table are named in the header, and the others in a chain of sectors of their own.
(define (table-sectors bs size)
  (define all (sectors-in bs size))
  (define wanted (u32 bs 44))
  (when (> wanted all) (damaged))
  (define per (sub1 (quotient size 4)))
  (define (named at n) (for/list ([i (in-range n)]) (u32 bs (+ at (* 4 i)))))
  (define first-ones (named 76 (min wanted in-header)))
  (define rest-ones
    (let loop ([sector (u32 bs 68)] [left (- wanted (length first-ones))])
      (cond
        [(<= left 0) '()]
        [else
         (define at (sector-place bs size sector))
         (when (> (+ at size) (bytes-length bs)) (damaged))
         (cons (named at (min per left)) (loop (u32 bs (+ at (* 4 per))) (- left per)))])))
  (list->vector (append first-ones (append* rest-ones))))
(define (next-in bs size table n)
  (define per (quotient size 4))
  (define k (quotient n per))
  (unless (< k (vector-length table)) (damaged))
  (define at (+ (sector-place bs size (vector-ref table k)) (* 4 (remainder n per))))
  (if (> (+ at 4) (bytes-length bs)) (damaged) (u32 bs at)))
(define (chain-from bs size table start)
  (define most (sectors-in bs size))
  (let loop ([n start] [found '()] [count 0])
    (cond [(= n last-sector) (list->vector (reverse found))]
          [(or (>= n most) (>= count most)) (damaged)]
          [else (loop (next-in bs size table n) (cons n found) (add1 count))])))

(define (read-stream c n [most (node-size n)])
  (define bs (compound-bytes c))
  (define size (compound-sector-size c))
  (define whole (node-size n))
  (when (or (not (eq? (node-kind n) 'stream)) (> whole (bytes-length bs))) (damaged))
  (define long (min whole most))
  (define out (make-bytes long))
  (define small? (< whole (compound-cutoff c)))
  (define unit (if small? mini-size size))
  (define minis (compound-minis c))
  (define (place k)
    (cond
      [small?
       (define sector (quotient (* k mini-size) size))
       (unless (< sector (vector-length minis)) (damaged))
       (+ (sector-place bs size (vector-ref minis sector)) (remainder (* k mini-size) size))]
      [else (sector-place bs size k)]))
  (define table (if small? (compound-mini-table c) (compound-table c)))
  (let loop ([k (node-start n)] [at 0])
    (when (< at long)
      (define from (place k))
      (define much (min unit (- long at)))
      (when (> (+ from much) (bytes-length bs)) (damaged))
      (bytes-copy! out at bs from (+ from much))
      (when (< (+ at much) long) (loop (next-in bs size table k) (+ at much)))))
  out)

;; ---- finding ----------------------------------------------------------------------------------------

(define (node-child n name) (findf (lambda (c) (string-ci=? (node-name c) name)) (node-children n)))
(define (node-at c names) (for/fold ([n (compound-root c)]) ([name (in-list names)]) (and n (node-child n name))))
(define (node-with-id c id) (let find ([n (compound-root c)]) (if (= (node-id n) id) n (ormap find (node-children n)))))
