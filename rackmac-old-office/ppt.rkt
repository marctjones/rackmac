#lang racket/base
;; .ppt files, of PowerPoint 97 to 2003 ([MS-PPT], and [MS-ODRAW] for shapes) as decks of rackmac-slides, with the looks that rackmac-pptx/main.rkt describes.
;;
;; A file is a tree of records. When it was saved more than once the new parts stand after the old ones, and a list at the end says which hold. Lengths are
;; in 576ths of an inch, eight to a point.
;;
;; Every number is somebody else's: a record never goes past the one it is in, there is a limit to how many are looked at, and a slide that is damaged is an
;; empty one with a sentence.
(require racket/contract/base racket/list racket/string (only-in "../rackmac-compound/main.rkt" compound-file? open-compound node-at read-stream write-compound) "../rackmac-compound/numbers.rkt" "../rackmac-flow/main.rkt" "../rackmac-slides/main.rkt"
         (only-in "../rackmac-docx/picture-size.rkt" picture-points) "../rackmac-pptx/geometry.rkt" "drawn-outline.rkt" (only-in "../rackmac-pptx/main.rkt" open-presentation read-presentation) "ppt-text.rkt")
(provide (contract-out
          [check-ppt (-> bytes? any)]                       ; quick; exn:fail:user says for the person why it cannot be opened
          [read-ppt (-> bytes? slides-view?)]               ; its losses say what is not shown, each with its slide's id; or exn:fail:user
          [empty-ppt-bytes (-> bytes?)]))

(define most-records 3000000)
(define most-letters 10000000)              ; of all the texts that are shown, one that shows twice twice; a paragraph counts as fifty
(define most-letters-of-one 200000)
(define most-slides 5000)
(define most-frames 100000)

(define too-much "This file has more in it than can be shown here.")
(define (refuse . said) (raise-user-error (string-append* said)))
(define password "This file needs a password. Rackmac cannot open it.")
(define (newer? bs) (regexp-match? #rx#"^PK\3\4" bs))
(define (check-ppt bs)
  (cond
    [(newer? bs) (void (open-presentation bs))]             ; one of today's with an old name
    [(not (compound-file? bs)) (refuse "This is not a .ppt file.")]
    [else (void (streams-of bs))]))
;; The document and the pictures.
(define (streams-of bs)
  (define c (open-compound bs))
  (when (string? c) (refuse c))
  ;; A file for PowerPoint 95 and 97 alike has the presentation twice, and that of 97 in a storage of its own.
  (define both '("PP97_DUALSTORAGE"))
  (define both? (and (node-at c both) #t))
  (define (stream name) (let ([n (node-at c (if both? (append both (list name)) (list name)))]) (and n (read-stream c n))))
  (when (or (node-at c '("EncryptedPackage")) (node-at c '("EncryptedSummary"))) (refuse password))
  (define user (stream "Current User"))
  (when (and user (>= (bytes-length user) 16) (= (u32 user 12) #xF3D1C4DF)) (refuse password))
  (define document (stream "PowerPoint Document"))
  (define older? (or (node-at c '("PP40")) (and (not both?) (node-at c '("PersistentStorage Directory")))))
  (unless (and document (not older?))
    (refuse (if older? "This file is from a PowerPoint before PowerPoint 97. Rackmac cannot read it."
                "This is not a .ppt file, though it may be another Office file.")))
  (list document (or (stream "Pictures") #"") (and user (>= (bytes-length user) 20) (u32 user 16))))

;; ---- records ------------------------------------------------------------------------------------------

;; from, to: of what it holds.
(struct rec (instance type from to))
(define looked (make-parameter #f))           ; a box: how many more may be looked at
(define letters (make-parameter #f))          ; the same for letters
(define (charge! purse n)
  (define left (- (unbox (purse)) n))
  (set-box! (purse) left)
  (when (negative? left) (refuse too-much)))
(define (record-at bs i end)
  (and (<= 0 i (- end 8))
       (let ([to (+ i 8 (u32 bs (+ i 4)))])
         (charge! looked 1)
         (and (<= to end) (rec (quotient (u16 bs i) 16) (u16 bs (+ i 2)) (+ i 8) to)))))
(define (records bs from to) (let loop ([i from]) (let ([r (record-at bs i to)]) (if r (cons r (loop (rec-to r))) '()))))
(define (inside bs r) (if r (records bs (rec-from r) (rec-to r)) '()))
(define (of-type rs type [instance #f]) (findf (lambda (r) (and (= type (rec-type r)) (or (not instance) (= instance (rec-instance r))))) rs))
(define (all-of rs type) (filter (lambda (r) (= type (rec-type r))) rs))
(define (content bs r) (subbytes bs (rec-from r) (rec-to r)))
(define (long? r n) (and r (>= (- (rec-to r) (rec-from r)) n)))

;; ---- the presentation -----------------------------------------------------------------------------------

;; places: number of a part -> where it is. fonts: number -> name. pictures: number -> bytes, or a sentence that says why it is not shown. links: number -> address.
;; feet: what the slides say below themselves, unless one says otherwise.
(struct reading (bs places width height fonts pictures links masters usual feet [frames #:mutable]))
;; levels: kind of text -> five levels, by a scheme's colours. shapes: number -> the settings of its shape.
(struct master (rs scheme styles shapes above))

(define (read-ppt bs)
  (cond
    [(newer? bs) (read-presentation (open-presentation bs))]
    [else (parameterize ([looked (box most-records)] [letters (box most-letters)]) (apply read-document (streams-of bs)))]))

(define (read-document bs pictures edit)
  (define places (parts-of bs (or edit (last-edit bs))))
  (define document
    (or (for/or ([at (in-list (cons (hash-ref places 'document #f) (hash-values places)))]) (let ([r (and (exact-integer? at) (record-at bs at (bytes-length bs)))]) (and r (= (rec-type r) #x3E8) r)))
        (refuse "This file is damaged.")))
  (define rs (inside bs document))
  (define said (of-type rs #x3E9))
  (define (extent at usual) (let ([v (if (long? said 8) (/ (u32 bs (+ (rec-from said) at)) 8.0) usual)]) (if (<= 10 v 20000) v usual)))
  (define-values (width height) (values (extent 0 720.0) (extent 4 540.0)))
  (define environment (inside bs (of-type rs #x3F2)))
  (define fonts
    (for/hasheqv ([f (in-list (all-of (inside bs (of-type environment #x7D5)) #xFB7))] #:when (long? f 64))
      (values (rec-instance f) (car (string-split (string-append (utf-16->string bs (rec-from f) (+ (rec-from f) 64)) "\0") "\0" #:trim? #f)))))
  (define (persists kind)      ; the slides, masters or notes in order: (list part number texts), texts: those that stand here and not on the slide
    (define all (inside bs (of-type rs #xFF0 kind)))
    (let loop ([all all])
      (cond [(null? all) '()]
            [(not (and (= (rec-type (car all)) #x3F3) (long? (car all) 16))) (loop (cdr all))]
            [else (define-values (its others) (splitf-at (cdr all) (lambda (r) (not (= (rec-type r) #x3F3)))))
                  (cons (list (u32 bs (rec-from (car all))) (u32 bs (+ (rec-from (car all)) 12)) its) (loop others))])))
  (define (part number) (let ([at (hash-ref places number #f)]) (and at (record-at bs at (bytes-length bs)))))
  (define r
    (reading bs places width height fonts (read-pictures bs rs pictures) (read-links bs rs) (make-hasheqv)
             (lambda (scheme) (let ([s (of-type environment #xFA3 4)]) (if s (levels-in bs s usual-levels scheme fonts) usual-levels)))
             (feet-in bs rs 3) most-frames))
  (define master-parts (for/hasheqv ([p (in-list (persists 1))]) (values (second p) (first p))))
  (define (master-of number [left 3])
    (hash-ref! (reading-masters r) number
               (lambda () (let ([its (and (> left 0) (hash-ref master-parts number #f))]) (and its (part its) (read-master r (part its) (lambda (n) (and (not (= n number)) (master-of n (sub1 left))))))))))
  (define notes-parts (for/hasheqv ([p (in-list (persists 2))]) (values (second p) (first p))))
  (define-values (slides losses)
    (for/fold ([slides '()] [losses '()]) ([p (in-list (persists 0))] [id (in-range 1 (add1 most-slides))])
      (define-values (made lost)
        (with-handlers ([exn:fail? (lambda (e)
                                     (values (slide id 'blank '() empty-flow-doc (hasheq 'number id))
                                             (list (cons 'slide (if (or (negative? (unbox (looked))) (negative? (unbox (letters)))) too-much "This slide cannot be shown. It is damaged.")))))])
          (read-slide r (or (part (first p)) (refuse "")) (third p) id master-of (lambda (n) (let ([its (hash-ref notes-parts n #f)]) (and its (part its)))))))
      (values (cons made slides) (append (reverse (for/list ([l (in-list (remove-duplicates lost))]) (flow-loss id (car l) (cdr l)))) losses))))
  (slides-view (make-deck (reverse slides) #:size (cons width height) #:meta (hasheq 'pictures (for/hash ([(n v) (in-hash (reading-pictures r))] #:when (bytes? v)) (values n v)))) (reverse losses)))

;; Where each part is, by its number. Each time that the file was saved has a list of those that were new, and says where the one before it is.
(define (parts-of bs edit)
  (let loop ([at edit] [places (hash)] [left 1000])
    (define r (and at (> left 0) (record-at bs at (bytes-length bs))))
    (cond
      [(not (and r (= (rec-type r) #xFF5) (long? r 20))) places]
      [else
       (when (long? r 32) (refuse password))
       (define (n k) (u32 bs (+ (rec-from r) k)))
       (define its (record-at bs (n 12) (bytes-length bs)))
       (define with
         (if (and its (= (rec-type its) #x1772))
             (let entries ([i (rec-from its)] [places places])
               (cond [(> (+ i 4) (rec-to its)) places]
                     [else
                      (define head (u32 bs i))
                      (define-values (first count) (values (bitwise-and head #xFFFFF) (quotient head #x100000)))
                      (define end (+ i 4 (* 4 count)))
                      (charge! looked count)
                      (entries end (for/fold ([places places]) ([k (in-range count)] #:when (<= (+ i 8 (* 4 k)) (rec-to its)))
                                     (if (hash-has-key? places (+ first k)) places (hash-set places (+ first k) (u32 bs (+ i 4 (* 4 k)))))))]))
             places))
       (define named (if (hash-has-key? with 'document) with (hash-set with 'document (hash-ref with (n 16) #f))))
       (loop (and (> (n 8) 0) (< (n 8) at) (n 8)) named (sub1 left))])))
(define (last-edit bs) (let ([all (all-of (records bs 0 (bytes-length bs)) #xFF5)]) (if (null? all) (refuse "This file is damaged.") (- (rec-from (last all)) 8))))

(define (read-links bs rs)
  (for*/hasheqv ([l (in-list (all-of (inside bs (of-type rs #x409)) #xFD7))]
                 [its (in-value (inside bs l))]
                 [id (in-value (of-type its #xFD3))] [target (in-value (of-type its #xFBA 1))]
                 #:when (and (long? id 4) target)
                 [address (in-value (utf-16->string bs (rec-from target) (min (rec-to target) (+ (rec-from target) 8000))))]
                 #:when (regexp-match? #rx"^(?i:https?|mailto):" address))
    (values (u32 bs (rec-from id)) address)))

;; ---- pictures ---------------------------------------------------------------------------------------------

(define (read-pictures bs rs stream)
  (define store (inside bs (of-type (inside bs (of-type (inside bs (of-type rs #x40B)) #xF000)) #xF001)))
  ;; pictures lie beside each other, so all of them are no longer than where they lie
  (define left (+ (bytes-length stream) (bytes-length bs)))
  (define made (make-hash))
  (for/hasheqv ([b (in-list store)] [n (in-naturals 1)])
    (define-values (from-bs at end)
      (cond [(not (and (= (rec-type b) #xF007) (long? b 36))) (values #f 0 0)]
            [(> (- (rec-to b) (rec-from b)) 44) (values bs (+ (rec-from b) 36 (bytes-ref bs (+ (rec-from b) 33))) (rec-to b))]       ; the picture stands right here
            [else (values stream (u32 bs (+ (rec-from b) 28)) (bytes-length stream))]))
    (define p (and from-bs (record-at from-bs at end)))
    (values n
            (cond
              [(not p) "A picture is missing from the file."]
              [else
               (define skip (+ 17 (if (odd? (rec-instance p)) 16 0)))
               (define from (+ (rec-from p) skip))
               (define kind (rec-type p))
               (cond
                 [(memv kind '(#xF01A #xF01B #xF01C)) "A picture in a format that Rackmac does not show (a Windows or Mac drawing) is left out."]
                 [(or (>= from (rec-to p)) (> (- (rec-to p) from) left)) "A picture is too large, or damaged, and is not shown."]
                 [else
                  (hash-ref! made (cons (eq? from-bs bs) from)
                             (lambda ()
                               (set! left (- left (- (rec-to p) from)))
                               (define its (subbytes from-bs from (rec-to p)))
                               (define picture (if (= kind #xF01F) (bitmap-file its) its))
                               (if (and picture (regexp-match? #rx#"^(\211PNG|\377\330\377|GIF8|BM)" picture)) (bytes->immutable-bytes picture)
                                   "A picture in a format that Rackmac does not show is left out.")))])]))))
;; A bitmap without the head that a file of its own has.
(define (bitmap-file its)
  (and (> (bytes-length its) 40)
       (let* ([head (u32 its 0)] [depth (u16 its 14)] [used (if (>= head 40) (u32 its 32) 0)] [colors (if (<= depth 8) (if (zero? used) (expt 2 depth) used) used)])
         (define (n4 n) (integer->integer-bytes (bitwise-and n #xFFFFFFFF) 4 #f #f))
         (bytes-append #"BM" (n4 (+ 14 (bytes-length its))) (n4 0) (n4 (+ 14 head (* 4 colors) (if (and (>= head 40) (= 3 (u32 its 16)) (= head 40)) 12 0))) its))))

;; ---- masters and slides -------------------------------------------------------------------------------------

(define plain-scheme (vector "#ffffff" "#000000" "#808080" "#000000" "#bbe0e3" "#333399" "#009999" "#99cc00"))
(define (scheme-in bs rs)
  (define s (of-type rs #x7F0 1))
  (and (long? s 32) (for/vector ([k 8]) (define p (+ (rec-from s) (* 4 k))) (color-of (bytes-ref bs p) (bytes-ref bs (+ p 1)) (bytes-ref bs (+ p 2)) 254 #f))))
(define (levels-in bs r under scheme fonts)
  (with-handlers ([exn:fail? (lambda (_) under)]) (read-levels (content bs r) under (>= (rec-instance r) 5) scheme fonts)))

(define (read-master r its master-of)
  (define bs (reading-bs r))
  (define rs (inside bs its))
  ;; one for titles takes after another master
  (define said (of-type rs #x3EF))
  (define above (and (= (rec-type its) #x3EE) (long? said 20) (master-of (u32 bs (+ (rec-from said) 12)))))
  (master (if above (append rs (filter (lambda (r) (= (rec-type r) #xFA3)) (master-rs above))) rs) (or (scheme-in bs rs) (and above (master-scheme above)) plain-scheme) (make-hash)
          (append (shape-settings r rs) (if above (master-shapes above) '())) above))
(define (shape-settings r rs)
  (define bs (reading-bs r))
  (let walk ([all (drawn-in bs rs)])
    (append* (for/list ([s (in-list all)])
               (cond [(= (rec-type s) #xF004) (let* ([k (inside bs s)] [f (of-type k #xF00A)]) (if (long? f 8) (list (cons (u32 bs (rec-from f)) (settings bs k (hasheqv)))) '()))]
                     [(= (rec-type s) #xF003) (walk (inside bs s))]
                     [else '()])))))
;; The levels of a kind of text by the master, in a scheme's colours. Kinds from 5 on take after one of the first ones.
(define (levels-of r m kind scheme)
  (define bs (reading-bs r))
  (define (own k under) (let ([s (and m (of-type (master-rs m) #xFA3 k))]) (if s (levels-in bs s under scheme (reading-fonts r)) under)))
  (define (make)
    (define usual ((reading-usual r) scheme))
    (case kind
      [(5 7 8) (own kind (own 1 usual))] [(6) (own 6 (own 0 usual))]
      [else (own kind usual)]))
  (if m (hash-ref! (master-styles m) (cons kind scheme) make) (make)))

;; What stands at the foot of a slide, which has its place on the master: placeholder -> its words, 'number, or 'today for a date that is filled in as the file is opened.
(define (feet-in bs rs instance)
  (define its (inside bs (of-type rs #xFD9 instance)))
  (define atom (of-type its #xFDA))
  (define (said k) (let ([r (of-type its #xFBA k)]) (if r (utf-16->string bs (rec-from r) (min (rec-to r) (+ (rec-from r) 2000))) "")))
  (and (long? atom 4)
       (let ([flags (u16 bs (+ (rec-from atom) 2))])
         (define (on? b) (bitwise-bit-set? flags b))
         (for/hasheqv ([(k v) (in-hash (hasheqv 7 (and (on? 0) (if (on? 1) 'today (said 0))) 8 (and (on? 3) 'number) 9 (and (on? 5) (said 2))))] #:when v) (values k v)))))

(define (drawing bs rs) (inside bs (of-type (inside bs (of-type rs #x40C)) #xF002)))
;; The shapes; the first of them is the page, which they are in.
(define (drawn-in bs rs) (let ([all (inside bs (of-type (drawing bs rs) #xF003))]) (if (pair? all) (cdr all) '())))

(define (read-slide r its texts id master-of notes-of)
  (define bs (reading-bs r))
  (define rs (inside bs its))
  (define said (of-type rs #x3EF))
  (define (number at) (if (long? said (+ at 4)) (u32 bs (+ (rec-from said) at)) 0))
  (define flags (if (long? said 22) (u16 bs (+ (rec-from said) 20)) 7))
  (define m (master-of (number 12)))
  (define scheme (or (and (not (bitwise-bit-set? flags 1)) (scheme-in bs rs)) (and m (master-scheme m)) (scheme-in bs rs) plain-scheme))
  (define losses '())
  (define (lose! what words) (set! losses (cons (cons what words) losses)))
  (define count 0)
  (define (next!) (set! count (add1 count)) count)
  (define feet (or (feet-in bs rs 0) (reading-feet r) (hasheqv)))
  (define (frames-of rs m texts slide?) (read-frames r rs m scheme texts id slide? feet next! lose!))
  (define under (if (and m (bitwise-bit-set? flags 0)) (frames-of (master-rs m) (master-above m) '() #f) '()))
  (define frames (frames-of rs m texts #t))
  (define (background rs)
    (define shape (of-type (drawing bs rs) #xF004))
    (define its (if shape (settings bs (inside bs shape) (hasheqv)) (hasheqv)))
    (fill-of r its scheme lose! 0))
  (define behind (or (if (and m (bitwise-bit-set? flags 2)) (or (background (master-rs m)) (and (master-above m) (background (master-rs (master-above m))))) (background rs)) (vector-ref scheme 0)))
  (define show (of-type rs #x3F9))
  (values (slide id 'blank frames (read-notes r (notes-of (number 16)) scheme)
                 (hasheq 'background behind 'under under 'number id 'hidden? (and (long? show 12) (bitwise-bit-set? (u16 bs (+ (rec-from show) 10)) 2))))
          (reverse losses)))

(define (read-notes r its scheme)
  (define bs (reading-bs r))
  (define texts
    (let walk ([all (if its (drawn-in bs (inside bs its)) '())])
      (append* (for/list ([s (in-list all)])
                 (cond [(= (rec-type s) #xF003) (walk (inside bs s))]
                       [else
                        (define k (inside bs s))
                        (define box (inside bs (of-type k #xF00D)))
                        (define p (of-type (inside bs (of-type k #xF011)) #xBC3))
                        (define header (of-type box #xF9F))
                        (if (and header (if (long? p 5) (memv (bytes-ref bs (+ (rec-from p) 4)) '(6 12)) (and (long? header 4) (= 2 (u32 bs (rec-from header)))))) (list box) '())])))))
  (define blocks (append-map (lambda (box) (let ([w (words-in r box '() #f #f (hasheqv))]) (if w (text-blocks w usual-levels scheme (reading-fonts r)) '()))) texts))
  (if (andmap (lambda (b) (null? (text-block-content b))) blocks) empty-flow-doc
      (make-flow-doc (for/list ([b (in-list blocks)] [i (in-naturals 1)]) (struct-copy para b [id i])))))

;; ---- words -----------------------------------------------------------------------------------------------------

;; box: the records with the text, which may name one that stands in the presentation's outline instead. numbered: what the shape says of its numbers, or #f.
(define (words-in r box texts number numbering feet)
  (define bs (reading-bs r))
  (define reference (of-type box #xF9E))
  (define all
    (cond
      [(long? reference 4)
       ;; those of the outline follow one another, each after its header
       (let loop ([left (memf (lambda (r) (= (rec-type r) #xF9F)) texts)] [n (u32 bs (rec-from reference))])
         (cond [(not left) '()]
               [else (define-values (its others) (splitf-at (cdr left) (lambda (r) (not (= (rec-type r) #xF9F)))))
                     (if (zero? n) (append its box) (loop (and (pair? others) others) (sub1 n)))]))]
      [else box]))
  (define wide (of-type all #xFA0))
  (define narrow (of-type all #xFA8))
  (define s
    (cond [wide (wide-text bs (rec-from wide) (min (rec-to wide) (+ (rec-from wide) (* 2 most-letters-of-one))))]
          [narrow (bytes->string/latin-1 (subbytes bs (rec-from narrow) (min (rec-to narrow) (+ (rec-from narrow) most-letters-of-one))))]
          [else #f]))
  (when s (charge! letters (+ (string-length s) (* 50 (for/sum ([c (in-string s)]) (if (char=? c #\return) 1 0))))))
  (define (its-content type) (let ([r (of-type all type)]) (and r (content bs r))))
  (define links
    (let loop ([left all])
      (cond [(or (null? left) (null? (cdr left))) '()]
            [(and (= (rec-type (car left)) #xFF2) (zero? (rec-instance (car left))) (= (rec-type (cadr left)) #xFDF) (long? (cadr left) 8))
             (define said (of-type (inside bs (car left)) #xFF3))
             (define address (and (long? said 8) (hash-ref (reading-links r) (u32 bs (+ (rec-from said) 4)) #f)))
             (define at (rec-from (cadr left)))
             (if address (cons (list (u32 bs at) (u32 bs (+ at 4)) address) (loop (cddr left))) (loop (cddr left)))]
            [else (loop (cdr left))])))
  (define fields
    (for/hasheqv ([f (in-list all)] #:when (and (memv (rec-type f) '(#xFD8 #xFF7 #xFF8 #xFF9 #xFFA #xFF6)) (long? f 4)))
      (define its (case (rec-type f) [(#xFD8) (and number (number->string number))] [(#xFF8) (hash-ref feet 7 #f)] [(#xFFA) (hash-ref feet 9 #f)] [else #f]))
      (values (u32 bs (rec-from f)) (if (string? its) its ""))))
  (and s (words s (its-content #xFA1) (its-content #xFA6) (or numbering '()) (take links (min 500 (length links))) fields)))
;; Its letters keep their places: one that takes two is followed by a sign that is left out when it is shown.
(define (wide-text bs from to)
  (define n (quotient (- to from) 2))
  (define s (make-string n))
  (for ([i (in-range n)])
    (define c (u16 bs (+ from (* 2 i))))
    (define d (if (and (<= #xD800 c #xDBFF) (< (add1 i) n)) (u16 bs (+ from (* 2 (add1 i)))) 0))
    (string-set! s i (cond [(<= #xDC00 d #xDFFF) (integer->char (+ #x10000 (* 1024 (- c #xD800)) (- d #xDC00)))]
                           [(<= #xDC00 c #xDFFF) (if (and (> i 0) (char>? (string-ref s (sub1 i)) #\uFFFF)) #\nul #\uFFFD)]
                           [(<= #xD800 c #xDBFF) #\uFFFD] [else (integer->char c)])))
  s)
;; The numbers of a shape's paragraphs, which newer PowerPoints keep aside: for each run (cons kind first) or #f.
(define (numbering-in bs client)
  (define r
    (for*/or ([tags (in-list (all-of client #x1388))] [t (in-list (inside bs tags))] [data (in-value (of-type (inside bs t) #x138B))] #:when data)
      (of-type (inside bs data) #xFAC)))
  (and r
       (with-handlers ([exn:fail? (lambda (_) #f)])
         (let loop ([i (rec-from r)])
           (cond
             [(> (+ i 4) (rec-to r)) '()]
             [else
              (define at i)
              (define (take! n) (begin0 at (set! at (+ at n))))
              (define p (u32 bs (take! 4)))
              (when (bitwise-bit-set? p 23) (take! 2))
              (define on? (and (bitwise-bit-set? p 24) (not (zero? (u16 bs (take! 2))))))
              (define its (if (bitwise-bit-set? p 25) (let ([k (take! 4)]) (cons (u16 bs k) (max 1 (u16 bs (+ k 2))))) '(3 . 1)))
              (define c (u32 bs (take! 4)))
              (when (bitwise-bit-set? c 20) (take! 4))
              (define s (u32 bs (take! 4)))
              (for ([b '(0 1 2 6)] #:when (bitwise-bit-set? s b)) (take! 2))
              (when (bitwise-bit-set? s 5) (take! 4))
              (when (bitwise-bit-set? s 9) (take! (+ 4 (* 4 (min 1000 (u32 bs at))))))
              (cons (and on? its) (loop at))])))))

;; ---- shapes ------------------------------------------------------------------------------------------------------

;; number -> value, over those that it takes after. What is too long for a number stands after them, one after the other: (cons from to).
(define (settings bs k under)
  (for/fold ([h under]) ([r (in-list k)] #:when (memv (rec-type r) '(#xF00B #xF121 #xF122))) (settings-in bs r h)))
(define (settings-in bs r under)
  (define count (min (rec-instance r) (quotient (- (rec-to r) (rec-from r)) 6)))
  (for/fold ([h under] [long (+ (rec-from r) (* 6 count))] #:result h) ([i (in-range count)])
    (define at (+ (rec-from r) (* 6 i)))
    (define id (u16 bs at))
    (define key (bitwise-and id #x3FFF))
    (define v (u32 bs (+ at 2)))
    (cond [(bitwise-bit-set? id 15) (define end (min (rec-to r) (+ long v (if (array-without-head? bs long v (rec-to r)) 6 0)))) (values (hash-set h key (cons long end)) end)]
          [else (values (with-setting h key v) long)])))
;; Some lists say of themselves only how long their items are together, without the six bytes in front.
(define (array-without-head? bs at long end) (and (> long 0) (<= (+ at 6) end) (= long (* (u16 bs at) (let ([n (u16 bs (+ at 4))]) (if (= n #xFFF0) 4 n))))))
(define (with-setting h key v)
    (cond ;; switches: only those that it says something of
          [(= 63 (remainder key 64)) (let ([said (quotient v 65536)] [old (hash-ref h key 0)])
                                       (if (exact-integer? old) (hash-set h key (bitwise-ior (bitwise-and old (bitwise-not said)) (bitwise-and v #xFFFF) (arithmetic-shift (bitwise-ior said (quotient old 65536)) 16))) h))]
          [else (hash-set h key v)]))
;; The items of a list in the settings, each where it stands; read: bs, place -> value.
(define (items-of bs h key size read)
  (define its (hash-ref h key #f))
  (cond
    [(and (pair? its) (>= (- (cdr its) (car its)) 6))
     (define n (u16 bs (car its)))
     (define its-size (let ([n (u16 bs (+ (car its) 4))]) (if (= n #xFFF0) 4 n)))
     (charge! looked n)
     (if (< its-size size) '() (for/list ([i (in-range n)] #:when (<= (+ (car its) 6 (* its-size (add1 i))) (cdr its))) (read (+ (car its) 6 (* i its-size)) its-size)))]
    [else '()]))
(define (number-of h key usual) (let ([v (hash-ref h key #f)]) (if (exact-integer? v) v usual)))
(define (signed n) (if (>= n #x80000000) (- n #x100000000) n))
(define (switch h key bit usual) (let ([v (hash-ref h key #f)]) (if (and (exact-integer? v) (bitwise-bit-set? v (+ bit 16))) (bitwise-bit-set? v bit) usual)))
;; h: the settings of its shape, for a colour that is made from another of them; or #f.
(define (shape-color n scheme [h #f])
  (define-values (red green blue flags) (values (bitwise-and n 255) (bitwise-and (quotient n 256) 255) (bitwise-and (quotient n 65536) 255) (quotient n 16777216)))
  (cond [(bitwise-bit-set? flags 3) (vector-ref scheme (min 7 red))]
        [(bitwise-bit-set? flags 4)            ; the system's, or one made from another
         (define from (and h (case red [(#xF0 #xF7) (cons #x181 #x08000004)] [(#xF1 #xF2) (cons #x1C0 #x08000001)] [(#xF5) (cons #x183 #xFFFFFF)] [else #f])))
         (define base (and from (shape-color (number-of h (car from) (cdr from)) scheme)))
         (define (each f) (apply string-append "#" (for/list ([i '(1 3 5)]) (hex-byte (max 0 (min 255 (f (string->number (substring base i (+ i 2)) 16))))))))
         (and base
              (case (bitwise-and green 15)     ; blue says how much
                [(1) (each (lambda (v) (quotient (* v blue) 255)))] [(2) (each (lambda (v) (- 255 (quotient (* (- 255 v) blue) 255))))]
                [(3) (each (lambda (v) (+ v blue)))] [(4) (each (lambda (v) (- v blue)))] [(5) (each (lambda (v) (- blue v)))] [else base]))]
        [else (color-of red green blue 254 scheme)]))
(define (hex-byte n) (let ([s (number->string n 16)]) (if (< n 16) (string-append "0" s) s)))
;; A colour of which only a part covers, as 65536ths.
(define (faded color part) (if (< part 65536) (string-append "#" (hex-byte (max 0 (quotient (* 255 part) 65536))) (substring color 1)) color))

(define (fill-of r h scheme lose! usual)
  (define bs (reading-bs r))
  (define (color key usual) (or (shape-color (number-of h key usual) scheme h) (vector-ref scheme 4)))
  (define (part key usual) (/ (signed (number-of h key usual)) 65536.0))
  (cond
    [(not (switch h #x1BF 4 #t)) #f]
    [else
     (define-values (front behind) (values (number-of h #x182 65536) (number-of h #x184 65536)))
     (define one (faded (color #x181 (if (eqv? usual 0) #x08000000 #x08000004)) front))
     (define two (faded (color #x183 #xFFFFFF) behind))
     (define name (number-of h #x186 0))
     (define picture (hash-ref (reading-pictures r) name #f))
     (define kind (number-of h #x180 0))
     (case kind
       [(4 5 6 7 8)
        ;; its own stops, or two; the last colour is where the focus says, and the first on both sides of it
        (define said (items-of bs h #x197 8 (lambda (at _size) (cons (max 0.0 (min 1.0 (/ (s32 bs (+ at 4)) 65536.0))) (or (shape-color (u32 bs at) scheme h) one)))))
        (define plain (if (< (length said) 2) (list (cons 0.0 one) (cons 1.0 two)) (sort said < #:key car)))
        (define stops (focused (backwards plain) (/ (max -100 (min 100 (signed (number-of h #x18C 0)))) 100.0)))
        (cond [(memv kind '(5 6)) (list 'radial stops (cons (/ (+ (part #x18D 0) (part #x18F 0)) 2) (/ (+ (part #x18E 0) (part #x190 0)) 2)))]
              [else (list 'linear (let ([a (+ 90.0 (part #x18B 0))]) (- a (* 360.0 (floor (/ a 360))))) stops)])]
       [(1 2 3)
        (cond [(not (bytes? picture)) (lose! 'picture "A picture that fills a shape or the background is not shown.") #f]
              [else
               (define size (and (= kind 2) (picture-points picture)))
               (define how (if (< front 65536) (hasheq 'opacity (max 0.0 (/ front 65536.0))) (hasheq)))
               (list 'picture name #f (if size (hash-set how 'tile (list 0.0 0.0 (car size) (cdr size) "tl")) how))])]
       [(9) #f]                                ; what is behind the slide
       [else one])]))
(define (backwards stops) (for/list ([s (in-list (reverse stops))]) (cons (- 1.0 (car s)) (cdr s))))
(define (focused stops focus)
  (define at (abs focus))
  (define its (if (negative? focus) (backwards stops) stops))
  (define (squeezed stops from to) (if (= from to) '() (for/list ([s (in-list stops)]) (cons (+ from (* (car s) (- to from))) (cdr s)))))
  (append (squeezed (backwards its) 0.0 at) (squeezed its at 1.0)))

(define names
  (hasheqv 1 "rect" 2 "roundRect" 3 "ellipse" 4 "diamond" 5 "triangle" 6 "rtTriangle" 7 "parallelogram" 8 "flowChartManualOperation" 9 "hexagon" 10 "octagon" 11 "plus" 12 "star5" 13 "rightArrow"
           15 "homePlate" 16 "cube" 19 "arc" 20 "line" 21 "plaque" 22 "can" 23 "donut" 32 "straightConnector1" 33 "bentConnector2" 34 "bentConnector3" 35 "bentConnector4" 36 "bentConnector5"
           37 "curvedConnector2" 38 "curvedConnector3" 39 "curvedConnector4" 40 "curvedConnector5" 55 "chevron" 56 "pentagon" 57 "noSmoking" 58 "star8" 59 "star16" 60 "star32"
           61 "wedgeRectCallout" 62 "wedgeRoundRectCallout" 63 "wedgeEllipseCallout" 65 "foldedCorner" 66 "leftArrow" 67 "downArrow" 68 "upArrow" 69 "leftRightArrow" 70 "upDownArrow" 71 "irregularSeal1"
           72 "irregularSeal2" 74 "heart" 75 "rect" 84 "bevel" 92 "star24" 93 "stripedRightArrow" 94 "notchedRightArrow" 95 "blockArc" 96 "smileyFace" 106 "cloudCallout" 109 "flowChartProcess"
           110 "flowChartDecision" 111 "flowChartInputOutput" 114 "flowChartDocument" 116 "flowChartTerminator" 117 "flowChartPreparation" 118 "flowChartManualInput" 119 "flowChartManualOperation"
           120 "flowChartConnector" 127 "flowChartExtract" 128 "flowChartMerge" 132 "flowChartMagneticDisk" 135 "flowChartDelay" 176 "flowChartAlternateProcess" 177 "flowChartOffpageConnector"
           183 "sun" 184 "moon" 187 "star4" 201 "rect" 202 "rect"))

;; The kind of frame that a placeholder is, by its number; #f for one of a master, whose words are only hints.
(define (placeholder-kind n)
  (case n [(13 15 17) 'title] [(16) 'subtitle] [(14 18 19 20 21 22 23 24 25 26) 'body] [else 'shape]))

(define (read-frames r rs m scheme texts number slide? feet next! lose!)
  (define bs (reading-bs r))
  (define models (if m (master-shapes m) '()))
  (define (frame-at kind x y w h content attrs) (frame (next!) kind (rect x y w h) content attrs))
  ;; Four numbers of a place, as left top right bottom.
  (define (corners a)
    (define at (rec-from a))
    (define-values (one size) (if (long? a 16) (values (lambda (k) (s32 bs (+ at (* 4 k)))) 4) (values (lambda (k) (s16 bs (+ at (* 2 k)))) 2)))
    (if (= (rec-type a) #xF010) (list (one 1) (one 0) (one 2) (one 3)) (list (one 0) (one 1) (one 2) (one 3))))
  ;; Where a shape or a group is, in the numbers of the group it is in, or in points; k: its records, h: its settings, flags: of its shape. One that stands on its side
  ;; is said to be where it is after it was turned. A mirrored one is turned the other way.
  (define (place-of k h flags)
    (define anchor (or (of-type k #xF00F) (of-type k #xF010)))
    (define c (if (= (rec-type anchor) #xF00F) (corners anchor) (map (lambda (n) (/ n 8.0)) (corners anchor))))
    (define turned (/ (signed (number-of h 4 0)) 65536.0))
    (define degrees (let ([d (if (eq? (bitwise-bit-set? flags 6) (bitwise-bit-set? flags 7)) turned (- turned))]) (- d (* 360 (floor (/ d 360))))))
    (define aside? (let ([d (- turned (* 180 (floor (/ turned 180))))]) (and (<= 45 d) (< d 135))))
    (define-values (w0 h0) (values (max 0.0 (- (third c) (first c))) (max 0.0 (- (fourth c) (second c)))))
    (define-values (w high) (if aside? (values h0 w0) (values w0 h0)))
    (values (place (+ (first c) (/ (- w0 w) 2)) (+ (second c) (/ (- h0 high) 2)) w high degrees (bitwise-bit-set? flags 6) (bitwise-bit-set? flags 7)) (= (rec-type anchor) #xF00F)))
  ;; to-slide: from a place in the group it is in to one on the slide
  (define (read-shape s to-slide)
    (define k (inside bs s))
    (define said (of-type k #xF00A))
    (define anchor (or (of-type k #xF00F) (of-type k #xF010)))
    (define flags (if (long? said 8) (u32 bs (+ (rec-from said) 4)) 0))
    (define client (inside bs (of-type k #xF011)))
    (define holder (of-type client #xBC3))
    (define ph (and (long? holder 5) (bytes-ref bs (+ (rec-from holder) 4))))
    (define own (settings bs k (hasheqv)))
    (define h (let ([model (assv (number-of own #x301 -1) models)]) (if model (settings bs k (cdr model)) own)))
    (cond
      [(or (not (long? anchor 8)) (bitwise-bit-set? flags 3) (switch h #x3BF 1 #f) (and (not slide?) ph (not (= ph 0)) (not (hash-ref feet ph #f)))) '()]
      [(begin (set-reading-frames! r (sub1 (reading-frames r))) (negative? (reading-frames r))) (lose! 'size "There is too much on this slide to be shown whole.") '()]
      [else
       (define where (let-values ([(its inside?) (place-of k h flags)]) (if inside? (to-slide its) its)))
       (define-values (x y w high degrees) (values (place-x where) (place-y where) (place-w where) (place-h where) (place-degrees where)))
       (define-values (flip-h? flip-v?) (values (and (place-flip-h? where) #t) (and (place-flip-v? where) #t)))
       (define type (if said (rec-instance said) 1))
       (define drawn (and (not (hash-ref names type #f)) (freehand h w high)))      ; or (cons what is filled what has a line)
       (define name (if drawn "rect" (hash-ref names type #f)))
       (define picture (number-of h #x104 0))
       (define o (or (and (pair? drawn) (car drawn)) (preset-outline (or name "rect") w high (if (and (= type 2) (exact-integer? (hash-ref h 327 #f))) (hash "adj" (inexact->exact (round (* 100000 (/ (min 10800 (hash-ref h 327)) 21600))))) (hash)))))
       (define line?  (switch h #x1FF 3 (not (or (= type 202) (= type 75) (> picture 0)))))
       (define ink (faded (or (shape-color (number-of h #x1C0 #x08000001) scheme h) (vector-ref scheme 1)) (number-of h #x1C1 65536)))
       (define its-fill (if (or (outline-open? o) (> picture 0) (and (not (hash-has-key? h #x181)) (not (hash-has-key? h #x180)) (or ph (= type 202)))) #f (fill-of r h scheme lose! 4)))
       (when (and slide? (not ph) (or its-fill line?) (or (not name) (not (outline-known? o)))) (lose! 'shape "Some shapes are shown as plain boxes."))
       (define (steps-of o) (turned-steps (outline-steps o) w high degrees flip-h? flip-v?))
       ;; parts of a drawing may have only a line, or none: those have a frame of their own
       (define apart? (and (pair? drawn) line? (not (equal? (outline-steps (car drawn)) (outline-steps (cdr drawn))))))
       (define look
         (hasheq 'outline (steps-of o)
                 'turn (and (or (< 0.01 degrees 359.99) flip-h? flip-v?) (list degrees flip-h? flip-v?))
                 'fill its-fill
                 'line (and line? (vector (max 0.25 (/ (number-of h #x1CB 9525) 12700.0)) ink (case (number-of h #x1CE 0) [(1 2) 'dot] [(0) 'solid] [else 'dash])
                                          (> (number-of h #x1D0 0) 0) (> (number-of h #x1D1 0) 0)))))
       (define box (inside bs (of-type k #xF00D)))
       (define header (of-type box #xF9F))
       (define reference (of-type box #xF9E))
       (define w* (words-in r box texts number (numbering-in bs client) feet))
       (when (and w* (or (of-type box #xFF7) (and (of-type box #xFF8) (eq? 'today (hash-ref feet 7 #f))))) (lose! 'date "A date that PowerPoint fills in when the file is opened is not shown."))
       (define kind
         (cond [(long? header 4) (u32 bs (rec-from header))]
               [(long? reference 4) (or (let ([heads (all-of texts #xF9F)] [n (u32 bs (rec-from reference))]) (and (< n (length heads)) (long? (list-ref heads n) 4) (u32 bs (rec-from (list-ref heads n))))) 4)]
               [else 4]))
       (define blocks (if w* (text-blocks w* (levels-of r m kind scheme) scheme (reading-fonts r)) '()))
       (define words? (for/or ([b (in-list blocks)]) (pair? (text-block-content b))))
       (define (inset key usual) (/ (signed (number-of h key usual)) 12700.0))
       (define-values (left top right bottom) (values (inset #x81 91440) (inset #x82 45720) (inset #x83 91440) (inset #x84 45720)))
       (define-values (tx ty tw th) (apply values (outline-text o)))
       (define of-shape (+ degrees (if flip-v? 180 0)))
       (define of-words (modulo (+ (case (bitwise-and (number-of h #x88 0) #xFFFF) [(1 3 5) 90] [(2) 270] [else 0]) (* 90 (bitwise-and (number-of h #x89 0) 3))) 360))
       (define-values (text-box text-turn)
         (turned-room w high (list (+ tx left) (+ ty top) (max 1.0 (- tw left right)) (max 1.0 (- th top bottom))) of-shape of-shape of-words))
       (define anchored (number-of h #x87 0))
       (append
        (if (and apart? its-fill) (list (frame-at 'shape x y w high empty-flow-doc (hash-set look 'line #f))) '())
        (cond
          [(= picture 0) '()]
          [(bytes? (hash-ref (reading-pictures r) picture #f))
           (define (cut key) (/ (signed (number-of h key 0)) 65536.0))
           (define crop (list (cut #x102) (cut #x100) (cut #x103) (cut #x101)))
           (list (frame-at 'image x y w high picture (hash-set* look 'crop (and (ormap (lambda (n) (not (zero? n))) crop) crop) 'alt "")))]
          [else (lose! 'picture (hash-ref (reading-pictures r) picture "A picture is missing from the file."))
                (list (frame-at 'shape x y w high empty-flow-doc (hasheq 'instead (if (bitwise-bit-set? flags 4) "Object" "Picture"))))])
        (cond
          [(and (not words?) (or (> picture 0) (not (or its-fill line?)))) '()]
          [else
           (list (frame-at (if ph (placeholder-kind ph) 'shape) x y w high (if words? (make-flow-doc blocks) empty-flow-doc)
                           (hash-set* (let ([look (if apart? (hash-set* look 'fill #f 'outline (steps-of (cdr drawn))) look)]) (if text-turn (hash-set look 'text-turn text-turn) look)) 'text-box text-box 'wrap? (not (= 2 (number-of h #x85 0)))
                                      'anchor (case anchored [(1 4) 'middle] [(2 5) 'bottom] [else 'top]) 'fit (vector 1.0 0.0 #f))))]))]))
  ;; The outlines that the file draws itself: what is filled, and what has a line; or #f.
  (define (freehand h w high)
    (define points
      (items-of bs h #x145 4 (lambda (at size) (if (= size 4) (cons (s16 bs at) (s16 bs (+ at 2))) (cons (s32 bs at) (if (>= size 8) (s32 bs (+ at 4)) 0))))))
    (define steps (items-of bs h #x146 2 (lambda (at _size) (u16 bs at))))
    (define (side key usual) (signed (number-of h key usual)))
    (define guides
      (items-of bs h #x156 8 (lambda (at _size) (list (u16 bs at) (u16 bs (+ at 2)) (u16 bs (+ at 4)) (u16 bs (+ at 6))))))
    (define worked-out (guide-values guides (lambda (key) (side key (if (memv key '(#x142 #x143)) 21600 0)))))
    (define (known n) (let ([i (cond [(< n -2147483000) (+ n 2147483648)] [(and (pair? guides) (< n -32000)) (+ n 32768)] [else #f])]) (if i (if (< i (vector-length worked-out)) (vector-ref worked-out i) 0) n)))
    (define placed (for/list ([p (in-list points)]) (cons (known (car p)) (known (cdr p)))))
    (and (pair? points)
         (drawn-outline placed steps (number-of h #x144 1) (list (side #x140 0) (side #x141 0) (side #x142 21600) (side #x143 21600)) w high)))
  (define (read-group g to-slide)
    (define all (inside bs g))
    (define k (if (and (pair? all) (= (rec-type (car all)) #xF004)) (inside bs (car all)) '()))
    (define its (of-type k #xF009))
    (define anchor (or (of-type k #xF00F) (of-type k #xF010)))
    (define inner
      (cond
        [(and (long? its 16) (long? anchor 8))
         (define said (of-type k #xF00A))
         (define-values (own inside?) (place-of k (settings bs k (hasheqv)) (if (long? said 8) (u32 bs (+ (rec-from said) 4)) 0)))
         (define-values (l t r b) (apply values (corners its)))
         (compose1 (if inside? to-slide values) (in-group own l t (- r l) (- b t)))]
        [else to-slide]))
    (read-all (if (pair? all) (cdr all) '()) inner))
  (define (read-all all to-slide)
    (append* (for/list ([s (in-list all)]) (case (rec-type s) [(#xF004) (read-shape s to-slide)] [(#xF003) (read-group s to-slide)] [else '()]))))
  (read-all (drawn-in bs rs) values))

;; A presentation with no slides.
(define (empty-ppt-bytes)
  (define (n2 n) (integer->integer-bytes n 2 #f #f))
  (define (n4 n) (integer->integer-bytes n 4 #f #f))
  (define (record head type . said) (let ([b (apply bytes-append said)]) (bytes-append (n2 head) (n2 type) (n4 (bytes-length b)) b)))
  (define document (record 15 #x3E8 (record 1 #x3E9 (n4 5760) (n4 4320) (make-bytes 32 0))))
  (define list-of-parts (record 0 #x1772 (n4 (+ #x100000 1)) (n4 0)))
  (define edit (+ (bytes-length document) (bytes-length list-of-parts)))
  (write-compound
   (list (cons "Current User" (record 0 #xFF6 (n4 20) (n4 #xE391C05F) (n4 edit) (make-bytes 8 0)))
         (cons "PowerPoint Document" (bytes-append document list-of-parts (record 0 #xFF5 (n4 0) (n4 #x03000000) (n4 0) (n4 (bytes-length document)) (n4 1) (n4 2) (n4 0)))))))
