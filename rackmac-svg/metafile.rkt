#lang racket/base
;; Pictures in Windows' own drawing formats, .wmf and .emf, as what is drawn of them (docs/SVG.md, section 6), by Microsoft's [MS-WMF] and [MS-EMF]. Such a file is a
;; list of the calls that a program made to draw it: canvas.rkt does them. A record that is not known, or that lies about its length, draws nothing.
;; Of the newer form, EMF+, only what the file also has in the older one is read, which nearly every file has.
(require racket/contract/base racket/list racket/match racket/math racket/string "bitmap.rkt" "canvas.rkt" "drawing.rkt" "steps.rkt" "values.rkt")
(provide
 (contract-out
  [looks-like-metafile? (-> bytes? boolean?)]
  [read-metafile (-> bytes? drawing?)]        ; exn:fail:user says why it cannot be shown
  ;; A .wmf file that does not say its size, with it: its box, in its own units, and how many of those are in an inch. One that says it already stays as it is.
  [metafile-with-size (-> bytes? (list/c exact-integer? exact-integer? exact-integer? exact-integer?) (and/c real? positive?) bytes?)]))

(define most-bytes (* 32 1024 1024))
(define most-side 20000.0)
(define most-points 400000)           ; of one record
(define most-objects 100000)
(define to-units (/ 96 25.4))         ; the drawing's units in a millimetre

(define (looks-like-metafile? bs) (or (enhanced? bs) (placed? bs) (bare? bs)))
(define (enhanced? bs) (and (>= (bytes-length bs) 88) (= (u32 bs 0) 1) (equal? (subbytes bs 40 44) #" EMF")))
(define (placed? bs) (and (>= (bytes-length bs) 40) (= (u32 bs 0) #x9AC6CDD7) (bare? bs 22)))
(define (bare? bs [at 0]) (and (>= (bytes-length bs) (+ at 18)) (memv (u16 bs at) '(1 2)) (= (u16 bs (+ at 2)) 9) (memv (u16 bs (+ at 4)) '(#x100 #x300)) #t))

(define (metafile-with-size bs box inch)
  (cond
    [(or (not (bare? bs)) (not (andmap (lambda (n) (<= -32768 n 32767)) box))) bs]
    [else
     (define head
       (apply bytes-append #"\327\315\306\232\0\0"
              (append (map (lambda (n) (integer->integer-bytes n 2 #t #f)) box) (list (integer->integer-bytes (max 1 (min 65535 (exact-round inch))) 2 #f #f) #"\0\0\0\0"))))
     (bytes-append head (integer->integer-bytes (for/fold ([sum 0]) ([at (in-range 0 20 2)]) (bitwise-xor sum (u16 head at))) 2 #f #f) bs)]))

(define (u16 bs at) (integer-bytes->integer bs #f #f at (+ at 2)))
(define (s16 bs at) (integer-bytes->integer bs #t #f at (+ at 2)))
(define (u32 bs at) (integer-bytes->integer bs #f #f at (+ at 4)))
(define (s32 bs at) (integer-bytes->integer bs #t #f at (+ at 4)))
(define (f32 bs at) (let ([v (floating-point-bytes->real bs #f at (+ at 4))]) (if (< -1e9 v 1e9) v 0.0)))

(define (read-metafile bs)
  (when (> (bytes-length bs) most-bytes) (raise-user-error "This drawing is too large to be shown."))
  (with-handlers ([(lambda (e) (and (exn:fail? e) (not (exn:fail:user? e)))) (lambda (_) (raise-user-error "This drawing cannot be shown. The file is damaged."))])
    (cond [(enhanced? bs) (read-enhanced bs)]
          [(or (placed? bs) (bare? bs)) (define newer (enhanced-in bs)) (if newer (read-enhanced newer) (read-old bs (if (placed? bs) 22 0)))]
          [else (raise-user-error "This is not a drawing that can be shown.")])))

;; Records after a damaged one still count, and one that is damaged is left out.
(define-syntax-rule (unless-damaged body ...)
  (with-handlers ([(lambda (e) (and (exn:fail? e) (not (exn:fail:user? e)))) void]) body ...))
(define (sized w h)
  (define k (min 1.0 (/ most-side (max w h))))
  (values (max 1.0 (* k w)) (max 1.0 (* k h))))
(define (finished c w h)
  (define-values (ops missing steps) (canvas-result c))
  (drawing w h #f ops missing steps))

;; ---- what both have ---------------------------------------------------------------------------------

(define-syntax-rule (with c [field v] ...) (change! c (struct-copy state (canvas-now c) [field v] ...)))
(define (matrix . ns) (apply vector-immutable (map real->double-flonum ns)))

(define (pen-of style width color)
  (define dashed (bitwise-and style 15))
  (pen (if (= dashed 5) #f (color-of color)) (abs width)
       (case (bitwise-and style #xF00) [(#x100) 'square] [(#x200) 'butt] [else 'round])
       (case (bitwise-and style #xF000) [(#x1000) 'bevel] [(#x2000) 'miter] [else 'round])
       (case dashed [(1) '(6 2)] [(2) '(1.5 1.5)] [(3) '(4 2 1.5 2)] [(4) '(4 2 1.5 2 1.5 2)] [(8) '(1 1)] [else '()])))
;; hatched: as the tint that its lines make.
(define (brush-of style color [bits #f])
  (case style
    [(0) (brush (color-of color))]
    [(2) (match-let ([(list r g b _) (color-of color)]) (brush (list r g b 0.3)))]
    [(3 5 6)
     (define its (and bits (bitmap-average bits)))
     (brush (cond [(not its) '(128 128 128 1)] [(and (= style 3) (= (bitmap-depth bits) 1)) (/ (first its) 255)] [else (append its '(1))]))]
    [else (brush #f)]))
(define (select! c object)
  (cond [(pen? object) (with c [pen object])] [(brush? object) (with c [brush object])] [(face? object) (with c [face object])] [else (void)]))

;; The steps through points, (list x y ...).
(define (lines ns) (let loop ([ns ns]) (if (null? ns) '() (cons (list 'line (real->double-flonum (car ns)) (real->double-flonum (cadr ns))) (loop (cddr ns))))))
(define (curves ns)
  (let loop ([ns (map real->double-flonum ns)] [left (quotient (length ns) 6)]) (if (zero? left) '() (cons (cons 'curve (take ns 6)) (loop (drop ns 6) (sub1 left))))))
(define (through ns make closed?)
  (if (null? ns) '() (append (list (list 'move (real->double-flonum (car ns)) (real->double-flonum (cadr ns)))) (make (cddr ns)) (if closed? '((close)) '()))))
(define (rounded l t r b w h) (box-steps (min l r) (min t b) (abs (- r l)) (abs (- b t)) (abs (/ w 2)) (abs (/ h 2))))
;; Of so many points for each part.
(define (parts counts ns make closed?)
  (let loop ([counts counts] [ns ns])
    (cond [(or (null? counts) (< (length ns) (* 2 (car counts)))) '()]
          [else (define-values (its rest) (split-at ns (* 2 (car counts)))) (append (through its make closed?) (loop (cdr counts) rest))])))
(define (cut-string s) (car (regexp-match #rx"^[^\0]*" s)))
(define (utf-16 bs from n)
  (define out (open-output-string))
  (let loop ([i 0])
    (when (< i n)
      (define v (u16 bs (+ from (* 2 i))))
      (define next (and (<= #xD800 v #xDBFF) (< (add1 i) n) (u16 bs (+ from (* 2 (add1 i))))))
      (cond [(and next (<= #xDC00 next #xDFFF)) (write-char (integer->char (+ #x10000 (* 1024 (- v #xD800)) (- next #xDC00))) out) (loop (+ i 2))]
            [else (write-char (if (<= #xD800 v #xDFFF) #\uFFFD (integer->char v)) out) (loop (add1 i))])))
  (get-output-string out))

;; Windows puts the .emf that a .wmf was made of into it, in pieces, as remarks. That is the better one of the two.
(define (enhanced-in bs)
  (define end (bytes-length bs))
  (define pieces
    (let loop ([at (if (placed? bs) 40 18)])
      (define size (and (<= (+ at 6) end) (* 2 (u32 bs at))))
      (cond [(or (not size) (< size 6) (> (+ at size) end)) '()]
            [(and (>= size 44) (= (u16 bs (+ at 4)) #x626) (= (u16 bs (+ at 6)) 15) (= (u32 bs (+ at 10)) #x43464D57) (= (u32 bs (+ at 14)) 1))
             (define long (u32 bs (+ at 32)))
             (if (<= (+ 44 long) size) (cons (subbytes bs (+ at 44) (+ at 44 long)) (loop (+ at size))) '())]
            [else (loop (+ at size))])))
  (define all (apply bytes-append pieces))
  (and (enhanced? all) (= (u32 all 48) (bytes-length all)) all))

;; ---- .wmf -------------------------------------------------------------------------------------------

(define (read-old bs from)
  (define end (bytes-length bs))
  (define start (+ from 18))
  (define-values (left top right bottom) (if (zero? from) (values 0 0 0 0) (values (s16 bs 6) (s16 bs 8) (s16 bs 10) (s16 bs 12))))
  (define inch (if (zero? from) 0 (u16 bs 14)))
  ;; without a size of its own, that of the first window
  (define-values (first-wide first-high)
    (or-window bs start end))
  (define boxed? (and (not (= left right)) (not (= top bottom))))
  (define-values (raw-w raw-h) (if boxed? (values (abs (- right left)) (abs (- bottom top))) (values (abs first-wide) (abs first-high))))
  (when (or (zero? raw-w) (zero? raw-h)) (raise-user-error "This drawing does not say how large it is."))
  (define k (cond [(and boxed? (positive? inch)) (/ 96.0 inch)] [(< (max raw-w raw-h) 2000) 1.0] [else 96/1440]))       ; in dots of a screen, or else in twips
  (define-values (w h) (sized (* k raw-w) (* k raw-h)))
  (define c (make-canvas unmoved (max w h)))
  (with c [mode 8] [port-wide w] [port-high h] [window-x (if boxed? left 0)] [window-y (if boxed? top 0)]
          [window-wide (if boxed? (- right left) first-wide)] [window-high (if boxed? (- bottom top) first-high)] [unit (cons to-units to-units)])
  (define objects (make-hasheqv))      ; the lowest number that is free is given to a new one
  (define free 0)
  (define (add-object! o)
    (define n (let loop ([n free]) (if (hash-has-key? objects n) (loop (add1 n)) n)))
    (when (< n most-objects) (hash-set! objects n o))
    (set! free (add1 n)))
  (let loop ([at start])
    (when (<= (+ at 6) end)
      (define size (* 2 (u32 bs at)))
      (define what (u16 bs (+ at 4)))
      (when (and (>= size 6) (<= (+ at size) end) (not (zero? what)))
        (unless-damaged (do-old! c bs (+ at 6) (+ at size) what add-object! objects (lambda (n) (hash-remove! objects n) (set! free (min free n)))))
        (loop (+ at size)))))
  (finished c w h))
(define (or-window bs start end)
  (let loop ([at start])
    (define size (and (<= (+ at 6) end) (* 2 (u32 bs at))))
    (cond [(or (not size) (< size 6) (> (+ at size) end)) (values 0 0)]
          [(and (= (u16 bs (+ at 4)) #x20C) (>= size 10)) (values (s16 bs (+ at 8)) (s16 bs (+ at 6)))]
          [else (loop (+ at size))])))

(define (do-old! c bs at end what add-object! objects forget!)
  (define (n i) (when (> (+ at (* 2 i) 2) end) (error 'metafile "too short")) (s16 bs (+ at (* 2 i))))
  (define (long i) (when (> (+ at (* 2 i) 4) end) (error 'metafile "too short")) (u32 bs (+ at (* 2 i))))
  (define (points from count) (for/list ([i (in-range (* 2 (min count most-points)))]) (n (+ from i))))
  (define now (canvas-now c))
  (define (put-dib! rop from place i #:bottom-up? [bottom-up? #f])
    (define b (bitmap-at bs (+ at (* 2 i)) #f end))
    (when b (put-bitmap! c b place (if (and from bottom-up?) (list (first from) (- (bitmap-height b) (second from) (fourth from)) (third from) (fourth from)) from) rop)))
  (case what
    [(#x1E) (save! c)]
    [(#x127) (restore! c (n 0))]
    [(#x102) (with c [ground? (= (n 0) 2)])]
    [(#x104) (with c [rop (n 0)])]
    [(#x106) (with c [evenodd? (not (= (n 0) 2))])]
    [(#x12E) (with c [align (bitwise-and (n 0) #xFFFF)])]
    [(#x201) (with c [ground (color-of (long 0))])]
    [(#x209) (with c [ink (color-of (long 0))])]
    [(#x20B) (with c [window-x (n 1)] [window-y (n 0)])]
    [(#x20C) (unless (or (zero? (n 0)) (zero? (n 1))) (with c [window-wide (n 1)] [window-high (n 0)]))]
    [(#x20F) (with c [window-x (+ (state-window-x now) (n 1))] [window-y (+ (state-window-y now) (n 0))])]
    [(#x410) (unless (zero? (* (n 0) (n 1) (n 2) (n 3)))
               (with c [window-wide (/ (* (state-window-wide now) (n 3)) (n 2) 1.0)] [window-high (/ (* (state-window-high now) (n 1)) (n 0) 1.0)]))]
    [(#x213) (line-to! c (list (list 'line (n 1) (n 0))))]
    [(#x214) (move-to! c (n 1) (n 0))]
    [(#x12D) (select! c (hash-ref objects (n 0) #f))]
    [(#x1F0) (forget! (n 0))]
    [(#x2FA) (add-object! (pen-of (bitwise-and (n 0) 15) (n 1) (long 3)))]
    [(#x2FC) (add-object! (brush-of (n 0) (long 1)))]
    [(#x2FB) (define (byte i) (bytes-ref bs (+ at i)))
             (define name (cut-string (bytes->string/latin-1 (subbytes bs (+ at 18) (min end (+ at 50))))))
             (add-object! (face (if (string=? name "") "Arial" name) (n 0) (max 0 (n 4)) (positive? (byte 10)) (positive? (byte 11)) (positive? (byte 12)) (byte 13) (n 2)))]
    [(#x142) (add-object! (brush-of (n 0) 0 (bitmap-at bs (+ at 4) #f end)))]
    [(#x1F9) (add-object! (brush-of 3 0))]
    [(#xF7) (add-object! 'palette)]
    [(#x6FF) (add-object! (cons 'region (for/list ([i (in-range 7 11)]) (n i))))]
    [(#x12C) (define its (hash-ref objects (n 0) #f))
             ;; its box is in what coordinates are mapped to, which is the drawing here
             (if (pair? its) (clip-to-region! c (list (cdr its)) #f) (clip-to-region! c #f #f))]
    [(#x416) (clip-to-box! c (n 3) (n 2) (n 1) (n 0))]
    [(#x324) (draw-steps! c (through (points 1 (n 0)) lines #t))]
    [(#x325) (draw-steps! c (through (points 1 (n 0)) lines #f) #:fill? #f)]
    [(#x538) (define counts (for/list ([i (in-range (n 0))]) (bitwise-and #xFFFF (n (+ 1 i)))))
             (draw-steps! c (parts counts (points (+ 1 (n 0)) (apply + counts)) lines #t))]
    [(#x41B) (draw-steps! c (box-of (n 3) (n 2) (n 1) (n 0)))]
    [(#x418) (draw-steps! c (oval-of (n 3) (n 2) (n 1) (n 0)))]
    [(#x61C) (draw-steps! c (rounded (n 5) (n 4) (n 3) (n 2) (n 1) (n 0)))]
    [(#x817 #x81A #x830)
     (define how (case what [(#x817) 'open] [(#x81A) 'pie] [else 'chord]))
     (draw-steps! c (arc-of c how (list (n 7) (n 6) (n 5) (n 4)) (list (n 3) (n 2) (n 1) (n 0))) #:fill? (not (eq? how 'open)))]
    [(#x41F) (define color (color-of (long 0)))
             (with c [brush (brush color)] [pen (pen #f 0 'round 'round '())])
             (draw-steps! c (box-of (n 3) (n 2) (add1 (n 3)) (add1 (n 2))))
             (with c [brush (state-brush now)] [pen (state-pen now)])]
    [(#x521) (define count (n 0))
             (define after (+ 1 (quotient (add1 count) 2)))
             (put-words! c (n (add1 after)) (n after) (letters-in c (subbytes bs (+ at 2) (+ at 2 count))) #f #f #f #f)]
    [(#xA32) (define count (n 2))
             (define how (n 3))
             (define box? (positive? (bitwise-and how 6)))
             (define from (+ 8 (if box? 8 0)))
             (define letters (letters-in c (subbytes bs (+ at from) (+ at from count))))
             (define apart-at (+ (quotient from 2) (quotient (add1 count) 2)))
             (define apart (and (positive? count) (<= (+ at (* 2 (+ apart-at count))) end) (for/list ([i (in-range count)]) (n (+ apart-at i)))))
             (put-words! c (n 1) (n 0) letters apart (and box? (for/list ([i (in-range 4 8)]) (n i))) (bitwise-bit-set? how 1) (bitwise-bit-set? how 2))]
    [(#x61D) (paint-box! c (list (n 5) (n 4) (n 3) (n 2)) (long 0))]
    [(#x940) (if (< (- end at) 24)
                 (paint-box! c (list (n 8) (n 7) (n 6) (n 5)) (long 0))
                 (put-dib! (long 0) (list (n 3) (n 2) (n 5) (n 4)) (list (n 7) (n 6) (n 5) (n 4)) 8))]
    [(#xB41) (if (< (- end at) 28)
                 (paint-box! c (list (n 10) (n 9) (n 8) (n 7)) (long 0))
                 (put-dib! (long 0) (list (n 5) (n 4) (n 3) (n 2)) (list (n 9) (n 8) (n 7) (n 6)) 10))]
    [(#xF43) (put-dib! (long 0) (list (n 6) (n 5) (n 4) (n 3)) (list (n 10) (n 9) (n 8) (n 7)) 11 #:bottom-up? #t)]
    [(#xD33) (put-dib! #xCC0020 #f (list (n 8) (n 7) (n 6) (n 5)) 9)]
    [(#x922 #xB23) (note! c "pictures in an old form")]
    [else (void)]))

;; ---- .emf -------------------------------------------------------------------------------------------

(define (stock n)          ; what every program has
  (case n
    [(0) (brush '(255 255 255 1))] [(1) (brush '(192 192 192 1))] [(2) (brush '(128 128 128 1))] [(3) (brush '(64 64 64 1))] [(4) (brush '(0 0 0 1))] [(5) (brush #f)]
    [(6) (pen '(255 255 255 1) 0 'round 'round '())] [(7) (pen '(0 0 0 1) 0 'round 'round '())] [(8) (pen #f 0 'round 'round '())]
    [(10 11 16) (face "Courier New" -13 400 #f #f #f 0 0)] [(12 13 14 17) (face "Arial" -13 400 #f #f #f 0 0)] [else #f]))

(define (read-enhanced bs)
  (define end (bytes-length bs))
  (match-define (list bl bt br bb fl ft fr fb) (for/list ([i (in-range 8)]) (s32 bs (+ 8 (* 4 i)))))
  (define (per device millimetres) (if (and (positive? device) (positive? millimetres)) (/ device millimetres 1.0) 4.0))
  (define unit (cons (per (s32 bs 72) (s32 bs 80)) (per (s32 bs 76) (s32 bs 84))))
  ;; the frame, in hundredths of a millimetre; without one, the box round all that is drawn
  (define-values (l t r b)
    (if (and (< fl fr) (< ft fb))
        (values (* 0.01 fl (car unit)) (* 0.01 ft (cdr unit)) (* 0.01 fr (car unit)) (* 0.01 fb (cdr unit)))
        (values bl bt (add1 br) (add1 bb))))
  (when (or (<= r l) (<= b t)) (raise-user-error "This drawing does not say how large it is."))
  (define-values (w h) (sized (/ (* to-units (- r l)) (car unit)) (/ (* to-units (- b t)) (cdr unit))))
  (define-values (kx ky) (values (/ w (- r l)) (/ h (- b t))))
  (define c (make-canvas (matrix kx 0 0 ky (- (* kx l)) (- (* ky t))) (max w h)))
  (with c [unit unit] [mode 1])
  (define objects (make-hasheqv))
  (define newer (box #f))
  (let loop ([at 0])
    (when (<= (+ at 8) end)
      (define what (u32 bs at))
      (define size (u32 bs (+ at 4)))
      (when (and (>= size 8) (<= (+ at size) end) (not (= what 14)))
        (unless-damaged (do-new! c bs at (+ at size) what objects newer))
        (loop (+ at size)))))
  (when (eq? (unbox newer) 'only) (note! c "parts that the file has in a newer form alone"))
  (finished c w h))

(define (do-new! c bs at end what objects newer)
  (define (in-it i size) (when (> (+ at i size) end) (error 'metafile "too short")))
  (define (n i) (in-it i 4) (s32 bs (+ at i)))
  (define (long i) (in-it i 4) (u32 bs (+ at i)))
  (define (real i) (in-it i 4) (f32 bs (+ at i)))
  (define (numbers i count) (for/list ([k (in-range count)]) (n (+ i (* 4 k)))))
  ;; points, of 4 bytes or of 2 each
  (define (points i count small?)
    (define all (* 2 (min count most-points)))
    (in-it i (* all (if small? 2 4)))
    (if small? (for/list ([k (in-range all)]) (s16 bs (+ at i (* 2 k)))) (numbers i all)))
  (define now (canvas-now c))
  (define (keep! o) (when (< (hash-count objects) most-objects) (hash-set! objects (long 8) o)))
  (define (bitmap-in head-at-i) ; four numbers: where its head is and how long, and the same of its bits
    (define head (long head-at-i))
    (define bits (long (+ head-at-i 8)))
    (and (positive? (long (+ head-at-i 4))) (bitmap-at bs (+ at head) (+ at bits) (min end (+ at bits (long (+ head-at-i 12)))))))
  (define (matrix-in i) (apply matrix (for/list ([k (in-range 6)]) (real (+ i (* 4 k))))))
  (define (region-in i size)
    (define count (if (< size 32) 0 (long (+ i 8))))
    (in-it (+ i 32) (* 16 (min count most-points)))
    (for/list ([k (in-range (min count most-points))]) (numbers (+ i 32 (* 16 k)) 4)))
  (define (blt! from-size opacity own? clear)
    (define place (numbers 24 4))
    (define b (bitmap-in 84))
    (cond [b (define-values (x y) (values (n 44) (n 48)))
             (define-values (wide high) (if from-size (values (n 100) (n 104)) (values (min (abs (third place)) (- (bitmap-width b) x)) (min (abs (fourth place)) (- (bitmap-height b) y)))))
             (put-bitmap! c b place (list x y wide high) (if (or own? clear (< opacity 1)) #xCC0020 (long 40)) #:opacity opacity #:own-opacity? own? #:clear clear)]
          [else (paint-box! c place (long 40))]))
  (define (poly small? make closed? [more 0]) (through (points 28 (long 24) small?) make closed?))
  (define (polys small? closed?)
    (define count (min (long 24) most-points))
    (define counts (numbers 32 count))
    (parts (map abs counts) (points (+ 32 (* 4 count)) (min most-points (long 28)) small?) lines closed?))
  (case what
    [(2 85) (draw-steps! c (poly (= what 85) curves #f) #:fill? #f)]
    [(3 86) (draw-steps! c (poly (= what 86) lines #t))]
    [(4 87) (draw-steps! c (poly (= what 87) lines #f) #:fill? #f)]
    [(5 88) (line-to! c (curves (points 28 (long 24) (= what 88))))]
    [(6 89) (line-to! c (lines (points 28 (long 24) (= what 89))))]
    [(7 90) (draw-steps! c (polys (= what 90) #f) #:fill? #f)]
    [(8 91) (draw-steps! c (polys (= what 91) #t))]
    [(9) (with c [window-wide (n 8)] [window-high (n 12)])]
    [(10) (with c [window-x (n 8)] [window-y (n 12)])]
    [(11) (with c [port-wide (n 8)] [port-high (n 12)])]
    [(12) (with c [port-x (n 8)] [port-y (n 12)])]
    [(31 32) (match-define (list a b x y) (numbers 8 4))
             (unless (zero? (* b y))
               (if (= what 31)
                   (with c [port-wide (/ (* a (state-port-wide now)) b 1.0)] [port-high (/ (* x (state-port-high now)) y 1.0)])
                   (with c [window-wide (/ (* a (state-window-wide now)) b 1.0)] [window-high (/ (* x (state-window-high now)) y 1.0)])))]
    [(15) (match-define (list x y) (numbers 8 2))
          (define color (color-of (long 16)))
          (with c [brush (brush color)] [pen (pen #f 0 'round 'round '())])
          (draw-steps! c (box-of x y (add1 x) (add1 y)))
          (with c [brush (state-brush now)] [pen (state-pen now)])]
    [(17) (with c [mode (n 8)])]
    [(18) (with c [ground? (= (n 8) 2)])]
    [(19) (with c [evenodd? (not (= (n 8) 2))])]
    [(20) (with c [rop (n 8)])]
    [(22) (with c [align (long 8)])]
    [(24) (with c [ink (color-of (long 8))])]
    [(25) (with c [ground (color-of (long 8))])]
    [(27) (move-to! c (n 8) (n 12))]
    [(30) (apply clip-to-box! c (numbers 8 4))]
    [(33) (save! c)]
    [(34) (restore! c (n 8))]
    [(35) (with c [world (matrix-in 8)])]
    [(36) (define m (matrix-in 8))
          (with c [world (case (n 32) [(1) unmoved] [(2) (matrix-times (state-world now) m)] [(3) (matrix-times m (state-world now))] [else m])])]
    [(37) (define i (long 8)) (select! c (if (bitwise-bit-set? i 31) (stock (bitwise-and i 255)) (hash-ref objects i #f)))]
    [(40) (hash-remove! objects (long 8))]
    [(38) (keep! (pen-of (bitwise-and (long 12) 15) (n 16) (long 24)))]
    [(95) (define style (long 28))
          ;; what is not geometric is one of the device's units wide
          (keep! (let ([its (pen-of style (if (bitwise-bit-set? style 16) (n 32) 0) (long 40))]) (if (= (long 36) 1) (struct-copy pen its [color #f]) its)))]
    [(39) (keep! (brush-of (long 12) (long 16)))]
    [(93 94) (keep! (brush-of (if (= what 93) 3 5) 0 (bitmap-in 16)))]
    [(82) (define name (cut-string (utf-16 bs (+ at 40) (min 32 (quotient (- end at 40) 2)))))
          (define (byte i) (positive? (bytes-ref bs (+ at i))))
          (keep! (face (if (string=? name "") "Arial" name) (n 12) (max 0 (n 28)) (byte 32) (byte 33) (byte 34) (bytes-ref bs (+ at 35)) (n 20)))]
    [(41) (match-define (list x y radius) (numbers 8 3))
          (define-values (from span) (values (degrees->radians (real 20)) (degrees->radians (real 24))))
          (define (ray a) (list (+ x (* radius (cos a))) (- y (* radius (sin a)))))
          (define its (arc-of c 'open (list (- x radius) (- y radius) (+ x radius) (+ y radius)) (append (ray from) (ray (+ from span)))))
          (line-to! c (cons (cons 'line (cdr (first its))) (rest its)))]
    [(42) (draw-steps! c (apply oval-of (numbers 8 4)))]
    [(43) (draw-steps! c (apply box-of (numbers 8 4)))]
    [(44) (draw-steps! c (apply rounded (numbers 8 6)))]
    [(45 46 47) (define how (case what [(45) 'open] [(46) 'chord] [else 'pie]))
                (draw-steps! c (arc-of c how (numbers 8 4) (numbers 24 4)) #:fill? (not (= what 45)))]
    [(55) (define its (arc-of c 'open (numbers 8 4) (numbers 24 4)))
          (line-to! c (cons (cons 'line (cdr (first its))) (rest its)))]
    [(54) (line-to! c (list (list 'line (n 8) (n 12))))]
    [(59) (begin-path! c)]
    [(60) (end-path! c)]
    [(61) (close-figure! c)]
    [(62) (draw-path! c #t #f)]
    [(63) (draw-path! c #t #t)]
    [(64) (draw-path! c #f #t)]
    [(67) (clip-to-path! c (n 8))]
    [(68) (begin-path! c) (end-path! c)]
    [(70) (define size (long 8))
          (when (and (>= size 20) (equal? (subbytes bs (+ at 12) (+ at 16)) #"EMF+") (not (unbox newer)))
            (set-box! newer (if (odd? (u16 bs (+ at 18))) 'both 'only)))]
    [(71) (define b (hash-ref objects (long 28) #f)) (when (brush? b) (fill-region! c (region-in 32 (long 24)) b))]
    [(74) (fill-region! c (region-in 28 (long 24)) (state-brush now))]
    [(75) (define size (long 8))
          (define how (long 12))
          (cond [(zero? size) (when (= how 5) (clip-to-region! c #f #f))]
                [(memv how '(1 5)) (clip-to-region! c (region-in 16 size) (= how 1))])]
    [(76 78) (blt! #f 1 #f #f)]
    [(77) (blt! #t 1 #f #f)]
    [(114) (define how (long 40)) (blt! #t (/ (bitwise-and (arithmetic-shift how -16) 255) 255) (bitwise-bit-set? how 24) #f)]
    [(116) (blt! #t 1 #f (color-of (long 40)))]
    [(80 81)
     (define b (bitmap-in 48))
     (match-define (list x y wide high) (numbers 32 4))
     (define place (append (numbers 24 2) (if (= what 81) (numbers 72 2) (list wide high))))
     (when b (put-bitmap! c b place (list x (if (bitmap-upright? b) y (- (bitmap-height b) y high)) wide high) (if (= what 81) (long 68) #xCC0020)))]
    [(83 84 108)
     (define small? (= what 108))
     (define-values (x y count how) (if small? (values (n 8) (n 12) (long 16) (long 20)) (values (n 36) (n 40) (long 44) (long 52))))
     (define box? (if small? (not (bitwise-bit-set? how 8)) (positive? (bitwise-and how 6))))
     (define from (if small? (if box? 52 36) (long 48)))
     (define bytes? (or (= what 83) (and small? (bitwise-bit-set? how 9))))
     (in-it from (* count (if bytes? 1 2)))
     (define box (and box? (positive? (bitwise-and how 6)) (numbers (if small? 36 56) 4)))
     (define pairs? (bitwise-bit-set? how 13))
     (define apart-at (if small? 0 (long 72)))
     (define apart (and (positive? apart-at) (<= (+ at apart-at (* count (if pairs? 8 4))) end) (for/list ([k (in-range count)]) (n (+ apart-at (* k (if pairs? 8 4)))))))
     (cond
       [(bitwise-bit-set? how 4) (when (positive? count) (note! c "words that the file has as shapes of a font alone"))]
       [else
        (define s (if bytes? (letters-in c (subbytes bs (+ at from) (+ at from count))) (utf-16 bs (+ at from) count)))
        (put-words! c x y s apart box (bitwise-bit-set? how 1) (bitwise-bit-set? how 2))])]
    [(118) (define-values (corners shapes how) (values (min most-points (long 24)) (min most-points (long 28)) (long 32)))
           (define (corner i) (define from (+ 36 (* 16 i))) (in-it from 16) (list (n from) (n (+ from 4)) (list (quotient (u16 bs (+ at from 8)) 256) (quotient (u16 bs (+ at from 10)) 256) (quotient (u16 bs (+ at from 12)) 256))))
           (if (< how 2)
               (for ([k (in-range shapes)])
                 (define from (+ 36 (* 16 corners) (* 8 k)))
                 (match-define (list (list l t one) (list r b two)) (list (corner (long from)) (corner (long (+ from 4)))))
                 (blend-box! c (list l t r b) (append one two) (= how 0)))
               (note! c "some blends of colors"))]
    [else (void)]))
