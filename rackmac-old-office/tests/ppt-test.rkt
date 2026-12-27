#lang racket/base
;; .ppt files. The two samples were made by LibreOffice 24.2 from the .pptx files beside them. What PowerPoint writes in another way than LibreOffice is made here by hand.
(require rackunit (only-in file/gzip deflate) racket/file racket/list racket/runtime-path racket/string "../ppt.rkt" "../drawn-outline.rkt" (only-in "../../rackmac-pptx/geometry.rkt" outline-steps) (only-in "../../rackmac-compound/main.rkt" compound-root open-compound read-stream write-compound [node-children streams-in] [node-name stream-name]) "../../rackmac-flow/main.rkt"
         "../../rackmac-slides/main.rkt" (only-in "../../rackmac-svg/metafile.rkt" metafile-with-size) (only-in "../../rackmac-pptx/main.rkt" open-presentation read-presentation))

(define-runtime-path here "files")
(define (sample name) (file->bytes (build-path here name)))
(define (slides-of v) (deck-slides (slides-view-deck v)))
(define (words f) (if (text-frame? f) (flow-text (frame-content f)) ""))
(define (its v key) (hash-ref v key #f))
(define (paragraphs f) (flow-doc-blocks (frame-content f)))

;; What of a frame has to be the same: its place to half a point, and each paragraph's look and each piece's.
(define (near n) (/ (round (* 2 n)) 2.0))
(define (look f)
  (define b (frame-box f))
  (list (if (eq? 'image (frame-kind f)) 'image 'other) (map near (list (rect-x b) (rect-y b) (rect-w b) (rect-h b)))
        (its (frame-attrs f) 'fill) (let ([l (its (frame-attrs f) 'line)]) (and l (list (round (vector-ref l 0)) (vector-ref l 1))))
        (if (text-frame? f)
            (for/list ([p (in-list (paragraphs f))] #:when (pair? (text-block-content p)))
              (define a (node-attrs p))
              (list (its a 'align) (near (its a 'margin)) (near (its a 'indent)) (let ([b (its a 'bullet)]) (and b (vector-ref b 0)))
                    (for/list ([i (in-list (text-block-content p))])
                      (define m (inline-marks i))
                      (list (inlines-plain (list i)) (its m 'size) (its m 'font) (its m 'bold) (its m 'underline) (its m 'link) (if (its m 'link) 'its-own (its m 'color))))))
            '())))
(define (same-looks? old new) (for ([a (in-list (slide-frames old))] [b (in-list (slide-frames new))]) (check-equal? (look a) (look b))) (check-equal? (length (slide-frames old)) (length (slide-frames new))))

(test-case "a file of LibreOffice has what the presentation it was made from has"
  (define old (read-ppt (sample "deck.ppt")))
  (define new (read-presentation (open-presentation (sample "deck.pptx"))))
  (check-equal? (slides-view-losses old) '())
  (check-equal? (length (slides-of old)) 5)
  (for ([a (in-list (slides-of old))] [b (in-list (slides-of new))])
    (same-looks? a b)
    (for ([key '(background number)]) (check-equal? (its (slide-attrs a) key) (its (slide-attrs b) key)))
    (check-equal? (and (its (slide-attrs a) 'hidden?) #t) (and (its (slide-attrs b) 'hidden?) #t))
    (check-equal? (map look (its (slide-attrs a) 'under)) (map look (its (slide-attrs b) 'under)) "the master's logo"))
  (define pictures (hash-ref (deck-meta (slides-view-deck old)) 'pictures))
  (define shown (for*/list ([s (in-list (slides-of old))] [f (in-list (slide-frames s))] #:when (eq? 'image (frame-kind f))) (hash-ref pictures (frame-content f))))
  (check-equal? (map (lambda (b) (subbytes b 0 2)) shown) '(#"\211P" #"\377\330")))

(test-case "text, levels, notes and a table as boxes"
  (define old (slides-of (read-ppt (sample "slides.ppt"))))
  (define new (slides-of (read-presentation (open-presentation (sample "slides.pptx")))))
  (check-equal? (map slide-title old) '("Old slides é 日本語" "Points" "Table"))
  (check-equal? (map (lambda (s) (flow-text (slide-notes s))) old) (map (lambda (s) (flow-text (slide-notes s))) new))
  (check-equal? (look (second (slide-frames (second old)))) (look (second (slide-frames (second new)))))
  (check-equal? (filter (lambda (w) (not (string=? w ""))) (map words (slide-frames (third old)))) '("Table" "1.1" "1.2" "1.3" "2.1" "2.2" "2.3")))

;; ---- by hand ----------------------------------------------------------------------------------------

(define (n1 . ns) (apply bytes ns))
(define (n2 . ns) (apply bytes-append (for/list ([n (in-list ns)]) (integer->integer-bytes (bitwise-and n #xFFFF) 2 #f #f))))
(define (n4 . ns) (apply bytes-append (for/list ([n (in-list ns)]) (integer->integer-bytes (bitwise-and n #xFFFFFFFF) 4 #f #f))))
(define (record instance type . said) (let ([b (apply bytes-append said)]) (bytes-append (n2 (* 16 instance)) (n2 type) (n4 (bytes-length b)) b)))
(define (holds instance type . said) (let ([b (apply record instance type said)]) (bytes-append (n2 (+ 15 (* 16 instance))) (subbytes b 2))))
(define (wide s)
  (apply bytes-append (for/list ([c (in-string s)]) (define n (char->integer c)) (if (< n #x10000) (n2 n) (n2 (+ #xD800 (quotient (- n #x10000) 1024)) (+ #xDC00 (remainder n 1024)))))))
(define (narrow s) (string->bytes/latin-1 s))
(define scheme (record 1 #x7F0 (n4 #xFFFFFF #x000000 #x808080 #x112233 #x00FF00 #x0000FF #xFF0000 #x123456)))

;; A shape: what is drawn, its place as left top right bottom in 576ths, settings (number value), with what is too long for a number after them, and what else is in it.
(define (shape type place #:settings [settings '()] #:long [long #""] #:placeholder [ph #f] #:box [box #f] #:flags [flags #xA00] #:data [data #""])
  (holds 0 #xF004 (record type #xF00A (n4 1024 flags)) (record (length settings) #xF00B (apply bytes-append (append (for/list ([s (in-list settings)]) (bytes-append (n2 (first s)) (n4 (second s)))) (list long))))
         (record 0 #xF010 (n2 (second place) (first place) (third place) (fourth place)))
         (if ph (holds 0 #xF011 (record 0 #xBC3 (n4 0) (n1 ph 0 0 0)) data) #"")
         (if box (record 0 #xF00D box) #"")))
(define (drawn . shapes) (holds 0 #x40C (holds 0 #xF002 (apply holds 0 #xF003 (holds 0 #xF004 (record 0 #xF00A (n4 1 5))) shapes))))
(define (sheet type master flags notes . rest) (apply holds 0 type (record 2 #x3EF (n4 0 0 0 master notes) (n2 flags 0)) (append rest (list scheme))))

;; saves: each a list of (number . part), number 'document for the document; a later one is over an earlier. Its bytes, and with cipher? as one with a password says.
(define (file saves #:pictures [pictures #""] #:cipher? [cipher? #f] #:user? [user? #t])
  (define-values (stream edit)
    (for/fold ([out #""] [before 0]) ([parts (in-list saves)])
      (define-values (with places)
        (for/fold ([out out] [places '()]) ([p (in-list parts)]) (values (bytes-append out (cdr p)) (cons (cons (if (eq? 'document (car p)) 1 (car p)) (bytes-length out)) places))))
      (define all (apply record 0 #x1772 (for/list ([p (in-list places)]) (n4 (+ #x100000 (car p)) (cdr p)))))
      (define at (+ (bytes-length with) (bytes-length all)))
      (values (bytes-append with all (record 0 #xFF5 (n4 0 0 before (bytes-length with) 1 9 0) (if cipher? (n4 9) #""))) at)))
  (write-compound (append (if user? (list (cons "Current User" (record 0 #xFF6 (n4 20 (if cipher? #xF3D1C4DF #xE391C05F) edit 0 0)))) '())
                          (list (cons "PowerPoint Document" stream)) (if (equal? pictures #"") '() (list (cons "Pictures" pictures))))))
(define (persist number id) (record 0 #x3F3 (n4 number 0 0 id 0)))
(define (document #:outline [outline #""] #:rest [rest #""] #:fonts [fonts #""] #:notes [notes #""])
  (holds 0 #x3E8 (record 0 #x3E9 (n4 5760 4320) (make-bytes 32 0)) (holds 0 #x3F2 fonts) rest (holds 1 #xFF0 (persist 2 #x80000000)) (holds 0 #xFF0 (persist 3 256) outline) notes))
(define plain-master (sheet #x3F8 0 0 0 (drawn)))
(define title-place '(288 288 5472 1008))
(define (only-frames bs) (slide-frames (first (slides-of (read-ppt bs)))))

(test-case "text that stands in the outline, as PowerPoint keeps it, with one byte for a letter"
  (define outline (bytes-append (record 0 #xF9F (n4 0)) (record 0 #xFA8 (narrow "Plan\vfor caf\351")) (record 0 #xF9F (n4 1)) (record 0 #xFA0 (wide "One\rTwo \U1F600 on"))
                                (record 0 #xFA1 (n4 4) (n2 0) (n4 0) (n4 10) (n2 1) (n4 0) (n4 8) (n4 0) (n4 4) (n4 #x20001) (n2 1 20) (n4 2) (n4 0))))
  (define a-slide
    (sheet #x3EE #x80000000 7 0 (drawn (shape 1 title-place #:placeholder 13 #:box (record 0 #xF9E (n4 0))) (shape 1 '(288 1200 5472 3000) #:placeholder 14 #:box (record 0 #xF9E (n4 1))))))
  (define frames (only-frames (file (list (list (cons 'document (document #:outline outline)) (cons 2 plain-master) (cons 3 a-slide))))))
  (check-equal? (map frame-kind frames) '(title body))
  (check-equal? (map words frames) '("Plan\nfor café" "One\nTwo 😀 on"))
  (define two (second (paragraphs (second frames))))
  (check-equal? (its (node-attrs two) 'level) 1)
  (check-equal? (for/list ([i (in-list (text-block-content two))]) (list (inlines-plain (list i)) (its (inline-marks i) 'bold) (its (inline-marks i) 'size)))
                '(("Two " #f 18.0) ("😀 o" #t 20.0) ("n" #f 18.0))))

(define (text-of s) (bytes-append (record 0 #xF9F (n4 4)) (record 0 #xFA0 (wide s))))
(define (saying s) (sheet #x3EE #x80000000 7 0 (drawn (shape 202 title-place #:box (text-of s)))))
(test-case "the last save holds, with or without the stream that says where it is"
  (define saves (list (list (cons 'document (document)) (cons 2 plain-master) (cons 3 (saying "Before"))) (list (cons 3 (saying "After")))))
  (check-equal? (map words (only-frames (file saves))) '("After"))
  (check-equal? (map words (only-frames (file saves #:user? #f))) '("After")))

(test-case "the number and the foot of a slide have their places on the master, and show where the slide says so"
  (define (foot field ph x) (shape 202 (list x 3900 (+ x 800) 4200) #:placeholder ph #:box (bytes-append (record 0 #xF9F (n4 4)) (record 0 #xFA0 (wide "*")) (record 0 field (n4 0)))))
  (define master (sheet #x3F8 0 0 0 (drawn (foot #xFF8 7 200) (foot #xFD8 8 1200) (foot #xFFA 9 2200) (shape 1 title-place #:placeholder 1 #:box (text-of "Click here")))))
  (define (shown flags)
    (define a-slide (sheet #x3EE #x80000000 7 0 (drawn) (holds 0 #xFD9 (record 0 #xFDA (n2 0 flags)) (record 0 #xFBA (wide "24 December")) (record 2 #xFBA (wide "Budget")))))
    (define v (read-ppt (file (list (list (cons 'document (document)) (cons 2 master) (cons 3 a-slide))))))
    (cons (map flow-loss-what (slides-view-losses v)) (map words (hash-ref (slide-attrs (first (slides-of v))) 'under))))
  (check-equal? (shown 0) '(()))
  (check-equal? (shown (+ 1 4 8 32)) '(() "24 December" "1" "Budget"))
  (check-equal? (shown (+ 1 2)) '((date))))

(test-case "colours of the scheme, a turned shape, a gradient, a deleted shape and a picture that cannot be shown"
  (define emf (record 0 #xF01A (make-bytes 60 0)))
  (define doc (document #:rest (holds 0 #x40B (holds 0 #xF000 (holds 1 #xF001 (record 0 #xF007 (make-bytes 28 0) (n4 0) (make-bytes 4 0)))))))

  (define a-slide
    (sheet #x3EE #x80000000 7 0
           (drawn (shape 1 '(0 0 800 400) #:settings '((#x181 #x08000004) (#x1C0 #x0000FF)))
                  (shape 1 '(800 0 1000 800) #:settings (list (list 4 (* 90 65536))))
                  (shape 1 '(0 800 800 1200) #:settings '((#x180 7) (#x181 #x0000FF) (#x183 #xFF0000)))
                  (shape 1 '(0 0 800 400) #:flags #xA08)
                  (shape 75 '(0 1600 800 2400) #:settings '((#x4104 1))))))
  (define v (read-ppt (file (list (list (cons 'document doc) (cons 2 plain-master) (cons 3 a-slide))) #:pictures emf)))
  (define frames (slide-frames (first (slides-of v))))
  (check-equal? (length frames) 4)
  (check-equal? (its (frame-attrs (first frames)) 'fill) "#00ff00")
  (check-equal? (vector-ref (its (frame-attrs (first frames)) 'line) 1) "#ff0000")
  (check-equal? (let ([b (frame-box (second frames))]) (map near (list (rect-x b) (rect-y b) (rect-w b) (rect-h b)))) '(62.5 37.5 100.0 25.0) "it stands on its side")
  (check-equal? (its (frame-attrs (third frames)) 'fill) '(linear 90.0 ((0.0 . "#0000ff") (1.0 . "#ff0000"))) "the first colour is below, unless the focus says otherwise")
  (check-equal? (its (frame-attrs (fourth frames)) 'instead) "Picture")
  (check-equal? (map flow-loss-what (slides-view-losses v)) '(picture)))

(define (frames-of . shapes) (only-frames (file (list (list (cons 'document (document)) (cons 2 plain-master) (cons 3 (sheet #x3EE #x80000000 7 0 (apply drawn shapes))))))))
(define (place-of f) (define b (frame-box f)) (map near (list (rect-x b) (rect-y b) (rect-w b) (rect-h b))))
(define (corner f) (for/first ([s (in-list (its (frame-attrs f) 'outline))] #:when (eq? 'move (car s))) (map near (cdr s))))

(test-case "Windows drawings of the file, packed and not, with the size that the file says"
  (define rest (bytes-append (n2 1 9 #x300) (n4 12) (n2 0) (n4 0) (n2 0)))
  (define packed (let ([out (open-output-bytes)]) (deflate (open-input-bytes rest) out) (bytes-append #"x\234" (get-output-bytes out) (make-bytes 4 0))))
  (define (stored its long packed?)
    (record 0 #xF01B (make-bytes 16 0) (n4 long 0 0 200 100 914400 457200 (bytes-length its)) (bytes (if packed? 0 254) 254) its))
  (define (shown . pictures)
    (define entries
      (for/list ([p (in-list pictures)] [i (in-naturals)])
        (record 0 #xF007 (make-bytes 28 0) (n4 (for/sum ([q (in-list (take pictures i))]) (bytes-length q))) (make-bytes 4 0))))
    (define doc (document #:rest (holds 0 #x40B (holds 0 #xF000 (apply holds 1 #xF001 entries)))))
    (define a-slide (sheet #x3EE #x80000000 7 0 (apply drawn (for/list ([_ pictures] [i (in-naturals 1)]) (shape 75 '(0 1600 800 2400) #:settings (list (list #x4104 i)))))))
    (define v (read-ppt (file (list (list (cons 'document doc) (cons 2 plain-master) (cons 3 a-slide))) #:pictures (apply bytes-append pictures))))
    (list (map frame-kind (slide-frames (first (slides-of v)))) (hash-values (its (deck-meta (slides-view-deck v)) 'pictures)) (length (slides-view-losses v))))
  (define sized (metafile-with-size rest '(0 0 200 100) 200))
  (check-equal? (shown (stored packed (bytes-length rest) #t) (stored rest (bytes-length rest) #f)) (list '(image image) (list sized sized) 0))
  (check-equal? (third (shown (stored #"x\234nothing of it" 100 #t))) 1)
  (check-equal? (third (shown (stored packed 5 #t))) 1 "more than it says"))

(test-case "a letter that is a place in a font of signs is the sign"
  (check-equal? (words (first (only-frames (file (list (list (cons 'document (document)) (cons 2 plain-master) (cons 3 (saying "\uF065 = \uF0D62")))))))) "ε = √2"))

;; PowerPoint writes a fill's colour, and that lines do not go on, at each shape that is not white, or whose lines do.
(test-case "a shape that says nothing of its looks has those that the file says all have, but for its colour, and braces are drawn"
  (define common (record 4 #xF00B (n2 #x181) (n4 #x0000FF) (n2 #x1C0) (n4 #xFF0000) (n2 #x1FF) (n4 #x80008) (n2 #x85) (n4 2)))
  (define (shown . shapes)
    (define a-slide (sheet #x3EE #x80000000 7 0 (apply drawn shapes)))
    (only-frames (file (list (list (cons 'document (document #:rest (holds 0 #x40B (holds 0 #xF000 common)))) (cons 2 plain-master) (cons 3 a-slide))))))
  (define (line-color f) (let ([l (its (frame-attrs f) 'line)]) (and l (vector-ref l 1))))
  (define all (shown (shape 1 title-place) (shape 202 title-place #:box (text-of "Words")) (shape 1 title-place #:settings '((#x181 #x00FF00))) (shape 75 title-place #:settings '((#x104 1))) (shape 87 title-place)))
  (check-equal? (map (lambda (f) (its (frame-attrs f) 'fill)) (take all 3)) '("#ffffff" #f "#00ff00"))
  (check-true (its (frame-attrs (second all)) 'wrap?))
  (check-equal? (map line-color all) '("#0000ff" "#0000ff" "#0000ff" #f "#0000ff"))
  (check-true (> (length (its (frame-attrs (last all)) 'outline)) 5)))

(define (text-setting words) (let ([b (wide (string-append words "\0"))]) (values (bytes-length b) b)))
(test-case "letters of many forms (WordArt) are words in the fill's colour"
  (define-values (long b) (text-setting "Big\rnews"))
  (define f (first (frames-of (shape 136 title-place #:settings (list '(#x181 #x0000FF) (list #x80C0 long)) #:long b))))
  (check-equal? (words f) "Big\nnews")
  (check-false (its (frame-attrs f) 'fill))
  (define m (inline-marks (first (text-block-content (first (paragraphs f))))))
  (check-equal? (its m 'color) "#ff0000")
  (check-true (> (its m 'size) 10)))

(test-case "a level that says nothing is like the one above it"
  (define styles (record 1 #xFA3 (n2 2) (n4 0 #x60000) (n2 30) (n4 #xFE0000FF) (n4 0 0)))
  (define text (bytes-append (record 0 #xF9F (n4 1)) (record 0 #xFA0 (wide "One\rTwo")) (record 0 #xFA1 (n4 4) (n2 0) (n4 0) (n4 4) (n2 1) (n4 0) (n4 8) (n4 0))))
  (define master (sheet #x3F8 0 0 0 (bytes-append (drawn) styles)))
  (define a-slide (sheet #x3EE #x80000000 7 0 (drawn (shape 1 title-place #:placeholder 14 #:box text))))
  (define f (first (only-frames (file (list (list (cons 'document (document)) (cons 2 master) (cons 3 a-slide)))))))
  (check-equal? (for/list ([p (in-list (paragraphs f))]) (define m (inline-marks (first (text-block-content p)))) (list (its m 'size) (its m 'color))) '((30.0 "#ff0000") (30.0 "#ff0000"))))

(test-case "gradients: where the focus is, which way, and how much is seen through"
  (define (fill . settings) (its (frame-attrs (first (frames-of (shape 1 title-place #:settings (list* '(#x180 7) '(#x181 #x0000FF) '(#x183 #xFF0000) settings))))) 'fill))
  (check-equal? (fill '(#x18C 100)) '(linear 90.0 ((0.0 . "#ff0000") (1.0 . "#0000ff"))))
  (check-equal? (map cdr (third (fill '(#x18C 50)))) '("#ff0000" "#0000ff" "#0000ff" "#ff0000"))
  (check-equal? (second (fill (list #x18B (* -90 65536)))) 0.0)
  (check-equal? (its (frame-attrs (first (frames-of (shape 1 title-place #:settings '((#x181 #x0000FF) (#x182 32768)))))) 'fill) "#7fff0000"))
(test-case "a shape that is mirrored one way is turned the other way"
  (define (first-corner flags) (corner (first (frames-of (shape 1 '(800 800 1600 1200) #:settings (list (list 4 (* 30 65536))) #:flags flags)))))
  (check-equal? (length (remove-duplicates (map first-corner '(#xA00 #xA40)))) 2)
  (check-equal? (place-of (first (frames-of (shape 1 '(0 0 800 1600) #:settings (list (list 4 (* 270 65536))) #:flags #xA40)))) '(-50.0 50.0 200.0 100.0)))
(test-case "text that runs upwards"
  (define (words-turn . settings) (its (frame-attrs (first (frames-of (shape 1 title-place #:settings settings #:box (text-of "Up"))))) 'text-turn))
  (check-false (words-turn))
  (check-equal? (words-turn '(#x88 2)) 270))
(test-case "a group that is mirrored and turned takes along what is in it"
  (define (a-group flags degrees)
    (holds 0 #xF003
           (holds 0 #xF004 (record 1 #xF009 (n4 0 0 100 100)) (record 0 #xF00A (n4 5 (+ 1 flags))) (record 1 #xF00B (n2 4) (n4 (* degrees 65536))) (record 0 #xF010 (n2 800 800 1600 1600)))
           (holds 0 #xF004 (record 1 #xF00A (n4 6 #xA02)) (record 0 #xF00F (n4 0 0 20 10)))))
  (define (where flags degrees) (place-of (first (frames-of (a-group flags degrees)))))
  (check-equal? (where 0 0) '(100.0 100.0 20.0 10.0))
  (check-equal? (where #x40 0) '(180.0 100.0 20.0 10.0))
  (check-equal? (where 0 180) '(180.0 190.0 20.0 10.0)))

(test-case "what somebody drew freehand"
  (define square '((0 . 0) (10 . 0) (10 . 10) (0 . 10)))
  (define (drawing points steps [how 1]) (drawn-outline points steps how '(0 0 10 10) 100 50))
  (define (what is) (map car (outline-steps (is (drawing square '(#x4000 3 #x6001 #xAA00 #x8000))))))
  (check-equal? (outline-steps (car (drawing square '()))) '((move 0.0 0.0) (line 100.0 0.0) (line 100.0 50.0) (line 0.0 50.0) (close)))
  (check-equal? (map car (outline-steps (car (drawing square '() 2)))) '(move curve))
  (check-equal? (what car) '() "one that says it is not filled")
  (check-equal? (what cdr) '(move line line line close))
  (check-equal? (map car (outline-steps (cdr (drawing (append square square) '(#x4000 3 #xAB00 #x8000 #x4000 3 #x8000))))) '(move line line line) "a part without a line")
  ;; the lower right quarter of an ellipse
  (define last-step (last (outline-steps (car (drawing '((0 . 0) (10 . 10) (10 . 5) (5 . 10)) '(#xA604 #x8000))))))
  (check-equal? (map near (take-right last-step 2)) '(50.0 50.0))
  (check-false (drawing '() '()))
  (check-equal? (guide-values '((0 5 7 2) (#x2001 #x400 3 2) (#x2001 327 1 0)) (lambda (key) key)) #(10.0 15.0 0.0)))

;; ---- what cannot be opened --------------------------------------------------------------------------

(test-case "a file for PowerPoint 95 and 97 alike opens as that of 97, and one for 95 alone says so"
  (define c (open-compound (file (list (list (cons 'document (document)) (cons 2 plain-master) (cons 3 (saying "Hello")))))))
  (define streams (for/list ([n (in-list (streams-in (compound-root c)))]) (cons (stream-name n) (read-stream c n))))
  (define older '(("PowerPoint Document" . #"of another kind") ("Current User" . #"old") ("PersistentStorage Directory" . #"abc")))
  (check-equal? (map words (only-frames (write-compound (cons (cons "PP97_DUALSTORAGE" streams) older)))) '("Hello"))
  (check-exn #rx"before PowerPoint 97" (lambda () (check-ppt (write-compound older)))))

(test-case "a file that cannot be read says why"
  (define simple (list (list (cons 'document (document)) (cons 2 plain-master) (cons 3 (saying "Hidden")))))
  (check-exn #rx"password" (lambda () (check-ppt (file simple #:cipher? #t))))
  (check-exn #rx"password" (lambda () (read-ppt (file simple #:cipher? #t #:user? #f))))
  (check-exn #rx"not a [.]ppt file" (lambda () (check-ppt #"nothing of the kind")))
  (check-exn #rx"another Office file" (lambda () (check-ppt (sample "formulas.xls"))))
  (check-exn #rx"before PowerPoint 97" (lambda () (check-ppt (write-compound (list (cons "PP40" #"abc")))))))
(test-case "one of today's with an old name opens, and one with nothing in it"
  (check-not-exn (lambda () (check-ppt (sample "deck.pptx"))))
  (check-equal? (length (slides-of (read-ppt (sample "deck.pptx")))) 5)
  (check-not-exn (lambda () (check-ppt (empty-ppt-bytes))))
  (check-equal? (slides-of (read-ppt (empty-ppt-bytes))) '()))

(define (timed work) (define from (current-inexact-milliseconds)) (define v (with-handlers ([exn:fail:user? exn-message]) (work))) (values v (- (current-inexact-milliseconds) from)))
(test-case "a small file cannot ask for endless work"
  (define a-slide (sheet #x3EE #x80000000 7 0 (drawn)))
  (define (many n s) (apply bytes-append (for/list ([_ n]) s)))
  (define returns (bytes-append (record 0 #xF9F (n4 1)) (record 0 #xFA8 (make-bytes 200000 13))))
  (define (slides n number) (holds 0 #xFF0 (many n (persist number 256))))
  (define (check-soon parts said)
    (define-values (v ms) (timed (lambda () (read-ppt (file (list parts))))))
    (check-true (< ms 30000) (format "~a ms" ms))
    (check-true (and (slides-view? v) (for/or ([l (in-list (slides-view-losses v))]) (regexp-match? said (flow-loss-detail l))))))
  ;; one text of returns, named by many shapes; and on the master of many slides
  (define naming (sheet #x3EE #x80000000 7 0 (drawn (many 2000 (shape 1 title-place #:placeholder 14 #:box (record 0 #xF9E (n4 0)))))))
  (check-soon (list (cons 'document (document #:outline returns)) (cons 2 plain-master) (cons 3 naming)) #rx"more in it")
  (define master (sheet #x3F8 0 0 0 (drawn (shape 1 title-place #:box returns))))
  (check-soon (list (cons 'document (document #:rest (slides 3000 3))) (cons 2 master) (cons 3 a-slide)) #rx"more in it")
  ;; a paragraph with a look for each letter is read in one go
  (define letter-looks (bytes-append (record 0 #xF9F (n4 1)) (record 0 #xFA8 (make-bytes 100000 65))
                                     (record 0 #xFA1 (n4 100001) (n2 0) (n4 0) (apply bytes-append (for/list ([i 100001]) (bytes-append (n4 1) (n4 #x20000) (n2 (+ 10 (remainder i 2)))))))))
  (define-values (v ms) (timed (lambda () (only-frames (file (list (list (cons 'document (document)) (cons 2 plain-master) (cons 3 (sheet #x3EE #x80000000 7 0 (drawn (shape 1 title-place #:box letter-looks)))))))))))
  (check-equal? (length (text-block-content (first (paragraphs (first v))))) 100000)
  (check-true (< ms 10000) (format "~a ms" ms)))

(test-case "a damaged file gives slides or a sentence, and soon"
  (random-seed 610)
  (define worst
    (for*/fold ([worst 0]) ([name '("slides.ppt" "deck.ppt")] [_ 400])
      (define bs (bytes-copy (sample name)))
      (for ([_ (add1 (random 12))]) (bytes-set! bs (+ 512 (random (- (bytes-length bs) 512))) (random 256)))
      (define broken (if (zero? (random 5)) (subbytes bs 0 (random (bytes-length bs))) bs))
      (define from (current-inexact-milliseconds))
      (define v (with-handlers ([exn:fail:user? exn-message]) (check-ppt broken) (read-ppt broken)))
      (check-true (or (slides-view? v) (string? v)))
      (max worst (- (current-inexact-milliseconds) from))))
  (check-true (< worst 5000) (format "~a ms" worst))
  (printf "the slowest damaged file took ~a ms\n" (round worst)))
