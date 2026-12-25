#lang racket/base
;; A Docling document with its text changed (docs/DOCLING.md, section 4). What is given is the document as it was and the text of it as it has become, with its
;; properties (text.rkt). The old text is read again, and only the items whose lines differ are written; all else in the file stays, such as where something stood
;; on the page. At the end the new document is read, and it must have the words that were asked for.
;;
;; The order is: the words of paragraphs that are still there, then what is gone, then what is new or stands elsewhere now, each after the line before it, then the
;; markers of lists. References are places in lists, so they are made anew at the very end, all at once.
(require racket/contract/base racket/list racket/string "json.rkt" "text.rkt" "tree.rkt")
(provide (contract-out [document-with-text (-> jobj? string? list? jobj?)]))      ; or exn:fail:user, when it cannot be

;; ---- a text as lines -----------------------------------------------------------------------------------

;; One paragraph or cell. id: as 'word-paragraph has it, #f for one that is only shown. runs: (piece text marks fixed) each. said: of its last break.
(struct line (id text runs said) #:transparent)
(struct piece (text marks fixed) #:transparent)
(struct table (id rows said) #:transparent)      ; rows: (cons what-its-break-says cells) each
(define (its l key [default #f]) (hash-ref (line-said l) key default))
(define (text-of l) (if (line? l) (line-text l) ""))

(define mark-keys '(bold italic underline strike word-position link word-font))
(define letter-keys (cons 'word-field mark-keys))

(define (units string settings)
  (define n (string-length string))
  (define says (make-vector n '()))
  (for* ([s (in-list settings)]
         [i (in-range (max 0 (first s)) (min n (second s)))]
         #:when (and (fourth s) (or (memq (third s) letter-keys) (char=? (string-ref string i) #\newline))))
    (vector-set! says i (cons (cons (third s) (fourth s)) (vector-ref says i))))
  (define (said i) (for/hash ([p (in-list (vector-ref says i))]) (values (car p) (cdr p))))
  (define (piece-at from to)
    (define its (vector-ref says from))
    (define (value key) (let ([p (assq key its)]) (and p (cdr p))))
    (define fixed (value 'word-field))
    (piece (substring string from to) (if fixed '() (for*/list ([k (in-list mark-keys)] [v (in-value (value k))] #:when v) (cons k v))) fixed))
  (define (pieces from to)
    (define all
      (let loop ([at from])
        (define end (if (< at to) (for/first ([i (in-range (add1 at) (add1 to))] #:when (or (= i to) (not (equal? (vector-ref says i) (vector-ref says at))))) i) to))
        (if (< at end) (cons (piece-at at end) (loop end)) '())))
    (coalesced all))
  ;; a line's own words have breaks in them, which say other things than letters do
  (define (line-at from end)
    (define s (said end))
    (define parts
      (let loop ([at from] [i from])
        (cond [(= i end) (pieces at end)]
              [(char=? (string-ref string i) #\newline) (append (pieces at i) (list (piece "\n" #f #f)) (loop (add1 i) (add1 i)))]
              [else (loop at (add1 i))])))
    ;; such a break is as the letters before it are
    (define filled
      (for/fold ([done '()] #:result (coalesced (reverse done))) ([p (in-list parts)])
        (cons (if (piece-marks p) p (piece "\n" (if (and (pair? done) (not (piece-fixed (first done)))) (piece-marks (first done)) '()) #f)) done)))
    (line (hash-ref s 'word-paragraph #f) (substring string from end) filled s))
  (define lines
    (let loop ([from 0] [i 0])
      (cond [(= i n) (if (< from n) (raise-user-error "The text does not end with a paragraph.") '())]
            [(and (char=? (string-ref string i) #\newline) (not (assq 'word-break (vector-ref says i)))) (cons (line-at from i) (loop (add1 i) (add1 i)))]
            [else (loop from (add1 i))])))
  (let loop ([lines lines] [cells '()] [rows '()])
    (cond
      [(null? lines) (if (and (null? cells) (null? rows)) '() (raise-user-error "A table in the text has no end."))]
      [else
       (define l (first lines))
       (case (its l 'ends)
         [(cell cell-paragraph) (loop (rest lines) (cons l cells) rows)]
         [(row) (loop (rest lines) '() (cons (cons (line-said l) (reverse cells)) rows))]
         [(table) (cons (table (its l 'docling-table) (reverse rows) (line-said l)) (loop (rest lines) '() '()))]
         [else (cons l (loop (rest lines) '() '()))])])))
(define (coalesced pieces)
  (reverse (for/fold ([done '()]) ([p (in-list pieces)])
             (cond [(string=? (piece-text p) "") done]
                   [(and (pair? done) (equal? (piece-fixed p) (piece-fixed (first done))) (equal? (piece-marks p) (piece-marks (first done))))
                    (cons (struct-copy piece p [text (string-append (piece-text (first done)) (piece-text p))]) (rest done))]
                   [else (cons p done)]))))

;; How many letters two strings have in common at the start, and then at the end.
(define (common a b)
  (define n (min (string-length a) (string-length b)))
  (define from (or (for/first ([i (in-range n)] #:unless (char=? (string-ref a i) (string-ref b i))) i) n))
  (define left (- n from))
  (values from (or (for/first ([i (in-range left)] #:unless (char=? (string-ref a (- (string-length a) i 1)) (string-ref b (- (string-length b) i 1)))) i) left)))

;; ---- the document --------------------------------------------------------------------------------------

(define (document-with-text root string settings)
  (define before (document->text root))
  (define old (units (car before) (cdr before)))
  (define new (units string settings))
  (cond
    [(equal? old new) root]
    [(not (changeable-version? root)) (raise-user-error "This Docling document is of a version that Rackmac cannot change.")]
    [else
     (define made (changed root old new))
     (unless (string=? (car (document->text made)) string)
       (raise-user-error "This change cannot be saved in a Docling document. Undo the last steps and save again."))
     made]))

(define (changed root old new)
  (define items (index root))
  (define older? (older-runs? root))
  (define sorted? (let ([keys (map car (jobj-fields root))]) (equal? keys (sort keys string<?))))
  (define gone (make-hash))
  (define made '())           ; references of new items, the last one first
  (define (arranged o) (if sorted? (jobj (sort (jobj-fields o) string<? #:key car)) o))

  ;; ---- the tree

  (define (item r) (hash-ref items r))
  (define (put! r o) (hash-set! items r (arranged o)))
  (define (set-field! r key value) (put! r (jset-after (item r) key words-fields value)))
  (define (drop-field! r key) (when (jref (item r) key) (put! r (jdrop (item r) key))))
  (define (children r) (refs-in (item r) "children"))
  (define (to r) (jobj (list (cons "$ref" r))))
  (define (set-children! r refs)
    (define have (for/hash ([c (in-list (jarray (jref (item r) "children")))]) (values (ref-of c) c)))
    (put! r (jset (item r) "children" (for/list ([c (in-list refs)]) (hash-ref have c (lambda () (to c)))))))
  (define (parent r) (let ([p (ref-of (jref (item r) "parent"))]) (and p (hash-has-key? items p) p)))
  (define (set-parent! r p) (unless (equal? (parent r) p) (put! r (jset-after (item r) "parent" '("self_ref") (to p)))))
  (define (adopt! p r) (set-parent! r p))
  ;; What stands in the place of a child, and is a child of the same one from then on.
  (define (replace-child! p child others)
    (set-children! p (append-map (lambda (c) (if (equal? c child) others (list c))) (children p)))
    (for ([o (in-list others)]) (adopt! p o)))
  (define (put-after! p child others) (if child (replace-child! p child (cons child others)) (begin (set-children! p (append others (children p))) (for ([o (in-list others)]) (adopt! p o)))))
  ;; From an item to the one that has all of them.
  (define (line-up r) (let loop ([r r] [up '()]) (if (and r (not (member r up))) (loop (parent r) (cons r up)) (reverse up))))
  (define (under? r above) (and (member above (line-up r)) #t))
  (define (new-item! list-name o)
    (define r (format "#/~a/new-~a" list-name (length made)))
    (set! made (cons r made))
    (put! r (jset o "self_ref" r))
    r)
  (define (new-group! label like)
    (new-item! "groups" (jobj (list (cons "self_ref" "") (cons "parent" (to "#/body")) (cons "children" '()) (cons "content_layer" (layer like)) (cons "name" (if (string=? label "list") "list" "group")) (cons "label" label)))))
  (define (layer r) (let ([l (and r (jstring (jref (hash-ref items r #f) "content_layer")))]) (or l "body")))
  (define (new-text! label words marks like prov)
    (define r (new-item! "texts" (jobj (append (list (cons "self_ref" "") (cons "parent" (to "#/body")) (cons "children" '()) (cons "content_layer" (layer like)) (cons "label" label) (cons "prov" prov)
                                                     (cons "orig" words) (cons "text" words))
                                               (if (string=? label "code") (list (cons "captions" '()) (cons "references" '()) (cons "footnotes" '()) (cons "code_language" "unknown")) '())))))
    (set-marks! r marks)
    r)
  ;; With all that is in it.
  (define (delete! r)
    (unless (hash-ref gone r #f)
      (hash-set! gone r #t)
      (for ([c (in-list (children r))] #:when (hash-has-key? items c)) (delete! c))))

  ;; Takes an item out of the tree. What is in it, but for its own runs, comes up to where it was.
  (define (detach! r)
    (define p (parent r))
    (define own (rich-group items r))
    (define kids (filter (lambda (c) (and (hash-has-key? items c) (not (hash-ref gone c #f)))) (if (equal? own r) '() (remove own (children r)))))
    (unless (equal? own r) (set-children! r (if own (list own) '())))
    (when p
      (define above (let ([before (takef (children p) (lambda (c) (not (equal? c r))))]) (and (pair? before) (last before))))
      (cond
        [(and (pair? kids) (list-group? items p))
         (cond [(and above (text-item? above)) (replace-child! p r '()) (set-children! above (append (children above) kids)) (for ([k (in-list kids)]) (adopt! above k))]
               [else (replace-child! p r (append-map (lambda (k) (if (list-group? items k) (begin0 (children k) (hash-set! gone k #t)) (list k))) kids))])]
        [else (replace-child! p r kids)])
      (drop-empty-list! p)))
  (define (drop-empty-list! p)
    (when (and (list-group? items p) (null? (children p)))
      (define above (parent p))
      (hash-set! gone p #t)
      (when above (replace-child! above p '()) (drop-empty-list! above))))

  ;; ---- words

  ;; shown: what the text showed of its words before.
  (define (set-text! r shown now)
    (define o (item r))
    (define text (item-text o))
    (define-values (a b) (common shown now))
    (define raw? (= (string-length text) (string-length shown)))
    (define new (if raw? (string-append (substring text 0 a) (substring now a (- (string-length now) b)) (substring text (- (string-length text) b))) now))
    (define same-origin? (equal? (jstring (jref o "orig")) text))
    (define n (string-length text))
    (define (moved at) (cond [(not at) at] [(<= at a) at] [(>= at (- n b)) (+ at (- (string-length new) n))] [else (min at (string-length new))]))
    (define with-text (jset-after o "text" '("orig" "label") new))
    (define with-origin (if same-origin? (jset with-text "orig" new) with-text))
    (define with-places
      (match-prov with-origin
                  (lambda (span) (if (and (= (length span) 2) (eqv? (jinteger (first span)) 0) (eqv? (jinteger (second span)) n)) (list (first span) (string-length new)) span))))
    (put! r (if (pair? (jarray (jref o "comments")))
                (jset with-places "comments"
                      (for/list ([c (in-list (jarray (jref o "comments")))])
                        (define range (jarray (jref c "range")))
                        (if (= (length range) 2) (jset c "range" (for/list ([v (in-list range)]) (or (moved (jinteger v)) v))) c)))
                with-places)))
  (define (match-prov o change)
    (define places (jarray (jref o "prov")))
    (if (and (= (length places) 1) (jobj? (first places)) (jref (first places) "charspan"))
        (jset o "prov" (list (jset (first places) "charspan" (change (jarray (jref (first places) "charspan"))))))
        o))
  ;; The places on the page of an item, for one with some of its words.
  (define (its-places r n)
    (for/list ([p (in-list (jarray (jref (item r) "prov")))]) (if (jref p "charspan") (jset p "charspan" (list 0 n)) p)))

  (define words-fields '("label" "prov" "orig" "text" "formatting" "hyperlink"))
  (define (set-marks! r marks)
    (define (value key) (let ([p (assq key marks)]) (and p (cdr p))))
    (define now (marks-of (item r)))
    (unless (equal? (filter formatting? now) (filter formatting? marks))
      (if (ormap formatting? marks)
          (put! r (jset-after (item r) "formatting" '("label" "prov" "orig" "text")
                              (for/fold ([o (let ([f (jref (item r) "formatting")]) (if (jobj? f) f (jobj '())))] #:result (arranged o))
                                        ([key (in-list '("bold" "italic" "underline" "strikethrough"))] [mark (in-list '(bold italic underline strike))])
                                (jset (jset o key (and (value mark) #t)) "script" (case (value 'word-position) [(super) "super"] [(sub) "sub"] [else "baseline"])))))
          (drop-field! r "formatting")))
    (define link (value 'link))
    (unless (equal? link (let ([p (assq 'link now)]) (and p (cdr p))))
      (if link (put! r (jset-after (item r) "hyperlink" '("label" "prov" "orig" "text" "formatting") link)) (drop-field! r "hyperlink"))))
  (define (formatting? mark) (and (memq (car mark) '(bold italic underline strike word-position)) #t))

  ;; Gives an item the words of a line. was: that line before, or #f for one that is new.
  (define (set-words! r was now)
    (define plain? (its now 'word-plain))
    (define group (and (not plain?) (rich-group items r)))
    (define pieces (if older? (without-spaces (line-runs now)) (line-runs now)))
    (cond
      [plain? (set-text! r (text-of was) (line-text now))]
      [group (set-runs! group pieces r)]
      [(or (null? pieces) (and (null? (rest pieces)) (not (piece-fixed (first pieces)))))
       (set-text! r (text-of was) (line-text now))
       (set-marks! r (if (null? pieces) '() (piece-marks (first pieces))))]
      [else
       ;; several looks in one paragraph are a group of runs in it, and it has no words of its own
       (define g (new-group! "inline" r))
       (define words (line-text now))
       (define host (item r))
       (define first-run (new-text! "text" (item-text host) (marks-of host) r (its-places r (string-length (item-text host)))))
       (set-children! g (list first-run))
       (adopt! g first-run)
       (put! r (jset (jset-after (jdrop (jdrop host "formatting") "hyperlink") "text" '("orig" "label") "") "orig" ""))
       (set-children! r (cons g (children r)))
       (adopt! r g)
       (set-runs! g pieces r)]))

  ;; The runs of a group become these. Those that are as they were at the start and at the end keep their items, and so do others, in their order.
  (define (set-runs! group pieces host)
    (define old (filter (lambda (o) (not (string=? (run-text o) ""))) (runs-of items group)))
    (define (shown o) (no-line-breaks (run-text o)))
    ;; Whether a run is what a piece starts or ends with. In an older file it is followed by a space that is not in the file, or it is all of the piece.
    (define ((is-at? front?) o p)
      (define-values (whole part) (values (piece-text p) (shown o)))
      (define-values (n left) (values (string-length whole) (- (string-length whole) (string-length part))))
      (if (run-fixed? o)
          (equal? (run-ref o) (piece-fixed p))
          (and (not (piece-fixed p)) (equal? (run-marks o) (piece-marks p)) ((if front? string-prefix? string-suffix?) whole part)
               (or (not older?) (= left 0) (and (> left 1) (char=? #\space (string-ref whole (if front? (- n left) (sub1 left)))))))))
    (define (less p n front?) (let ([s (piece-text p)]) (struct-copy piece p [text (if front? (substring s n) (substring s 0 (- (string-length s) n)))])))
    (define (size o p)
      (define-values (whole part) (values (string-length (piece-text p)) (string-length (shown o))))
      (cond [(run-fixed? o) whole] [(and older? (> whole part)) (add1 part)] [else part]))
    ;; same: references of runs that stay as they are
    (define (matching old pieces ok? front?)
      (let loop ([old old] [pieces pieces] [same '()])
        (cond [(or (null? old) (null? pieces) (not (ok? (first old) (first pieces)))) (values old pieces same)]
              [else (define left (less (first pieces) (size (first old) (first pieces)) front?))
                    (loop (rest old) (if (string=? (piece-text left) "") (rest pieces) (cons left (rest pieces))) (cons (run-ref (first old)) same))])))
    (define-values (old1 pieces1 at-start) (matching old pieces (is-at? #t) #t))
    (define-values (old2 pieces2 at-end) (matching (reverse old1) (reverse pieces1) (is-at? #f) #f))
    (define-values (_left middle)
      (for/fold ([free (filter (lambda (o) (not (run-fixed? o))) (reverse old2))] [refs '()] #:result (values free (reverse refs))) ([p (in-list (reverse pieces2))])
        (define label (if (assq 'word-font (piece-marks p)) "code" "text"))
        (cond
          [(piece-fixed p) (values free (cons (piece-fixed p) refs))]
          [(and (pair? free) (equal? (and (assq 'word-font (run-marks (first free))) #t) (string=? label "code")))
           (define r (run-ref (first free)))
           (set-text! r (shown (first free)) (piece-text p))
           (set-marks! r (piece-marks p))
           (values (rest free) (cons r refs))]
          [else (values free (cons (new-text! label (piece-text p) (piece-marks p) host (its-places (if (pair? old) (run-ref (first old)) host) (string-length (piece-text p)))) refs))])))
    (define refs (append (reverse at-start) middle at-end))
    (define kept (for/hash ([r (in-list refs)]) (values r #t)))
    (let clear ([r group]) (for ([c (in-list (children r))] #:unless (hash-ref kept c #f) #:when (hash-has-key? items c)) (clear c) (hash-set! gone c #t)))
    (set-children! group refs)
    (for ([r (in-list refs)]) (adopt! group r)))

  ;; For a file in which a space stands between any two runs that is not in it: without these spaces. Where there is none, the letters up to the next space
  ;; go to the run before, for their words would be parted.
  (define (without-spaces pieces)
    (define (text p) (piece-text p))
    (define (with p s) (struct-copy piece p [text s]))
    (define (trimmed-end s) (substring s 0 (sub1 (string-length s))))
    (let loop ([pieces pieces])
      (cond
        [(or (null? pieces) (null? (rest pieces))) pieces]
        [else
         (define-values (a b more) (values (first pieces) (second pieces) (cddr pieces)))
         (cond
           [(string=? (text b) "") (loop (cons a more))]
           [(and (string-suffix? (text a) " ") (not (piece-fixed a)) (> (string-length (text a)) 1)) (cons (with a (trimmed-end (text a))) (loop (cons b more)))]
           [(and (string-prefix? (text b) " ") (not (piece-fixed b)))
            (if (string=? (text b) " ") (if (null? more) (list (with a (string-append (text a) " "))) (cons a (loop more))) (cons a (loop (cons (with b (substring (text b) 1)) more))))]
           [(or (piece-fixed a) (piece-fixed b)) (cons a (loop (cons b more)))]
           [else
            (define word (cadr (regexp-match #rx"^([^ ]*)" (text b))))
            (define left (with b (substring (text b) (string-length word))))
            (loop (cons (with a (string-append (text a) word)) (if (string=? (text left) "") more (cons left more))))])])))

  ;; ---- what a paragraph is

  (define (kind l) (its l 'docling-item '("text" #f)))
  (define (group-of l) (let ([p (its l 'docling-list)]) (and p (first p))))
  (define (set-kind! r label level)
    (define o (item r))
    (define was (item-label o))
    (define layered (if (member was '("page_header" "page_footer")) (jset o "content_layer" "body") o))
    (define labelled (jset layered "label" label))
    (define cleared (for/fold ([o labelled]) ([key (in-list '("level" "enumerated" "marker"))]) (jdrop o key)))
    (put! r (cond [(member label '("section_header" "field_heading")) (jset-after cleared "level" words-fields (or level 1))]
                  [(string=? label "list_item") (jset-after (jset-after cleared "enumerated" words-fields #f) "marker" (cons "enumerated" words-fields) "-")]
                  [else cleared])))
  ;; -> the reference that it has from now on
  (define (as-kind! r l)
    (define-values (label level) (values (first (kind l)) (second (kind l))))
    (cond
      [(or (member label '("inline" "text")) (not (inline-group? items r)))
       (unless (or (inline-group? items r) (and (equal? label (item-label (item r))) (equal? level (and (jref (item r) "level") (jinteger (jref (item r) "level"))))))
         (set-kind! r (if (string=? label "inline") "text" label) level))
       r]
      [else        ; a paragraph that is only a group of runs has no place for what it is, so it gets an item round it
       (define p (parent r))
       (define host (new-text! "text" "" '() r (let ([runs (children r)]) (if (pair? runs) (jarray (jref (item (first runs)) "prov")) '()))))
       (when p (replace-child! p r (list host)))
       (set-children! host (list r))
       (adopt! host r)
       (set-kind! host label level)
       host]))

  ;; ---- where a paragraph goes

  ;; after, next: the references of what stands before and after it in the text, or #f.
  (define (place! r after next)
    (define (child-with above r) (let ([up (line-up r)]) (for/first ([x (in-list up)] #:when (member x (children above))) x)))
    (cond
      [(not after) (put-after! "#/body" #f (list r))]
      [(and next (under? next after) (open-place? items after)) (replace-child! after (child-with after next) (list r (child-with after next)))]
      [else
       ;; what is in the item before and stands below the new one comes out of it
       (define first-one (and next (under? next after) (not (equal? next after)) (child-with after next)))
       (define-values (stay out) (if first-one (splitf-at (children after) (lambda (c) (not (equal? c first-one)))) (values '() '())))
       (when first-one (set-children! after stay))
       (let climb ([at after] [carried out])
         (define p (parent at))
         (cond
           [(not p) (put-after! "#/body" (let ([l (children "#/body")]) (and (pair? l) (last l))) (cons r carried))]
           [(open-place? items p) (put-after! p at (cons r carried))]
           [else
            (define below (let ([l (member at (children p))]) (if l (rest l) '())))
            (define moves? (and (pair? below) (or (list-group? items p) (equal? (item-label (item p)) "list_item"))))
            (when moves? (set-children! p (filter (lambda (c) (not (member c below))) (children p))))
            (climb p (append carried
                             (cond [(not moves?) '()]
                                   [(list-group? items p)
                                    (define g (new-group! "list" p))
                                    (set-children! g below)
                                    (for ([b (in-list below)]) (adopt! g b))
                                    (list g)]
                                   [else below])))]))]))
  (define lists (make-hash))        ; the name of a new list in the text -> its group
  (define (place-item! r name after next)
    (define group (hash-ref lists name (lambda () (and (hash-has-key? items name) (not (hash-ref gone name #f)) name))))
    (define (in-it x) (and x group (for/first ([y (in-list (line-up x))] #:when (equal? (parent y) group)) y)))
    (cond
      [(in-it after)
       => (lambda (above)
            (put-after! group above (list r))
            ;; what was in the item above and stands below the new one now is in that
            (when (and next (under? next above) (not (equal? next above)))
              (define kids (children above))
              (define first-one (for/first ([x (in-list (line-up next))] #:when (member x kids)) x))
              (define-values (stay go) (splitf-at kids (lambda (c) (not (equal? c first-one)))))
              (set-children! above stay)
              (set-children! r (append (children r) go))
              (for ([g (in-list go)]) (adopt! r g))))]
      [(in-it next) => (lambda (below) (replace-child! group below (list r below)))]
      [else (define g (new-group! "list" after))
            (hash-set! lists name g)
            (place! g after next)
            (set-children! g (list r))
            (adopt! g r)]))

  ;; ---- tables

  (define (new-cell r c like)
    (define all (list (cons "row_span" 1) (cons "col_span" 1) (cons "start_row_offset_idx" r) (cons "end_row_offset_idx" (add1 r)) (cons "start_col_offset_idx" c) (cons "end_col_offset_idx" (add1 c))
                      (cons "text" "") (cons "column_header" #f) (cons "row_header" #f) (cons "row_section" #f) (cons "fillable" #f)))
    (arranged (jobj (if like (filter (lambda (f) (assoc (car f) (jobj-fields like))) all) all))))
  (define (set-table! was now)
    (define ref (table-id was))
    (define data (jref (item ref) "data"))
    (define cells (list->vector (jarray (jref data "table_cells"))))
    (define like (and (> (vector-length cells) 0) (vector-ref cells 0)))
    (define old-lines (for*/hash ([row (in-list (table-rows was))] [l (in-list (cdr row))] #:when (line-id l)) (values (line-id l) l)))
    ;; which of the file's cells a line is; one that is only shown has no other name
    (define (number l) (if (line-id l) (named-number l) (its l 'docling-cell)))
    (define (named-number l) (let ([m (and (string? (line-id l)) (regexp-match #rx"/cells/([0-9]+)$" (line-id l)))]) (and m (string-prefix? (line-id l) (string-append ref "/")) (string->number (second m)))))
    (define (says-text cell l)
      (define before (hash-ref old-lines (line-id l) #f))
      (cond [(or (not (line-id l)) (and before (equal? (line-runs before) (line-runs l)))) cell]
            [else (define host (cell-host items cell))
                  (when (string? host) (set-words! host before l))
                  (define-values (a b) (common (text-of before) (line-text l)))
                  (define text (item-text cell))
                  (jset cell "text" (if (and before (= (string-length text) (string-length (text-of before))))
                                        (string-append (substring text 0 a) (substring (line-text l) a (- (string-length (line-text l)) b)) (substring text (- (string-length text) b)))
                                        (line-text l)))]))
    (define shape (lambda (t) (list (map (lambda (row) (hash-ref (car row) 'word-row #f)) (table-rows t)) (hash-ref (table-said t) 'word-columns #f))))
    (define same-shape? (equal? (shape was) (shape now)))
    (define columns (if (null? (table-rows now)) 0 (length (cdr (first (table-rows now))))))
    (define placed      ; (list row column line) of each cell that is one
      (for*/list ([(row r) (in-indexed (table-rows now))] [(l c) (in-indexed (cdr row))] #:when (or (line-id l) (number l))) (list r c l)))
    (define (header-near r c key)
      (for/or ([p (in-list placed)])
        (define i (number (third p)))
        (define cell (and i (vector-ref cells i)))
        (and cell (eq? (jref cell key) #t)
             (if (string=? key "column_header") (= (first p) r) (and (= (second p) c) (not (eq? (jref cell "column_header") #t)))))))
    (define (made-cell r c l)
      (define cell (new-cell r c like))
      (define (flag o key) (if (assoc key (jobj-fields o)) (jset o key (and (header-near r c key) #t)) o))
      (jset (flag (flag cell "column_header") "row_header") "text" (line-text l)))
    (define new-cells
      (cond
        [same-shape?
         (define changed (for*/hash ([p (in-list placed)] [i (in-value (number (third p)))] #:when i) (values i (says-text (vector-ref cells i) (third p)))))
         (append (for/list ([(cell i) (in-indexed cells)]) (hash-ref changed i cell))
                 (for/list ([p (in-list placed)] #:unless (or (number (third p)) (string=? (line-text (third p)) ""))) (made-cell (first p) (second p) (third p))))]
        [else
         (for*/list ([p (in-list placed)]
                     [i (in-value (number (third p)))]
                     #:unless (and (not i) (string=? (line-text (third p)) "") (regexp-match? #rx"/none/" (line-id (third p)))))
           (define-values (r c l) (apply values p))
           (cond
             [i (define cell (says-text (vector-ref cells i) l))
                (define (span key) (max 1 (or (its l key) 1)))
                (for/fold ([o cell]) ([key (in-list '("start_row_offset_idx" "end_row_offset_idx" "start_col_offset_idx" "end_col_offset_idx"))] [v (in-list (list r (+ r (span 'row-span)) c (+ c (span 'column-span))))])
                  (if (eqv? (jinteger (jref o key)) v) o (jset o key v)))]
             [else (made-cell r c l)]))]))
    ;; items that only a cell which is gone had
    (define hosts (for/hash ([c (in-list new-cells)] #:when (ref-of (jref c "ref"))) (values (ref-of (jref c "ref")) #t)))
    (for* ([c (in-vector cells)] [r (in-value (ref-of (jref c "ref")))] #:when (and r (hash-has-key? items r) (not (hash-ref hosts r #f))))
      (when (parent r) (replace-child! (parent r) r '()))
      (delete! r))
    (define rows (length (table-rows now)))
    (define with-size (if same-shape? data (jset (jset data "num_rows" rows) "num_cols" columns)))
    (define with-cells (jset with-size "table_cells" new-cells))
    (put! ref (jset (item ref) "data" (if (jref data "grid") (jset with-cells "grid" (grid with-cells rows columns)) with-cells))))
  ;; Docling also writes each row with all its cells, those that are merged more than once.
  (define (grid data rows columns)
    (define all (make-vector (* rows columns) #f))
    (define-values (places _covered) (place-cells data rows columns))
    (for* ([(p at) (in-indexed places)] #:when p [y (in-range (third p))] [x (in-range (fourth p))]) (vector-set! all (+ at (* y columns) x) (second p)))
    (define like (for/or ([c (in-vector all)]) c))
    (for/list ([r (in-range rows)]) (for/list ([c (in-range columns)]) (or (vector-ref all (+ (* r columns) c)) (new-cell r c like)))))

  ;; ---- all of it

  (define old-lines (for/hash ([u (in-list old)] #:when (and (line? u) (line-id u))) (values (line-id u) u)))
  (define old-tables (for/hash ([u (in-list old)] #:when (table? u)) (values (table-id u) u)))
  (define lines (once-each (whose-is-whose new old-lines) old))
  (define (known u) (and (line? u) (hash-ref old-lines (line-id u) #f)))
  (define still (for/hash ([u (in-list lines)] #:when (or (known u) (table? u))) (values (if (line? u) (line-id u) (table-id u)) u)))
  (define (moves? u) (let ([was (known u)]) (and was (not (equal? (group-of was) (group-of u))))))
  (define empty "#/body/empty")       ; the line of a document with nothing in it

  ;; of a paragraph that was one with the one beside it: where that stood on the page
  (define (places-for u after next)
    (define (split-from r) (and r (hash-has-key? items r) (for/or ([(id l) (in-hash old-lines)]) (and (equal? id r) (not (string=? (line-text u) "")) (string-contains? (line-text l) (line-text u))))))
    (cond [(split-from after) (its-places after (string-length (line-text u)))]
          [(split-from next) (its-places next (string-length (line-text u)))]
          [else '()]))
  (define (set-markers! lines ref)
    (for/fold ([counts (hash)] #:result (void)) ([l (in-list lines)])
      (define-values (name mark) (values (first (its l 'docling-list)) (second (its l 'docling-list))))
      (define-values (kind start before after said?) (apply values mark))
      (define count (hash-ref counts name 0))
      (define r (ref l))
      (define o (item r))
      (define was (known l))
      (define changed? (not (and was (equal? (its was 'docling-list) (its l 'docling-list)))))
      (define (set! key value) (unless (equal? (jstring (jref (item r) key) (jref (item r) key)) value) (set-field! r key value)))
      (when (equal? (item-label o) "list_item")
        (when changed? (unless (and (eq? kind 'number) (not (jref (item r) "enumerated")) (equal? (item-label (item (parent r))) "ordered_list")) (set! "enumerated" (or (eq? kind 'number) (and (eq? kind 'literal) (regexp-match? #px"\\d" start))))))
        (cond [(eq? kind 'number) (cond [said? (set! "marker" (string-append before (number->string (+ start count)) after))]
                                        [changed? (set! "marker" "")])]
              [changed? (set! "marker" start)]))
      (hash-set counts name (if (eq? kind 'number) (add1 count) count))))

  (define refs (make-hasheq))      ; line -> its reference
  (for ([u (in-list lines)])
    (define was (known u))
    (cond
      [(table? u) (define t (hash-ref old-tables (table-id u) #f))
                  (unless t (raise-user-error "A new table cannot be saved in a Docling document."))
                  (unless (equal? (table->plain t) (table->plain u)) (set-table! t u))
                  (hash-set! refs u (table-id u))]
      [(and was (not (equal? (line-id u) empty)))
       (define r (line-id u))
       (unless (equal? (line-runs was) (line-runs u)) (set-words! r was u))
       (hash-set! refs u (if (or (moves? u) (equal? (kind was) (kind u))) r (as-kind! r u)))]
      [(its u 'docling-ref) (hash-set! refs u (its u 'docling-ref))]))
  (for ([u (in-list old)])
    (define r (if (line? u) (line-id u) (table-id u)))
    (when (and r (not (equal? r empty)) (not (hash-ref still r #f)) (hash-has-key? items r))
      (when (table? u)
        (define-values (captions notes) (attached items r))
        (for ([c (in-list (children r))] #:unless (or (member c captions) (member c notes))) (delete! c))
        (set-children! r (filter (lambda (c) (not (hash-ref gone c #f))) (children r))))
      (detach! r)
      (delete! r)))
  (for ([u (in-list lines)] #:when (moves? u)) (detach! (line-id u)))
  (let loop ([units lines] [after #f])
    (unless (null? units)
      (define u (first units))
      (define next (for/or ([x (in-list (rest units))]) (and (not (and (line? x) (moves? x))) (hash-ref refs x #f))))
      (define was (known u))
      (define new? (and (line? u) (or (not was) (equal? (line-id u) empty)) (not (its u 'docling-ref))))
      (cond
        [(and new? (equal? (line-id u) empty) (string=? (line-text u) "") (not (group-of u))) (loop (rest units) after)]
        [(or new? (moves? u))
         (define r
           (cond [new? (define r (new-text! "text" "" '() after (places-for u after next)))
                       (unless (string=? (line-text u) "") (set-words! r #f u))
                       (as-kind! r u)]
                 [else (as-kind! (line-id u) u)]))
         (if (group-of u) (place-item! r (group-of u) after next) (place! r after next))
         (hash-set! refs u r)
         (loop (rest units) r)]
        [else (loop (rest units) (hash-ref refs u after))])))
  (set-markers! (filter (lambda (u) (and (line? u) (group-of u))) lines) (lambda (u) (hash-ref refs u)))


  (finished root items gone (reverse made)))

(define (table->plain t) (list (for/list ([row (in-list (table-rows t))]) (cons (hash-ref (car row) 'word-row #f) (map (lambda (l) (list (line-id l) (line-runs l))) (cdr row)))) (hash-ref (table-said t) 'word-columns #f)))

;; Enter gives the old name to what comes after it, also at the end of a paragraph, where that is the new one. So of new lines and the old one below them that
;; is the old one which begins as it did.
(define (whose-is-whose new old-lines)
  (define (new? u) (and (line? u) (not (hash-ref old-lines (line-id u) #f)) (line-id u) #t))
  (let loop ([units new])
    (define-values (fresh others) (splitf-at units new?))
    (cond
      [(null? others) fresh]
      [else
       (define u (first others))
       (define was (and (line? u) (hash-ref old-lines (line-id u) #f)))
       (define its
         (and was (pair? fresh) (not (string=? (line-text was) "")) (not (string=? (line-text was) (line-text u)))
              (findf (lambda (l) (and (not (string=? (line-text l) "")) (string-prefix? (line-text was) (line-text l)))) fresh)))
       (append (if its (map (lambda (l) (if (eq? l its) (struct-copy line l [id (line-id u)]) l)) fresh) fresh)
               (list (if its (struct-copy line u [id 'new]) u))
               (loop (rest others)))])))
;; A name counts once, and only in the order that the names had.
(define (once-each units old)
  (define order (for/hash ([(u i) (in-indexed old)]) (values (if (line? u) (line-id u) (table-id u)) i)))
  (for/fold ([at -1] [done '()] #:result (reverse done)) ([u (in-list units)])
    (define i (hash-ref order (if (line? u) (line-id u) (table-id u)) #f))
    (cond [(not (and i (or (table? u) (line-id u)))) (values at (cons u done))]
          [(> i at) (values i (cons u done))]
          [(line? u) (values at (cons (struct-copy line u [id 'new]) done))]
          [else (raise-user-error "A table cannot be moved in a Docling document.")])))

;; ---- the references -------------------------------------------------------------------------------------

;; The document with these items, without those that are gone and with those that were made. An item's reference is its place, so those after one that is gone
;; have another one now, wherever it stands in the file.
(define (finished root items gone made)
  (define names (make-hash))
  (define kept
    (for/list ([key (in-list kept-lists)])
      (define refs
        (append (for/list ([(_ i) (in-indexed (jarray (jref root key)))] #:unless (hash-ref gone (format "#/~a/~a" key i) #f)) (format "#/~a/~a" key i))
                (filter (lambda (r) (and (string-prefix? r (format "#/~a/" key)) (not (hash-ref gone r #f)))) made)))
      (for ([(r i) (in-indexed refs)]) (let ([now (format "#/~a/~a" key i)]) (unless (string=? r now) (hash-set! names r now))))
      (cons key refs)))
  (define (gone-ref? v) (let ([r (and (jobj? v) (ref-of v))]) (and r (null? (rest (jobj-fields v))) (hash-ref gone r #f))))
  (define (gone-comment? v) (let ([r (and (jobj? v) (ref-of v))]) (and r (hash-ref gone r #f))))
  (define (renamed v)
    (cond
      [(jobj? v) (jobj (for/list ([f (in-list (jobj-fields v))])
                         (define key (car f))
                         (cond [(member key '("$ref" "cref" "self_ref")) (cons key (let ([s (jstring (cdr f))]) (if s (hash-ref names s (cdr f)) (cdr f))))]
                               [(gone-ref? (cdr f)) (cons key 'null)]
                               [else (cons key (renamed (cdr f)))])))]
      [(list? v) (for/list ([x (in-list v)] #:unless (gone-comment? x)) (renamed x))]
      [else v]))
  (define (list-value key)
    (define refs (cdr (assoc key kept)))
    (define old (jarray (jref root key)))
    (define by-place (list->vector old))
    (for/list ([r (in-list refs)]) (hash-ref items r (lambda () (vector-ref by-place (string->number (second (regexp-match #px"/(\\d+)$" r))))))))
  (define whole
    (for/fold ([o root]) ([key (in-list (append '("body" "furniture") kept-lists))])
      (cond [(member key '("body" "furniture")) (if (jref root key) (jset o key (hash-ref items (string-append "#/" key) (jref root key))) o)]
            [(or (jref root key) (pair? (cdr (assoc key kept)))) (jset-after o key '("body") (list-value key))]
            [else o])))
  (if (and (zero? (hash-count names)) (zero? (hash-count gone))) whole (renamed whole)))
