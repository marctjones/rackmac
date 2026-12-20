#lang racket/base
;; CSV and TSV as a structure provider (TEXT-ENGINE-DESIGN §4.5; Wave D, D5b part 1, #557). Pure: no GUI.
;; The text of a .csv or .tsv tab stays plain characters; this provider gives its records and fields,
;; with their ranges in the text, as the structure field's tree (structure.rkt), updated per transaction
;; from the old tree. Part 2 of D5b (the grid as a view over the text) draws from it.
;;
;; ---- the rules: the grid's (table/delimited.rkt), character for character ------------------------------
;; A record ends at an LF, a CRLF or a lone CR outside quotes; the terminator is not part of the record.
;; Text that ends with a terminator has no empty last record; a blank line is a record of one empty field.
;; Fields are split at the delimiter outside quotes. A quote opens a quoted field only at the start of a
;; field (elsewhere it is an ordinary character); inside one, "" is a quote, and delimiters and line
;; breaks belong to the field; whatever follows the closing quote, up to the delimiter, stays in the field.
;; A quote that never closes does not raise: its record runs to the end of the text, its field from the
;; quote to the end, and the tree says where the quote is (`csv-tree-unclosed`), as `read-delimited` does.
;; A field's raw text is its range of the text, quotes included; `csv-field-value` gives the value the
;; grid shows (quotes off, "" read as ", a line break inside the cell read as "\n").
;;
;; ---- the delimiter ----------------------------------------------------------------------------------
;; The grid sniffs it (`sniff-dialect`: the most consistent of , ; tab | over the first 100 records, the
;; file's extension deciding a tie). A provider sees only the text, so there are two kinds:
;;   - fixed: `csv-structure-provider` (comma), `tsv-structure-provider` (tab), `(delimited-structure-provider c)`.
;;   - sniffing: the delimiter is `sniff-dialect`'s for the text, with "csv" or "tsv" as the tie-breaking
;;     extension: `(table-structure-provider-for-extension ext)`. The one registered for `table-mode` breaks
;;     ties as .csv does (the registry is keyed by Language, which cannot tell .csv from .tsv). An edit
;;     that starts inside the sniff window (the furthest end of the first 100 records over the four
;;     candidates) sniffs again; if the delimiter changes, the text is parsed again whole.
;; So the tree is always a function of the text alone: the update equals a fresh parse.
;;
;; ---- the tree --------------------------------------------------------------------------------------
;; A `csv-tree`: the delimiter, the record starts (absolute), and per record a fixnum vector with its
;; terminator's length and its fields' ends relative to the record's start (so a record untouched by an
;; edit is shared, `eq?`, with the old tree; only the starts after the edit move). Never mutated once made.
;; Generic nodes (structure.rkt's interface) are made on demand: 'document -> 'record -> 'field. The
;; document's children list every record, so `structure-at` is linear in the record count; the grid uses
;; the indexed accessors below instead (binary search).
;;
;; ---- the update -------------------------------------------------------------------------------------
;; A record start is always a ground state of the scan (outside quotes, at a field's start), and the scan
;; of a record reads only its own characters and, after a CR, the next one. So for each changed range the
;; scan restarts at the start of the record holding the change (one record earlier when the change starts
;; at a record's start: a typed LF after a lone-CR terminator changes the record before), and stops at the
;; first record start past the change that, mapped back, is an old record start: from there the old
;; records are the new ones, shifted. Several ranges are taken in order; a scan that reaches the next range
;; goes on through it. The report names the rescanned records (`csv-change`), and its ranges cover them.
;; Cost: one record's scan for an ordinary keystroke, plus copying the record starts (linear in the record
;; count, measured in tests/text-engine-csv-structure-test.rkt). A quote typed at a field's start makes the
;; rest of the file one field until it is closed: that rescans to the end, by the rules, not by accident.
(require racket/fixnum racket/list racket/string
         "../../text-lib.rkt" "../../text-engine/structure.rkt"
         (only-in "../../table/delimited.rkt" sniff-dialect dialect-delimiter))
(provide (struct-out csv-change)
         csv-tree? csv-tree-delimiter csv-tree-unclosed csv-tree-length
         csv-record-count csv-record-start csv-record-end csv-record-terminator-length csv-record-next
         csv-record-field-count csv-field-range csv-record-index-at csv-field-index-at
         csv-field-value csv-token-value csv-field-quoted?
         csv-node? csv-node-kind csv-node-from csv-node-to
         delimited-structure-provider csv-structure-provider tsv-structure-provider
         table-structure-provider table-structure-provider-for-extension
         parse-csv-tree csv-tree-dump csv-reader-chunk-size)

(define qc #\")

;; ---- records --------------------------------------------------------------------------------------
;; A record: (fxvector term end_1 ... end_k): term is 0, 1 or 2 (none, LF or CR, CRLF); end_i the end of
;; field i relative to the record's start; end_k is the record's length. Field i starts at 0 (i = 1) or
;; end_{i-1} + 1.

(define (make-rec term ends-rev)
  (define k (length ends-rev))
  (define v (make-fxvector (fx+ k 1) term))
  (let loop ([i k] [es ends-rev])
    (unless (null? es) (fxvector-set! v i (car es)) (loop (fx- i 1) (cdr es))))
  v)
(define (rec-len r) (fxvector-ref r (fx- (fxvector-length r) 1)))
(define (rec-term r) (fxvector-ref r 0))
(define (rec-span r) (fx+ (rec-len r) (rec-term r)))   ; characters to the next record's start
(define (rec-fields r) (fx- (fxvector-length r) 1))

;; Scans the record starting at index i of string s, s holding the text's characters up to index n (the
;; text's end when final?). Returns (values record unclosed-index-or-#f), or (values #f #f) when it needs
;; characters past n to decide. Same rules as delimited.rkt's `scan` and `field-end`.
(define (scan-record s i n final? delim)
  (let loop ([j i] [fs #t] [q #f] [ends '()])
    (cond
      [(fx>= j n)
       (if final? (values (make-rec 0 (cons (fx- j i) ends)) q) (values #f #f))]
      [else
       (define c (string-ref s j))
       (cond
         [q
          (cond
            [(eqv? c qc)
             (cond
               [(fx< (fx+ j 1) n)
                (if (eqv? (string-ref s (fx+ j 1)) qc)
                    (loop (fx+ j 2) #f q ends)      ; "" inside quotes
                    (loop (fx+ j 1) #f #f ends))]   ; the closing quote
               [final? (loop (fx+ j 1) #f #f ends)]
               [else (values #f #f)])]
            [else (loop (fx+ j 1) #f q ends)])]
         [(eqv? c delim) (loop (fx+ j 1) #t #f (cons (fx- j i) ends))]
         [(eqv? c #\newline) (values (make-rec 1 (cons (fx- j i) ends)) #f)]
         [(eqv? c #\return)
          (cond
            [(fx< (fx+ j 1) n)
             (values (make-rec (if (eqv? (string-ref s (fx+ j 1)) #\newline) 2 1) (cons (fx- j i) ends)) #f)]
            [final? (values (make-rec 1 (cons (fx- j i) ends)) #f)]
            [else (values #f #f)])]
         [(and fs (eqv? c qc)) (loop (fx+ j 1) #f j ends)]
         [else (loop (fx+ j 1) #f #f ends)])])))

;; A reader of records at absolute positions of text t: slices of the rope, grown when a record needs more.
;; The slice size is a parameter so tests can make it tiny and reach every edge of a slice.
(define csv-reader-chunk-size (make-parameter 16384))
(define (make-reader t delim)
  (define chunk-size (csv-reader-chunk-size))
  (define len (text-length t))
  (define base 0)
  (define str "")
  (define (load! pos size)
    (set! base pos)
    (set! str (text-ref-string t pos (min len (+ pos size)))))
  (lambda (pos)
    (let retry ([want chunk-size])
      (define end (+ base (string-length str)))
      (cond
        [(and (<= base pos) (< pos end))
         (define-values (r u) (scan-record str (- pos base) (string-length str) (= end len) delim))
         (cond
           [r (values r (and u (+ base u)))]
           [else (load! pos (max want (* 2 (- end pos)))) (retry (* 2 want))])]
        [else (load! pos want) (retry want)]))))

;; A reader over a whole string (a full parse).
(define (string-reader s delim)
  (define n (string-length s))
  (lambda (pos) (scan-record s pos n #t delim)))

;; ---- the tree --------------------------------------------------------------------------------------

;; delimiter; starts: fxvector of absolute record starts; recs: vector of records; len: the text's length;
;; unclosed: the position of a quote that never closes, or #f; window, complete?: the sniff window's end
;; and whether every candidate reached 100 records in it (a sniffing provider; #f #f for a fixed one).
(struct csv-tree (delimiter starts recs length unclosed window complete?))

(define (csv-record-count tr) (vector-length (csv-tree-recs tr)))
(define (csv-record-start tr i) (fxvector-ref (csv-tree-starts tr) i))
(define (csv-record-end tr i) (fx+ (csv-record-start tr i) (rec-len (vector-ref (csv-tree-recs tr) i))))
(define (csv-record-terminator-length tr i) (rec-term (vector-ref (csv-tree-recs tr) i)))
(define (csv-record-next tr i) (fx+ (csv-record-start tr i) (rec-span (vector-ref (csv-tree-recs tr) i))))
(define (csv-record-field-count tr i) (rec-fields (vector-ref (csv-tree-recs tr) i)))
;; Field k (0-based) of record i, as (from . to) in the text.
(define (csv-field-range tr i k)
  (define r (vector-ref (csv-tree-recs tr) i))
  (define s (csv-record-start tr i))
  (cons (if (fx= k 0) s (fx+ s (fx+ 1 (fxvector-ref r k)))) (fx+ s (fxvector-ref r (fx+ k 1)))))

;; The index of the last record starting at or before pos (so a position in a record's terminator, or
;; past the last record, is that record's); #f when there are no records.
(define (csv-record-index-at tr pos)
  (define v (csv-tree-starts tr))
  (define n (fxvector-length v))
  (and (> n 0)
       (let loop ([lo 0] [hi (fx- n 1)])   ; invariant: v[lo] <= pos, or lo = 0
         (if (fx>= lo hi)
             lo
             (let ([mid (fxquotient (fx+ lo hi 1) 2)])
               (if (<= (fxvector-ref v mid) pos) (loop mid hi) (loop lo (fx- mid 1))))))))
;; The field of record i holding pos: the last one starting at or before it.
(define (csv-field-index-at tr i pos)
  (define r (vector-ref (csv-tree-recs tr) i))
  (define rel (- pos (csv-record-start tr i)))
  (let loop ([k 0])
    (if (and (fx< (fx+ k 1) (rec-fields r)) (> rel (fxvector-ref r (fx+ k 1)))) (loop (fx+ k 1)) k)))

;; Whether the raw field at from (in text t) is quoted.
(define (csv-field-quoted? t from to) (and (< from to) (char=? (text-char-ref t from) qc)))

;; The value the grid shows for the raw field text in [from, to) of t: delimited.rkt's `token->text`.
(define (csv-field-value t from to) (csv-token-value (text-ref-string t from to)))
;; The same for a field's raw text as a string (the grid decodes a field it spliced, table-document.rkt).
(define (csv-token-value tok)
  (define n (string-length tok))
  (define raw
    (cond
      [(and (> n 0) (char=? (string-ref tok 0) qc))
       (define out (open-output-string))
       (let loop ([j 1])
         (cond [(>= j n) (void)]
               [(char=? (string-ref tok j) qc)
                (cond [(and (< (add1 j) n) (char=? (string-ref tok (add1 j)) qc))
                       (write-char qc out) (loop (+ j 2))]
                      [else (write-string tok out (add1 j) n)])]
               [else (write-char (string-ref tok j) out) (loop (add1 j))]))
       (get-output-string out)]
      [else tok]))
  (if (for/or ([c (in-string raw)]) (char=? c #\return))
      (string-replace (string-replace raw "\r\n" "\n") "\r" "\n")
      raw))

;; All records of a text of length len, from read (pos -> (values record unclosed)).
(define (read-all read len)
  (let loop ([pos 0] [starts '()] [recs '()] [u #f])
    (if (>= pos len)
        (values (list->fxvector (reverse starts)) (list->vector (reverse recs)) u)
        (let-values ([(r u2) (read pos)])
          (loop (+ pos (rec-span r)) (cons pos starts) (cons r recs) (or u2 u))))))

(define (list->fxvector l)
  (define v (make-fxvector (length l)))
  (for ([x (in-list l)] [i (in-naturals)]) (fxvector-set! v i x))
  v)

;; ---- sniffing -------------------------------------------------------------------------------------

(define candidates (list #\, #\; #\tab #\|))
(define sniff-records 100)

;; (values window complete?): the furthest end of the first 100 records over the candidates (past the
;; last one's terminator), and whether each candidate had 100 records.
(define (sniff-window t)
  (define len (text-length t))
  (for/fold ([w 0] [complete? #t]) ([d (in-list candidates)])
    (define read (make-reader t d))
    (let loop ([pos 0] [k 0])
      (if (or (= k sniff-records) (>= pos len))
          (values (max w pos) (and complete? (= k sniff-records)))
          (let-values ([(r u) (read pos)]) (loop (+ pos (rec-span r)) (add1 k)))))))

;; The grid's delimiter for t, with ext breaking ties; and the window. sniff-dialect reads only the first
;; 100 records of each candidate, all inside the window, so the window's text is enough.
(define (sniff t ext)
  (define-values (w complete?) (sniff-window t))
  (values (dialect-delimiter (sniff-dialect (text-ref-string t 0 w) ext)) w complete?))

;; ---- parse and update ------------------------------------------------------------------------------

;; delim: a character (fixed), or #f to sniff with ext.
(define (parse-csv-tree t delim [ext #f])
  (define-values (d w complete?) (if delim (values delim #f #f) (sniff t ext)))
  (define s (text->string t))
  (define-values (starts recs u) (read-all (string-reader s d) (string-length s)))
  (csv-tree d starts recs (string-length s) u w complete?))

(define no-change (structure-report '() #f #f))

;; first-new: the index in the new tree of the first record rescanned; new-count of them; they replace
;; old-count records from old-first in the old tree.
(struct csv-change (first-new new-count old-first old-count) #:transparent)

(define (update-csv-tree old old-text new-text cs delim ext)
  (define reps (changes-replacements cs))
  (cond
    [(null? reps) (values old no-change)]
    [(not delim)
     ;; sniffing: an edit at or before the window's end (or a window that has not seen 100 records of every
     ;; candidate) may change the delimiter; sniff again
     (define es (car (car reps)))
     (cond
       [(or (not (csv-tree-complete? old)) (<= es (csv-tree-window old)))
        (define-values (d w complete?) (sniff new-text ext))
        (if (eqv? d (csv-tree-delimiter old))
            (incremental old new-text cs reps d w complete?)
            (let ([tr (parse-csv-tree new-text d)])
              (values (struct-copy csv-tree tr [window w] [complete? complete?])
                      (full-structure-report (text-length new-text)
                                             (list (csv-change 0 (csv-record-count tr) 0 (csv-record-count old)))))))]
       [else (incremental old new-text cs reps (csv-tree-delimiter old) (csv-tree-window old) #t)])]
    [else (incremental old new-text cs reps delim #f #f)]))

(define (incremental old new-text cs reps delim window complete?)
  (define os (csv-tree-starts old))
  (define orecs (csv-tree-recs old))
  (define n-old (vector-length orecs))
  (define new-len (text-length new-text))
  (define nreps (length reps))
  ;; per replacement: old start, new start, new end (after its insertion), and the total shift after it
  (define A (make-vector nreps)) (define NA (make-vector nreps)) (define NE (make-vector nreps))
  (define DD (make-vector nreps))
  (for/fold ([d 0]) ([r (in-list reps)] [j (in-naturals)])
    (define a (car r)) (define b (cadr r)) (define il (string-length (caddr r)))
    (vector-set! A j a) (vector-set! NA j (+ a d)) (vector-set! NE j (+ a d il))
    (define d2 (+ d il (- a b)))
    (vector-set! DD j d2)
    d2)
  (define (old-index-at pos)   ; last old record starting at or before pos (0 when none)
    (let loop ([lo 0] [hi (fx- n-old 1)])
      (if (fx>= lo hi)
          (max lo 0)
          (let ([mid (fxquotient (fx+ lo hi 1) 2)])
            (if (<= (fxvector-ref os mid) pos) (loop mid hi) (loop lo (fx- mid 1)))))))
  (define (old-start-index pos)   ; the old record starting exactly at pos, or #f
    (and (> n-old 0)
         (let ([i (old-index-at pos)]) (and (= (fxvector-ref os i) pos) i))))
  (define read (make-reader new-text delim))
  (define (same-mapped? or os-start nr ns-start)
    (and (= (rec-fields or) (rec-fields nr))
         (for/and ([k (in-range (rec-fields or))])
           (define ofrom (if (= k 0) os-start (+ os-start 1 (fxvector-ref or k))))
           (define nfrom (if (= k 0) ns-start (+ ns-start 1 (fxvector-ref nr k))))
           (and (= (changes-map-pos cs ofrom #:side 'before) nfrom)
                (= (changes-map-pos cs (+ os-start (fxvector-ref or (add1 k))) #:side 'after)
                   (+ ns-start (fxvector-ref nr (add1 k))))))))
  ;; the new tree, in segments: (vector 'copy from to shift) old records; (vector 'new starts recs) rescanned
  (define segs '())
  (define changes '())
  (define ranges '())
  (define structure-changed? #f)
  (define unclosed #f)
  (define new-count 0)
  (define (copy! from to shift)
    (when (< from to)
      (set! segs (cons (vector 'copy from to shift) segs))
      (set! new-count (+ new-count (- to from)))
      (when (and (= to n-old) (csv-tree-unclosed old)) (set! unclosed (+ shift (csv-tree-unclosed old))))))
  ;; clusters
  (let cluster ([j 0] [oi 0] [d 0])
    (cond
      [(= j nreps) (copy! oi n-old d)]
      [else
       (define a (vector-ref A j))
       (define r
         (cond [(= n-old 0) 0]
               [else (define i (old-index-at a))
                     (if (and (> i oi) (= (fxvector-ref os i) a)) (sub1 i) i)]))
       (copy! oi r d)
       (define scan-start (if (< r n-old) (+ (fxvector-ref os r) d) 0))   ; no old records: from the start
       (define first-new new-count)
       ;; scan until the end, or a realignment
       (let scan ([p scan-start] [m (sub1 j)] [starts '()] [recs '()])
         (define (finish! end old-end starts recs)
           (define rs (reverse recs))
           (set! segs (cons (vector 'new (reverse starts) rs) segs))
           (set! new-count (+ new-count (length rs)))
           (define old-count (- old-end r))
           (set! changes (cons (csv-change first-new (length rs) r old-count) changes))
           ;; the same records when each old one, its field boundaries mapped through the change (a start
           ;; before an insertion there, an end after it), is a new one
           (unless (and (= old-count (length rs))
                        (for/and ([nr (in-list rs)] [ns (in-list (reverse starts))] [i (in-naturals r)])
                          (same-mapped? (vector-ref orecs i) (fxvector-ref os i) nr ns)))
             (set! structure-changed? #t))
           (set! ranges (cons (cons scan-start end) ranges)))
         (cond
           [(>= p new-len) (finish! new-len n-old starts recs)]
           [else
            (define-values (rec u) (read p))
            (when u (set! unclosed u))
            (define p2 (+ p (rec-span rec)))
            (define starts2 (cons p starts))
            (define recs2 (cons rec recs))
            ;; the last replacement starting at or before p2
            (define m2 (let loop ([m m]) (if (and (< (add1 m) nreps) (<= (vector-ref NA (add1 m)) p2)) (loop (add1 m)) m)))
            (define q (and (>= m2 j) (< p2 new-len) (>= p2 (vector-ref NE m2))
                           (old-start-index (- p2 (vector-ref DD m2)))))
            (cond
              [(and q (>= q r))
               (finish! p2 q starts2 recs2)
               (cluster (add1 m2) q (vector-ref DD m2))]
              [else (scan p2 m2 starts2 recs2)])]))]))
  ;; assemble
  (define starts (make-fxvector new-count))
  (define recs (make-vector new-count))
  (for/fold ([k 0]) ([s (in-list (reverse segs))])
    (case (vector-ref s 0)
      [(copy)
       (define from (vector-ref s 1)) (define to (vector-ref s 2)) (define shift (vector-ref s 3))
       (vector-copy! recs k orecs from to)
       (if (= shift 0)
           (for ([i (in-range from to)] [kk (in-naturals k)]) (fxvector-set! starts kk (fxvector-ref os i)))
           (for ([i (in-range from to)] [kk (in-naturals k)]) (fxvector-set! starts kk (fx+ shift (fxvector-ref os i)))))
       (+ k (- to from))]
      [else
       (for ([st (in-list (vector-ref s 1))] [rc (in-list (vector-ref s 2))] [kk (in-naturals k)])
         (fxvector-set! starts kk st) (vector-set! recs kk rc))
       (+ k (length (vector-ref s 2)))]))
  (define merged   ; sorted (they are, by construction), adjacent ones joined, empty ones dropped
    (let loop ([rs (reverse ranges)] [acc '()])
      (cond [(null? rs) (reverse acc)]
            [(= (caar rs) (cdar rs)) (loop (cdr rs) acc)]
            [(and (pair? acc) (<= (caar rs) (cdar acc))) (loop (cdr rs) (cons (cons (caar acc) (max (cdar acc) (cdar rs))) (cdr acc)))]
            [else (loop (cdr rs) (cons (car rs) acc))])))
  (values (csv-tree delim starts recs new-len unclosed window complete?)
          (structure-report merged structure-changed? (reverse changes))))

;; ---- generic nodes ---------------------------------------------------------------------------------

;; tree: the csv-tree (document), the record's index (record), #f (field)
(struct csv-node (kind from to tree index) #:transparent)

(define (csv-root tr) (csv-node 'document 0 (csv-tree-length tr) tr #f))
(define (csv-children n)
  (define tr (csv-node-tree n))
  (case (csv-node-kind n)
    [(document)
     (for/list ([i (in-range (csv-record-count tr))])
       (csv-node 'record (csv-record-start tr i) (csv-record-end tr i) tr i))]
    [(record)
     (define i (csv-node-index n))
     (for/list ([k (in-range (csv-record-field-count tr i))])
       (define r (csv-field-range tr i k))
       (csv-node 'field (car r) (cdr r) tr #f))]
    [else '()]))

;; The tree as plain data, for tests and checks: delimiter, unclosed, and each record's start, terminator
;; length and field ranges.
(define (csv-tree-dump tr)
  (list (csv-tree-delimiter tr) (csv-tree-unclosed tr) (csv-tree-length tr)
        (csv-tree-window tr) (csv-tree-complete? tr)
        (for/list ([i (in-range (csv-record-count tr))])
          (list (csv-record-start tr i) (csv-record-terminator-length tr i)
                (for/list ([k (in-range (csv-record-field-count tr i))]) (csv-field-range tr i k))))))

;; ---- the providers ---------------------------------------------------------------------------------

(define (make-provider name delim ext)
  (make-structure-provider name
                           #:parse (lambda (memo t) (parse-csv-tree t delim ext))
                           #:update (lambda (memo old ot nt cs) (update-csv-tree old ot nt cs delim ext))
                           #:root csv-root
                           #:kind csv-node-kind
                           #:range (lambda (n) (cons (csv-node-from n) (csv-node-to n)))
                           #:children csv-children))

;; One provider per delimiter, so asking twice gives the same (eq?) provider: switching a state to the
;; provider it has is then a no-op.
(define fixed (make-hasheqv))
(define (delimited-structure-provider c)
  (unless (and (char? c) (not (memv c (list qc #\newline #\return))))
    (raise-argument-error 'delimited-structure-provider "a delimiter character" c))
  (hash-ref! fixed c (lambda () (make-provider (string->symbol (format "delimited-~a" (char->integer c))) c #f))))
(define csv-structure-provider (delimited-structure-provider #\,))
(define tsv-structure-provider (delimited-structure-provider #\tab))

;; Sniffing, ties to comma (as a .csv file) or to tab (.tsv, .tab).
(define table-structure-provider (make-provider 'table-csv #f "csv"))
(define table-tsv-structure-provider (make-provider 'table-tsv #f "tsv"))
(define (table-structure-provider-for-extension ext)
  (if (member (and ext (string-downcase ext)) '("tsv" ".tsv" "tab" ".tab"))
      table-tsv-structure-provider
      table-structure-provider))

(register-structure-provider! 'table-mode table-structure-provider)
