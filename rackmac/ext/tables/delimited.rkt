#lang racket/base
;; Delimited text on the table model (docs/TABULAR-MODE-DESIGN.md §2.3 and §3.3): CSV, TSV, semicolon and
;; pipe files. Pure (no GUI): it works on the decoded text of a file (fileio.rkt's `decode-text`, which
;; strips a byte order mark and keeps line endings as the file has them) and on a `table`.
;;
;; Reading is one quote-aware scan of the text. Every record becomes a lazy row: a slice of the text and its
;; own terminator (LF, CRLF, CR or none), so a file that mixes endings, or a cell holding a bare LF inside a
;; CRLF file, round-trips exactly. A row's cells are parsed only when something reads them, and each cell
;; keeps `(token . text)` as its `extra`: the token as written (quotes, doubled quotes and all) and the text
;; it decoded to, which is what a writer uses while the text is unchanged.
;;
;; Writing is by provenance:
;;   1. a row that is verbatim in this very dialect is its slice plus its own terminator;
;;   2. an edited row keeps every unchanged cell's token and passes only changed cells through the quoting
;;      rule: a cell that was quoted stays quoted, one that now needs quotes gets them, and a new cell
;;      follows the file's quoting style;
;;   3. the table's final line ending is the table's (`'final-eol` in the meta), so moving the last row does
;;      not move it; a row with no terminator of its own takes the majority ending (`'eol`).
;; `write-delimited` returns the slices of the text it wrote, which `table-rebase!` takes, so the next save
;; of an untouched row is verbatim again.
;;
;; Never raises on malformed input. A quote that never closes is reported (`unclosed-quote`, with its line);
;; the rest of the text is then one last record, so the caller can still show the file as text.
(require racket/list racket/string racket/unsafe/ops "../../table/model.rkt")
(provide (struct-out dialect) (struct-out unclosed-quote)
         csv-dialect tsv-dialect dialect-tag dialect-for-extension sniff-dialect
         read-delimited write-delimited table->delimited-text delimited-source
         ;; the quoting rules, for the CSV grid that edits the text itself (table-codec.rkt; D5b)
         needs-quotes? quote-text numeric? sniff-style)

;; delimiter and quote are characters; style is how fields are quoted: 'minimal (only where the content
;; needs it), 'all, 'text (everything but numbers) or 'mixed (no rule; an edited cell keeps its old way).
(struct dialect (delimiter quote style) #:transparent)
(define csv-dialect (dialect #\, #\" 'minimal))
(define tsv-dialect (dialect #\tab #\" 'minimal))

;; What the table's source is tagged with: a slice is verbatim only in the dialect it was read in.
(define (dialect-tag d) (list 'delimited (dialect-delimiter d) (dialect-quote d) (dialect-style d)))

;; `.tsv` and `.tab` mean tab; everything else starts as comma.
(define (dialect-for-extension ext)
  (if (member (and ext (string-downcase ext)) '("tsv" ".tsv" "tab" ".tab")) tsv-dialect csv-dialect))

;; A quote that never closes: `line` is the line (1-based) of the quote mark that opened it, `position` its
;; character offset in the text.
(struct unclosed-quote (line position) #:transparent)

;; ---- the scan ----------------------------------------------------------------------------------

;; Calls (on-record start end term delimiter-count) for each record of `text`, in order, until `limit`
;; records (or the end). end excludes the terminator; term is "\n", "\r\n", "\r" or #f for a last record with
;; none. A quote opens a quoted field only at the start of a field (so a quote in the middle of a field is
;; an ordinary character), "" inside one is a quote, and a line break inside one belongs to the field.
;; Returns (values unclosed-position-or-#f first-cell-eol-or-#f).
(define (scan text delim qc limit on-record)
  (define n (string-length text))
  (define cell-eol #f)
  (define (note-eol! i)
    (unless cell-eol
      (set! cell-eol
            (if (char=? (string-ref text i) #\newline)
                "\n"
                (if (and (< (add1 i) n) (char=? (string-ref text (add1 i)) #\newline)) "\r\n" "\r")))))
  ;; `count` is checked only where a record ends. Unsafe string and fixnum operations: every index is
  ;; tested against n first, and this loop runs once per character of a file that can be a gigabyte.
  (define open-at
    (let loop ([i 0] [start 0] [fs #t] [q #f] [nd 0] [count 0])
      (cond
        [(unsafe-fx>= i n)
         (when (unsafe-fx< start n) (on-record start n #f nd))   ; the last record, with no terminator
         q]                                                      ; the opening quote's position if it never closed
        [else
         (define c (unsafe-string-ref text i))
         (cond
           [q
            (cond
              [(eq? c qc)
               (if (and (unsafe-fx< (unsafe-fx+ i 1) n) (eq? (unsafe-string-ref text (unsafe-fx+ i 1)) qc))
                   (loop (unsafe-fx+ i 2) start #f q nd count)
                   (loop (unsafe-fx+ i 1) start #f #f nd count))]
              [else
               (when (or (eq? c #\newline) (eq? c #\return)) (note-eol! i))
               (loop (unsafe-fx+ i 1) start #f q nd count)])]
           [(eq? c delim) (loop (unsafe-fx+ i 1) start #t #f (unsafe-fx+ nd 1) count)]
           [(eq? c #\newline)
            (on-record start i "\n" nd)
            (if (unsafe-fx>= (unsafe-fx+ count 1) limit)
                #f
                (loop (unsafe-fx+ i 1) (unsafe-fx+ i 1) #t #f 0 (unsafe-fx+ count 1)))]
           [(eq? c #\return)
            (define crlf? (and (unsafe-fx< (unsafe-fx+ i 1) n) (eq? (unsafe-string-ref text (unsafe-fx+ i 1)) #\newline)))
            (define next (if crlf? (unsafe-fx+ i 2) (unsafe-fx+ i 1)))
            (on-record start i (if crlf? "\r\n" "\r") nd)
            (if (unsafe-fx>= (unsafe-fx+ count 1) limit)
                #f
                (loop next next #t #f 0 (unsafe-fx+ count 1)))]
           [(and fs (eq? c qc)) (loop (unsafe-fx+ i 1) start #f i nd count)]
           [else (loop (unsafe-fx+ i 1) start #f #f nd count)])])))
  (values open-at cell-eol))

;; The 1-based line of character offset `pos`: a line break is LF, CRLF or a lone CR.
(define (line-of text pos)
  (let loop ([i 0] [line 1])
    (cond [(>= i pos) line]
          [(char=? (string-ref text i) #\newline) (loop (add1 i) (add1 line))]
          [(char=? (string-ref text i) #\return)
           (if (and (< (add1 i) (string-length text)) (char=? (string-ref text (add1 i)) #\newline))
               (loop (+ i 2) (add1 line))
               (loop (add1 i) (add1 line)))]
          [else (loop (add1 i) line)])))

;; ---- cells -------------------------------------------------------------------------------------

;; The index just past the field that starts at i, within [i, e): at the delimiter that ends it, or e. A
;; field that opens with a quote ends at the delimiter after its closing quote (an unclosed one takes the
;; rest). Same rules as `scan`, so the two never disagree about where a field or record ends.
(define (field-end text i e delim qc)
  (define (to-delim j) (let loop ([j j]) (if (or (>= j e) (char=? (string-ref text j) delim)) j (loop (add1 j)))))
  (if (and (< i e) (char=? (string-ref text i) qc))
      (let loop ([j (add1 i)])
        (cond [(>= j e) e]
              [(char=? (string-ref text j) qc)
               (if (and (< (add1 j) e) (char=? (string-ref text (add1 j)) qc))
                   (loop (+ j 2))
                   (to-delim (add1 j)))]
              [else (loop (add1 j))]))
      (to-delim i)))

;; A token's text: the quotes taken off, "" read as ", whatever follows the closing quote kept as it is,
;; and a line break inside the cell read as "\n".
(define (token->text tok qc)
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

(define (make-parse delim qc)
  (lambda (text s e)
    (let loop ([i s] [acc '()])
      (define fe (field-end text i e delim qc))
      (define tok (substring text i fe))
      (define txt (token->text tok qc))
      (define acc* (cons (make-cell txt #:extra (cons tok txt)) acc))
      (if (< fe e)
          (loop (add1 fe) acc*)
          (list->vector (reverse acc*))))))

;; ---- reading -----------------------------------------------------------------------------------

(define numeric-rx #px"^[-+]?(?:[0-9]+[.,]?[0-9]*|[.,][0-9]+)(?:[eE][-+]?[0-9]+)?$")
(define (numeric? s) (regexp-match? numeric-rx s))
(define (quoted-token? tok qc) (and (> (string-length tok) 0) (char=? (string-ref tok 0) qc)))
(define (needs-quotes? s delim qc)
  (for/or ([c (in-string s)]) (or (char=? c delim) (char=? c qc) (char=? c #\newline) (char=? c #\return))))

;; The delimiter that occurs the same number of times outside quotes on the most of the first 100
;; records, the extension deciding a tie (then the larger count, then the order , ; tab |); the quote is `"`;
;; the style is read from how the fields of those records were written.
(define (sniff-dialect text [ext #f])
  (define default (dialect-for-extension ext))
  (define candidates (list #\, #\; #\tab #\|))
  (define (score d)
    (define counts '())
    (scan text d #\" 100 (lambda (s e t nd) (set! counts (cons nd counts))))
    (define nonzero (filter positive? counts))
    (cond [(null? nonzero) (list 0 0)]
          [else
           (define modal (argmax (lambda (k) (count (lambda (x) (= x k)) counts)) (remove-duplicates nonzero)))
           (list (count (lambda (x) (= x modal)) counts) modal)]))
  (define scored (for/list ([d (in-list candidates)]) (cons d (score d))))
  (define best
    (for/fold ([best #f]) ([s (in-list scored)])
      (define (better? a b)   ; is a better than b
        (or (> (cadr a) (cadr b))
            (and (= (cadr a) (cadr b))
                 (or (and (char=? (car a) (dialect-delimiter default)) (not (char=? (car b) (dialect-delimiter default))))
                     (and (not (char=? (car b) (dialect-delimiter default)))
                          (> (caddr a) (caddr b)))))))
      (cond [(zero? (cadr s)) best]
            [(or (not best) (better? s best)) s]
            [else best])))
  (define delim (if best (car best) (dialect-delimiter default)))
  (dialect delim #\" (sniff-style text delim)))

(define (sniff-style text delim)
  (define parse (make-parse delim #\"))
  (define toks '())
  (scan text delim #\" 100
        (lambda (s e t nd)
          (for ([c (in-vector (parse text s e))])
            (set! toks (cons (car (cell-extra c)) toks)))))
  (define-values (q plain) (partition (lambda (tk) (quoted-token? tk #\")) toks))
  (define plain* (filter (lambda (tk) (positive? (string-length tk))) plain))
  (cond
    [(null? q) 'minimal]
    [(null? plain*) 'all]
    [(andmap (lambda (tk) (needs-quotes? (token->text tk #\") delim #\")) q) 'minimal]
    [(and (andmap (lambda (tk) (not (numeric? (token->text tk #\")))) q) (andmap numeric? plain*)) 'text]
    [else 'mixed]))

;; (values table problem). `problem` is #f, or an `unclosed-quote`. The table is always made: with an
;; unclosed quote, the text from that quote to the end is the last record. #:dialect skips the sniffing;
;; #:header-rows is how many leading rows are a header (1 by default, less for an empty table).
(define (read-delimited text #:extension [ext #f] #:dialect [dialect* #f] #:header-rows [header-rows 1])
  (define d (or dialect* (sniff-dialect text ext)))
  (define delim (dialect-delimiter d))
  (define qc (dialect-quote d))
  (define src (source text (make-parse delim qc) (dialect-tag d)))
  (define rows '())
  (define width 0)
  (define lf 0) (define crlf 0) (define cr 0)
  (define-values (open-at cell-eol)
    (scan text delim qc (expt 2 60)
          (lambda (s e t nd)
            (set! rows (cons (lazy-row src s e t) rows))
            (when (>= nd width) (set! width (add1 nd)))
            (when t (cond [(string=? t "\n") (set! lf (add1 lf))] [(string=? t "\r\n") (set! crlf (add1 crlf))] [else (set! cr (add1 cr))])))))
  (define lazy (reverse rows))
  (define majority   ; ties go to LF, then CRLF
    (cond [(and (>= lf crlf) (>= lf cr)) "\n"] [(>= crlf cr) "\r\n"] [else "\r"]))
  (define final (if (null? lazy) "" (or (lazy-row-term (last lazy)) "")))
  (define t
    (make-table #:rows lazy #:columns width #:header-rows (min header-rows (length lazy))
                #:meta (hasheq 'dialect d 'eol majority 'final-eol final 'cell-eol cell-eol)))
  (values t (and open-at (unclosed-quote (line-of text open-at) open-at))))

;; ---- writing -----------------------------------------------------------------------------------

;; How a cell is written, by the rules at the top. `reuse?`: the row came from this very dialect, so the
;; cell's token means something here.
(define (cell->token c reuse? d cell-eol)
  (define text (cell-text c))
  (define x (cell-extra c))
  (define delim (dialect-delimiter d))
  (define q (dialect-quote d))
  (define old (and reuse? (pair? x) (string? (car x)) (string? (cdr x)) x))
  (define (quoted) (quote-text text q cell-eol))
  (cond
    [(and old (equal? (cdr old) text)) (car old)]
    [(and old (quoted-token? (car old) q)) (quoted)]
    [(needs-quotes? text delim q) (quoted)]
    [else
     (case (dialect-style d)
       [(all) (quoted)]
       [(text) (if (or (string=? text "") (numeric? text)) text (quoted))]
       [else text])]))

(define (quote-text text q cell-eol)
  (define body
    (let* ([s (if (for/or ([c (in-string text)]) (char=? c q))
                  (string-replace text (string q) (string q q))
                  text)])
      (if (and (not (equal? cell-eol "\n")) (for/or ([c (in-string s)]) (char=? c #\newline)))
          (string-replace s "\n" cell-eol)
          s)))
  (string-append (string q) body (string q)))

;; (values text slice). `slice` is what `table-rebase!` takes: (slice i) -> (values start end term) for the
;; row at position i, in characters of `text`. #:dialect writes in another dialect (every cell fresh, since no
;; row is verbatim there); by default the dialect the table was read in, or CSV with minimal quoting.
(define (write-delimited t #:dialect [dialect* #f])
  (define d (or dialect* (table-meta-ref t 'dialect) csv-dialect))
  (define delim (dialect-delimiter d))
  (define tag (dialect-tag d))
  (define eol (table-meta-ref t 'eol "\n"))
  (define final-eol (table-meta-ref t 'final-eol eol))
  (define cell-eol (or (table-meta-ref t 'cell-eol) eol))
  (define n (table-nrows t))
  (define ncols (table-ncols t))
  (define out (open-output-string))
  (define marks (make-vector n #f))
  (define pos 0)
  (define (emit! s) (write-string s out) (set! pos (+ pos (string-length s))))
  (define delim-str (string delim))
  (for ([i (in-range n)])
    (define r (table-row t i))
    (define src (row-src r))
    (define same? (and src (equal? (source-tag src) tag)))
    (define start pos)
    (cond
      [(and same? (row-verbatim? t r))
       (emit! (substring (source-text src) (row-start r) (row-end r)))]
      [else
       ;; the cells of a ragged row that are missing at its end are not written unless something put them there
       (define last-col
         (if src
             (let loop ([c (sub1 ncols)])
               (cond [(< c 0) -1]
                     [(let* ([col (table-column t c)] [li (hash-ref (row-layout r) (column-id col) #f)])
                        (and li (>= li (vector-length (row-cells r))) (not (hash-ref (row-extras r) (column-id col) #f))))
                      (loop (sub1 c))]
                     [else c]))
             (sub1 ncols)))
       (for ([c (in-range (max 0 (add1 last-col)))])
         (when (> c 0) (emit! delim-str))
         (emit! (cell->token (table-cell t i c) same? d cell-eol)))])
    (define end pos)
    (define term (if (= i (sub1 n)) final-eol (or (row-term r) eol)))
    (emit! term)
    (vector-set! marks i (vector start end (if (string=? term "") #f term))))
  (values (get-output-string out)
          (lambda (i) (let ([m (vector-ref marks i)]) (values (vector-ref m 0) (vector-ref m 1) (vector-ref m 2))))))

(define (table->delimited-text t #:dialect [d #f])
  (define-values (text slice) (write-delimited t #:dialect d))
  text)

;; The `source` a reader makes for `text` in dialect d: what `table-rebase!` takes together with the slices
;; `write-delimited` reports, once the text has been written to a file.
(define (delimited-source text d)
  (source text (make-parse (dialect-delimiter d) (dialect-quote d)) (dialect-tag d)))
