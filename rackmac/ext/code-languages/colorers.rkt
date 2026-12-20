#lang racket/base
;; How a code Language colors its text in the engine (E1): the seam a Language plugs its coloring into,
;; and the two light colorers built on lexers. Pure: no GUI, no state, no thread. A colorer runs on the
;; coloring worker (code/worker.rkt) over an immutable snapshot of the text.
;;
;; A colorer is a procedure
;;     (colorer text regions old emit!) -> any
;;   text  the snapshot's text (a rackmac-text text: immutable, read with no lock)
;;   regions   what to color again: sorted (from . to), whole lines holding what changed since the
;;             last coloring
;;   old   the marks the snapshot holds (a decoration set of code/colors.rkt's text-style marks), so a
;;         colorer can tell where its new tokens agree with the old ones again and stop there
;;   emit! (bf bt spans): "the colored tokens STARTING in [bf, bt) are exactly spans", each span
;;         (start end key) with start in [bf, bt) and key one of highlight.rkt's keys ('comment
;;         'string 'constant 'keyword 'error 'heading), or 'plain: a token with no color that crosses a
;;         line, kept so the next coloring sees it (drawn as the text). Called any number of times, bf ascending, the
;;         windows apart; the worker posts what it has to the GUI thread between calls.
;; A colorer may read and emit beyond the regions (a string opened on one line colors the lines after
;; it), and must cover all of them. It may raise: the worker logs it (Racket's log) and the regions lose
;; their marks (code/worker.rkt), so the lines it was coloring show uncolored until an edit colors them
;; again.
;;
;; The seam for a real parser per Language (owner question 10, open): a parser is one more colorer,
;; registered for its Language here; it may keep its own tree in a weak table keyed by the text.
;;
;; An extension's code Language registers its colorer the same way, through rackmac/api (#584), which
;; exports register-code-colorer!, lexer-colorer and whole-text-colorer; README.md "Coloring a code
;; Language" is the guide, docs/examples/ini-language.rkt the example.
;;
;;   (register-code-colorer! mode make)  make: (path-or-#f) -> colorer, for the Language named mode
;;                                       and its children (the nearest registration wins)
;;   (code-colorer-for chain path #:on-error on-error)
;;                                       chain: the tab's Language and its ancestors, most specific first;
;;                                       a make that raises (an extension's) is no colorer:
;;                                       (on-error mode exn), then #f
;;   (lexer-colorer lexer [classify])    incremental, for a lexer of racket-lexer's shape; classify
;;                                       defaults to token-type-key
;;   (whole-text-colorer spans-of)       for a pure (string -> spans) function: the whole text, every time
;;   (token-type-key lexeme type)        a token's key from its type alone, for a lexer whose types
;;                                       are the keys' names or racket-lexer's
(require racket/list "../../text-lib.rkt" (only-in "../../owner.rkt" register-undo!)
         (only-in "colors.rkt" code-style-key code-key-style))
(provide register-code-colorer! code-colorer-for code-colorer-registered? lexer-colorer whole-text-colorer
         token-type-key old-spans)

(define colorers (make-hasheq))      ; mode name -> (path -> colorer)
;; Under an extension, the registration goes when the extension does (Pollen's, when Pollen goes).
(define (register-code-colorer! mode make)
  (define before (hash-ref colorers mode #f))
  (hash-set! colorers mode make)
  (register-undo! 'code-colorer
                  (lambda () (if before (hash-set! colorers mode before) (hash-remove! colorers mode)))))
;; Whether a Language in chain (names, the Language first) has a colorer, without making one.
(define (code-colorer-registered? chain) (for/or ([m (in-list chain)]) (hash-has-key? colorers m)))
;; The nearest registration's colorer. Its make runs here, on the GUI thread: one that raises is
;; reported through on-error and gives no colorer (it does not fall through to a parent's), so a broken
;; extension leaves its files uncolored rather than failing their open or the coloring timer.
(define (code-colorer-for chain path #:on-error [on-error (lambda (mode e) (log-error "code colorer for ~a: ~a" mode (if (exn? e) (exn-message e) e)))])
  (let loop ([ms chain])
    (cond
      [(null? ms) #f]
      [(hash-ref colorers (car ms) #f)
       => (lambda (make)
            (with-handlers ([exn:fail? (lambda (e) (on-error (car ms) e) #f)])
              (make path)))]
      [else (loop (cdr ms))])))

;; A key a colorer gave, or #f when it is not one the engine draws ('plain is one: it is kept, drawn
;; as the text). A colorer's own key outside the set is no color, never a dropped span: dropped, a
;; token that crosses a line would leave no mark there for the next coloring to see.
(define (known-key k) (and k (code-key-style k) k))

;; The old marks as spans (start end key), sorted by start, then end, then key.
(define (old-spans old)
  (sort-spans (for/list ([d (in-list (decoration-set->list old))])
                (list (decoration-from d) (decoration-to d) (code-style-key (decoration-spec d))))))
(define (sort-spans ss)
  (sort ss (lambda (a b) (or (< (car a) (car b))
                             (and (= (car a) (car b))
                                  (or (< (cadr a) (cadr b))
                                      (and (= (cadr a) (cadr b))
                                           (symbol<? (or (caddr a) '||) (or (caddr b) '||)))))))))

;; ---- an incremental lexer ---------------------------------------------------------------------------

;; The default classify: a token's key from its type, racket-lexer's types (comment, sexp-comment,
;; string, constant, hash-colon-keyword, error) and the keys' own names (keyword, heading); any other
;; type has no color. Racket's own colorer uses highlight.rkt's racket-token-key, which also knows
;; which symbols are Racket's keywords.
(define (token-type-key lexeme type)
  (case type
    [(comment sexp-comment) 'comment]
    [(string) 'string]
    [(constant hash-colon-keyword) 'constant]
    [(keyword) 'keyword]
    [(heading) 'heading]
    [(error) 'error]
    [else #f]))

;; A lexer of racket-lexer's shape: (lexer port) -> (values lexeme type paren start end), positions from
;; 1 on the port (port-count-lines! is on), an eof lexeme at the end. classify: (lexeme type) -> key or #f.
;;
;; Racket's lexer reads every token from where it stands, with no state carried between lines, so
;; lexing from any line start that no multi-line token (a string, a block comment) crosses gives the
;; tokens lexing the whole text would. So:
;;   restart  the start of a region's first line, moved up to the line where an old mark crossing it
;;            (or ending at it) starts
;;   stop     past the region, and past every later region lexing has run into, at the first line
;;            start that neither a new token nor an old mark crosses (blank space aside): from there on
;;            the text, and so the tokens, are what they were. An edit inside a line stops at the next
;;            line; one that opens a string goes on until the string closes.
;; Tokens with no color that hold a line break are kept as 'plain marks, so the old marks show every
;; line start a token crosses.
;; #:window: a pass's first window of text; #:margin: a token ending this near the window's end (short of
;; the text's) is not trusted. Both are keywords so a test can make the window small.
(define (lexer-colorer lexer [classify token-type-key] #:batch-ms [batch-ms 30] #:window [window-chars 65536]
                       #:margin [window-margin 256])
  (lambda (t regions old emit!)
    (define len (text-length t))
    (define (line-start-of p) (text-line->offset t (text-offset->line t (max 0 (min p len)))))
    ;; the start of the line after the one holding p, or len
    (define (next-line-start p)
      (define l (text-offset->line t (max 0 (min p len))))
      (if (< l (text-line-count t)) (text-line->offset t (add1 l)) len))
    ;; an old mark starting before p and ending after it (or AT it, with at?: it swallowed the line
    ;; break, as an unclosed string to the end of the text does, so text typed at p may belong to it)
    (define (old-over p #:at? [at? #f])
      (for/first ([d (in-list (decorations-in old (max 0 (sub1 p)) (add1 p)))]
                  #:when (and (< (decoration-from d) p) (if at? (>= (decoration-to d) p) (> (decoration-to d) p))))
        d))
    (define t0 (current-inexact-milliseconds))
    ;; One pass per run of regions that lexing joins: from the first region's restart to a stop past
    ;; every region it has entered. pending: the regions not reached yet, sorted.
    ;; floor: where the last pass stopped. No token crosses it and every region before it was lexed,
    ;; so a pass never restarts before it: walking back past it over an old mark that ends exactly
    ;; there (which the restart counts and the stop does not) restarted the same pass for ever.
    (let pass ([pending regions] [floor 0])
      (unless (null? pending)
        (define restart
          (let loop ([p (max floor (line-start-of (car (car pending))))])
            (define d (and (> p floor) (old-over p #:at? #t)))
            (if d (loop (max floor (line-start-of (decoration-from d)))) p)))
        ;; Per token, the questions below read this string, never the rope: a rope's line lookup
        ;; scans a chunk, and four of them per token made a 5 MB file take ten times as long. The
        ;; string is a window from restart, not the rest of the text (a pass usually ends a line or two
        ;; on, and copying to the end cost a 5 MB file a 20 MB string per keystroke): when lexing
        ;; comes near the window's end, the pass starts again on one four times as long, emitting the
        ;; same spans again (emit! is idempotent), so the work is at most a third more.
        (let attempt ([w window-chars])
        (define wend (min len (+ restart w)))
        (define str (text-ref-string t restart wend))
        (define in (open-input-string str))
        (port-count-lines! in)
        ;; whether a token holds a line break (it may end right after one: a symbol's escaped line
        ;; break); costs the token's length
        (define (crosses-line? s e)
          (for/or ([i (in-range (- s restart) (- (min e len) restart))]) (char=? (string-ref str i) #\newline)))
        ;; the start of the line after the one holding p (p >= restart), or len; asked once per token
        ;; with p moving along a line, so the answer is kept while p stays on the line it was found
        ;; for (scanning from each token's p made an edit at the start of a 1 MB line quadratic)
        (define last-p -1)
        (define last-nls -1)                ; nothing kept yet: no p is below it
        (define (next-line-start* p)
          (unless (and (<= last-p p) (< p last-nls))
            (set! last-p p)
            (set! last-nls (let find ([i (- p restart)])
                             (cond [(>= i (string-length str)) (if (= wend len) len (next-line-start p))]
                                   [(char=? (string-ref str i) #\newline) (+ restart i 1)]
                                   [else (find (add1 i))]))))
          last-nls)
        ;; to: the end of the last region entered; nc: the next line start where lexing may stop
        (define (enter pending to)
          (if (and (pair? pending) (< (car (car pending)) (if (>= to len) len (next-line-start* to))))
              (enter (cdr pending) (max to (cdr (car pending))))
              (values pending to)))
        (let loop ([pending pending] [to restart] [batch-from restart] [spans '()] [n 0])
          (define-values (pending* to*) (enter pending to))
          (define nc0 (if (>= to* len) len (next-line-start* to*)))
          (define-values (lexeme type paren start end) (lexer in))
          (cond
            ;; near the window's end a token may be cut short, or decided by what lies past it
            [(and (< wend len) (or (eof-object? lexeme) (> (+ restart (sub1 end)) (- wend window-margin))))
             (attempt (* 4 w))]
            [(eof-object? lexeme) (emit! batch-from len (reverse spans))]
            [else
             (define s (+ restart (sub1 start)))
             (define e (+ restart (sub1 end)))
             ;; the token starts at or past a line start that no new token crosses: stop there if no
             ;; old token crosses it either (from there on, old and new are the same text, so the
             ;; same tokens), and no region not yet entered begins before it
             (define stop
               (let check ([nc nc0])
                 (cond
                   [(or (< s nc) (>= nc len)) #f]
                   [(and (pair? pending*) (< (car (car pending*)) nc)) #f]
                   [(not (old-over nc)) nc]
                   [else (check (next-line-start nc))])))
             (cond
               [stop (emit! batch-from stop (reverse spans))
                     (pass pending* stop)]
               [else
                (define key (and (< s e)
                                 (or (known-key (classify lexeme type))
                                     (and (not (eq? type 'white-space)) (crosses-line? s e) 'plain))))
                (define spans* (if key (cons (list s e key) spans) spans))
                ;; lexing has reached e: the stop is past it, and past any region it entered. Not for
                ;; blank space, which racket-lexer gives as one token from a line break through the
                ;; next line's indentation: counted, it carried the stop a line further at every line,
                ;; so every recolor ran to the end of the text. Blank space has no color, and where it
                ;; ends depends only on the text after it, so a stop inside it is safe.
                (define to** (max to* (if (and (not (eq? type 'white-space)) (crosses-line? s e)) e s)))
                (cond
                  [(and (zero? (modulo (add1 n) 256)) (> (- (current-inexact-milliseconds) t0) batch-ms))
                   (emit! batch-from e (reverse spans*))       ; every token so far starts before e
                   (set! t0 (current-inexact-milliseconds))
                   (loop pending* to** e '() (add1 n))]
                  [else (loop pending* to** batch-from spans* (add1 n))])])])))))))

;; ---- the whole text, then only what differs -----------------------------------------------------------

;; spans-of: string -> spans (start end key), as lang-scribble.rkt's and lang-pollen.rkt's functions,
;; for a Language whose lexer carries a mode from the text's start. The whole text is read every time
;; (on the worker), and only the window where the spans differ from the old marks is emitted, so the
;; GUI thread restyles only that.
(define (whole-text-colorer spans-of)
  (lambda (t regions old emit!)
    ;; a span whose key the engine does not draw is left out, as no color: kept, it would differ from
    ;; the old marks (which cannot hold it) at every run, and the whole window be restyled each time
    (define new (sort-spans (filter (lambda (sp) (and (< (car sp) (cadr sp)) (known-key (caddr sp))))
                                    (spans-of (text-ref-string t 0 (text-length t))))))
    (define was (old-spans old))
    (define-values (a b) (differing-window was new))
    (when a
      (emit! a b (filter (lambda (sp) (and (<= a (car sp)) (< (car sp) b))) new)))))

;; The window [a, b) by start where two sorted span lists differ: every span starting outside it is in
;; both. #f #f when they are the same.
(define (differing-window xs ys)
  (define (common-prefix xs ys)
    (let loop ([xs xs] [ys ys] [n 0])
      (if (and (pair? xs) (pair? ys) (equal? (car xs) (car ys))) (loop (cdr xs) (cdr ys) (add1 n)) n)))
  (define p (common-prefix xs ys))
  (define xs* (drop xs p))
  (define ys* (drop ys p))
  (define q (common-prefix (reverse xs*) (reverse ys*)))
  (define xd (take xs* (- (length xs*) q)))
  (define yd (take ys* (- (length ys*) q)))
  (define diff (append xd yd))
  (if (null? diff)
      (values #f #f)
      (values (apply min (map car diff)) (add1 (apply max (map car diff))))))
