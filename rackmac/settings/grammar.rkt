#lang racket/base
;; The grammar of `#lang rackmac/settings` (docs/PRESENTATIONS.md §3.6 and #916 (old text-first surfaces design §3.1)): a pure
;; function from a settings file's text to its entries, each with positions, and the patches that
;; change one entry and nothing else. Nothing here evaluates the file, looks at the registry or
;; touches the disk; rackmac/settings.rkt does that, and the module language
;; (rackmac/settings/language.rkt) checks each entry with the same `entry-shape`.
;;
;;   #lang rackmac/settings
;;   ;; Court filings are reviewed on paper.     <- a leading comment: belongs to the next entry
;;   (pdf-paper-size letter)
;;   (wrap-width 72)          ; trailing         <- belongs to the entry on its line
;;
;;   ;; anything after a blank line, or at the end, belongs to the file and never moves
;;
;; Each entry is (name value): an identifier and one literal datum, never evaluated ('x is read as
;; x). Positions are 0-based character offsets, half-open, like rackmac-markdown's and text%'s;
;; `read-syntax` counts from 1, hence the sub1s. Comments are found by a scanner of their own (comment-spans), and
;; the text is sliced by position.
;;
;; The same grammar reads `#lang rackmac/keymap` (rackmac/keymap/shape.rkt): parse-settings takes
;; the file's #lang line and its entry shape, and the patches take how an entry is written. Names
;; are compared with equal?, so a name may be any datum (a shortcut's is its keys and Language).
(require racket/list racket/string "../patch.rkt" "shape.rkt")
(provide parse-settings (struct-out entry) (struct-out problem) (struct-out parsed)
         entry-shape parsed-ref parsed-entry
         set-value-edits add-entry-edits remove-entry-edits render-value
         settings-file-header settings-lang-line)

(define settings-file-header
  (string-append settings-lang-line "\n"
                 ";; Rackmac's settings. The Settings dialog changes values here in place and keeps\n"
                 ";; your comments; a comment just above a setting, or after it on its line, goes with it.\n"))

;; start/end: the whole (name value) form. value-start/value-end: the value. attached-start/end:
;; the form with the comments that belong to it, what removing or moving it takes along.
(struct entry (name value start end value-start value-end attached-start attached-end) #:transparent)
(struct problem (start end message) #:transparent)
;; ok?: #f when part of the file could not be read at all; nothing is written to such a file.
(struct parsed (text entries problems ok?) #:transparent)

;; ---- reading ----------------------------------------------------------------------------------

(define (parse-settings text #:lang-line [lang-line settings-lang-line] #:shape [shape entry-shape])
  (define body-start (lang-line-end text))
  (define lang-problems
    (if (or (string=? (string-trim text) "")
            (string=? (string-trim (substring text 0 body-start)) lang-line))
        '()
        (list (problem 0 body-start (format "the first line should be ~a" lang-line)))))
  (define in (open-input-string text))
  (port-count-lines! in)
  (read-string body-start in)
  (define-values (forms read-problem) (read-forms in))
  (define comments (comment-spans text body-start))
  (define lines (line-starts text))
  (define-values (entries problems)
    (for/fold ([es '()] [ps '()] #:result (values (reverse es) (reverse ps)))
              ([stx (in-list forms)])
      (define s (sub1 (syntax-position stx)))
      (define e (+ s (syntax-span stx)))
      (define-values (name value) (shape stx))
      (cond
        [name
         (define v-stx (cadr (syntax->list stx)))   ; the value: the form's second part
         (define vs (sub1 (syntax-position v-stx)))
         (define-values (as ae) (attachment text lines comments s e))
         (values (cons (entry name value s e vs (+ vs (syntax-span v-stx)) as ae) es) ps)]
        [else (values es (cons (problem s e value) ps))])))
  (define dup-problems
    (for/list ([en (in-list entries)]
               #:when (> (count (lambda (x) (equal? (entry-name x) (entry-name en))) entries) 1)
               #:unless (eq? en (parsed-entry* entries (entry-name en))))
      (problem (entry-start en) (entry-end en)
               (format "~a is set again further down; the last one counts" (entry-name en)))))
  (parsed text entries (append lang-problems problems dup-problems (if read-problem (list read-problem) '()))
          (not read-problem)))

;; Where the body starts: after a first line that begins with #lang, else 0.
(define (lang-line-end text)
  (cond [(regexp-match-positions #rx"^#lang[^\n]*\n?" text) => (lambda (m) (cdr (car m)))]
        [else 0]))

;; Every datum to the end, or up to the first read error (then a problem saying where).
(define (read-forms in)
  (let loop ([acc '()])
    (define-values (line col pos) (port-next-location in))
    (define r (with-handlers ([exn:fail:read? (lambda (x) x)]) (read-syntax 'settings in)))
    (cond
      [(eof-object? r) (values (reverse acc) #f)]
      [(exn:fail:read? r)
       (define loc (let ([ls (exn:fail:read-srclocs r)]) (and (pair? ls) (car ls))))
       (define at (sub1 (or (and loc (srcloc-position loc)) pos)))
       (values (reverse acc) (problem at (add1 at) (format "could not be read here: ~a" (exn-message r))))]
      [else (loop (cons r acc))])))

;; Comment spans (start . end), 0-based, from body-start on: each `;` comment to its line's end, and each `#|...|#`
;; (nested) whole, as racket-lexer marks them 'comment. A scanner of its own rather than racket-lexer, whose module
;; costs some 150 ms to instantiate at every launch (tools/bench.rkt). It steps over what can hold a `;` or `#|`
;; without starting a comment: strings and byte strings ("..." with \ escapes), |...| in symbols, and characters
;; (#\; #\" #\|). An unclosed string or block runs to the end, as the lexer's error token does: no comment after it.
(define (comment-spans text body-start)
  (define n (string-length text))
  (define (at i) (and (< i n) (string-ref text i)))
  (define (line-end i) (let loop ([i i]) (if (or (>= i n) (char=? (string-ref text i) #\newline)) i (loop (add1 i)))))
  ;; past a "...", from just after its opening quote
  (define (string-end i)
    (let loop ([i i])
      (cond [(>= i n) n]
            [(char=? (string-ref text i) #\\) (loop (+ i 2))]
            [(char=? (string-ref text i) #\") (add1 i)]
            [else (loop (add1 i))])))
  ;; past a |...|, from just after its opening bar
  (define (bar-end i)
    (let loop ([i i]) (cond [(>= i n) n] [(char=? (string-ref text i) #\|) (add1 i)] [else (loop (add1 i))])))
  ;; past a #|...|#, from just after its opening #|; #f when it never closes
  (define (block-end i)
    (let loop ([i i] [depth 1])
      (cond [(>= i n) #f]
            [(and (eqv? (at i) #\|) (eqv? (at (add1 i)) #\#))
             (if (= depth 1) (+ i 2) (loop (+ i 2) (sub1 depth)))]
            [(and (eqv? (at i) #\#) (eqv? (at (add1 i)) #\|)) (loop (+ i 2) (add1 depth))]
            [else (loop (add1 i) depth)])))
  ;; past a character literal, from its #\: a letter runs on through the letters after it (#\newline), anything else
  ;; is the one character (#\; #\( #\|)
  (define (char-end i)
    (define c (at (+ i 2)))
    (if (and c (char-alphabetic? c))
        (let loop ([j (+ i 3)]) (if (and (at j) (char-alphabetic? (at j))) (loop (add1 j)) j))
        (min n (+ i 3))))
  (define (delimiter? c) (or (char-whitespace? c) (memv c '(#\( #\) #\[ #\] #\{ #\} #\" #\, #\' #\` #\;))))
  ;; mid?: inside a symbol or number, where # is an ordinary character (sym#|x is one symbol)
  (let loop ([i 0] [acc '()] [mid? #f])
    (define c (at i))
    (define (keep s e) (if (>= s body-start) (cons (cons s e) acc) acc))
    (cond
      [(not c) (reverse acc)]
      [(char=? c #\;) (let ([e (line-end i)]) (loop e (keep i e) #f))]
      [(char=? c #\") (loop (string-end (add1 i)) acc #f)]
      [(char=? c #\|) (loop (bar-end (add1 i)) acc #t)]
      [(char=? c #\\) (loop (+ i 2) acc #t)]
      [(and (char=? c #\#) (not mid?))
       (case (at (add1 i))
         [(#\|) (let ([e (block-end (+ i 2))]) (if e (loop e (keep i e) #f) (reverse acc)))]
         [(#\\) (loop (char-end i) acc #f)]   ; a character: #\; is not a comment
         [(#\;) (loop (+ i 2) acc #f)]          ; #; comments out a datum: racket-lexer marks it 'sexp-comment
         [(#\") (loop (string-end (+ i 2)) acc #f)]   ; a byte string
         [else (loop (add1 i) acc #t)])]
      [else (loop (add1 i) acc (not (delimiter? c)))])))

;; For tests/settings-grammar-test.rkt, which checks comment-spans against racket-lexer on generated text.
(module+ for-tests (provide comment-spans))

(define (line-starts text)
  (list->vector (cons 0 (for/list ([c (in-string text)] [i (in-naturals)] #:when (char=? c #\newline)) (add1 i)))))
(define (line-of lines pos)
  (let loop ([lo 0] [hi (sub1 (vector-length lines))])
    (if (>= lo hi) lo
        (let ([mid (quotient (+ lo hi 1) 2)]) (if (<= (vector-ref lines mid) pos) (loop mid hi) (loop lo (sub1 mid)))))))
(define (line-start lines k) (vector-ref lines k))
(define (line-end text lines k)
  (if (< (add1 k) (vector-length lines)) (sub1 (vector-ref lines (add1 k))) (string-length text)))

;; Is line k blank, or only comments (and whitespace)?
(define (blank-line? text lines k)
  (string=? (string-trim (substring text (line-start lines k) (line-end text lines k))) ""))
(define (comment-line? text lines comments k)
  (define s (line-start lines k)) (define e (line-end text lines k))
  (and (not (blank-line? text lines k))
       (for/and ([i (in-range s e)])
         (or (char-whitespace? (string-ref text i))
             (for/or ([c (in-list comments)]) (and (<= (car c) i) (< i (cdr c))))))))

;; The span of an entry with its comments: the run of comment-only lines directly above it (no
;; blank line between), and a comment that starts on its last line after it.
(define (attachment text lines comments s e)
  (define first-line (line-of lines s))
  (define top
    (let up ([k first-line])
      (if (and (> k 0) (comment-line? text lines comments (sub1 k))
               (string=? (string-trim (substring text (line-start lines first-line) s)) ""))
          (up (sub1 k))
          k)))
  (define as (if (= top first-line) s
                 (let ([ls (line-start lines top)])
                   (+ ls (- (string-length (substring text ls (line-end text lines top)))
                            (string-length (string-trim (substring text ls (line-end text lines top)) #:right? #f)))))))
  (define last-line (line-of lines (max s (sub1 e))))
  (define trailing (findf (lambda (c) (and (>= (car c) e) (= (line-of lines (car c)) last-line))) comments))
  (values as (if trailing (cdr trailing) e)))

;; The entry that counts for name (the last one), or #f.
(define (parsed-entry* entries name) (for/last ([en (in-list entries)] #:when (equal? (entry-name en) name)) en))
(define (parsed-entry p name) (parsed-entry* (parsed-entries p) name))
(define (parsed-ref p name [default #f])
  (define en (parsed-entry p name))
  (if en (entry-value en) default))

;; ---- patches ----------------------------------------------------------------------------------

(define (render-value v) (format "~s" v))

;; Sets name to v: the value's characters replaced when the entry exists (nothing at all when the
;; value is already v, so a file is never rewritten to say the same thing), else a new entry.
(define (set-value-edits p name v #:header [header settings-file-header] #:entry-line [entry-line default-entry-line])
  (define en (parsed-entry p name))
  (cond
    [(not en) (add-entry-edits p name v #:header header #:entry-line entry-line)]
    [(equal? (entry-value en) v) '()]
    [else (normalize-edits (parsed-text p) (list (edit (entry-value-start en) (entry-value-end en) (render-value v))))]))

;; How a settings entry is written: (name value).
(define (default-entry-line name v) (format "(~a ~a)" name (render-value v)))

;; A new (name v) on its own line after the last entry (and its trailing comment), or at the end of
;; the file before nothing; an empty file gets the header first. entry-line: name value -> the text.
(define (add-entry-edits p name v #:header [header settings-file-header] #:entry-line [entry-line default-entry-line])
  (define text (parsed-text p))
  (define line (entry-line name v))
  (define es (parsed-entries p))
  (cond
    [(string=? (string-trim text) "") (list (edit 0 (string-length text) (string-append header line "\n")))]
    [(pair? es)
     (define lines (line-starts text))
     (define at (line-end text lines (line-of lines (max 0 (sub1 (entry-attached-end (last es)))))))
     (list (edit at at (string-append "\n" line)))]
    [else
     (define n (string-length text))
     (list (edit n n (string-append (if (string-suffix? text "\n") "" "\n") line "\n")))]))

;; Removes name's entry with the comments that belong to it, and its line when nothing else is on it.
(define (remove-entry-edits p name)
  (define en (parsed-entry p name))
  (cond
    [(not en) '()]
    [else
     (define text (parsed-text p))
     (define lines (line-starts text))
     (define s (entry-attached-start en)) (define e (entry-attached-end en))
     (define ls (line-start lines (line-of lines s)))
     (define le (line-end text lines (line-of lines (max s (sub1 e)))))
     (define whole-lines? (and (string=? (string-trim (substring text ls s)) "")
                               (string=? (string-trim (substring text e le)) "")))
     (list (if whole-lines?
               (edit ls (min (string-length text) (add1 le)) "")
               (edit s e "")))]))
