#lang racket/base
;; What a part that checks spelling needs (rackmac #901, #1014): `(require rackmac/spelling)`.
;;
;;   (misspellings-in ctx)   the misspelled words in the document of a context, and
;;   (misspellings-of record)   those in one by its record; none when it is not prose
;;   (misspellings-in-background record)   the same for a `derived` value: it rests while the person types
;;   (misspellings text)     those in a text by itself, in the system's own language
;;
;;   (misspelled-at ctx)     the one that the caret is in or at, or that is selected, in the document of a context, or #f
;;   correction-type         for an argument: what to write in its place, from the checker's suggestions, or typed when it has none
;;   (ignore-word! word)     takes it for right while Rackmac runs; the command learn-word teaches it to the system, for its other programs too
;;
;; A word is misspelled when the system's checker does not know it, by its own dictionary and the words the person taught it.
;; Which kinds are prose, and what in them is not, their own `prose` entries say: code, links and tags in a note, or a whole file of a program. So they do of the
;; language that text is in, and of what is there and no longer part of the words, as tracked text that was deleted.
(require racket/contract/base racket/list racket/match racket/string
         (only-in "../rally/rally/platform/spelling.rkt" check-spelling current-spelling-backend learn-word! spelling-languages system-spelling-backend misspelling-end misspelling-kind misspelling-start misspelling-suggestions)
         (only-in "../rally/rally/editor.rkt" sel-range-from sel-range-to selection-main)
         "../rackmac-kernel/main.rkt" "typing-first.rkt" "workspace.rkt" (only-in "../rackmac-kernel/part/text.rkt" document? document-text rope-length rope-line->offset rope-line-end rope-offset->line rope-ref-string))
(provide learn-word
         (contract-out
          ;; letters: the stretches that its letters are in, (from . to) each, in order: more than one where deleted text stands between them.
          ;; language: that of the dictionary that has not got it, or #f for the system's own
          [struct misspelled ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [word string?]
                              [letters (non-empty-listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]
                              [language (or/c #f string?)])]
          [misspelled-suggestions (-> misspelled? (listof string?))]
          [misspelled-at (-> context? (or/c #f misspelled?))]
          [ignore-word! (-> string? void?)]
          [prose-kind? (-> context? boolean?)]                    ; quick, and does not look into the document
          [misspellings-in (-> context? (listof misspelled?))]   ; in the whole document of a context
          [correction-type presentation-type?]
          [misspellings-of (-> document-record? (listof misspelled?))]
          [misspellings-in-background (-> document-record? (listof misspelled?))]
          [misspellings (-> string? (listof misspelled?))]
          [spelling-problem (-> (or/c #f string?))]))

(define-registry-kind prose
  #:key symbol? #:value (-> document-record? exact-nonnegative-integer? exact-nonnegative-integer? (or/c #f (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? (or/c 'other 'gone string?))))) #:access '(documents read)
  #:doc "Under the name of a kind of document: a procedure that is given one and two places, where a line starts and where one ends, and says what is to be known of ranges between them, (list from to what), or #f when nothing in the document is prose. what: 'other for what is no prose, such as code; 'gone for what is not part of the words, as deleted text; the language it is in, such as \"en-GB\". The rest is prose in the system's own language.")

;; Of a file that no kind claims only the name says what it is: a program opens as text too.
(define (named-as-prose? record)
  (define path (document-record-source record))
  (or (not (path? path)) (regexp-match? #rx"(?i:^[^.]+$|[.]te?xt$)" (let-values ([(_base name _dir?) (split-path path)]) (path->string name)))))
(void (register! 'prose 'text (lambda (record _from _to) (and (named-as-prose? record) '())) #:doc "Plain text, unless its file's name says that it is something else."))

(define (entry-for record) (findf (lambda (e) (eq? (entry-key e) (document-record-kind record))) (registry-entries 'prose)))
(define (prose-kind? ctx) (and (context-view ctx) (context-record ctx) (entry-for (context-record ctx)) #t))

;; A stretch of a document that starts at `start`. text: with a space for each character that is not prose, and `gone` for each that is not part of the words.
;; languages: (list from to language), in order, by the places in the text
(struct prose (start text languages))
(define gone #\uFFFF)      ; no text has it: it is no character

;; Of these lines of a document, or #f.
(define (prose-in record from to)
  (define e (entry-for record))
  (define ranges (and e ((entry-value e) record from to)))
  (and ranges
       (let ([text (string-copy (rope-ref-string (text-of record) from to))])
         (define (here i) (- (max from (min to i)) from))
         (define-values (languages others) (partition (lambda (r) (string? (third r))) ranges))
         (for* ([r (in-list others)] [i (in-range (here (first r)) (here (second r)))])
           (unless (memv (string-ref text i) '(#\newline #\space)) (string-set! text i (if (eq? (third r) 'gone) gone #\space))))
         (prose from (string->immutable-string text)
                (sort (for/list ([l (in-list languages)]) (list (here (first l)) (here (second l)) (third l))) < #:key first)))))
(define (text-of record) (document-text (document-record-value record)))
(define (line-start text place) (rope-line->offset text (rope-offset->line text place)))
(define (line-end text place) (rope-line-end text (rope-offset->line text place)))

;; ---- the checker ------------------------------------------------------------------------------------

(struct misspelled (from to word letters language) #:transparent)
;; What to write in its place, as the checker has it. That takes it about ten milliseconds, so it is asked only for the word that somebody asks about.
(define (misspelled-suggestions m)
  (define word (misspelled-word m))
  (with-handlers ([exn:fail:unsupported? (lambda (_) '())])
    (or (for/first ([its (in-list (check-spelling word #:language (misspelled-language m)))] #:when (eq? (misspelling-kind its) 'misspelled))
          (map string->immutable-string (misspelling-suggestions its)))
        '())))

;; Why nothing is checked until Rackmac starts again, such as Linux without a dictionary, or #f.
(define problem (box #f))
(define (spelling-problem) (unbox problem))

;; Nothing else runs while the checker does. So a text is checked in
;; pieces, with a turn for the others after each, and what a piece gave is kept: after an edit only the line it was in is checked.
(define most-kept 20000)
(define longest-piece 100)
;; (cons language piece) -> list of (list start end), by their places in it. Two threads may lose each other's, which are then checked again
(define kept (box (hash)))

(define (misspellings text) (all-in (prose 0 text '())))
;; A document is asked for some pages at a time, since a part that says what is prose has two milliseconds for an answer.
(define asked-at-once 20000)
(define longest-rest 1000)      ; milliseconds, of one check: whoever goes on typing sees the marks too
(define (misspellings-of record) (misspellings-in-all record void))
;; The same for a check that nobody waits for, on a thread in the background: it rests while the person types.
(define (misspellings-in-background record)
  (define left longest-rest)
  (misspellings-in-all record (lambda () (when (positive? left) (set! left (- left (let-typing-go-first left)))))))
;; rest!: called before each piece that has to be checked.
(define (misspellings-in-all record rest!)
  (define text (and (entry-for record) (document? (document-record-value record)) (text-of record)))
  (define end (if text (rope-length text) 0))
  (let loop ([from 0] [found '()])
    (cond
      [(>= from end) (append* (reverse found))]
      [else
       (define to (line-end text (min end (+ from asked-at-once))))
       (define its (prose-in record from to))
       (if its (loop (add1 to) (cons (all-in its rest!) found)) '())])))
(define (misspellings-in ctx) (if (context-record ctx) (misspellings-of (context-record ctx)) '()))

(define (all-in its [rest! void])
  (append*
   (for/list ([p (in-list (pieces its))])
     (match-define (list from to tag) p)
     (define language (dictionary-for tag))
     (define-values (words place) (without-gone (prose-text its) from to))
     (for*/list ([m (in-list (if (eq? language 'none) '() (checked words language rest!)))]
                 [word (in-value (substring words (first m) (second m)))]
                 #:unless (right? word))
       (define letters (stretches (for/list ([i (in-range (first m) (second m))]) (+ (prose-start its) (place i)))))
       (misspelled (car (first letters)) (cdr (last letters)) (string->immutable-string word) letters language)))))

;; What is left of from..to without what is gone, and where each character of that is in the text.
(define (without-gone text from to)
  (cond
    [(for/or ([i (in-range from to)]) (char=? (string-ref text i) gone))
     (define places (for/vector ([i (in-range from to)] #:unless (char=? (string-ref text i) gone)) i))
     (values (string->immutable-string (build-string (vector-length places) (lambda (i) (string-ref text (vector-ref places i)))))
             (lambda (i) (vector-ref places i)))]
    [else (values (string->immutable-string (substring text from to)) (lambda (i) (+ from i)))]))
;; Places in order as (from . to) for each run of neighbours.
(define (stretches places)
  (reverse (for/fold ([found '()]) ([p (in-list places)])
             (if (and (pair? found) (= (cdr (first found)) p))
                 (cons (cons (car (first found)) (add1 p)) (rest found))
                 (cons (cons p (add1 p)) found)))))

;; Rally loads the system's checker when it is first asked, and that is in a part's call, which may read no file and can be ended in the middle. So a
;; thread that nobody ends loads it then, begun here, where there is no part yet. What is wrong with it shows when it is used.
(define first-asked (make-semaphore 0))
(define loader (thread (lambda () (sync first-asked) (with-handlers ([exn:fail? void]) (system-spelling-backend)))))
(define (load-checker!)
  (unless (current-spelling-backend)      ; a test's
    (semaphore-post first-asked)
    (void (sync (thread-dead-evt loader)))))

(define (checked piece language rest!)
  (define key (cons language piece))
  (cond
    [(or (spelling-problem) (string=? (string-trim piece) "")) '()]
    [(hash-ref (unbox kept) key #f)]
    [else
     (rest!)
     (load-checker!)
     (define found
       (with-handlers ([exn:fail:unsupported? (lambda (e) (cond [language '()] [else (set-box! problem (string->immutable-string (exn-message e))) #f]))])
         (for/list ([m (in-list (check-spelling piece #:language language #:suggestions? #f))] #:when (eq? (misspelling-kind m) 'misspelled))
           (list (misspelling-start m) (misspelling-end m)))))
     (when found
       (define now (unbox kept))
       (set-box! kept (hash-set (if (< (hash-count now) most-kept) now (hash)) key found)))
     (sleep 0)
     (or found '())]))

;; Each line, and one that is long or in several languages in several, as (list from to language). A long one is cut after a space, and where another
;; language begins in the middle of a word, that word is in the first one.
(define (pieces its)
  (define text (prose-text its))
  (define end (string-length text))
  (define (space? i) (char-whitespace? (string-ref text i)))
  (define (after-word i line-end) (if (and (< i line-end) (> i 0) (in-word? (string-ref text (sub1 i))) (in-word? (string-ref text i))) (after-word (add1 i) line-end) i))
  (define (cut-from from line-end)
    (cond
      [(<= (- line-end from) longest-piece) line-end]
      [else (or (for/first ([i (in-range (+ from longest-piece) line-end)] #:when (space? i)) (add1 i)) line-end)]))
  (let loop ([from 0] [languages (prose-languages its)] [found '()])
    (cond
      [(>= from end) (reverse found)]
      [(and (pair? languages) (<= (second (first languages)) from)) (loop from (rest languages) found)]
      [else
       (define line-end (or (for/first ([i (in-range from end)] #:when (char=? (string-ref text i) #\newline)) i) end))
       (define its-language (and (pair? languages) (<= (first (first languages)) from) (first languages)))
       (define changes (cond [its-language (second its-language)] [(pair? languages) (first (first languages))] [else end]))
       (define to (min (cut-from from line-end) (after-word (min changes line-end) line-end)))
       (loop (if (= to line-end) (add1 to) to) languages (cons (list from to (and its-language (third its-language))) found))])))
(define (in-word? c) (or (char-alphabetic? c) (char=? c gone) (memv c '(#\' #\u2019))))

;; The dictionary for a language as a document names it: its own, that of the language alone, or of the same one in another country. #f is the system's
;; own, and 'none that it has none.
(define dictionaries (box #f))
(define (dictionary-for tag)
  (define have
    (or (unbox dictionaries)
        (let ([found (with-handlers ([exn:fail:unsupported? (lambda (_) '())]) (load-checker!) (spelling-languages))]) (set-box! dictionaries found) found)))
  (cond
    [(or (not tag) (null? have)) #f]
    [else
     (define wanted (string-downcase (string-replace tag "_" "-")))
     (define (main t) (let ([m (first (string-split (string-downcase t) "-" #:trim? #f))]) (if (string=? m "no") "nb" m)))
     (define (one-with ok?) (findf ok? have))
     (or (one-with (lambda (t) (string=? (string-downcase t) wanted)))
         (one-with (lambda (t) (string=? (string-downcase t) (main wanted))))
         (one-with (lambda (t) (string=? (main t) (main wanted))))
         'none)]))

;; ---- one word ---------------------------------------------------------------------------------------

;; Words that were learned or ignored since Rackmac started. What is kept of the pieces need not change for them.
(define right (box (hash)))
(define (right? word) (hash-ref (unbox right) (string-foldcase word) #f))
(define (ignore-word! word)
  (define now (unbox right))
  (unless (box-cas! right now (hash-set now (string-foldcase word) #t)) (ignore-word! word)))

;; language: that of the dictionary, or #f for the system's own
(define-command (learn-word [word value-type] [language value-type])
  #:title "Learn a Word" #:help "Adds a word to the system's dictionary."
  (begin
    (unless (and (string? word) (positive? (string-length word))) (raise-argument-error 'learn-word "a word" word))
    (learn-word! word #:language language)
    (ignore-word! word)))

;; Only the line is looked at, and in the same pieces as when the whole text is, so that what was found then is there.
(define (misspelled-at ctx)
  (define record (context-record ctx))
  (define v (and record (context-view ctx) (view-of (context-workspace ctx) (context-view ctx))))
  (define chosen (and v (view-state-selection v)))
  (cond
    [(and chosen (entry-for record) (document? (document-record-value record)))
     (define text (text-of record))
     (define-values (from to) (values (sel-range-from (selection-main chosen)) (sel-range-to (selection-main chosen))))
     (define its (prose-in record (line-start text from) (line-end text from)))
     (and its (findf (lambda (m) (<= (misspelled-from m) from to (misspelled-to m))) (all-in its)))]
    [else #f]))

(define-presentation-type correction
  #:contract string? #:noun "word" #:parent #f #:examples '("cat") #:read values
  #:candidates (lambda (ctx) (let ([m (misspelled-at ctx)]) (if m (misspelled-suggestions m) '())))
  #:doc "What to write in place of the misspelled word at the caret.")
