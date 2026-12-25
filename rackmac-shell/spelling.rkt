#lang racket/base
;; What a part that checks spelling needs (rackmac #901): `(require rackmac/spelling)`.
;;
;;   (prose-in record)       the text of a document with a space for each character that is not prose, or #f when it is none
;;   (misspellings text)     the words in it that the system's checker does not know, by its own dictionary and the words the person taught it
;;
;;   (misspelled-at ctx)     the one that the caret is in or at, or that is selected, in the document of a context, with its places there, or #f
;;   correction-type         for an argument: what to write in its place, from the checker's suggestions, or typed when it has none
;;   (ignore-word! word)     takes it for right while Rackmac runs; the command learn-word teaches it to the system, for its other programs too
;;
;; Which kinds are prose, and what in them is not, their own `prose` entries say: code, links and tags in a note, or a whole file of a program.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/platform/spelling.rkt" check-spelling learn-word! misspelling-end misspelling-kind misspelling-start misspelling-suggestions)
         (only-in "../rally/rally/editor.rkt" sel-range-from sel-range-to selection-main)
         "../rackmac-kernel/main.rkt" "workspace.rkt" (only-in "../rackmac-kernel/part/text.rkt" document? document-text rope->string))
(provide learn-word
         (contract-out
          [struct misspelled ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [suggestions (listof string?)])]
          [misspelled-at (-> context? (or/c #f misspelled?))]
          [ignore-word! (-> string? void?)]
          [prose-kind? (-> context? boolean?)]                    ; quick, and does not look into the document
          [misspellings-in (-> context? (listof misspelled?))]   ; in the whole document of a context
          [correction-type presentation-type?]
          [prose-in (-> document-record? (or/c #f string?))]
          [misspellings (-> string? (listof misspelled?))]
          [spelling-problem (-> (or/c #f string?))]))

(define-registry-kind prose
  #:key symbol? #:value (-> document-record? (or/c #f (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))) #:access '(documents read)
  #:doc "Under the name of a kind of document: the ranges of one that are not prose, such as code, or #f when all of it is not.")

;; Of a file that no kind claims only the name says what it is: a program opens as text too.
(define (named-as-prose? record)
  (define path (document-record-source record))
  (or (not (path? path)) (regexp-match? #rx"(?i:^[^.]+$|[.]te?xt$)" (let-values ([(_base name _dir?) (split-path path)]) (path->string name)))))
(void (register! 'prose 'text (lambda (record) (and (named-as-prose? record) '())) #:doc "Plain text, unless its file's name says that it is something else."))

(define (entry-for record) (findf (lambda (e) (eq? (entry-key e) (document-record-kind record))) (registry-entries 'prose)))
(define (prose-kind? ctx) (and (context-view ctx) (context-record ctx) (entry-for (context-record ctx)) #t))

;; The last one is kept, since a menu asks for it more than once, and the check in the background was for the same text.
(define last-prose (box (cons (make-weak-box #f) #f)))     ; (cons (weak-box value) text). A document's value is another after each change
(define (prose-in record)
  (define kept (unbox last-prose))
  (cond
    [(eq? (weak-box-value (car kept)) (document-record-value record)) (cdr kept)]
    [else
     (define text (prose-of record))
     (set-box! last-prose (cons (make-weak-box (document-record-value record)) text))
     text]))
(define (prose-of record)
  (define e (entry-for record))
  (define others (and e (document? (document-record-value record)) ((entry-value e) record)))
  (and others
       (let ([text (string-copy (rope->string (document-text (document-record-value record))))])
         (for* ([r (in-list others)] [i (in-range (car r) (min (cdr r) (string-length text)))])
           (unless (char=? (string-ref text i) #\newline) (string-set! text i #\space)))
         (string->immutable-string text))))

;; ---- the checker ------------------------------------------------------------------------------------

(struct misspelled (from to suggestions) #:transparent)

;; Why nothing is checked until Rackmac starts again, such as Linux without a dictionary, or #f.
(define problem (box #f))
(define (spelling-problem) (unbox problem))

;; A word that is wrong takes the checker about ten milliseconds, for its suggestions, and nothing else runs meanwhile. So a text is checked in
;; pieces, with a turn for the others after each, and what a piece gave is kept: after an edit only the line it was in is checked.
(define most-kept 20000)
(define longest-piece 200)
(define kept (box (hash)))     ; piece -> list of misspelled, by their places in it. Two threads may lose each other's, which are then checked again

(define (misspellings text)
  (append* (for/list ([p (in-list (pieces text))])
             (for/list ([m (in-list (checked (cdr p)))] #:unless (right? (substring (cdr p) (misspelled-from m) (misspelled-to m))))
               (misspelled (+ (car p) (misspelled-from m)) (+ (car p) (misspelled-to m)) (misspelled-suggestions m))))))

(define (checked piece)
  (cond
    [(or (spelling-problem) (string=? (string-trim piece) "")) '()]
    [(hash-ref (unbox kept) piece #f)]
    [else
     (define found
       (with-handlers ([exn:fail:unsupported? (lambda (e) (set-box! problem (string->immutable-string (exn-message e))) #f)])
         (for/list ([m (in-list (check-spelling piece))] #:when (eq? (misspelling-kind m) 'misspelled))
           (misspelled (misspelling-start m) (misspelling-end m) (map string->immutable-string (misspelling-suggestions m))))))
     (when found
       (define now (unbox kept))
       (set-box! kept (hash-set (if (< (hash-count now) most-kept) now (hash)) piece found)))
     (sleep 0)
     (or found '())]))

;; Each line, and a long one in several, cut after a space: (cons place piece).
(define (pieces text)
  (define end (string-length text))
  (define (cut-from from line-end)
    (cond
      [(<= (- line-end from) longest-piece) line-end]
      [else (or (for/first ([i (in-range (+ from longest-piece) line-end)] #:when (char-whitespace? (string-ref text i))) (add1 i)) line-end)]))
  (let loop ([from 0] [found '()])
    (cond
      [(>= from end) (reverse found)]
      [else
       (define line-end (or (for/first ([i (in-range from end)] #:when (char=? (string-ref text i) #\newline)) i) end))
       (define to (cut-from from line-end))
       (loop (if (= to line-end) (add1 to) to) (cons (cons from (string->immutable-string (substring text from to))) found))])))

(define (misspellings-in ctx) (misspellings (or (and (context-record ctx) (prose-in (context-record ctx))) "")))

;; ---- one word ---------------------------------------------------------------------------------------

;; Words that were learned or ignored since Rackmac started. What is kept of the pieces need not change for them.
(define right (box (hash)))
(define (right? word) (hash-ref (unbox right) (string-foldcase word) #f))
(define (ignore-word! word)
  (define now (unbox right))
  (unless (box-cas! right now (hash-set now (string-foldcase word) #t)) (ignore-word! word)))

(define-command (learn-word [word value-type])
  #:title "Learn a Word" #:help "Adds a word to the system's dictionary."
  (begin
    (unless (and (string? word) (positive? (string-length word))) (raise-argument-error 'learn-word "a word" word))
    (learn-word! word)
    (ignore-word! word)))

;; Only the line is looked at, and in the same pieces as when the whole text is, so that what was found then is there.
(define (misspelled-at ctx)
  (define record (context-record ctx))
  (define v (and record (context-view ctx) (view-of (context-workspace ctx) (context-view ctx))))
  (define chosen (and v (view-state-selection v)))
  (define text (and chosen (prose-in record)))
  (cond
    [text
     (define-values (from to) (values (sel-range-from (selection-main chosen)) (sel-range-to (selection-main chosen))))
     (define start (or (for/first ([i (in-range (sub1 (min from (string-length text))) -1 -1)] #:when (char=? (string-ref text i) #\newline)) (add1 i)) 0))
     (define end (or (for/first ([i (in-range start (string-length text))] #:when (char=? (string-ref text i) #\newline)) i) (string-length text)))
     (for/first ([m (in-list (misspellings (substring text start end)))]
                 #:when (<= (+ start (misspelled-from m)) from to (+ start (misspelled-to m))))
       (misspelled (+ start (misspelled-from m)) (+ start (misspelled-to m)) (misspelled-suggestions m)))]
    [else #f]))

(define-presentation-type correction
  #:contract string? #:noun "word" #:parent #f #:examples '("cat") #:read values
  #:candidates (lambda (ctx) (let ([m (misspelled-at ctx)]) (if m (misspelled-suggestions m) '())))
  #:doc "What to write in place of the misspelled word at the caret.")
