#lang rackmac/part
;; Changes to the words and lines that are selected: their case, their order, their width, and the spaces at their ends. Each is one step of Undo,
;; and none when there is nothing to change. The edits are as small as they can be, so that a caret elsewhere stays where it was. But for the
;; case they are for text without formatting, a note's too: the word processor gives new words the look of what is before them. The note 'each-letter
;; says that each new letter takes the place of an old one, whose look it then has (rackmac #1012).
(require rackmac/documents rackmac/shell rackmac/text racket/list racket/string)
(provide start)

(define cases '("UPPERCASE" "lowercase" "Title Case" "Sentence case"))
(define orders '("A to Z" "Z to A"))

(define (start _grants)
  (define document (make-argument 'document document-handle-type))
  (define (add! name title help proc #:applies [applies? plain?] . arguments)
    (register! 'command name (make-command name (changing (string-trim title "\u2026") proc) #:title title #:help help #:applies applies? #:arguments (cons document arguments))))
  (add! 'change-case "Change Case\u2026" "Writes the selected words, or the word at the caret, in capitals or small letters." case-edits #:applies (lambda (ctx) (or (plain? ctx) (letter? ctx)))
        (make-argument 'case (one-of-type "case" cases) #:prompt "How to write it"))
  (add! 'sort-lines "Sort Lines\u2026" "Puts the selected lines in the order of the alphabet." sort-edits
        (make-argument 'order (one-of-type "order" orders) #:prompt "In which order"))
  (add! 'wrap-lines "Break Lines at a Width\u2026" "Breaks the selected paragraphs, or the one at the caret, into lines that are no longer than a number of letters." wrap-edits
        (make-argument 'width number-type #:prompt "Letters in a line" #:default (lambda (_ctx) 80)))
  (add! 'remove-end-spaces "Remove Spaces at Line Ends" "Takes the spaces off the ends of the selected lines, or of all lines." end-space-edits)
  (add! 'remove-duplicate-lines "Remove Duplicate Lines" "Leaves the first of the lines that are the same, among the selected lines or all of them. Empty lines stay." duplicate-edits)
  (add! 'keep-lines-with "Keep Only Lines With\u2026" "Deletes every other line, among the selected lines or all of them. Capitals make no difference." keep-edits
        (make-argument 'words string-type #:prompt "Keep the lines that have"))
  (add! 'remove-lines-with "Remove Lines With\u2026" "Deletes the lines that have some words, among the selected lines or all of them. Capitals make no difference." remove-edits
        (make-argument 'words string-type #:prompt "Remove the lines that have"))
  (add! 'number-lines "Number Lines\u2026" "Writes a number before each of the selected lines that is not empty." number-edits
        (make-argument 'from number-type #:prompt "First number" #:default (lambda (_ctx) 1)))
  (add! 'swap-words "Swap Words" "Changes the places of the words before and after the caret." swap-word-edits)
  (add! 'swap-lines "Swap Lines" "Changes the places of the line with the caret and the one below it." swap-line-edits)
  (register! 'menu-item 'change-case (menu-item 'change-case 'edit 35 10))
  (register! 'menu-item 'sort-lines (menu-item 'sort-lines 'edit 35 20)))

(define (plain? ctx) (and (document? (context-value ctx)) (zero? (property-set-count (document-properties (context-value ctx))))))

;; Whether the caret is in a paragraph of a letter, such as a .docx document, that can be changed.
(define (letter? ctx)
  (define d (context-value ctx))
  (define place (and (document? d) (context-selection ctx)))
  (define end (and place (rope-line-end (document-text d) (rope-offset->line (document-text d) (first place)))))
  (and end (hash-ref (property-set-at (document-properties d) end) 'word-paragraph #f) #t))

;; edits-of: from a snapshot, where the selection starts and ends, and the command's other arguments -> edits.
(define ((changing label edits-of) ctx document . arguments)
  (define now (call-service 'documents 'read document))
  (define place (or (context-selection ctx) '(0 0)))
  (define edits (filter (lambda (e) (not (string=? (third e) (part-of now (first e) (second e))))) (apply edits-of now (first place) (second place) arguments)))
  (unless (null? edits)
    (unless (call-service 'documents 'commit-one document (snapshot-version now) (text-change (snapshot-value now) edits) (hasheq 'label label 'each-letter (eq? edits-of case-edits)))
      (error "The text cannot be changed here.")))
  (void))

(define (text-of now) (document-text (snapshot-value now)))
(define (part-of now from to) (rope-ref-string (text-of now) from to))

;; ---- words ------------------------------------------------------------------------------------------

;; A word is letters with what is written inside them, as in it's.
(define word #px"\\p{L}(?:\\p{L}|\\p{M}|\\p{N}|['\u2019](?=\\p{L}))*")
(define (words-in now from to) (for/list ([p (in-list (regexp-match-positions* word (part-of now from to)))]) (cons (+ from (car p)) (+ from (cdr p)))))
;; The words of the row that has this place, since no word goes over its end.
(define (words-around now at)
  (define t (text-of now))
  (define line (rope-offset->line t at))
  (words-in now (rope-line->offset t line) (rope-line-end t line)))

(define (case-edits now from to how)
  (define words
    (if (= from to)
        (filter (lambda (w) (<= (car w) from (cdr w))) (words-around now from))
        (words-in now from to)))
  (append*
   (for/list ([w (in-list words)] [before (in-list (cons #f words))])
    (define old (part-of now (car w) (cdr w)))
    (define first? (or (not before) (regexp-match? #rx"[.!?\u2026\n]" (part-of now (cdr before) (car w)))))
    (define new
      (case how
        [("UPPERCASE") (string-upcase old)]
        [("lowercase") (string-downcase old)]
        [("Title Case") (capitalized old)]
        [else (if first? (capitalized old) (string-downcase old))]))
    (letter-edits (car w) old new))))
;; Only the letters that become others.
(define (letter-edits from old new)
  (define n (string-length old))
  (define (same? i) (char=? (string-ref old i) (string-ref new i)))
  (if (= n (string-length new))
      (let loop ([i 0])
        (cond [(= i n) '()]
              [(same? i) (loop (add1 i))]
              [else (define end (or (for/first ([k (in-range (add1 i) n)] #:when (same? k)) k) n))
                    (cons (list (+ from i) (+ from end) (substring new i end)) (loop end))]))
      (list (list from (+ from n) new))))
(define (capitalized s) (string-append (string-titlecase (substring s 0 1)) (string-downcase (substring s 1))))

;; The word before the caret with the one after it. A caret in a word is after it.
(define (swap-word-edits now from _to)
  (define words (words-around now from))
  (define left (findf (lambda (w) (< (car w) from)) (reverse words)))
  (define right (findf (lambda (w) (>= (car w) from)) words))
  (unless (and left right) (error "Put the caret between two words of a line."))
  (list (list (car left) (cdr left) (part-of now (car right) (cdr right))) (list (car right) (cdr right) (part-of now (car left) (cdr left)))))

;; ---- lines ------------------------------------------------------------------------------------------

;; The numbers of the selected lines. One that the selection only reaches the start of is not selected.
(define (lines-in now from to)
  (define t (text-of now))
  (define-values (start end) (values (rope-offset->line t from) (rope-offset->line t to)))
  (range start (if (and (> end start) (= to (rope-line->offset t end))) end (add1 end))))
(define (last-line now) (rope-line-count (text-of now)))      ; the first is 1
(define (all-lines now) (range 1 (add1 (last-line now))))
(define (line-text now n) (rope-line-string (text-of now) n))
(define (line-edit now n new) (let ([t (text-of now)]) (list (rope-line->offset t n) (rope-line-end t n) new)))

(define (sort-edits now from to order)
  (define lines (lines-in now from to))
  (when (null? (rest lines)) (error "Select the lines to sort."))
  (define sorted (sort (for/list ([n (in-list lines)]) (line-text now n)) string<? #:key letters #:cache-keys? #t))
  (for/list ([n (in-list lines)] [s (in-list (if (equal? order "Z to A") (reverse sorted) sorted))]) (line-edit now n s)))

;; By letter, as in a dictionary: capitals and accents make no difference.
(define (letters s) (regexp-replace* #px"\\p{M}" (string-normalize-nfd (string-foldcase s)) ""))

(define (swap-line-edits now from _to)
  (define line (rope-offset->line (text-of now) from))
  (define other (cond [(< line (last-line now)) (add1 line)] [(> line 1) (sub1 line)] [else (error "There is only one line.")]))
  (sort (list (line-edit now line (line-text now other)) (line-edit now other (line-text now line))) < #:key first))

(define (blank? now n) (string=? "" (string-trim (line-text now n))))
;; The selected lines, or all: without what follows the last line break, when that is nothing.
(define (chosen-lines now from to)
  (define lines (if (= from to) (all-lines now) (lines-in now from to)))
  (if (and (pair? (rest lines)) (= (last lines) (last-line now)) (string=? "" (line-text now (last lines)))) (drop-right lines 1) lines))
;; Takes the lines out, each with the line break after it, or the one before it at the end of the text.
(define (without-lines now numbers)
  (define t (text-of now))
  (for/list ([r (in-list (runs numbers))])
    (define-values (top bottom) (values (first r) (last r)))
    (if (< bottom (last-line now))
        (list (rope-line->offset t top) (rope-line->offset t (add1 bottom)) "")
        (list (if (= top 1) 0 (rope-line-end t (sub1 top))) (rope-line-end t bottom) ""))))

(define (duplicate-edits now from to)
  (define-values (again _seen)
    (for/fold ([again '()] [seen (hash)]) ([n (in-list (chosen-lines now from to))] #:unless (blank? now n))
      (define s (line-text now n))
      (if (hash-has-key? seen s) (values (cons n again) seen) (values again (hash-set seen s #t)))))
  (without-lines now (reverse again)))
(define (keep-edits now from to words) (let-values ([(_with without) (lines-by now from to words)]) (without-lines now without)))
(define (remove-edits now from to words) (let-values ([(with _without) (lines-by now from to words)]) (without-lines now with)))
;; Those that have the words, and the others.
(define (lines-by now from to words)
  (when (string=? words "") (error "Type what the lines have."))
  (define wanted (string-foldcase words))
  (define-values (with without) (partition (lambda (n) (string-contains? (string-foldcase (line-text now n)) wanted)) (chosen-lines now from to)))
  (when (null? with) (error (format "No line has \u201C~a\u201D." words)))
  (values with without))

(define (number-edits now from to first-number)
  (unless (exact-nonnegative-integer? first-number) (error "Type a number, such as 1."))
  (when (= from to) (error "Select the lines to number."))
  (for/list ([n (in-list (filter (lambda (n) (not (blank? now n))) (lines-in now from to)))] [number (in-naturals first-number)])
    (define at (rope-line->offset (text-of now) n))
    (list at at (format "~a. " number))))

;; In a note two spaces at the end of a line are a line break, where a line of the same paragraph follows.
(define (end-space-edits now from to)
  (define note? (eq? (snapshot-kind now) 'markdown))
  (define (nothing? n) (or (> n (last-line now)) (blank? now n)))
  (for/list ([n (in-list (if (= from to) (all-lines now) (lines-in now from to)))])
    (define old (line-text now n))
    (define new (string-trim old #:left? #f))
    (define start (rope-line->offset (text-of now) n))
    (define break (if (and note? (not (nothing? n)) (not (nothing? (add1 n))) (regexp-match? #rx"  $" old)) "  " ""))
    (list (+ start (string-length new)) (+ start (string-length old)) break)))

;; ---- breaking lines ---------------------------------------------------------------------------------

;; What is no line of a paragraph: an empty one, and in a note also a heading, an item, a quotation, a line of a table, and anything between fences or in the matter at its top.
(define marked #px"^ {0,3}(?:#{1,6}(?:[ \t]|$)|[-*+][ \t]|[0-9]{1,9}[.)][ \t]|>|[|]|[-=*_]{3,}[ \t]*$|\\[[^\\]]+\\]:)|^(?: {4}|\t)|^ {0,3}<")
(define fence #px"^ {0,3}(?:```|~~~)")
(define (apart now)
  (define note? (eq? (snapshot-kind now) 'markdown))
  (define-values (found _in)
    (for/fold ([found (hasheqv)] [in #f]) ([n (in-list (all-lines now))])
      (define s (line-text now n))
      (define edge (and note? (cond [(regexp-match? #px"^---\\s*$" s) (if (or (= n 1) (eq? in 'matter)) 'matter #f)] [(regexp-match? fence s) 'fence] [else #f])))
      (define next (cond [(not edge) in] [(not in) edge] [(eq? in edge) #f] [else in]))
      (values (if (or in edge (string=? "" (string-trim s)) (and note? (regexp-match? marked s))) (hash-set found n #t) found) next)))
  found)

(define (wrap-edits now from to width)
  (unless (and (exact-integer? width) (<= 10 width 1000)) (error "A line has 10 to 1000 letters."))
  (define-values (away t) (values (apart now) (text-of now)))
  (define (paragraph? n) (and (<= 1 n (last-line now)) (not (hash-ref away n #f))))
  (define chosen
    (if (= from to)
        (let ([line (rope-offset->line t from)])
          (if (paragraph? line)
              (let ([top (let up ([n line]) (if (paragraph? (sub1 n)) (up (sub1 n)) n))] [bottom (let down ([n line]) (if (paragraph? (add1 n)) (down (add1 n)) n))])
                (range top (add1 bottom)))
              '()))
        (lines-in now from to)))
  (for/list ([p (in-list (runs (filter paragraph? chosen)))])
    (list (rope-line->offset t (first p)) (rope-line-end t (last p)) (string-join (broken (append-map (lambda (n) (string-split (line-text now n))) p) width) "\n"))))
;; Numbers that follow each other, together.
(define (runs numbers)
  (define-values (done current)
    (for/fold ([done '()] [current '()]) ([n (in-list numbers)])
      (if (or (null? current) (= n (add1 (first current)))) (values done (cons n current)) (values (cons (reverse current) done) (list n)))))
  (reverse (if (null? current) done (cons (reverse current) done))))
(define (broken words width)
  (define-values (done line)
    (for/fold ([done '()] [line (first words)]) ([w (in-list (rest words))])
      (define longer (string-append line " " w))
      (if (<= (string-length longer) width) (values done longer) (values (cons line done) w))))
  (reverse (cons line done)))
