#lang racket/base
;; Two copies of a note that a sync program left when it was changed in two places (rackmac #768): which names say so, what differs, and one text of both.
;; Nothing here reads a file, and nothing is dropped unsaid: every difference is given, with an answer that is only a suggestion.
(require racket/contract/base racket/list racket/string (only-in "../rackmac-docx/diff.rkt" diff))
(provide
 (contract-out
  ;; Among the names of the files of one folder, those that are a copy of another there: (list original copy sure?). Not sure: the name could be the person's
  ;; own, as "Lease 2.md" beside "Lease.md", so the texts have to be alike as well.
  [conflicts-among (-> (listof string?) (listof (list/c string? string? boolean?)))]
  [alike? (-> string? string? boolean?)]
  ;; Both are logs, notes with a line for each thing that happened, which starts with its day and time: all lines of both, by their time. #f when one is not.
  [merged-logs (-> string? string? (or/c #f string?))]
  ;; What both have, a list of lines, or where they differ. suggested: 'ours, 'theirs or 'both.
  [struct difference ([ours (listof string?)] [theirs (listof string?)] [suggested answer/c])]
  ;; earlier: the texts that the note had on this computer, the newest first, by which the suggestions are made.
  [differences (->* (string? string?) ((listof string?)) (listof (or/c (listof string?) difference?)))]
  ;; answers: one for each difference, in their order. ours: the note's text, for its line ends.
  [merged (-> string? (listof (or/c (listof string?) difference?)) (listof answer/c) string?)]))
(define answer/c (or/c 'ours 'theirs 'both))

;; ---- names ------------------------------------------------------------------------------------------

;; Dropbox: "Lease (Jane's conflicted copy 2027-01-08).md"; Nextcloud: "Lease (conflicted copy 2027-01-08 101500).md"; Syncthing:
;; "Lease.sync-conflict-20270108-101500-ABCDEFG.md".
(define sure '(#px"^(.+?) ?\\((?i:[^()]*(?:\\([^()]*\\))?[^()]*conflicted copy[^()]*)\\)$" #px"^(.+)[.]sync-conflict-[0-9]{8}-[0-9]{6}(?:-[A-Z0-9]+)?$"))
;; iCloud: "Lease 2.md" and "Lease (1).md"; OneDrive: the name of the computer after a -, "Lease-DESKTOP-4F7A.md".
(define unsure '(#px"^(.+) [0-9]{1,2}$" #px"^(.+?) ?\\([0-9]{1,2}\\)$"))
(define (stem-and-ending name) (cdr (regexp-match #px"^(.*?)((?:[.](?:md|markdown|txt|MD|TXT))?)$" name)))
(define (conflicts-among names)
  (define there (for/hash ([n (in-list names)]) (values n #t)))
  (define (known stem ending) (let ([n (string-append stem ending)]) (and (hash-has-key? there n) n)))
  (define (by rxs stem ending) (for*/or ([rx (in-list rxs)] [m (in-value (regexp-match rx stem))] #:when m) (known (second m) ending)))
  (define (before-a-dash stem ending)
    (for/or ([p (in-list (regexp-match-positions* #rx"-" stem))]) (and (positive? (car p)) (< (cdr p) (string-length stem)) (known (substring stem 0 (car p)) ending))))
  (filter values
          (for/list ([name (in-list names)])
            (define-values (stem ending) (apply values (stem-and-ending name)))
            (cond [(by sure stem ending) => (lambda (original) (list original name #t))]
                  [(or (by unsure stem ending) (before-a-dash stem ending)) => (lambda (original) (list original name #f))]
                  [else #f]))))

;; ---- lines ------------------------------------------------------------------------------------------

(define (lines-of text) (string-split (string-replace text "\r\n" "\n") "\n" #:trim? #f))
(define (said? line) (not (string=? (string-trim line) "")))
(define (alike? a b)
  (define-values (as bs) (values (remove-duplicates (filter said? (lines-of a))) (remove-duplicates (filter said? (lines-of b)))))
  (define both (let ([in-b (for/hash ([l (in-list bs)]) (values l #t))]) (count (lambda (l) (hash-has-key? in-b l)) as)))
  (define shorter (min (length as) (length bs)))
  (and (positive? shorter) (>= (* 2 both) shorter)))

(define entry #px"^- ([0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2})[ -]")       ; a time log has the end right after it
(define (when-of line) (cond [(regexp-match entry line) => second] [else #f]))
;; The lines before the first entry, which have to be front matter, a heading and blank ones, and the entries.
(define (log-parts text)
  (define lines (lines-of text))
  (define-values (head others) (splitf-at lines (lambda (l) (not (when-of l)))))
  (define after-front (if (and (pair? head) (string=? (first head) "---")) (let ([m (member "---" (rest head))]) (if m (rest m) head)) head))
  (and (pair? others) (andmap (lambda (l) (or (not (said? l)) (regexp-match? #rx"^#+ " l))) after-front) (andmap (lambda (l) (or (not (said? l)) (when-of l))) others)
       (cons head (filter said? others))))
(define (merged-logs ours theirs)
  (define-values (a b) (values (log-parts ours) (log-parts theirs)))
  (cond
    [(and a b)
     (define (counted lines) (for/fold ([n (hash)]) ([l (in-list lines)]) (hash-update n l add1 0)))
     (define-values (in-a in-b) (values (counted (cdr a)) (counted (cdr b))))
     ;; a line that one has twice stays twice. By the time and then by the words, so that every computer makes the same file of them
     (define all (for*/list ([l (in-list (remove-duplicates (append (cdr a) (cdr b))))] [_ (in-range (max (hash-ref in-a l 0) (hash-ref in-b l 0)))]) l))
     (define break (break-of ours))
     (string-append (string-join (append (car a) (sort all string<?)) break) break)]
    [else #f]))
(define (break-of text) (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))

;; ---- what differs -----------------------------------------------------------------------------------

(struct difference (ours theirs suggested) #:transparent)
(define most 2000)               ; differing lines; what is more is one difference

(define (differences ours theirs [earlier '()])
  (define-values (as bs) (values (list->vector (lines-of ours)) (list->vector (lines-of theirs))))
  (define suggestion (suggester ours theirs earlier))
  (define ops (or (diff (vector->list as) (vector->list bs) #:most most)
                  (append (for/list ([i (in-range (vector-length as))]) (list 'delete i)) (for/list ([j (in-range (vector-length bs))]) (list 'insert j)))))
  (let loop ([ops ops])
    (cond
      [(null? ops) '()]
      [(eq? 'equal (first (first ops)))
       (define-values (same others) (splitf-at ops (lambda (o) (eq? 'equal (first o)))))
       (cons (map (lambda (o) (vector-ref as (second o))) same) (loop others))]
      [else
       (define-values (stretch others) (splitf-at ops (lambda (o) (not (eq? 'equal (first o))))))
       (define (of kind lines) (for/list ([o (in-list stretch)] #:when (eq? kind (first o))) (vector-ref lines (second o))))
       (define-values (mine its) (values (of 'delete as) (of 'insert bs)))
       (cons (difference mine its (suggestion mine its)) (loop others))])))

;; The earlier texts are of one of the two sides, the one that this computer had last. What the other side says and this one said before, the person has changed since;
;; what this one says and said from the start, somebody changed on the other side. Else both stay. When it is not clear whose they are, they say nothing.
(define (suggester ours theirs earlier)
  (define plain (map lines-of earlier))
  (define (had? text) (and (member (lines-of text) plain) #t))
  (define-values (our-past? their-past?) (values (and (had? ours) (not (had? theirs))) (and (had? theirs) (not (had? ours)))))
  (define (run-in? run lines) (and (pair? run) (let ([n (length run)]) (let loop ([l lines] [left (length lines)]) (and (>= left n) (or (equal? run (take l n)) (loop (rest l) (sub1 left))))))))
  (define (choose here there here-name there-name)
    (cond [(ormap (lambda (t) (run-in? there t)) plain) here-name]
          [(run-in? here (last plain)) there-name]
          [else 'both]))
  (lambda (mine its)
    (cond [our-past? (choose mine its 'ours 'theirs)]
          [their-past? (choose its mine 'theirs 'ours)]
          [else 'both])))

(define (merged ours parts answers)
  (define-values (lines left)
    (for/fold ([out '()] [answers answers]) ([p (in-list parts)])
      (cond [(difference? p)
             (values (append (reverse (case (first answers) [(ours) (difference-ours p)] [(theirs) (difference-theirs p)] [else (append (difference-ours p) (difference-theirs p))])) out) (rest answers))]
            [else (values (append (reverse p) out) answers)])))
  (string-join (reverse lines) (break-of ours)))
