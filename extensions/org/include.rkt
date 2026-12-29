#lang rackmac/part
;; An Org file with the files that its lines `#+INCLUDE:` name put in their place, as Emacs's own export does it. Rackmac reads the files (exports.rkt); this only says which, and what of
;; them goes where. It knows nothing of Rackmac.
(require racket/list racket/string "parser.rkt" "edits.rkt" "links.rkt")
(provide with-includes read-as)

;; file: a name as it is written, and what gave the file that it stands in, or #f for the first one -> (cons what the-text), or a few words that say why it is not there, such as "is not there".
;; -> the text to read instead, and what could not be put in: a list of words, each such as "the file “a.org”, which is not there"
(define (with-includes d file)
  (define left (box '()))
  (define later (box '()))             ; the footnotes of parts of files, which go to the end
  (define room (box most-characters))
  (define s (expanded d file #f '() left later room))
  (values (if s (string-append s (string-append* (for/list ([n (in-list (reverse (unbox later)))]) (string-append "\n\n" n))) (if (null? (unbox later)) "" "\n")) d) (reverse (unbox left))))
(define most-characters 20000000)      ; a few short files can ask for more than any computer holds

;; Another text, read as d was.
(define (read-as d s) (read-document s (settings-with-entities default-settings (settings-entity? (org-text-settings d)))))
(define (missing! left name why) (set-box! left (cons (format "the file \u201C~a\u201D, which ~a" name why) (unbox left))))

;; What d says with its files put in, or #f when it names none. from: what gave d. around: the files that d is in, the inmost first.
(define (expanded d file from around left later room)
  (define s (org-text-text d))
  (define tree (org-text-tree d))
  (define changes
    (if (not (regexp-match? #px"(?i:#\\+include:)" s)) '()
        (for*/list ([k (in-list (nodes-of tree 'keyword))] #:when (string=? (first (node-facts k)) "INCLUDE")
                    [path (in-value (path-to tree (node-begin k)))]
                    #:unless (ormap (lambda (h) (or (fifth (node-facts h)) (commented? s h))) path))
          (define from-line (regexp-match-positions #px"[ \t]*#\\+(?i:include):" s (node-begin k)))
          (define at (caar from-line))
          (define in (car (regexp-match #px"^[ \t]*" s at)))
          (define new (put-in d (second (node-facts k)) (if (null? path) 0 (first (node-facts (last path)))) in file from around left later room))
          (list at (line-end s at (string-length s)) new))))
  (and (pair? changes) (apply-changes s changes)))

(define (put-in d words level in file from around left later room)
  (define m (regexp-match #px"^(?:\"([^\"]*)\"|(\\S+))[ \t]*(.*)$" words))
  (define whole (and m (or (second m) (third m))))
  (define-values (name place) (if whole (apply values (rest (regexp-match #px"^(.*?)(?:::(.*))?$" whole))) (values #f #f)))
  (define (no why) (missing! left (or whole "") why) "")
  (cond
    [(or (not name) (string=? name "")) ""]
    [(regexp-match? #px"^(?i:https?|ftp)://" name) (no "is on the web, and Rackmac does not fetch it")]
    [else
     (define its (file name from))
     (cond
       [(string? its) (no its)]
       [(member (car its) around) (no "includes itself")]
       [else
        (define text (string-replace (cdr its) "\r\n" "\n"))
        (define asked (asked-for (fourth m)))
        (set-box! room (- (unbox room) (string-length text)))
        (cond [(negative? (unbox room)) (set-box! room 0) (no "is too long to put in")]
              [(hash-ref asked 'block #f) => (lambda (block) (in-block block (lines-of text (hash-ref asked ":lines" "")) in))]
              [else (as-org d text name place asked level in file (car its) (cons (car its) around) left later room no)])])]))

;; What stands after the name: 'block -> (cons kind the-rest-of-its-line), and `:key` -> words
(define (asked-for words)
  (define keys (for/hash ([k (in-list (regexp-match* #px"(:(?:minlevel|lines|only-contents))[ \t]+(\"[^\"]*\"|[^ \t]+)" words #:match-select rest))]) (values (first k) (string-trim (second k) "\""))))
  (define block (regexp-match #px"^([^: \t][^ \t]*)[ \t]*(.*)$" words))
  (if block (hash-set keys 'block (cons (second block) (string-trim (regexp-replace* #px":(?:minlevel|lines|only-contents)[ \t]+(?:\"[^\"]*\"|[^ \t]+)" (third block) "")))) keys))

;; Of `5-10` the last one does not count, as in Emacs; either may be left out.
(define (lines-of text which)
  (define all (string-split text "\n" #:trim? #f))
  (define m (regexp-match #px"^[ \t]*([0-9]*)[ \t]*-[ \t]*([0-9]*)[ \t]*$" which))
  (define (number i usual) (or (and m (string->number (list-ref m i))) usual))
  (define-values (from to) (values (max 1 (number 1 1)) (number 2 (add1 (length all)))))
  (string-trim (string-join (for/list ([l (in-list all)] [i (in-naturals 1)] #:when (and (>= i from) (< i to))) l) "\n") #px"\n+" #:left? #f))
(define (in-block block text in)
  (define kind (car block))
  (define kept? (member (string-downcase kind) '("src" "example" "export")))
  (define body (if (string=? text "") '() (for/list ([l (in-list (string-split text "\n" #:trim? #f))]) (if kept? (regexp-replace #px"^(,*)(?=[*]|#[+])" l ",\\1") l))))
  (string-join (append (list (string-append in "#+begin_" kind (if (string=? (cdr block) "") "" " ") (cdr block))) (map (lambda (l) (moved-in in l)) body) (list (string-append in "#+end_" kind))) "\n"))
(define (moved-in in l) (if (string=? l "") l (string-append in l)))

;; ------------------------------------------------------------------------------------------------ what is Org itself

(define (as-org d text name place asked level in file its-from around left later room no)
  (define read-in (read-as d text))
  (define whole (let ([s (expanded read-in file its-from around left later room)]) (if s (read-as d s) read-in)))       ; with the files that it names itself
  (define part (part-of whole place (equal? (hash-ref asked ":only-contents" "nil") "t")))
  (cond
    [(not part) (no (format "has nothing called \u201C~a\u201D" place))]
    [else
     (define words (string-trim (lines-of part (hash-ref asked ":lines" "")) #px"\n+" #:right? #f))
     (define own (first around))
     (define its (read-as d words))
     (define wanted (or (string->number (hash-ref asked ":minlevel" "")) (add1 level)))
     (define tree (org-text-tree its))
     (define highest (for/fold ([least #f]) ([h (in-list (nodes-of tree 'headline))]) (define l (first (node-facts h))) (if (and least (< least l)) least l)))
     (define folder (first (regexp-match #px"^(?:.*/)?" (string-replace name "\\" "/"))))
     (define moved (apply-changes words (sort (append (levels tree (if highest (- wanted highest) 0)) (labels words tree own) (links words tree folder)) < #:key first)))
     (notes-for! whole tree own folder later)
     (string-join (map (lambda (l) (moved-in in l)) (string-split moved "\n" #:trim? #f)) "\n")]))

(define (levels tree by)
  (if (= by 0) '()
      (for/list ([h (in-list (nodes-of tree 'headline))])
        (define-values (at level) (values (node-begin h) (first (node-facts h))))
        (list at (+ at level) (make-string (max 1 (+ level by)) #\*)))))
;; Two files can both have a footnote 1, so a label gets the number of its file.
(define (labels s tree own)
  (for*/list ([n (in-list (append (nodes-of tree 'footnote-reference) (nodes-of tree 'footnote-definition)))]
              [label (in-value (first (node-facts n)))] #:when label
              [m (in-value (regexp-match-positions (regexp-quote (string-append "[fn:" label)) s (node-begin n)))] #:when m)
    (list (+ (caar m) 4) (cdar m) (label-in own label))))
(define (label-in own label) (format "~a-~a" own label))
;; A file that a link names is beside the file that the link was in.
(define (links s tree folder)
  (if (string=? folder "") '()
      (for*/list ([l (in-list (nodes-of tree 'link))]
                  [m (in-value (regexp-match-positions #px"^(?:\\[\\[|<)?((?:(?i:file(?:[+](?:sys|emacs))?):(?!:|[/~]|[A-Za-z]:)(?:[.]/)?)|[.]/|(?=[.][.]/))" s (node-begin l)))] #:when m)
        (define-values (from to) (values (car (second m)) (cdr (second m))))
        (define kind (regexp-match #px"^[^:/]*:" (substring s from to)))
        (list from to (string-append (if kind (car kind) "file:") folder)))))
;; The footnotes that a part of a file names, and does not have in it
(define (notes-for! whole tree own folder later)
  (define here (map (lambda (n) (first (node-facts n))) (nodes-of tree 'footnote-definition)))
  (define s (org-text-text whole))
  (define definitions (for/hash ([n (in-list (reverse (nodes-of (org-text-tree whole) 'footnote-definition)))]) (values (first (node-facts n)) n)))
  (let more ([tree tree] [done here])
    (for/fold ([done done]) ([r (in-list (nodes-of tree 'footnote-reference))])
      (define label (first (node-facts r)))
      (define n (and label (eq? (second (node-facts r)) 'standard) (not (member label done)) (hash-ref definitions label #f)))
      (cond [n (define words (string-trim (substring s (node-begin n) (node-end n)) #px"\n+"))
               (define its (org-text-tree (read-as whole words)))
               (define moved (apply-changes words (sort (append (labels words its own) (links words its folder)) < #:key first)))
               (unless (member moved (unbox later)) (set-box! later (cons moved (unbox later))))
               (more its (cons label done))]
            [else done]))))

;; What `::` after the name asks for: a heading with all under it, or what has that name; or all of it.
(define (part-of d place only-contents?)
  (define s (org-text-text d))
  (define tree (org-text-tree d))
  (define at (and place (not (string=? place "")) (place-in d s tree place)))
  (define (elements n) (append* (for/list ([c (in-list (node-children n))]) (if (memq (node-type c) '(section headline)) (elements c) (cons c (elements c))))))
  (define n (and at (or (findf (lambda (h) (= (node-begin h) at)) (nodes-of tree 'headline))
                        (findf (lambda (e) (and (<= (node-begin e) at) (< at (node-end e)))) (elements tree)))))
  (cond [(or (not place) (string=? place "")) s]
        [(not n) #f]
        [(not only-contents?) (substring s (node-begin n) (node-end n))]
        [(eq? (node-type n) 'headline)
         (define after (append* (for/list ([c (in-list (node-children n))] #:when (memq (node-type c) '(section headline))) (if (eq? (node-type c) 'section) (node-children c) (list c)))))
         (define first-one (findf (lambda (c) (not (memq (node-type c) '(planning property-drawer)))) after))
         (if first-one (substring s (node-begin first-one) (node-end n)) "")]
        [(node-inside n) (substring s (node-inside n) (node-inside-end n))]
        [else (substring s (node-begin n) (node-end n))]))
(define (place-in d s tree place)
  (define at (place-of d s tree place))
  (and (exact-nonnegative-integer? at) at))
