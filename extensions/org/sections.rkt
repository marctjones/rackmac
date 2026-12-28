#lang rackmac/part
;; A heading with all under it, moved under another one or into another file. Rackmac asks where to, and writes the files.
(require racket/list racket/string rackmac/shell "parser.rkt" "edits.rkt" "dates.rkt" "links.rkt")
(provide section-at headings-for-moving section-moved finished-sections archived)

(define (section-at d place)           ; -> (list from to title) or #f
  (define h (heading-at d place))
  (and h (list (node-begin h) (node-end h) (title-of (org-text-text d) h))))
(define (headings-for-moving d)
  (each-heading d (lambda (h s place) (outline-entry (first (node-facts h)) (let ([t (title-of s h)]) (if (string=? t "") "(no title)" t)) place))))

;; It is the last one under the heading at `to-place` of the text `to`, or for #f the last of that file. All its headings keep their distance from each other. Its line ends become
;; those of that file. -> (list place words), or a text that says why not: a state that the other file does not know would be read as a word of the title there, and the task as none.
(define (section-moved d place to to-place)
  (define s (org-text-text d))
  (define h (heading-at d place))
  (define target (and to-place (heading-at to to-place)))
  (define all (nodes-of h 'headline))
  (define states (settings-todo (org-text-settings to)))
  (define unknown (for*/first ([x (in-list all)] [word (in-value (second (node-facts x)))] #:when (and word (not (member word states)))) word))
  (define deeper (- (if target (add1 (first (node-facts target))) 1) (first (node-facts h))))
  (define text (org-text-text to))
  (define at (if target (node-end target) (string-length text)))
  (cond
    [unknown (format "the other file has no state \u201C~a\u201D. Give the task another state first, or add the word to a line #+TODO: of that file" unknown)]
    [else
     (define newline (newline-at text (if target (node-begin target) 0)))
     (list at (string-append (break-before text at newline) (with-line-ends (at-level s h (+ (first (node-facts h)) deeper)) newline)))]))
;; The text of a heading and all under it, as it is when the heading has this level.
(define (at-level s h level)
  (define deeper (- level (first (node-facts h))))
  (apply-changes (substring s (node-begin h) (node-end h))
                 (for/list ([x (in-list (nodes-of h 'headline))])
                   (define i (- (node-begin x) (node-begin h)))
                   (if (negative? deeper) (list i (- i deeper) "") (list i i (make-string deeper #\*))))))
(define (with-line-ends words newline)
  (define all (string-join (string-split words #px"\r?\n" #:trim? #f) newline))
  (if (string-suffix? all "\n") all (string-append all newline)))
(define (break-before text at newline) (if (or (= at 0) (char=? (string-ref text (sub1 at)) #\newline)) "" newline))

;; ------------------------------------------------------------------------------------------------ the archive

;; Each heading that is done, with all under it, and has nothing open under it. One under a task that is still open stays there, and one that is in an archive already too.
(define (finished-sections d)
  (define s (org-text-text d))
  (define done-words (settings-done (org-text-settings d)))
  (define (state h) (second (node-facts h)))
  (define (done? h) (and (state h) (member (state h) done-words) #t))
  (define (open? h) (and (state h) (not (done? h))))
  (let find ([n (org-text-tree d)])
    (append* (for/list ([h (in-list (node-children n))] #:when (eq? (node-type h) 'headline))
               (cond [(or (open? h) (property s h "ARCHIVE_TIME") (member "ARCHIVE" (fourth (node-facts h)))) '()]
                     [(and (done? h) (not (ormap open? (nodes-of h 'headline)))) (list (list (node-begin h) (node-end h) (title-of s h)))]
                     [else (find h)])))))

;; Where the headings at `places` go when they are archived, and how they read there: at the end of the file that Org names, or of a heading in it, with where they were in properties, as Org
;; writes them. moment: "2027-01-08 Fri 10:00". name: this file's.
(define (archived d places name moment)
  (define s (org-text-text d))
  (define tree (org-text-tree d))
  (define paths (map (lambda (place) (path-to tree place)) places))                ; the headings around each, itself the last
  (define (inherited path key) (or (for/or ([h (in-list (reverse path))]) (property s h key)) (keyword s key)))
  (define locations (remove-duplicates (map (lambda (path) (string-replace (or (inherited path "ARCHIVE") "%s_archive::") "%s" name)) paths)))
  (define where (regexp-match #px"^(.*?)::[ \t]*(.*)$" (first locations)))
  (define under (and where (regexp-match #px"^(\\*+)[ \t]+(.+)$" (third where))))
  (cond
    [(pair? (rest locations)) (format "they have different archives (~a). Archive them one at a time" (string-join locations ", "))]
    [(or (not where) (and (not under) (not (string=? (third where) "")))) (format "Rackmac cannot archive to \u201C~a\u201D" (first locations))]
    [else
     (define file (second where))
     (define states (regexp-match* #px"(?mi:^[ \t]*#\\+(?:todo|seq_todo|typ_todo):[^\r\n]*)" s))
     (define level (if under (add1 (string-length (second under))) 1))
     (define tags (string-split (or (keyword s "FILETAGS") "") #px"[: \t]+"))
     (define (words-of path)
       (define h (last path))
       (define around (drop-right path 1))
       (define above (remove-duplicates (filter (lambda (t) (not (string=? t ""))) (append tags (append-map (lambda (x) (fourth (node-facts x))) around)))))
       (with-properties (at-level s h level)
                        `(("ARCHIVE_TIME" ,moment) ("ARCHIVE_FILE" ,name)
                          ("ARCHIVE_OLPATH" ,(and (pair? around) (string-join (map (lambda (x) (title-of s x)) around) "/")))
                          ("ARCHIVE_CATEGORY" ,(or (inherited path "CATEGORY") (regexp-replace #rx"[.][^.]*$" name "")))
                          ("ARCHIVE_TODO" ,(second (node-facts h)))
                          ("ARCHIVE_ITAGS" ,(and (pair? above) (string-join above " "))))))
     (define (put text)
       (define target
         (and under (for/first ([h (in-list (headings-of (read-document text)))] #:when (and (= (first (node-facts h)) (sub1 level)) (string=? (title-of text h) (string-trim (third under))))) h)))
       (define at (if target (node-end target) (string-length text)))
       (define newline (newline-at text (if target (node-begin target) 0)))
       (define words (append (if (and under (not target)) (list (with-line-ends (third where) newline)) '()) (map (lambda (path) (with-line-ends (words-of path) newline)) paths)))
       (list at (string-append* (break-before text at newline) words)))
     (list (and (not (string=? file "")) (not (string=? file name)) file)
           (string-join `(,(string-append "#+TITLE: Archive of " name) ,@states "" "") "\n")
           put)]))
(define (keyword s name) (cond [(regexp-match (pregexp (string-append "(?mi:^[ \t]*#\\+" name ":[ \t]*(\\S[^\r\n]*?)[ \t]*\r?$)")) s) => second] [else #f]))
;; words: a heading with all under it. pairs: names and values, #f for one that it does not get.
(define (with-properties words pairs)
  (define d (read-document words))
  (define h (first (headings-of d)))
  (apply-changes words (add-properties words h (filter second pairs))))
