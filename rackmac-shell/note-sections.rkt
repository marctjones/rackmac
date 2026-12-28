#lang racket/base
;; A heading of a Markdown note with all under it, moved under another heading, in the note or in another one (rackmac #905): what changes in the texts. As in
;; note-links.rkt nothing on the disk is looked at.
;;
;; Links go on leading where they did: those in the section, those in the rest of its note that lead into it, those of other notes, and `after ^task`. The words of a
;; footnote and the target of [a link][like this] stand anywhere in a note, mostly at its end, so they go where they are used, and are in both notes when both use them.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/text.rkt" apply-edits edit)
         (prefix-in md: "../rackmac-markdown/main.rkt") "../rackmac-markdown/footnotes.rkt" (only-in "../rackmac-markdown/headings.rkt" inlines->text) (only-in "../rackmac-markdown/refs.rkt" normalize-label)
         (only-in "../rackmac-markdown/index.rkt" document-headings document-images document-links) "../rackmac-markdown/outline.rkt" "entries.rkt" "links.rkt" "note-links.rkt")
(define place/c exact-nonnegative-integer?)
(define edits/c (listof (list/c place/c place/c string?)))
(provide
 (contract-out
  [note-sections section-format?]                 ; in one note, and which there are
  ;; For another note: the edits of the note that it leaves, and of the one that it goes to, and of each other note whose links change; or words that say why not.
  ;; to-place: as for a section-format's move. others: (list path text links) of each other note. index: of all notes.
  [section-to-note (-> note-index? #:text string? #:path path? #:place place/c #:to string? #:to-path path? #:to-place (or/c #f place/c) #:others (listof (list/c path? string? (listof note-link?)))
                       (or/c string? (list/c edits/c edits/c (listof (cons/c path? edits/c)))))]))

(define (parse text) (md:parse-document text #:extensions md:all-extensions))
(define (applied text edits) (apply-edits text (map (lambda (e) (apply edit e)) edits)))
(define (in-order edits) (sort edits < #:key first))
(define (line-start text i) (if (or (= i 0) (char=? (string-ref text (sub1 i)) #\newline)) i (line-start text (sub1 i))))
(define (next-line text i) (cond [(= i (string-length text)) i] [(char=? (string-ref text i) #\newline) (add1 i)] [else (next-line text (add1 i))]))

;; ---- sections -------------------------------------------------------------------------------------------

;; One in a quote or a list has nothing under it, as in the outline.
(define (headings-of doc) (filter md:heading? (md:document-children doc)))
(define (words-of h) (string-trim (inlines->text (md:block-inlines h))))
(define (start-of text h) (line-start text (md:block-start h)))
(define (heading-at text doc place) (for/last ([h (in-list (headings-of doc))] #:when (<= (start-of text h) place)) h))
(define (end-of text doc h)
  (define next (findf (lambda (o) (and (> (md:block-start o) (md:block-start h)) (<= (md:heading-level o) (md:heading-level h)))) (headings-of doc)))
  (if next (start-of text next) (string-length text)))

(define (find text place)
  (define doc (parse text))
  (define h (heading-at text doc place))
  (and h (list (start-of text h) (end-of text doc h) (words-of h))))
(define (headings text)
  (for/list ([h (in-list (headings-of (parse text)))])
    (define words (words-of h))
    (outline-entry (md:heading-level h) (if (string=? words "") "(no title)" words) (start-of text h))))

;; The edits that move all headings of a section some levels in or out.
(define (level-edits text its deeper)
  (append*
   (for/list ([h (in-list its)])
     (define level (+ (md:heading-level h) deeper))
     (cond
       [(zero? deeper) '()]
       [(md:heading-setext? h)
        (define line (findf (lambda (t) (eq? (md:token-role t) 'setext-underline)) (md:block-tokens h)))
        (define-values (from to) (values (md:token-start line) (md:token-end line)))
        (cond [(<= level 2) (list (list from to (regexp-replace* #rx"[=-]" (substring text from to) (if (= level 1) "=" "-"))))]
              ;; there is no line under a deeper one, and it has to be on one line
              [else (define words-end (let back ([i (line-start text from)]) (if (memv (string-ref text (sub1 i)) '(#\newline #\return #\space #\tab)) (back (sub1 i)) i)))
                    (append (list (list (md:block-start h) (md:block-start h) (string-append (make-string level #\#) " ")))
                            (for/list ([b (in-list (regexp-match-positions* #px"[ \t]*\r?\n[ \t]*" text (md:block-start h) words-end))]) (list (car b) (cdr b) " "))
                            (list (list words-end to "")))])]
       [else
        (define mark (findf (lambda (t) (eq? (md:token-role t) 'heading-marker)) (md:block-tokens h)))
        (define from (caar (regexp-match-positions #rx"#+" text (md:token-start mark))))
        (list (list from (+ from (md:heading-level h)) (make-string level #\#)))]))))

(define (with-line-ends words break) (string-join (string-split words #px"\r?\n" #:trim? #f) break))
(define (break-in text) (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
(define (states text from to)
  (for/list ([i (in-list (outline-items text))] #:when (and (<= from (outline-item-pos i)) (< (outline-item-pos i) to))) (item-line-keyword (outline-item-item i))))

;; It is the last one under the heading at to-place of the text `to`, or for #f the last of that note. more: what is put after it.
(define (move text place to to-place [more '()])
  (define doc (parse text))
  (define h (heading-at text doc place))
  (define-values (from end) (values (start-of text h) (end-of text doc h)))
  (define its (filter (lambda (o) (and (<= from (md:block-start o)) (< (md:block-start o) end))) (headings-of doc)))
  (define to-doc (parse to))
  (define target (and to-place (heading-at to to-doc to-place)))
  (define at (if target (end-of to to-doc target) (string-length to)))
  (define deeper (- (if target (add1 (md:heading-level target)) 1) (md:heading-level h)))
  (cond
    [(> (+ deeper (apply max (map md:heading-level its))) 6) "a heading would be deeper than level 6, which Markdown does not have"]
    [else
     (define break (break-in to))
     (define (tidy s) (regexp-replace #px"\\s+$" (with-line-ends s break) ""))
     (define body (applied (substring text from end) (in-order (for/list ([e (in-list (level-edits text its deeper))]) (list (- (first e) from) (- (second e) from) (third e))))))
     (define before (substring to 0 at))
     (define words
       (string-append (cond [(regexp-match? #px"^\\s*$|\n[ \t]*\r?\n$" before) ""] [(regexp-match? #rx"\n$" before) break] [else (string-append break break)])        ; a blank line above it
                      (string-join (cons (tidy body) (map tidy more)) (string-append break break)) break (if (= at (string-length to)) "" break)))
     ;; the states of a note's own workflow are plain words elsewhere, and what was a word can be a state there
     (define-values (were are) (values (states text from end) (states (string-append before words (substring to at)) at (+ at (string-length words)))))
     (define strange (for/first ([a (in-list were)] [b (in-list are)] #:unless (equal? a b)) (cons a b)))
     (cond
       [(and strange (car strange)) (format "the place that it goes to has no state \u201C~a\u201D. Give the task another state first, or add the word to the workflow there" (car strange))]
       [strange (format "\u201C~a\u201D would be read as a state there" (cdr strange))]
       [else (list at words)])]))
(define note-sections (section-format find headings (lambda (text place to to-place) (move text place to to-place))))

;; ---- what stands elsewhere in the note and belongs to it ------------------------------------------------

;; The words of a footnote or the target of a link: whole lines of the note's text. kind: 'footnote or 'link.
(struct definition (kind label from to dest) #:transparent)
(struct use (kind label from to) #:transparent)         ; from, to: of a footnote's mark

(define (definitions text doc)
  (define notes
    (for*/list ([f (in-list (footnotes-all (document-footnotes doc)))] [m (in-value (footnote-mark f))] #:when (= (md:inline-start m) (line-start text (md:inline-start m))))
      (define last-place (if (pair? (footnote-words f)) (md:inline-end (last (footnote-words f))) (md:inline-end m)))
      (definition 'footnote (footnote-label f) (md:inline-start m) (next-line text last-place) #f)))
  (define targets
    (for*/list ([d (in-list (md:document-children doc))] #:when (md:link-ref-def? d))
      (definition 'link (normalize-label (md:link-ref-def-label d)) (line-start text (md:block-start d)) (next-line text (max (md:block-start d) (sub1 (md:block-end d)))) (md:link-ref-def-dest d))))
  ;; the first one with a label is the one that counts
  (remove-duplicates (sort (append notes targets) < #:key definition-from) #:key (lambda (d) (cons (definition-kind d) (definition-label d)))))
(define (uses doc)
  (define found '())
  (define (add! u) (set! found (cons u found)))
  (define (inline! i)
    (cond
      [(md:footnote-ref? i) (add! (use 'footnote (normalize-label (md:footnote-ref-label i)) (md:inline-start i) (md:inline-end i)))]
      [(md:link? i) (when (md:link-label i) (add! (use 'link (normalize-label (md:link-label i)) (md:inline-start i) (md:inline-end i)))) (for-each inline! (md:link-children i))]
      [(md:image? i) (when (md:image-label i) (add! (use 'link (normalize-label (md:image-label i)) (md:inline-start i) (md:inline-end i)))) (for-each inline! (md:image-children i))]
      [(md:strong? i) (for-each inline! (md:strong-children i))]
      [(md:emph? i) (for-each inline! (md:emph-children i))]
      [(md:strike? i) (for-each inline! (md:strike-children i))]
      [else (void)]))
  (define (block! b)
    (cond
      [(or (md:paragraph? b) (md:heading? b) (md:table-cell? b)) (for-each inline! (md:block-inlines b))]
      [(md:block-quote? b) (for-each block! (md:block-quote-children b))]
      [(md:list-block? b) (for-each block! (md:list-block-children b))]
      [(md:list-item? b) (for-each block! (md:list-item-children b))]
      [(md:table? b) (for-each block! (md:table-head b)) (for ([r (in-list (md:table-rows b))]) (for-each block! r))]
      [else (void)]))
  (for-each block! (md:document-children doc))
  (reverse found))
(define ((within ranges) i) (ormap (lambda (r) (and (<= (first r) i) (< i (second r)))) ranges))
(define (range-of d) (list (definition-from d) (definition-to d)))
;; The definitions that the text in these ranges needs, and those that these need.
(define (needed defs all-uses in?)
  (let more ([have '()] [in? in?])
    (define wanted (for/list ([u (in-list all-uses)] #:when (in? (use-from u))) (cons (use-kind u) (use-label u))))
    (define new (filter (lambda (d) (and (not (memq d have)) (member (cons (definition-kind d) (definition-label d)) wanted))) defs))
    (if (null? new) have (more (append new have) (within (map range-of new))))))

;; ---- to another note ------------------------------------------------------------------------------------

(define (section-to-note index #:text text #:path path #:place place #:to to #:to-path to-path #:to-place to-place #:others others)
  (define-values (from end title) (apply values (find text place)))
  (define-values (doc to-doc) (values (parse text) (parse to)))
  (define-values (defs all-uses) (values (definitions text doc) (uses doc)))
  (define (in-section? i) (and (<= from i) (< i end)))
  (define in-a-definition? (within (map range-of defs)))
  (define for-it (needed defs all-uses (lambda (i) (and (in-section? i) (not (in-a-definition? i))))))
  (define for-the-rest (needed defs all-uses (lambda (i) (not (or (in-section? i) (in-a-definition? i))))))
  (define (inside? d) (in-section? (definition-from d)))
  (define stay-only (filter (lambda (d) (and (inside? d) (memq d for-the-rest) (not (memq d for-it)))) defs))
  (define brought (filter (lambda (d) (and (not (inside? d)) (memq d for-it))) defs))
  ;; what the other note defines too: the same target is not needed twice, and a footnote gets another label
  (define there (definitions to to-doc))
  (define (also-there d) (findf (lambda (o) (and (eq? (definition-kind o) (definition-kind d)) (string=? (definition-label o) (definition-label d)))) there))
  (define goes (append (filter (lambda (d) (and (inside? d) (not (memq d stay-only)))) defs) brought))
  (define clash (findf (lambda (d) (and (eq? (definition-kind d) 'link) (let ([o (also-there d)]) (and o (not (string=? (definition-dest o) (definition-dest d))))))) goes))
  (define new-labels
    (for/fold ([new (hash)] [taken (append (map definition-label (append there defs)))] #:result new) ([d (in-list goes)] #:when (and (eq? (definition-kind d) 'footnote) (also-there d)))
      (define label (for/first ([n (in-naturals 1)] #:unless (member (number->string n) taken)) (number->string n)))
      (values (hash-set new (definition-label d) label) (cons label taken))))
  (define moved? (within (cons (list from end) (map range-of brought))))
  (define label-edits
    (for/list ([u (in-list all-uses)] #:when (and (moved? (use-from u)) (eq? (use-kind u) 'footnote) (hash-has-key? new-labels (use-label u))))
      (list (use-from u) (use-to u) (format "[^~a]" (hash-ref new-labels (use-label u))))))

  ;; ---- links. A link leads to the first heading with its words, or to the task with its name
  (define items (outline-items text))
  (define (id-of i) (item-line-field-value (outline-item-item i) 'id))
  (define its-ids (for*/list ([i (in-list items)] #:when (in-section? (outline-item-pos i)) [id (in-value (id-of i))] #:when id) id))
  (define (heading-place d heading) (let ([h (findf (lambda (h) (string=? (slug (words-of h)) (slug heading))) (document-headings d))]) (and h (md:block-start h))))
  (define (into? heading)          ; whether a link to this in the section's note leads into the section
    (and heading
         (if (string-prefix? heading "^") (and (member (substring heading 1) its-ids) #t) (let ([p (heading-place doc heading)]) (and p (in-section? p))))))
  (define (goal-of l own) (if (note-link-path l) (or (link-note index l) (note-link-path l)) own))
  (define ((to? note own) l) (same-file? (goal-of l own) note))
  (define links (links-in text path))
  (define-values (moving staying) (partition (lambda (l) (moved? (note-link-from l))) links))
  (define-values (own others-of-it) (partition (to? path path) moving))
  (define (into-it links own) (filter (lambda (l) (and ((to? path own) l) (into? (note-link-heading l)))) links))
  (define moving-edits
    (append (for*/list ([l (in-list own)]
                        [in? (in-value (into? (note-link-heading l)))]
                        #:when (or (not in?) (note-link-path l)))       ; [[#Budget]] is right there as it was here
              (link-to-note index text l (if in? to-path path) to-path))
            (link-edits index index text path others-of-it (lambda (p) (if (same-file? p path) to-path p)))))
  (define (redirected note-text own links) (for/list ([l (in-list (into-it links own))]) (link-to-note index note-text l to-path own)))
  (define staying-edits (redirected text path staying))
  (define changed-others
    (for*/list ([o (in-list others)] [its (in-value (redirected (second o) (first o) (third o)))] #:when (pair? its)) (cons (first o) (in-order its))))
  (define links-there (links-in to to-path))
  (define to-edits (redirected to to-path links-there))

  ;; `after ^name` is for a task of the same note
  (define after-edits
    (for*/list ([i (in-list items)] [f (in-list (item-line-fields-named (outline-item-item i) 'after))] [ref (in-value (field-value f))]
                #:when (and (eq? (task-ref-kind ref) 'id) (findf (lambda (o) (equal? (id-of o) (task-ref-target ref))) items))
                [here? (in-value (in-section? (outline-item-pos i)))]
                #:unless (eq? here? (and (member (task-ref-target ref) its-ids) #t)))
      (define m (last (regexp-match-positions* (regexp-quote (field-raw f)) text (outline-item-pos i) (next-line text (outline-item-pos i)))))
      (define mark (caar (regexp-match-positions #rx"\\^" text (car m))))
      (define goal (if here? path to-path))
      (define link (first (links-in (format "[[#^~a]]" (task-ref-target ref)) path)))
      (define written (third (link-to-note index (format "[[#^~a]]" (task-ref-target ref)) link goal (if here? to-path path))))
      (list mark (cdr m) (if (string-prefix? written "[[") written (format "[[~a#^~a]]" (path->string (path-replace-extension (file-name-from-path goal) #"")) (task-ref-target ref))))))

  (define ids-there (filter values (map id-of (outline-items to))))
  (define same-id (findf (lambda (id) (member id ids-there)) its-ids))
  (define to-name (path->string (path-replace-extension (file-name-from-path to-path) #"")))
  (cond
    [same-id (format "there is a task named ^~a in \u201C~a\u201D too. Give one of them another name first" same-id to-name)]
    [clash (format "[~a] is the name of another link in \u201C~a\u201D. Give one of them another name first" (definition-label clash) to-name)]
    [else
     ;; the section as it is to read there: what stays behind is cut out of it, and the edits of links are made
     (define-values (inside-edits outside-edits) (partition (lambda (e) (moved? (first e))) (append label-edits moving-edits after-edits)))
     (define not-needed (filter (lambda (d) (and (eq? (definition-kind d) 'link) (also-there d))) goes))
     (define cut (map range-of (append stay-only (filter inside? not-needed))))
     (define (with-edits a b) (applied (substring text a b) (in-order (for/list ([e (in-list inside-edits)] #:when (and (<= a (first e)) (< (first e) b))) (list (- (first e) a) (- (second e) a) (third e))))))
     (define section
       (let loop ([at from] [cut (sort cut < #:key first)] [parts '()])
         (if (null? cut) (string-append* (reverse (cons (with-edits at end) parts)))
             (loop (second (first cut)) (rest cut) (cons (with-edits at (first (first cut))) parts)))))
     ;; what the workflow of its note says of it stays in force while it is read
     (define left-of-it (string-append (substring text 0 from) section (substring text end)))
     (define answer (move left-of-it from to to-place (for/list ([d (in-list brought)] #:unless (memq d not-needed)) (with-edits (definition-from d) (definition-to d)))))
     (cond
       [(string? answer) answer]
       [else
        (define-values (at words) (apply values answer))
        ;; a link to a heading leads to the first one with its words
        (define notes-links (append (list (cons path links) (cons to-path links-there)) (map (lambda (o) (cons (first o) (third o))) others)))
        (define (headings-led-to pick) (filter (lambda (s) (and s (not (string-prefix? s "^")) (heading-place to-doc s))) (append-map (lambda (n) (map note-link-heading (pick (cdr n) (car n)))) notes-links)))
        (define section-doc (parse section))
        (define twice
          (or (for/first ([s (in-list (headings-led-to into-it))]) s)
              (for/first ([s (in-list (headings-led-to (lambda (links own) (filter (to? to-path own) links))))] #:when (and (>= (heading-place to-doc s) at) (heading-place section-doc s))) s)))
        (cond
          [twice (format "there is a heading \u201C~a\u201D in \u201C~a\u201D already, and a link to one of the two would lead to the other. Rename one first" twice to-name)]
          [else
           ;; what the rest of the note needs is left where it was; what it does not need any more goes from there
           (define kept (sort (map range-of (filter (lambda (d) (and (inside? d) (memq d for-the-rest))) defs)) < #:key first))
           (define section-out
             (let loop ([at from] [kept kept] [out '()])
               (cond [(null? kept) (reverse (if (= at end) out (cons (list at end "") out)))]
                     [else (define k (first kept)) (loop (second k) (rest kept) (if (= at (first k)) out (cons (list at (first k) "") out)))])))
           (define gone (for/list ([d (in-list brought)] #:unless (memq d for-the-rest)) (list (definition-from d) (definition-to d) "")))
           (define left-edits (filter (lambda (e) (not (moved? (first e)))) (append outside-edits staying-edits)))
           (list (in-order (append section-out gone left-edits))
                 (in-order (append to-edits (list (list at at words))))
                 changed-others)])])]))
