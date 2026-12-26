#lang racket/base
;; What views ask about (view-query.rkt): the tasks and the sections of a note, and the note itself, as records. Read from its text by docs/OUTLINE-FORMAT.md.
(require racket/contract/base racket/list racket/string
         (only-in "../rackmac-markdown/main.rkt" document-children front-matter? front-matter-fields parse-document all-extensions) "../rackmac-markdown/outline.rkt"
         (only-in "../rackmac-sheets/kinds.rkt" written-number) (only-in "expression.rkt" iso->number) "habits.rkt" "view-query.rkt")
(provide
 (contract-out
  ;; What is known of a note's text, which stays while the text is the same: its items and its front matter.
  [struct read-note ([items (listof outline-item?)] [front list?])]
  [note-read (-> string? read-note?)]
  ;; title, folder: as people see them. modified: a day, or #f. waits: from one of the items, the names of what it waits for. source: is given what a record is
  ;; of, an outline-item or #f for the note itself, for the record's source.
  ;; log: of the activity log, by log-entries.
  [note-records (->* (read-note? #:title string? #:folder string? #:modified (or/c #f string?) #:today string? #:waits (-> outline-item? (listof string?)) #:source (-> (or/c #f outline-item?) any/c))
                     (#:log hash?) (listof record?))]))

(struct read-note (items front))
(define (note-read text)
  (define front
    (if (regexp-match? #rx"^\uFEFF?---" text)
        (or (for/or ([b (in-list (document-children (parse-document (first-part text) #:extensions all-extensions)))]) (and (front-matter? b) (front-matter-fields b))) '())
        '()))
  (read-note (outline-items text) front))
;; Front matter ends at the second line of ---.
(define (first-part text) (let ([m (regexp-match-positions #px"^.*?\n(?:---|[.]{3})[ \t]*(?:\r?\n|$)" text)]) (if m (substring text 0 (cdar m)) text)))

;; Of front matter and of braces: a day, a number, a list of words, or the words.
(define (value-of v)
  (cond [(list? v) (map (lambda (x) (string-trim (format "~a" x))) v)]
        [(not (string? v)) (format "~a" v)]
        [(parse-date (string-trim v)) (as-day (string-trim v))]
        [(member (string-downcase (string-trim v)) '("yes" "true")) #t]
        [(member (string-downcase (string-trim v)) '("no" "false" "")) #f]
        [else (or (written-number v) (string-trim v))]))
(define (as-day s) (and s (day (iso->number s))))
(define (tags-of v) (map (lambda (t) (regexp-replace #rx"^#" t "")) (cond [(list? v) (map (lambda (x) (format "~a" x)) v)] [(string? v) (string-split v #px"[,\\s]+")] [else '()])))

(define (note-records n #:title title #:folder folder #:modified modified #:today now #:waits waits #:source source #:log [log (hash)])
  (define items (read-note-items n))
  (define (kind-of i) (item-line-kind (outline-item-item i) (outline-item-workflow i)))
  (define tasks (filter kind-of items))
  (define (own i name) (item-line-field-value (outline-item-item i) name))
  (define (overdue? i) (and (memq (kind-of i) '(open in-progress)) (own i 'due) (string<? (own i 'due) now)))
  (define (left? i) (and (memq (kind-of i) '(open in-progress)) #t))
  (define (hours i) (let ([e (own i 'estimate)]) (and e (/ (duration-minutes e) 60))))
  (define (rolled-up its)
    (hash "open tasks" (count left? its) "done tasks" (count (lambda (i) (eq? (kind-of i) 'done)) its) "overdue tasks" (count overdue? its)
          "estimate" (for/sum ([i (in-list its)] #:when (left? i)) (or (hours i) 0))))
  (define (with-braces fields i)
    (define b (item-line-braces (outline-item-item i)))
    (for/fold ([fields fields]) ([p (in-list (if b (braces-pairs b) '()))] #:unless (hash-has-key? fields (string-downcase (car p)))) (hash-set fields (string-downcase (car p)) (value-of (cdr p)))))
  (define (people-of i) (remove-duplicates (append (map person-name (map field-value (item-line-fields-named (outline-item-item i) 'person))) (map person-name (outline-item-people i)))))
  (define (all-tags i) (remove-duplicates (append (map field-value (item-line-fields-named (outline-item-item i) 'tag)) (outline-item-tags i))))

  (define front (for/hash ([p (in-list (read-note-front n))]) (values (string-downcase (car p)) (if (member (string-downcase (car p)) '("tags")) (tags-of (cdr p)) (value-of (cdr p))))))
  (define note-fields
    (for/fold ([all (hash-set* (hash-remove front "tags") "tag" (hash-ref front "tags" '()))]) ([(k v) (in-hash (hash-set* (rolled-up tasks) "title" title "folder" folder "modified" (as-day modified)))])
      (hash-set all k v)))
  (define of-note (for/hash ([(k v) (in-hash note-fields)]) (values (string-append "note." k) v)))

  (define (task-record i)
    (define l (outline-item-item i))
    (define kind (kind-of i))
    (define waiting (if (left? i) (waits i) '()))
    (define sections (outline-item-sections i))
    (define fields
      (for/fold ([all of-note])
                ([(k v) (in-hash
                         (hash "title" (item-line-title-text l) "note" title "folder" folder "heading" (and (pair? sections) (last sections))
                               "state" (case kind [(in-progress) "in progress"] [else (symbol->string kind)]) "keyword" (item-line-keyword l)
                               "open" (eq? kind 'open) "in progress" (eq? kind 'in-progress) "done" (eq? kind 'done) "cancelled" (eq? kind 'cancelled)
                               "overdue" (and (overdue? i) #t) "blocked" (pair? waiting) "ready" (and (left? i) (null? waiting) (let ([s (own i 'start)]) (or (not s) (string<=? s now))))
                               "waits for" (and (pair? waiting) waiting)
                               "due" (as-day (own i 'due)) "start" (as-day (own i 'start)) "on" (as-day (own i 'on)) "at" (own i 'at) "closed" (as-day (own i 'done)) "created" (as-day (own i 'created))
                               "every" (let ([f (item-line-field l 'every)]) (and f (string-trim (regexp-replace #px"^\\s*every\\s+" (field-raw f) "")))) "estimate" (hours i)
                               "done days" (and (own i 'every) (days-done log title #:title (item-line-title-text l) #:id (own i 'id) #:words (cons "DONE" (workflow-done (outline-item-workflow i)))))
                               "priority" (let ([p (own i 'priority)]) (and p (symbol->string p))) "tag" (all-tags i) "person" (people-of i) "id" (own i 'id)))])
        (hash-set all k v)))
    (record 'task (with-braces fields i) (own i 'id) (source i)))

  (define (section-record i below)
    (define l (outline-item-item i))
    (define its (filter kind-of below))
    (define fields
      (for/fold ([all of-note]) ([(k v) (in-hash (hash-set* (rolled-up its) "title" (item-line-title-text l) "note" title "folder" folder "level" (item-line-level l) "tag" (all-tags i) "person" (people-of i)))])
        (hash-set all k v)))
    (record 'section (with-braces fields i) (own i 'id) (source i)))
  (define sections
    (let loop ([left items])
      (cond [(null? left) '()]
            [(eq? 'heading (item-line-form (outline-item-item (first left))))
             (define level (item-line-level (outline-item-item (first left))))
             (define below (takef (rest left) (lambda (i) (let ([l (outline-item-item i)]) (not (and (eq? (item-line-form l) 'heading) (<= (item-line-level l) level)))))))
             (cons (section-record (first left) below) (loop (rest left)))]
            [else (loop (rest left))])))
  (append (list (record 'note note-fields #f (source #f))) sections (map task-record tasks)))
(define (person-name p) (regexp-replace* #rx"^@|\\[\\[|\\]\\]" (format "~a" p) ""))
