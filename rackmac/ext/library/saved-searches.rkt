#lang racket/base
;; Saved searches (docs/TEXT-FIRST-SURFACES-DESIGN.md §3.3, `tfs-saved-searches`): a note a lawyer
;; can read, reorder and sync, "Saved searches.md" in the first Library folder.
;;
;;   # Saved searches
;;
;;   - **Smith matter, open tasks**: `#smith TODO`
;;   - **Due this week**: `due:week`
;;
;; Each list item that starts with bold text followed by a code span is a search: the bold text
;; its name, the code span its query. Anything else in the note is prose and is left alone. Saving
;; a search adds one line; nothing else in the note changes.
;;
;; The query: terms separated by spaces, all of which a note must match.
;;   #smith  or  tag:smith
;;                         notes tagged smith (a #tag in the text, or tags: in front matter)
;;   folder:Clients  or  folder:"Smith Matter"
;;                         notes in a folder whose path has that in it (any case)
;;   TODO  or  is:open     notes with an open task;  DONE  or  is:done: with a done one
;;   due:today  due:tomorrow  due:week  due:month  due:overdue  due:2026-11-01
;;   due:2026-11-01..2026-11-30
;;                         notes with an open task due then (week: the next seven days, from today)
;;   "a phrase", or words  notes whose text has them (the Library index's full-text search); a phrase
;;                         needs its words together, in that order
;; The parsing is pure; running a query asks the Library index (rackmac/library/index.rkt).
(require racket/class racket/gui/base racket/list racket/string racket/file racket/date
         "../../patch.rkt" "../../text-first.rkt" "../../command.rkt" "../../editor.rkt" "../../picker.rkt" "../../platform.rkt"
         "index.rkt" "folders.rkt")
(provide (struct-out saved-search) parse-saved-searches saved-search-edits
         parse-query (struct-out query-term) query-problem
         run-query saved-searches-path saved-searches-header saved-search-now
         saved-search-rows saved-search-result-rows)

;; ---- the note (pure) --------------------------------------------------------------------------

;; name, query: the strings. start/end: the item's line (end before its newline).
;; query-start/query-end: the query inside the backticks.
(struct saved-search (name query start end query-start query-end) #:transparent)

(define item-rx #px"^[ \t]*[-*+][ \t]+\\*\\*([^*\n]+)\\*\\*[ \t]*:?[ \t]*`([^`\n]*)`")

(define (parse-saved-searches text)
  (let loop ([pos 0] [acc '()])
    (cond
      [(> pos (string-length text)) (reverse acc)]
      [else
       (define nl (or (for/first ([i (in-range pos (string-length text))] #:when (char=? (string-ref text i) #\newline)) i)
                      (string-length text)))
       (define line (substring text pos nl))
       (define m (regexp-match-positions item-rx line))
       (define acc*
         (if m
             (cons (saved-search (string-trim (substring line (car (cadr m)) (cdr (cadr m))))
                                 (substring line (car (caddr m)) (cdr (caddr m)))
                                 pos nl (+ pos (car (caddr m))) (+ pos (cdr (caddr m))))
                   acc)
             acc))
       (loop (add1 nl) acc*)])))

(define saved-searches-header "# Saved searches\n\nEach line like the ones below is a search: a name in bold, then the search in backticks.\n\n")

(define (item-line name query) (format "- **~a**: `~a`" name query))

;; Adds name's search: its query replaced when a search of that name exists, else a new line after
;; the last search (or at the end, after the header when the note is empty).
(define (saved-search-edits text name query)
  (define ss (parse-saved-searches text))
  (define same (findf (lambda (s) (string=? (string-foldcase (saved-search-name s)) (string-foldcase name))) ss))
  (cond
    [same (if (string=? (saved-search-query same) query)
              '()
              (list (edit (saved-search-query-start same) (saved-search-query-end same) query)))]
    [(pair? ss) (let ([at (saved-search-end (last ss))]) (list (edit at at (string-append "\n" (item-line name query)))))]
    [(string=? (string-trim text) "")
     (list (edit 0 (string-length text) (string-append saved-searches-header (item-line name query) "\n")))]
    [else (let ([n (string-length text)])
            (list (edit n n (string-append (if (string-suffix? text "\n") "" "\n") (item-line name query) "\n"))))]))

;; ---- the query (pure) -------------------------------------------------------------------------

;; kind: 'tag (value: the tag), 'folder (value: part of a folder's path), 'state ('open or 'done), 'due (value: (cons from to), date strings,
;; either #f), or 'text (value: the words). problem: #f, or why the term is not understood.
(struct query-term (kind value) #:transparent)

;; now: seconds, for due:'s relative dates.
(define (parse-query q [now (current-seconds)])
  (for/list ([tok (in-list (tokens q))])
    (cond
      [(and (> (string-length tok) 1) (char=? (string-ref tok 0) #\#)) (query-term 'tag (substring tok 1))]
      [(regexp-match #rx"^tag:#?(.+)$" tok) => (lambda (m) (query-term 'tag (cadr m)))]
      [(regexp-match #rx"^folder:(.+)$" tok) => (lambda (m) (query-term 'folder (string-trim (cadr m) "\"")))]
      [(member tok '("TODO" "is:open")) (query-term 'state 'open)]
      [(member tok '("DONE" "is:done")) (query-term 'state 'done)]
      [(regexp-match #rx"^due:(.*)$" tok) => (lambda (m) (query-term 'due (due-range (cadr m) now)))]
      [else (query-term 'text (string-trim tok "\""))])))

;; Words, with "quoted phrases" kept whole.
(define (tokens q) (regexp-match* #px"\\S*\"[^\"]*\"|\\S+" q))

(define (day now n) (parameterize ([date-display-format 'iso-8601])
                      (date->string (seconds->date (+ now (* n 86400))))))
(define (iso? s) (regexp-match? #px"^\\d{4}-\\d{2}-\\d{2}$" s))

;; (cons from to), or #f for a due: Rackmac does not understand.
(define (due-range s now)
  (case s
    [("today") (cons (day now 0) (day now 0))]
    [("tomorrow") (cons (day now 1) (day now 1))]
    [("week") (cons (day now 0) (day now 6))]
    [("month") (cons (day now 0) (day now 30))]
    [("overdue") (cons #f (day now -1))]
    [else
     (cond
       [(iso? s) (cons s s)]
       [(regexp-match #px"^(\\d{4}-\\d{2}-\\d{2})\\.\\.(\\d{4}-\\d{2}-\\d{2})$" s) => (lambda (m) (cons (cadr m) (caddr m)))]
       [else #f])]))

;; The first term Rackmac does not understand, as a sentence, or #f.
(define (query-problem q)
  (for/or ([t (in-list (parse-query q))])
    (and (eq? (query-term-kind t) 'due) (not (query-term-value t))
         "after due: comes today, tomorrow, week, month, overdue, a date like 2026-11-01, or two dates with .. between")))

;; ---- running a query ----------------------------------------------------------------------------

(define saved-search-now (make-parameter current-seconds))

;; The paths of the notes that match every term, sorted (#:ranked? #t: best match for the first
;; word or phrase first; the terms other than words come after them, so they never lead). A query with a term Rackmac does not
;; understand matches nothing.
(define (run-query q #:index [idx (current-library-index)] #:ranked? [ranked? #f])
  (define terms (parse-query q ((saved-search-now))))
  (define texts (filter (lambda (t) (eq? (query-term-kind t) 'text)) terms))
  (define filter-sets
    (for/list ([t (in-list terms)] #:unless (eq? (query-term-kind t) 'text))
       (case (query-term-kind t)
         [(tag) (map index-note-path (library-index-notes-with-tag (query-term-value t) #:index idx))]
         [(folder) (define want (string-foldcase (query-term-value t)))
                   (for/list ([n (in-list (library-index-notes #:index idx))]
                              #:when (let-values ([(dir name d?) (split-path (index-note-path n))])
                                       (and (path? dir) (string-contains? (string-foldcase (path->string dir)) want))))
                     (index-note-path n))]
         [(state) (map index-task-path (library-index-tasks #:state (query-term-value t) #:index idx))]
         [(due) (define r (query-term-value t))
                (if r
                    (map index-task-path (library-index-tasks #:state 'open #:due-from (car r) #:due-to (cdr r)
                                                              #:due? #t #:index idx))
                    '())])))
  ;; (no small limit: a word common to every note must still meet a `tag:` that narrows it)
  ;; each word, and each "quoted phrase" (words together, in order), is a term of its own
  (define text-sets
    (for/list ([t (in-list texts)])
      (define v (query-term-value t))
      (library-index-search-paths v #:limit 50000 #:phrase? (and (string-contains? v " ") #t) #:index idx)))
  (define sets (if ranked? (append text-sets filter-sets) (append filter-sets text-sets)))
  ;; the note of searches is in the Library too, and holds every query's words and tags: never a result
  (define (own-note? p) (equal? (path->string (file-name-from-path* p)) "Saved searches.md"))
  ;; `member` over a list would be quadratic over thousands of notes: each set is hashed
  (define (hashed s) (for/hash ([p (in-list s)]) (values p #t)))
  (define found
    (if (null? sets)
        '()
        (filter (lambda (p) (not (own-note? p)))
                (remove-duplicates
                 (for/fold ([acc (car sets)]) ([s (in-list (cdr sets))])
                   (define h (hashed s))
                   (filter (lambda (p) (hash-ref h p #f)) acc))))))
  ;; ranked? keeps the order of the first set, which is the best match first when it is the words'
  (if (and ranked? (pair? texts)) found (sort found string<?)))

;; ---- the note in the Library, and the commands ---------------------------------------------------

;; "Saved searches.md" in the first Library folder, or in the config folder when there is none.
(define (saved-searches-path)
  (define folders (library-folder-paths))
  (build-path (if (pair? folders) (car folders) (config-dir)) "Saved searches.md"))

;; ---- Saved Searches…: two arguments (docs/COMMAND-ARGS-DESIGN.md) -------------------------------
;; The search, by name; then one of the notes it matches, listed from that earlier answer. Rows are
;; read fresh each time the command asks, so an edit to the note shows up the next time.

(define (file-name-from-path* p) (let-values ([(base name dir?) (split-path p)]) name))

(define (note-text) (or (text-first-read (saved-searches-path)) ""))

(define (saved-search-named name)
  (findf (lambda (s) (equal? (saved-search-name s) name)) (parse-saved-searches (note-text))))

;; (name query name): the query is the row's detail.
(define (saved-search-rows)
  (for/list ([s (in-list (parse-saved-searches (note-text)))])
    (list (saved-search-name s) (saved-search-query s) (saved-search-name s))))

;; The notes the search chosen first matches: (file name, folder, path).
(define (saved-search-result-rows)
  (define s (saved-search-named (earlier-answer 0)))
  (define q (and s (saved-search-query s)))
  (if (or (not q) (query-problem q))
      '()
      (for/list ([p (in-list (run-query q))])
        (define-values (dir name _) (split-path p))
        (list (path->string name) (if (path? dir) (path->string dir) "") (path->string p)))))

;; Why the second list is empty: the query's problem, or that nothing matches.
(define (no-results-message)
  (define name (earlier-answer 0))
  (define s (saved-search-named name))
  (define why (and s (query-problem (saved-search-query s))))
  (if why (format "~a: ~a" name why) (format "No notes match “~a”." name)))

(define-command (saved-searches
                 [name (ask-choice "Saved search" saved-search-rows #:describe "a saved search"
                                   #:detail-heading "Search"
                                   #:empty "No saved searches yet. Choose Save Search… to add one.")]
                 [note (ask-choice "Note" saved-search-result-rows #:describe "a matching note"
                                   #:detail-heading "Where" #:empty no-results-message)])
  #:aliases ("saved search" "run saved search" "searches" "smart folder")
  #:help "Run one of the searches in your Saved searches note."
  #:title "Saved Searches…" #:menu #f
  (set-current-buffer! (open-file! (string->path note))))

(define-command (save-search
                 [query (ask-text "Search, for example #smith TODO or due:week" #:describe "a search")]
                 [name (ask-text "Name" #:describe "a name")])
  #:aliases ("add saved search" "new saved search")
  #:help "Add a search to your Saved searches note."
  #:title "Save Search…" #:menu #f
  (define q (string-trim query))
  (define n (string-trim name))
  (unless (or (string=? q "") (string=? n ""))       ; a blank search or name saves nothing
    (define why (query-problem q))
    (cond
      [why (message "~a" why)]
      [else
       (define path (saved-searches-path))
       (define text (note-text))
       (define es (saved-search-edits text n q))
       (unless (null? es)
         (make-directory* (let-values ([(base dir-name dir?) (split-path path)]) base))
         (text-first-write! path (apply-edits text es) es))
       (message "Saved “~a”." n)])))

(define-command (edit-saved-searches)
  #:aliases ("open saved searches")
  #:help "Open your Saved searches note, to reorder, rename or remove searches."
  #:title "Edit Saved Searches" #:menu #f
  (define path (saved-searches-path))
  (unless (file-exists? path)
    (make-directory* (let-values ([(base name dir?) (split-path path)]) base))
    (call-with-output-file path (lambda (o) (write-string saved-searches-header o))))
  (set-current-buffer! (open-file! path)))
