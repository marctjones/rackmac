#lang racket/base
;; Two panels about all the notes in the folders that the person added: what a search found (rackmac #898), and what links to the note in front. Each has the
;; notes as rows, with the lines in question below them.
(require racket/contract/base racket/list racket/path racket/set racket/string
         (only-in "../rally/rally/main.rkt" ask-choice call-soon choose-file signal signal-peek signal-ref signal-set!)
         (only-in "../rally/rally/documents.rkt" document-set-ids document-set-ref document-title)
         (only-in "../rally/rally/editor.rkt" rope->string search-matches selection-single string->rope text-search)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-facts) (only-in "../rackmac-kernel/part/text.rkt" document? document-text)
         (prefix-in md: (only-in "../rackmac-markdown/main.rkt" all-extensions parse-document)) (only-in "../rackmac-markdown/headings.rkt" doc-heading-text document-headings slug)
         (only-in "../rackmac-markdown/outline.rkt" item-line-field-value item-line-kind outline-item-item outline-item-workflow outline-tasks)
         (only-in "document-pane.rkt" searched-in show-place!) "entries.rkt" "files.rkt" "folder-texts.rkt" "folders.rkt" "jumps.rkt" "keys.rkt" "menus.rkt" (only-in "note-changes.rkt" note-change note-change-before note-change-edits note-change-path replace-in-notes!) "note-links.rkt" "note-query.rkt" "note-tags.rkt" "note-texts.rkt" "panel.rkt" "panels.rkt" "workspace.rkt")
(provide search-notes search-open-tabs open-tab-place search-folder replace-in-all-notes replace-what-was-found find-lost-links open-note-place
         (contract-out
          ;; Where the words are in a text, as (cons from to) in order; '() unless all of them are in it, or in `also`. Capitals do not count.
          [places-of (->* (string? (listof string?)) (string?) (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))]))

;; ---- a place in a note ----------------------------------------------------------------------------------

(struct note-place (where line from to)       ; where: a grant to read the file, or the view of a document without one. line: as it shows
  #:transparent
  #:methods gen:presentable [(define (present-text p) (note-place-line p)) (define (present-title p) (note-place-line p))])
(define-presentation-type note-place
  #:contract (lambda (v) (and (note-place? v) (let ([w (note-place-where v)]) (or (not (grant? w)) (grant-live? w))))) #:noun "place in a note" #:default 'open-note-place
  #:doc "A line of a note in one of the person's folders, or of another text that was searched.")
(define (path-of file) (string->path (cadr (grant-request file))))
(define (name-of path) (path->string (path-replace-extension (file-name-from-path path) #"")))

(define-command (open-note-place [place note-place-type #:from-subject])
  #:title "Go to This Place" #:help "Opens the note, with the place chosen in it." #:repeatable? #f
  (let ([where (note-place-where place)])
    (when (and (grant? where) (not (file-facts where))) (raise-user-error (format "\u201C~a\u201D is not there any more." (name-of (path-of where)))))
    (unless (or (grant? where) (view-record (signal-peek workspace-signal) where)) (raise-user-error "This tab was closed."))
    (leaving!)
    (call-soon (lambda ()
                 (define view (if (grant? where) (open-file! (path-of where)) where))
                 (define record (and view (view-record (signal-peek workspace-signal) view)))
                 (when (and record (not (grant? where))) (show-view! view))
                 (when (and record (document? (document-record-value record)))
                   ;; the note may have changed since: the line is looked for again
                   (define text (rope->string (document-text (document-record-value record))))
                   (define-values (from to) (values (note-place-from place) (note-place-to place)))
                   (define line (note-place-line place))
                   (define there? (and (<= to (string-length text)) (let-values ([(a b) (line-round text from)]) (string=? (shown-line text a b from) line))))
                   (when there? (update-view! view #:selection (selection-single from to))))))))

;; What a view of its own shows, such as a cell. place: what that view takes to go there (searched-places in document-pane.rkt).
(struct tab-place (view line place)
  #:methods gen:presentable [(define (present-text p) (tab-place-line p)) (define (present-title p) (tab-place-line p))])
(define-presentation-type tab-place
  #:contract tab-place? #:noun "place in an open file" #:default 'open-tab-place
  #:doc "A cell or a slide of an open file, which was searched.")
(define-command (open-tab-place [place tab-place-type #:from-subject])
  #:title "Go to This Place" #:help "Shows the open file at this place." #:repeatable? #f
  (let ([view (tab-place-view place)])
    (define (there?) (view-record (signal-peek workspace-signal) view))
    (unless (there?) (raise-user-error "This tab was closed."))
    (leaving!)
    (call-soon (lambda () (when (there?) (show-view! view) (show-place! view (tab-place-place place)))))))

(define (line-round text at)
  (define start (let loop ([i at]) (if (or (zero? i) (char=? (string-ref text (sub1 i)) #\newline)) i (loop (sub1 i)))))
  (define end (let loop ([i at]) (if (or (= i (string-length text)) (memv (string-ref text i) '(#\newline #\return))) i (loop (add1 i)))))
  (values start end))
;; A long line is cut near the place.
(define (shown-line text start end at)
  (define from (if (> (- at start) 40) (- at 30) start))
  (define to (min end (+ from 120)))
  (string-append (if (> from start) "\u2026" "") (string-normalize-spaces (substring text from to)) (if (< to end) "\u2026" "")))

;; The rows for a note: each line that has one of the places, with the first of them in it.
(define most-lines 8)
(define (note-row n places) (text-row (note-text-file n) (note-text-file n) (path->string (note-text-path n)) (name-of (note-text-path n)) (note-text-text n) places))
;; value: what the row of the text itself stands for, or #f.
(define (text-row where value key name text places #:most [most most-lines])
  (define lines (for/list ([l (in-list (lines-with text places))]) (note-place where (first l) (second l) (third l))))
  (places-row value key name (for/list ([p (in-list (up-to most lines))]) (panel-item (note-place-from p) (list (note-place-line p)) p '() #f)) (length lines)))
;; Each line that has a place, as it shows, with the first place in it.
(define (lines-with text places)
  (let loop ([places places] [past -1] [found '()])
    (cond [(null? places) (reverse found)]
          [(<= (car (first places)) past) (loop (rest places) past found)]
          [else (define-values (from to) (values (car (first places)) (cdr (first places))))
                (define-values (start end) (line-round text from))
                (loop (rest places) end (cons (list (shown-line text start end from) from (min to end)) found))])))
(define (up-to n l) (take l (min n (length l))))
;; shown: the rows of the first places, of so many.
(define (places-row value key name shown count)
  (define more (- count (length shown)))
  (panel-item key (list name) value
              (append shown
                      (if (positive? more) (list (said 'more (format "and ~a more" more))) '()))
              #t))
(define (said key words) (panel-item key (list words) words '() #f))
(define (type-of v) (cond [(grant? v) 'note-file] [(note-place? v) 'note-place] [(tab-place? v) 'tab-place] [(replacing? v) 'replacing] [else #f]))

;; ---- the search -----------------------------------------------------------------------------------------

;; The same matcher Find uses in a document: capitals do not count, and the words are not a pattern.
(define (places-in text word) (search-matches (text-search word) (string->rope text)))
(define (places-of text words [also ""])
  (define found (for/list ([w (in-list words)]) (places-in text w)))
  (if (for/and ([f (in-list found)] [w (in-list words)]) (or (pair? f) (pair? (places-in also w))))
      (sort (append* found) (lambda (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (> (cdr a) (cdr b))))))
      '()))
;; The words that were typed; those "in quotes" stay together.
(define (words-in typed)
  (remove-duplicates (for*/list ([m (in-list (regexp-match* #px"\"([^\"]+)\"|([^\\s\"]+)" (string-normalize-nfc typed) #:match-select rest))] [w (in-value (or (first m) (second m)))]
                                 #:unless (string=? (string-trim w) ""))
                       w)))

(define (not-looked-at files)
  (define n (length files))
  (if (zero? n) '() (list (said 'left-out (format "~a not looked at: too large, or only in the cloud" (if (= n 1) "1 note was" (format "~a notes were" n)))))))
(define most-notes 300)
(define found (signal '() #:equal? eq?))
(define last-search "")
(define asked 0)
(define (has-tag? text tag) (for/or ([t (in-list (tags-in text))]) (string-ci=? t tag)))
(define (in-folder? path folder)
  (define want (string-foldcase folder))
  (string-contains? (string-foldcase (path->string path)) want))
(define (due-in? text range)
  (define from (car range))
  (define to (cdr range))
  (for/or ([task (in-list (outline-tasks text))]
           #:when (memq (item-line-kind (outline-item-item task) (outline-item-workflow task)) '(open in-progress)))
    (define day (item-line-field-value (outline-item-item task) 'due))
    (and (string? day) (or (not from) (not (string<? day from))) (or (not to) (not (string<? to day))))))
(define (fits? n q)
  (define text (note-text-text n))
  (define path (note-text-path n))
  (and (andmap (lambda (tag) (has-tag? text tag)) (query-tags q))
       (andmap (lambda (folder) (in-folder? path folder)) (query-folders q))
       (or (not (query-due q)) (due-in? text (query-due q)))))
(define (asked-of q)
  (string-join (append (query-words q) (map (lambda (t) (string-append "tag:" t)) (query-tags q))
                       (map (lambda (f) (string-append "folder:" f)) (query-folders q))
                       (if (query-due q) (list "due") '()))
               " + "))
(define (search! typed)
  (define q (read-query typed))
  (define words (query-words q))
  (set! last-search typed)
  (define (rows-for notes left-out)
    (define hits
      (for*/list ([n (in-list notes)] #:when (fits? n q)
                  [name (in-value (name-of (note-text-path n)))]
                  [places (in-value (if (null? words) '() (places-of (note-text-text n) words name)))]
                  [named? (in-value (and (pair? words) (pair? (places-of name words))))]
                  #:when (or (null? words) named? (pair? places)))
        (cons (if named? 0 1) (lambda () (note-row n places)))))
    (define in-order (map cdr (sort hits < #:key car)))        ; first those whose name says it
    (define n (length in-order))
    (define what (asked-of q))
    (append (list (said 'said (string-append (case n [(0) "No note has"] [(1) "1 note has"] [else (format "~a notes have" n)]) " " what
                                             (if (> n most-notes) (format ". The first ~a:" most-notes) ""))))
            (for/list ([row (in-list in-order)] [_ (in-range most-notes)]) (row))
            (not-looked-at left-out)))
  (look! rows-for))
;; Shows what rows-for makes of all notes.
(define (look! rows-for)
  (define this (start-looking!))
  (call-with-notes!
   (lambda (files) (with-note-texts! files rows-for (lambda (rows) (show! this rows))))))
;; Gives the number of this search, which show! takes: what an earlier one finds is no longer shown.
(define (start-looking!)
  (set! asked (add1 asked))
  (define this asked)
  (signal-set! found (list (said 'looking "Looking\u2026")))
  (define w (signal-peek workspace-signal))
  (unless (panel-in-front? (shown-layout w) 'note-search) (run-from-window! (active-view w) 'show-panel 'note-search))
  (when searched (revoke-grant! searched) (set! searched #f))
  this)
(define (show! this rows) (when (= this asked) (signal-set! found rows)))
(define searched #f)             ; the grant for the folder that was searched, until the next search

(define no-folder "There is no folder of notes yet. Choose File > Add Notes Folder.")
(define-command (search-notes [words string-type #:prompt "Search all notes for" #:default (lambda (_ctx) last-search)])
  #:title "&Search All Notes\u2026" #:help "Looks for words in every note of your notes folders. Notes that have all of them are listed; words \"in quotes\" stay together. tag:, folder: and due: narrow the notes."
  (cond [(not (any-notes-folder?)) (raise-user-error no-folder)]
        [(query-problem words) => raise-user-error]
        [(query-empty? (read-query words)) (raise-user-error "Type a word to look for.")]
        [else (call-soon (lambda () (search! words)))]))

;; ---- in other texts -------------------------------------------------------------------------------------

(define (rows-said rows more? one many words)
  (define n (length rows))
  (cons (said 'said (string-append (cond [more? (format "More than ~a ~a have" n many)] [(zero? n) (format "No ~a has" one)] [(= n 1) (format "1 ~a has" one)] [else (format "~a ~a have" n many)])
                                   " " (string-join words " + ")))
        rows))

(define-command (search-open-tabs [words string-type #:prompt "Search the open tabs for" #:default (lambda (_ctx) last-search)])
  #:title "Search Open Ta&bs\u2026" #:help "Looks for words in every file that is open, saved or not: notes, documents, tables and slides. Words \"in quotes\" stay together."
  (cond [(null? (words-in words)) (raise-user-error "Type a word to look for.")]
        [else (call-soon (lambda () (set! last-search words) (search-tabs! (words-in words))))]))
(define (search-tabs! words)
  (define this (start-looking!))
  (define w (signal-peek workspace-signal))
  (define tabs
    (for*/list ([view (in-list (signal-peek (document-set-ids files)))] [record (in-value (view-record w view))] #:when record)
      (list view (signal-peek (document-title (document-set-ref files view))) record (searched-in w view))))
  (void
   (spawn-task #:name 'search-open-tabs
     (lambda (_w)
       (define rows (for/list ([t (in-list tabs)] #:when (= this asked)) (apply tab-row words t)))
       (define unread (count (lambda (r) (eq? r 'unread)) rows))
       (define all (append (rows-said (filter panel-item? rows) #f "open file" "open files" words)
                           (if (zero? unread) '() (list (said 'left-out (format "~a not read yet, or cannot be read" (if (= unread 1) "1 open file was" (format "~a open files were" unread))))))))
       (call-soon (lambda () (show! this all)))))))
;; The row of an open file that has all the words, #f for one that does not, or 'unread. look-through: an entry of searched-places, or #f for a text.
(define (tab-row words view name record look-through)
  (define value (document-record-value record))
  (cond
    [look-through
     (define-values (missing shown found) (values (filter (lambda (word) (null? (places-of name (list word)))) words) '() 0))
     (define named? (null? missing))
     (define (look! place its-name text)
       (define its (for/list ([word (in-list words)]) (cons word (places-of text (list word)))))
       (define lines (lines-with text (sort (append-map cdr its) < #:key car)))
       (unless (null? lines)
         (set! missing (filter (lambda (word) (null? (cdr (assoc word its)))) missing))
         (for ([l (in-list lines)])
           (when (< found most-lines)
             (define line (string-append its-name ": " (first l)))
             (set! shown (cons (panel-item found (list line) (tab-place view line place) '() #f) shown)))
           (set! found (add1 found)))))
     (define read?
       (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: ~a was not searched: ~a" name (exn-message e)) #f)])
         (look-through record look!)))
     (cond [(or named? (and read? (null? missing) (positive? found))) (places-row #f view name (reverse shown) found)]
           [read? #f]
           [else 'unread])]
    [(document? value)
     (define text (rope->string (document-text value)))
     (define places (places-of text words name))
     (and (or (pair? places) (pair? (places-of name words))) (text-row view #f view name text places))]
    [else #f]))

;; List All in Find, which has found the places already.
(define most-listed 1000)
(define-presentation-type text-places
  #:contract (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))
  #:noun "places in a text" #:parent #f #:examples (list '((0 . 1))) #:doc "Where something is in a text: from and to of each.")
(define-command (list-found [words string-type] [places text-places-type])
  #:title "List What Was Found" #:help "Lists the lines of this document that have what Find looks for." #:repeatable? #f
  #:applies (lambda (ctx) (document? (context-value ctx)))
  (let ([view (context-view ctx)] [text (rope->string (document-text (context-value ctx)))])
    (call-soon
     (lambda ()
       (define this (start-looking!))
       (define here (filter (lambda (p) (<= (car p) (cdr p) (string-length text))) places))
       (define name (signal-peek (document-title (document-set-ref files view))))
       (show! this (cons (said 'said (format "~a for ~a" (counted (length here) "place") words))
                         (if (null? here) '() (list (text-row view #f view name text here #:most most-listed)))))))))

(define-command (search-folder [words string-type #:prompt "Search a folder for" #:default (lambda (_ctx) last-search)])
  #:title "Search a Fo&lder\u2026" #:repeatable? #f
  #:help "Looks for words in every text of a folder you pick, and of the folders in it, but not in .git, compiled or node_modules. Words \"in quotes\" stay together."
  (cond [(null? (words-in words)) (raise-user-error "Type a word to look for.")]
        [else (call-soon (lambda ()
                           (choose-file #f 'folder (lambda (paths) (when paths (set! last-search words) (search-in-folder! (first paths) (words-in words))))
                                        #:title "Choose a Folder to Search")))]))
(define (search-in-folder! path words)
  (define this (start-looking!))
  (define name (path->string (simple-form-path path)))
  (define folder (make-grant (list 'folder (string->immutable-string name) 'read)))
  (set! searched folder)
  (define open (open-texts))
  (void
   (spawn-task #:name 'search-folder
     (lambda (_w)
       (define rows '())
       (define (enough?) (= (length rows) most-notes))
       (define more? #f)
       (define (look-at! file text)
         (define its (path-of file))
         (define way (path->string (find-relative-path name its)))
         (define now (cond [(hash-ref open its #f) => rope->string] [else text]))
         (define places (places-of now words way))
         (when (or (pair? places) (pair? (places-of way words)))
           (if (enough?) (set! more? #t) (set! rows (cons (text-row file #f way way now places) rows)))))
       (define left? (for-each-text folder (lambda () (and (= this asked) (not more?))) look-at!))
       (define all (append (rows-said (reverse rows) more? "file" "files" words)
                           (if left? (list (said 'left-out "There are more files than Rackmac looks at. Pick a folder in this one.")) '())))
       (call-soon (lambda () (show! this all)))))))

;; ---- replacing ------------------------------------------------------------------------------------------

;; What Replace in All Notes found. Nothing is written until this is chosen, which is the first row above all the places. changes: with the text that each
;; note had, and a note that has another one by then is left alone (note-changes.rkt).
(struct replacing (from to places changes)
  #:transparent
  #:methods gen:presentable
  [(define (present-title r) (format "Replace ~a in ~a\u2026" (counted (replacing-places r) "place") (counted (length (replacing-changes r)) "note")))
   (define (present-text r) (present-title r))])
(define-presentation-type replacing
  #:contract replacing? #:noun "words to replace" #:default 'replace-what-was-found
  #:doc "Places in the person's notes where words would be replaced.")
(define (counted n what) (format "~a ~a~a" n what (if (= n 1) "" "s")))

;; As they are typed, capitals too: what is replaced in many notes at once should be no surprise.
(define (offer-to-replace! from to)
  (define exactly (regexp (regexp-quote from)))
  (look! (lambda (notes left-out)
           (define hits
             (for*/list ([n (in-list notes)] [places (in-value (regexp-match-positions* exactly (note-text-text n)))] #:when (pair? places))
               (cons n places)))
           (append
            (cond
              [(null? hits) (list (said 'said (string-append "No note has \u201C" from "\u201D")))]
              [else
               (define changes
                 (for/list ([h (in-list hits)])
                   (note-change (note-text-path (car h)) (note-text-text (car h)) (for/list ([p (in-list (cdr h))]) (list (car p) (cdr p) to)))))
               (define offer (replacing from to (for/sum ([h (in-list hits)]) (length (cdr h))) changes))
               (cons (panel-item 'replacing (list (present-title offer)) offer '() #f)
                     (for/list ([h (in-list hits)] [_ (in-range most-notes)]) (note-row (car h) (cdr h))))])
            (not-looked-at left-out)))))

(define-command (replace-in-all-notes [words string-type #:prompt "Replace in all notes" #:default (lambda (_ctx) last-search)] [with string-type #:prompt "Replace it with"])
  #:title "Replace in All N&otes\u2026" #:repeatable? #f
  #:help "Lists the places in your notes that have these words, with the same capitals, and replaces them once you say so. Undo Rename, Move or Replace takes it back."
  (cond [(not (any-notes-folder?)) (raise-user-error no-folder)]
        [(string=? words "") (raise-user-error "Type the words to replace.")]
        [(string=? words with) (raise-user-error "The new words are the same.")]
        [else (call-soon (lambda () (offer-to-replace! words with)))]))
(define-command (replace-what-was-found [found replacing-type #:from-subject])
  #:title "Replace Them\u2026" #:help "Replaces the words in all the notes that are listed, or asks at each place, as you say." #:repeatable? #f
  (call-soon (lambda ()
               (ask-choice #f
                           (format (if (string=? (replacing-to found) "") "Delete \u201C~a\u201D~a in ~a?" "Replace \u201C~a\u201D with \u201C~a\u201D in ~a?")
                                   (replacing-from found) (replacing-to found) (counted (length (replacing-changes found)) "note"))
                           '("Replace All" "One by One" "Cancel") (lambda (answer) (case answer [(0) (replace! found)] [(1) (one-by-one! found)] [else (void)])) #:default 0
                           #:detail "A note that was changed since it was listed is left as it is. Undo Rename, Move or Replace takes it all back."))))
(define (replace! r)
  (define (tell! words level) (change-workspace! (message-change (make-message words #:level level))))
  (with-handlers ([exn:fail? (lambda (e) (tell! (string-append "The words were not replaced. " (exn-message e)) 'warning))])
    ;; the rows are no longer what there is; a search that is made meanwhile keeps its own
    (define this (add1 asked))
    (define (say! words) (show! this (list (said 'said words))))
    (define all? #f)
    (replace-in-notes! (replacing-from r) (replacing-to r) (replacing-changes r)
                       (lambda (n)
                         (define words (if (zero? n) (format "\u201C~a\u201D was not replaced." (replacing-from r)) (format "\u201C~a\u201D was replaced in ~a." (replacing-from r) (counted n "note"))))
                         (set! all? #t)
                         (set! asked (max asked this))
                         (say! words)
                         (tell! words (if (zero? n) 'warning 'info))))
    (unless all?
      (set! asked this)
      (say! "Replacing\u2026"))))

;; Asks at each place, and writes what was said once the last is answered or the person stops. So each note changes once, in one step of Undo, and Undo Replace
;; has all of it. After a stop, what is left is listed again, with the row that replaces the rest.
(define (one-by-one! r)
  (define places (for*/list ([c (in-list (replacing-changes r))] [e (in-list (note-change-edits c))]) (cons c e)))
  (define (finish chosen stopped?)
    (define changes
      (for*/list ([c (in-list (replacing-changes r))]
                  [its (in-value (for/list ([p (in-list (reverse chosen))] #:when (eq? (car p) c)) (cdr p)))] #:when (pair? its))
        (struct-copy note-change c [edits its])))
    (when (pair? changes) (replace! (struct-copy replacing r [places (length chosen)] [changes changes])))
    (when stopped? (offer-to-replace! (replacing-from r) (replacing-to r))))
  (let ask ([left places] [number 1] [chosen '()])
    (cond
      [(null? left) (finish chosen #f)]
      [else
       (define-values (c at) (values (car (first left)) (cadr (first left))))
       (define-values (start end) (line-round (note-change-before c) at))
       (ask-choice #f (format "Replace \u201C~a\u201D in \u201C~a\u201D? (~a of ~a)" (replacing-from r) (name-of (note-change-path c)) number (length places))
                   '("Replace" "Skip" "Stop") #:default 0 #:detail (shown-line (note-change-before c) start end at)
                   (lambda (answer)
                     (case answer
                       [(0) (ask (rest left) (add1 number) (cons (first left) chosen))]
                       [(1) (ask (rest left) (add1 number) chosen)]
                       [else (finish chosen #t)])))])))

;; ---- links that lead nowhere ----------------------------------------------------------------------------

;; To a note, a picture or another file that is not there, or to a heading that its note does not have. An address of the web is not looked at. In what is no Markdown a
;; heading is not either, nor is a line, as in code.rkt#L12.
(define (lost-links notes left-out)
  (define index (notes-index notes left-out))
  (define texts (for/hash ([n (in-list notes)] #:when (regexp-match? #rx"(?i:[.](md|markdown))$" (path->string (note-text-path n)))) (values (file-key (note-text-path n)) n)))
  (define headings (make-hash))      ; the key of a note's file -> its headings as links name them, once a link asks for one
  (define (headings-of key n) (hash-ref! headings key (lambda () (heading-slugs (note-text-text n)))))
  (define (lost? n l)
    (define path (note-link-path l))
    (define to (if path (link-note index l) (note-text-path n)))
    (define heading (note-link-heading l))
    (define its-note (and to heading (hash-ref texts (file-key to) #f)))
    (cond [(and path (not to) (not (there? path))) #t]
          [(and its-note (not (and path (regexp-match? #px"^L[0-9]+$" heading)))) (not (set-member? (headings-of (file-key to) its-note) (slug heading)))]
          [else #f]))
  (define (there? p) (or (file-exists? p) (directory-exists? p)))
  (define lost
    (for*/list ([n (in-list notes)] [places (in-value (for/list ([l (in-list (note-text-links n))] #:when (lost? n l)) (cons (note-link-from l) (note-link-to l))))] #:when (pair? places))
      (cons (length places) (lambda () (note-row n (sort places < #:key car))))))
  (define-values (links in) (values (apply + (map car lost)) (length lost)))
  (append (list (said 'said (if (zero? links) "Every link leads somewhere" (format "~a nowhere, in ~a" (if (= links 1) "1 link leads" (format "~a links lead" links)) (if (= in 1) "1 note" (format "~a notes" in))))))
          (for/list ([l (in-list lost)] [_ (in-range most-notes)]) ((cdr l)))
          (not-looked-at left-out)))
(define (heading-slugs text)
  (for/set ([h (in-list (document-headings (md:parse-document text #:extensions md:all-extensions)))]) (slug (doc-heading-text h))))
(define-command (find-lost-links)
  #:title "Find Links That Lead No&where" #:help "Lists the links in all your notes to notes, headings, pictures and other files that are not there."
  (if (any-notes-folder?) (call-soon (lambda () (look! lost-links))) (raise-user-error no-folder)))

;; ---- what links here ------------------------------------------------------------------------------------

(define linking (signal '() #:equal? eq?))
(define linking-for #f)          ; what the rows are, or will be, the answer to
(define (links-here ctx)
  (define record (context-record ctx))
  (define path (and record (document-record-source record)))
  (define listed (listed-notes))
  ;; what is typed in the note itself changes nothing here
  (define others (for/hash ([(number r) (in-hash (workspace-documents (context-workspace ctx)))] #:unless (eq? r record)) (values number (document-record-version r))))
  (define question (list path listed others))
  (unless (equal? question linking-for)
    (define same-note? (and linking-for (equal? path (first linking-for))))
    (set! linking-for question)
    (call-soon (lambda ()
                 (unless same-note? (signal-set! linking '()))
                 (when (path? path) (find-links! path question)))))
  (signal-ref linking))
(define (find-links! path question)
  (define (rows-for notes left-out)
    (define index (notes-index notes left-out))
    (for*/list ([n (in-list notes)] #:unless (same-file? (note-text-path n) path)
                [places (in-value (for/list ([l (in-list (note-text-links n))] #:when (let ([to (link-note index l)]) (and to (same-file? to path)))) (cons (note-link-from l) (note-link-to l))))]
                #:when (pair? places))
      (note-row n (sort places < #:key car))))
  (call-with-notes!
   (lambda (files) (with-note-texts! files rows-for (lambda (rows) (when (eq? question linking-for) (signal-set! linking rows)))))))

(void
 (register! 'menu-item 'search-notes (menu-item 'search-notes 'edit 30 40))
 (register! 'menu-item 'search-open-tabs (menu-item 'search-open-tabs 'edit 30 50))
 (register! 'menu-item 'search-folder (menu-item 'search-folder 'edit 30 52))
 (register! 'menu-item 'replace-in-all-notes (menu-item 'replace-in-all-notes 'edit 30 42))
 (register! 'menu-item 'find-lost-links (menu-item 'find-lost-links 'edit 30 45))
 (register! 'key-binding (key-chord "Mod+Shift+F") (invocation-template 'search-notes '()))
 (register! 'panel 'note-search (panel "Search" 'sidebar (lambda (_ctx) (signal-ref found)) #:type type-of #:activate-on 'click #:empty "Choose Edit > Search All Notes or Replace in All Notes."))
 (register! 'panel 'links-here (panel "Links to This Note" 'sidebar links-here #:type type-of #:activate-on 'click #:empty "No other note links to this one.")))
