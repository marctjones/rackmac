#lang racket/base
;; A view in a note (rackmac #769): a block of code that is called view shows what it asks for from all notes, as a list, a table or a board
;; (docs/OUTLINE-FORMAT.md, section 14). A click on a row goes to its place, and a task's box ticks it in its note. The note keeps the question alone.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" button call-soon checkbox column first-day-of-week format-date fr grid px row signal signal-observe! signal-peek signal-set! signal-map signal-view text text-link theme-color)
         (only-in "../rally/rally/draw.rkt" fill-rounded-rect! size size-h size-w)
         (only-in "../rally/rally/element.rkt" constraints constraints-max-w define-element element-children element-data element-theme element-type? layout-child! look-properties place-child! properties property
                  set-children! while-attached!)
         (only-in "../rally/rally/editor.rkt" selection-cursor)
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/tables.rkt" blocks-in) (except-in "../rackmac-notes/view-query.rkt" row) (prefix-in v: (only-in "../rackmac-notes/view-query.rkt" row-record row-cells row-days)) (only-in "../rackmac-notes/expression.rkt" iso->number number->iso) (only-in "../rackmac-notes/habits.rkt" streak) (only-in "../rackmac-markdown/outline.rkt" date-add-months parse-date)
         (only-in "../rackmac-kernel/main.rkt" address document-record-source document-record-value presented workspace-version) (only-in "markdown-chart.rkt" closed-block-of?) (only-in "markdown-parse.rkt" parsed)
         "date-words.rkt" (only-in "workspace.rkt" chosen-subject) (only-in "files.rkt" open-file!) "link-layer.rkt" "note-tasks.rkt" "note-views.rkt" "on-paper.rkt" "workspace.rkt")
(provide (contract-out
          [view-block? (-> any/c boolean?)]
          [view-words (-> string? md:block? string?)]            ; the note's text and the block: what it asks, on one line
          [view-in-text-type element-type?]
          [view-in-text? (-> any/c boolean?)]
          [view-in-text-answer (-> view-in-text? (or/c #f string? answer?))]
          [view-shown (-> (or/c #f string? answer?) any/c)]      ; the element that shows it
          [cell-words (-> any/c string?)]))

(define (view-block? b) (and (md:block? b) (closed-block-of? b "view")))
(define (view-words text b) (string-normalize-spaces (string-join (for/list ([l (in-list (md:code-block-lines b))]) (substring text (first l) (second l))) " ")))

(define (cell-words v) (if (day? v) (day-in-words (value-words v) (today)) (value-words v)))

;; ---- the element ------------------------------------------------------------------------------------

(define (its el key [default #f]) (hash-ref (element-data el) key default))
(define (put! el key v) (hash-set! (element-data el) key v))
(define (view-in-text-answer el) (let ([s (its el 'state)]) (and s (signal-peek s))))

;; query: what it asks. index: which of the note's views it is, from 0.
(define-element view-in-text
  #:properties (append look-properties (properties [query "" measure paint accessibility #:contract string?]
                                                   [index 0 #:contract exact-nonnegative-integer?]))
  #:intrinsic (lambda (_el) (size 560 60))
  #:layout (lambda (el c)
             (unless (its el 'state) (follow! el))
             (define inside (first (element-children el)))
             (define wide (min 900 (constraints-max-w c)))
             (define its-size (layout-child! inside (constraints wide wide 0 100000)))
             (place-child! inside 0 0)
             (size wide (size-h its-size))))

(define (follow! el)
  (define state (signal #f #:equal? eq?))
  (put! el 'state state)
  (define shown (shower))
  (define p (current-paper))
  (set-children! el (list (column #:gap 4 #:padding 6 #:align 'stretch
                                  (and (not p) (row #:gap 8 #:align 'center (text (property el 'query) #:font 'caption #:foreground 'text-2 #:wrap? #t #:grow 1)
                                       (button "Change\u2026" #:name "Change View" #:style-class 'subtle #:action (lambda () (change! el)))))
                                  (signal-view state shown))))
  (cond [p (answer-on-paper! el p state)] [else (keep-answered! el state)]))
;; What it asks of the notes as they are now, and once.
(define (answer-on-paper! el p state)
  (define record (view-record (for-paper-workspace p) (for-paper-view p)))
  (define source (and record (document-record-source record)))
  (define query (property el 'query))
  (define got (paper-answer p (cons 'view query) (lambda (done) (ask-notes! query (and (path? source) (stem-of-path source)) done))))
  (when got (signal-set! state got)))
(define (keep-answered! el state)
  (while-attached! el
    (lambda ()
      (define stop-watching (watch-notes!))
      (define view (view-round el))
      (define this (signal-map (lambda (w) (let* ([r (view-record w view)] [source (and r (document-record-source r))]) (and (path? source) (stem-of-path source)))) workspace-signal))
      (define (ask! _)
        (define records (signal-peek note-records-signal))
        (define query (property el 'query))
        (when records (answer-view! query records (signal-peek this) (lambda (a) (when (equal? query (property el 'query)) (signal-set! state a))))))
      (ask! #f)
      (define stops (list (signal-observe! note-records-signal ask!) (signal-observe! this ask!) stop-watching))
      (lambda () (for ([stop (in-list stops)]) (stop))))))

;; ---- what it shows ----------------------------------------------------------------------------------

(define most-rows 200)
;; What shows an answer, and the next one of the same view with the month that the person turned to.
(define (shower)
  (define month (signal (string-append (substring (today) 0 7) "-01")))      ; that a calendar shows
  (define open-day (signal #f))                                            ; whose tasks a calendar shows all, when there are many
  (lambda (a) (shown a month open-day)))
(define (view-shown a) ((shower) a))
(define (shown a month open-day)
  (cond
    [(not a) (text "Looking\u2026" #:foreground 'text-2)]
    [(string? a) (text a #:wrap? #t)]
    [(null? (answer-groups a)) (text "Nothing found" #:foreground 'text-2)]
    [(eq? (answer-layout a) 'calendar) (as-calendar a month open-day)]
    [else
     (define-values (groups left-out) (first-rows (answer-groups a)))
     (define hidden (+ left-out (max 0 (- (answer-found a) (length (remove-duplicates (append-map (lambda (g) (map v:row-record (group-rows g))) (answer-groups a)) eq?))))))
     (apply column #:gap 4 #:align 'stretch
            (append (case (answer-layout a) [(board) (list (as-board a groups))] [(table) (as-table a groups)] [(timeline) (as-timeline a groups)] [(habits) (as-habits a groups)] [else (as-list a groups)])
                    (if (positive? hidden) (list (text (format "\u2026 and ~a more" hidden) #:foreground 'text-2)) '())))]))
(define (first-rows groups)
  (for/fold ([out '()] [room most-rows] [left-out 0] #:result (values (reverse out) left-out)) ([g (in-list groups)])
    (define rows (group-rows g))
    (define n (min room (length rows)))
    (values (if (zero? n) out (cons (group (group-name g) (take rows n) (group-totals g)) out)) (- room n) (+ left-out (- (length rows) n)))))

(define (group-title a g)
  (define name (group-name g))
  (format "~a (~a)" (cond [(not name) (format "No ~a" (answer-grouped-by a))] [(string? name) (string-append (string-upcase (substring name 0 (min 1 (string-length name)))) (substring name (min 1 (string-length name))))] [else (cell-words name)])
          (length (group-rows g))))
(define (heading a g) (if (answer-grouped-by a) (list (text (group-title a g) #:style-class 'heading)) '()))

(define (go! source)
  (call-soon
   (lambda ()
     (cond [(pair? source) (define view (open-file! (car source))) (when view (update-view! view #:selection (selection-cursor (cdr source))))]
           [else (run-on-task! 'open-the-task source)]))))
;; The task is what the command is about, as it is in the panel Today.
(define (run-on-task! command task)
  (define w (signal-peek workspace-signal))
  (void (run-from-window! (active-view w) command #:subject (chosen-subject (list (presented task (address 'workspace '(note-view)) (workspace-version w) 'note-task))))))
(define (change! el)
  (define view (view-round el))
  (define record (and view (view-record (signal-peek workspace-signal) view)))
  (define blocks (if record (filter view-block? (blocks-in (md:document-children (parsed (document-record-value record))))) '()))
  (define index (property el 'index))
  (when (< index (length blocks))
    (define at (md:block-start (list-ref blocks index)))
    (call-soon (lambda () (update-view! view #:selection (selection-cursor at)) (run-from-window! view 'change-view)))))
(define (tick! source) (call-soon (lambda () (run-on-task! 'finish-the-task source))))

;; The first column is what is pressed to go there, after the box of a task that is left to do.
(define (first-cell r words #:width [width #f] #:grow [grow 0])
  (define record (v:row-record r))
  (define source (record-source record))
  (define its-closed? (closed? record))
  (row #:gap 6 #:align 'center #:width width #:grow grow
       (and (eq? (record-kind record) 'task)
            (checkbox "" #:name (string-append "Done: " words) #:checked? its-closed? #:enabled? (not its-closed?) #:on-change (lambda (_) (tick! source))))
       (button (if (string=? words "") "\u2013" words) #:style-class 'subtle #:center? #f #:action (lambda () (go! source)))))
(define (field-true? record name) (eq? #t (hash-ref (record-fields record) name #f)))

(define (as-list a groups)
  (append* (for/list ([g (in-list groups)])
             (append (heading a g)
                     (for/list ([r (in-list (group-rows g))])
                       (define words (map cell-words (v:row-cells r)))
                       (define others (filter (lambda (w) (not (string=? w ""))) (rest words)))
                       (row #:gap 8 #:align 'center (first-cell r (first words))
                            (and (pair? others) (text (string-join others "  \u00B7  ") #:foreground 'text-2))))))))

(define cell-width 120)
(define (as-table a groups)
  (define columns (answer-columns a))
  (define (line first-one others) (apply row #:gap 8 #:align 'center first-one (map (lambda (w) (text w #:width cell-width)) others)))
  (define (sum-line name sums) (line (text name #:grow 1 #:style-class 'heading) (map (lambda (t) (if t (value-words t) "")) (rest sums))))
  (define (titled s) (string-append (string-upcase (substring s 0 1)) (substring s 1)))
  (append
   (list (apply row #:gap 8 (text (titled (first columns)) #:style-class 'heading #:grow 1) (map (lambda (c) (text (titled c) #:style-class 'heading #:width cell-width)) (rest columns))))
   (append* (for/list ([g (in-list groups)])
              (append (if (and (group-totals g) (answer-grouped-by a))       ; its sums stand beside its name
                          (list (sum-line (group-title a g) (group-totals g)))
                          (heading a g))
                      (for/list ([r (in-list (group-rows g))]) (define words (map cell-words (v:row-cells r))) (line (first-cell r (first words) #:grow 1) (rest words))))))
   (if (answer-totals a)
       (list (sum-line "Total" (answer-totals a)))
       '())))

(define (as-board a groups)
  (apply row #:gap 12 #:align 'start
         (for/list ([g (in-list groups)])
           (apply column #:gap 4 #:grow 1 #:align 'stretch
                  (append (heading a g)
                          (for/list ([r (in-list (group-rows g))])
                            (define words (map cell-words (v:row-cells r)))
                            (define others (filter (lambda (w) (not (string=? w ""))) (rest words)))
                            (column #:gap 0 #:align 'stretch (first-cell r (first words))
                                    (and (pair? others) (text (string-join others "  \u00B7  ") #:font 'caption #:foreground 'text-2)))))))))

;; ---- days -------------------------------------------------------------------------------------------

(define (as-date iso) (let ([d (parse-date iso)]) (seconds->date (find-noon (first d) (second d) (third d)) #f)))
(define (find-noon y m d) (+ 43200 (* 86400 (- (iso->number (string-append (four y) "-" (two m) "-" (two d))) (iso->number "1970-01-01")))))
(define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
(define (four n) (let ([s (number->string n)]) (string-append (make-string (max 0 (- 4 (string-length s))) #\0) s)))
(define month-names '("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))
(define day-names '("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"))
(define (month-title iso) (format "~a ~a" (list-ref month-names (sub1 (second (parse-date iso)))) (first (parse-date iso))))
(define (without-day a rows)
  (define n (count (lambda (r) (not (v:row-days r))) rows))
  (if (zero? n) '() (list (text (if (= n 1) "1 has no day" (format "~a have no day" n)) #:foreground 'text-2))))
(define (row-words r) (let ([t (hash-ref (record-fields (v:row-record r)) "title" #f)]) (if (string? t) t "")))

;; A month with its weeks, and in each day what is on it. A day with many shows a few, and all once asked.
(define most-in-day 4)
(define (as-calendar a month open-day)
  (define rows (append-map group-rows (answer-groups a)))
  (define by-day (for/fold ([all (hasheqv)]) ([r (in-list (reverse rows))] #:when (v:row-days r)) (hash-update all (car (v:row-days r)) (lambda (its) (cons r its)) '())))
  (define (turn! n) (signal-set! open-day #f) (signal-set! month (date-add-months (signal-peek month) n)))
  (column #:gap 4 #:align 'stretch
          (signal-view month
            (lambda (first-day)
              (define from (iso->number first-day))
              (define to (iso->number (date-add-months first-day 1)))        ; the day after its last
              (define week-start (first-day-of-week))
              (define before (modulo (- (weekday from) week-start) 7))
              (define now (iso->number (today)))
              (column #:gap 4 #:align 'stretch
                      (row #:gap 6 #:align 'center
                           (text (month-title first-day) #:style-class 'heading #:grow 1)
                           (button "\u2039" #:name "Previous Month" #:style-class 'subtle #:action (lambda () (turn! -1)))
                           (button "Today" #:style-class 'subtle #:action (lambda () (signal-set! open-day #f) (signal-set! month (string-append (substring (today) 0 7) "-01"))))
                           (button "\u203A" #:name "Next Month" #:style-class 'subtle #:action (lambda () (turn! 1))))
                      (signal-view open-day
                        (lambda (opened)
                          (apply grid #:columns (make-list 7 (fr 1)) #:rows (make-list 7 'auto) #:row-gap 8 #:column-gap 4
                                 (append
                                  (for/list ([i (in-range 7)]) (text (list-ref day-names (modulo (+ week-start i) 7)) #:font 'caption #:foreground 'text-2 #:grid-row 0 #:grid-column i))
                                  (for/list ([d (in-range from to)])
                                    (define place (+ before (- d from)))
                                    (define its (sort (hash-ref by-day d '()) string<? #:key (lambda (r) (or (time-of r) "")) #:cache-keys? #t))
                                    (define shown-ones (if (or (equal? opened d) (<= (length its) most-in-day)) its (take its (sub1 most-in-day))))
                                    (define left (- (length its) (length shown-ones)))
                                    (apply column #:gap 0 #:align 'stretch #:grid-row (add1 (quotient place 7)) #:grid-column (remainder place 7)
                                           (append (list (text (if (= d now) (format "~a  Today" (add1 (- d from))) (number->string (add1 (- d from)))) #:font 'caption #:foreground (if (= d now) 'accent 'text-2)))
                                                   (for/list ([r (in-list shown-ones)]) (day-item r))
                                                   (if (positive? left)
                                                       (list (text (text-link (format "~a more" left) (lambda () (signal-set! open-day d))) #:font 'caption #:name (format "~a more on ~a" left (format-date (as-date (number->iso d)) 'long))))
                                                       '()))))))))))) 
          (without-day a rows)))
;; On as many lines as the day's width needs; the tooltip has a very long one whole.
(define (day-item r)
  (define words (let ([t (time-of r)] [title (row-words r)]) (string-append (if (closed? (v:row-record r)) "\u2713 " "") (if t (string-append (car (regexp-match #rx"^[^-]*" t)) " ") "") (if (string=? title "") "\u2013" title))))
  (define short (if (> (string-length words) 60) (string-append (substring words 0 59) "\u2026") words))
  (text (text-link short (lambda () (go! (record-source (v:row-record r))))) #:font 'caption #:wrap? #t #:tooltip words))
(define (weekday n) (modulo (+ 4 (- n (iso->number "1970-01-01"))) 7))       ; 0 is Sunday
(define (time-of r) (let ([t (hash-ref (record-fields (v:row-record r)) "at" #f)]) (and (string? t) t)))

;; The words beside it say the same, so it is nothing to who cannot see it.
(define-element time-bar
  #:properties (append look-properties (properties [color 'accent paint #:contract symbol?]))
  #:intrinsic (lambda (_el) (size 3 30))
  #:layout (lambda (_el c) (size (max 3 (constraints-max-w c)) 30))
  #:paint (lambda (el g w h) (fill-rounded-rect! g (theme-color (element-theme el) (property el 'color)) 0 9 w 12 3)))

;; A line for each, with a bar from its first day to its last, all in the same stretch of time.
(define most-days 400)
(define title-width 220)
(define (as-timeline a groups)
  (define rows (append-map group-rows groups))
  (define dated (filter v:row-days rows))
  (cond
    [(null? dated) (without-day a rows)]
    [else
     (define now (iso->number (today)))
     (define earliest (apply min (map (lambda (r) (car (v:row-days r))) dated)))
     (define latest (apply max (map (lambda (r) (cdr (v:row-days r))) dated)))
     ;; when that is more than fits, from a month ago on, or from the first
     (define from (month-start (if (<= (- latest earliest) most-days) earliest (max earliest (min (- now 30) (- latest most-days))))))
     (define to (iso->number (date-add-months (number->iso (month-start (min latest (+ from most-days)))) 1)))       ; the day after the last
     (define (seen? r) (and (v:row-days r) (< (car (v:row-days r)) to) (>= (cdr (v:row-days r)) from)))
     (define outside (count (lambda (r) (not (seen? r))) dated))
     ;; parts: (cons days element-or-#f), one after another
     (define (line title parts)
       (define wide (filter (lambda (p) (positive? (car p))) parts))
       (apply grid #:columns (cons (px title-width) (map (lambda (p) (fr (car p))) wide))
              (cons title (for/list ([p (in-list wide)] [i (in-naturals 1)] #:when (cdr p)) ((cdr p) i)))))
     (define months (let loop ([m from]) (if (>= m to) '() (cons m (loop (iso->number (date-add-months (number->iso m) 1)))))))
     (append
      (list (line (text "" #:grid-column 0 #:grid-row 0)
                  (for/list ([m (in-list months)] [next (in-list (append (rest months) (list to)))])
                    (define name (substring (month-title (number->iso m)) 0 3))
                    (cons (- next m) (lambda (i) (text (if (regexp-match? #rx"-01-01$" (number->iso m)) (format "~a ~a" name (first (parse-date (number->iso m)))) name) #:font 'caption #:foreground 'text-2 #:grid-row 0 #:grid-column i))))))
      (append* (for/list ([g (in-list groups)])
                 (append (heading a g)
                         (for/list ([r (in-list (group-rows g))] #:when (seen? r))
                           (define-values (start end) (values (max from (car (v:row-days r))) (min to (add1 (cdr (v:row-days r))))))
                           (define words (span-words (v:row-days r)))
                           (line (column #:grid-row 0 #:grid-column 0 #:align 'stretch (first-cell r (row-words r)) (text words #:font 'caption #:foreground 'text-2))
                                 (list (cons (- start from) #f)
                                       (cons (- end start) (lambda (i) (time-bar #:grid-row 0 #:grid-column i #:color (if (closed? (v:row-record r)) 'text-2 'accent))))
                                       (cons (- to end) #f)))))))
      (if (zero? outside) '() (list (text (format "~a more before or after these days" outside) #:foreground 'text-2)))
      (without-day a rows))]))
(define (month-start n) (iso->number (string-append (substring (number->iso n) 0 7) "-01")))
(define (span-words days)
  (define (words n) (day-in-words (number->iso n) (today)))
  (if (= (car days) (cdr days)) (words (car days)) (format "~a \u2013 ~a" (words (car days)) (words (cdr days)))))
(define (closed? record) (or (field-true? record "done") (field-true? record "cancelled")))

;; Each task that repeats with a mark for each day of the last four weeks, the last one today, and how many times in a row it was done.
(define days-shown 28)
(define (as-habits a groups)
  (define now (iso->number (today)))
  (append*
   (for/list ([g (in-list groups)])
     (append
      (heading a g)
      (for/list ([r (in-list (group-rows g))])
        (define fields (record-fields (v:row-record r)))
        (define days (hash-ref fields "done days" '()))
        (define in-a-row (streak days (hash-ref fields "every" "day") (today)))
        (define recent (count (lambda (d) (< (- now days-shown) (iso->number d) (add1 now))) days))
        (row #:gap 8 #:align 'center
             (column #:width title-width #:align 'stretch (first-cell r (row-words r)))
             (row #:gap 2 (for/list ([d (in-range (- now days-shown -1) (add1 now))]) (time-bar #:width 8 #:color (if (member (number->iso d) days) 'accent 'divider))))
             (text (format "~a in a row, ~a in 4 weeks" in-a-row recent) #:font 'caption #:foreground 'text-2)))))))
