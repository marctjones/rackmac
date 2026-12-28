#lang racket/base
;; The tasks, sections and notes of the person's folders for the views in notes (rackmac #769), kept while a view is on the screen. What a view asks is
;; rackmac-notes/view-query.rkt's to read; the Markdown part shows the answers (rackmac-parts/markdown/view.rkt). Nothing of them is written into a note.
(require racket/contract/base racket/list racket/promise racket/string
         (only-in "../rally/rally/main.rkt" call-soon computed signal signal-observe! signal-peek signal-ref signal-set!)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document?) (only-in "../rackmac-markdown/outline.rkt" item-line-field outline-item-item outline-item-pos)
         "../rackmac-notes/habits.rkt" "../rackmac-notes/note-types.rkt" "../rackmac-notes/records.rkt" "../rackmac-notes/time-log.rkt" "../rackmac-notes/view-query.rkt"
         "date-words.rkt" "entries.rkt" "folders.rkt" "formula-functions.rkt" "note-tasks.rkt" "note-texts.rkt" "note-waits.rkt" "workspace.rkt")
(provide (contract-out
          ;; A record's source: a note-task, or where in a note: (cons path position).
          [note-records-signal any/c]                          ; its value: a list of records, or #f while they are read for the first time
          [watch-notes! (-> (-> void?))]                       ; keeps them up to date until what it gives is called. For the window's thread
          ;; done: is given an answer, or a sentence that says why there is none, on the window's thread. this: the title of the view's note.
          [answer-view! (-> string? (listof record?) (or/c #f string?) (-> (or/c answer? string?) any) void?)]
          ;; The same of the notes as they are now, for when no view need be on the screen.
          [ask-notes! (-> string? (or/c #f string?) (-> (or/c answer? string?) any) void?)]
          [stem-of-path (-> path? string?)]
          [cell-words (-> any/c string?)]))                    ; a value of an answer, as a person reads it: a day is seen from today

;; Who asks, for `me` in a view: the name that stands for the person in notes, after the @.
(void
 (register! 'setting 'notes.me (make-setting-spec 'notes.me string? "" #:doc "The name that stands for you in notes, as in @Jane, for views that ask for me." #:scopes '(everywhere)))
 (register! 'settings-item 'notes.me (settings-item "Your name in notes" "The word after @ that means you, such as Jane for @Jane. Views that ask for \u201Cme\u201D look for it." "Notes" 20 'text)))
(define (me) (regexp-replace #rx"^@" (string-trim (setting-ref 'notes.me (context-scope (make-context (signal-peek workspace-signal) #:source 'menu)))) ""))

(define (cell-words v) (if (day? v) (day-in-words (value-words v) (today)) (value-words v)))

(define (stem-of-path path) (regexp-replace #rx"[.][^.]*$" (path->string (let-values ([(_base name _dir?) (split-path path)]) name)) ""))
(define (folder-of path)
  (define-values (base _name _dir?) (split-path path))
  (define-values (_base folder _dir2?) (if (path? base) (split-path base) (values #f #f #f)))
  (if (path? folder) (path->string folder) ""))
(define (day-of path)
  (define seconds (with-handlers ([exn:fail? (lambda (_) #f)]) (file-or-directory-modify-seconds path)))
  (and seconds (let ([d (seconds->date seconds)] [two (lambda (n) (if (< n 10) (format "0~a" n) (number->string n)))]) (format "~a-~a-~a" (date-year d) (two (date-month d)) (two (date-day d))))))

(define note-records-signal (signal #f #:equal? eq?))
(define kept (make-weak-hasheq))      ; note-text -> read-note. Only the thread that reads the notes uses it
(define (read-of n) (or (hash-ref kept n #f) (let ([r (note-read (note-text-text n))]) (hash-set! kept n r) r)))

(define kept-records (make-weak-hasheq))      ; note-text -> (cons what they go by, its records)
(define kept-log (make-weak-hasheq))
(define (log-of n) (or (hash-ref kept-log n #f) (let ([l (log-entries (note-text-text n))]) (hash-set! kept-log n l) l)))

(define (named notes name) (findf (lambda (n) (string=? name (stem-of-path (note-text-path n)))) notes))
(define kept-times (make-weak-hasheq))
(define (times-of n) (or (hash-ref kept-times n #f) (let ([its (stretches (note-text-text n))]) (hash-set! kept-times n its) its)))
(define (time-in log notes now)
  (define folders (for/hash ([n (in-list notes)]) (values (stem-of-path (note-text-path n)) (folder-of (note-text-path n)))))
  (time-records (times-of log) #:today now #:folder-of (lambda (name) (hash-ref folders name #f)) #:source (lambda (place) (cons (note-text-path log) place))))

(define (records-of notes left-out)
  (define now (today))
  ;; the names of all notes are only looked at when some task waits
  (define all-waits (delay (waiting (notes-index notes left-out) (for/list ([n (in-list notes)]) (cons (note-text-path n) (note-text-tasks n))))))
  (define (waits path item) (if (item-line-field (outline-item-item item) 'after) ((force all-waits) path item) '()))
  (define log (let ([its (named notes "Activity")]) (if its (log-of its) (hash))))
  ;; what is in a template does not count (docs/OUTLINE-FORMAT.md, 2), but a view may ask for its fields before there is a note of the type
  (define-values (templates others) (partition (lambda (n) (equal? (assoc "template" (read-note-front (read-of n))) '("template" . "true"))) notes))
  (define texts (append (map (lambda (e) (note-template-text (entry-value e))) (registry-entries 'note-type)) (map note-text-text templates)))
  (append*
   (let ([its (named notes "Time Log")]) (if its (time-in its notes now) '()))
   (for/list ([text (in-list texts)]) (record 'template (for/hash ([name (in-list (field-names-in text))]) (values name #f)) #f #f))
   (for/list ([n (in-list others)])
     (define path (note-text-path n))
     (define open (note-text-tasks n))
     (define modified (day-of path))
     (define (make) (note-records (read-of n) #:title (stem-of-path path) #:folder (folder-of path) #:modified modified #:today now #:log log
                   ;; what waits is found by the line, since the two were read apart
                   #:waits (lambda (i) (let ([its (findf (lambda (t) (= (outline-item-pos t) (outline-item-pos i))) open)]) (if its (waits path its) '())))
                   #:source (lambda (i) (cond [(not i) (cons path 0)] [(task-in (note-text-file n) i)] [else (cons path (outline-item-pos i))]))))
     ;; they are made again when the note changed, or something that they go by: the day, the log for what repeats, and other notes for what waits
     (define its-log (and (ormap (lambda (t) (item-line-field (outline-item-item t) 'every)) open) log))
     (define key (list now modified its-log))
     (define had (hash-ref kept-records n #f))
     (cond [(ormap (lambda (t) (item-line-field (outline-item-item t) 'after)) open) (make)]
           [(and had (andmap (lambda (a b) (or (eq? a b) (and (string? a) (equal? a b)))) (car had) key)) (cdr had)]
           [else (define made (make))
                 (hash-set! kept-records n (cons key made))
                 made]))))

;; ---- while a view is shown --------------------------------------------------------------------------

(define question
  (computed (lambda ()
              (define texts
                (for/hash ([(number r) (in-hash (workspace-documents (signal-ref shown-signal)))] #:when (and (path? (document-record-source r)) (document? (document-record-value r))))
                  (values number (document-record-version r))))
              (list (listed-notes) texts (notes-written)))
            #:equal? equal?))
(define pause 0.5)
(define watching 0)
(define stop void)
(define reading? #f)
(define again? #f)
(define (watch-notes!)
  (set! watching (add1 watching))
  (when (= watching 1)
    (set! stop (signal-observe! question (lambda (_) (read-soon! pause))))
    (read-soon! 0))
  (define ended? #f)
  (lambda ()
    (unless ended?
      (set! ended? #t)
      (set! watching (sub1 watching))
      (when (zero? watching) (stop) (set! stop void)))))
(define (read-soon! seconds)
  (cond
    [reading? (set! again? #t)]
    [else
     (set! reading? #t)
     (void (spawn-task #:name 'wait-for-views
             (lambda (_w)
               (sleep seconds)
               (call-soon (lambda ()
                            (set! again? #f)
                            (call-with-notes!
                             (lambda (files)
                               (with-note-texts! files records-of
                                 (lambda (records)
                                   (signal-set! note-records-signal records)
                                   (set! reading? #f)
                                   (when (and again? (positive? watching)) (read-soon! pause)))))))))))]))

(define (answer-view! text records this done)
  (define functions (formula-functions))
  (define-values (now who) (values (today) (me)))
  (void
   ;; a part's function runs under that part's custodian, which a parallel thread must not (#935)
   (spawn-task #:name 'answer-view #:parallel? (null? functions)
     (lambda (_w)
       (define its
         (with-handlers ([exn:fail:user? exn-message]
                         [exn:fail? (lambda (e) (log-warning "rackmac: a view was not answered: ~a" (exn-message e)) "This view cannot be worked out.")])
           (ask-view text records #:today now #:me who #:this this #:function (function-named functions))))
       (call-soon (lambda () (done its)))))))
(define (ask-notes! text this done)
  (call-with-notes! (lambda (files) (with-note-texts! files records-of (lambda (records) (answer-view! text records this done))))))
