#lang racket/base
;; `(require rackmac/note-questions)` in a part with (notes tasks): what a question, such as that of a view in a note, finds in all the notes of the person's folders, and what is done with
;; what was found. The notes are read and written here, so the part opens no file (docs/OUTLINE-FORMAT.md, section 14).
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" call-soon format-date signal-map signal-observe! signal-peek)
         (only-in "../rally/rally/element.rkt" element?) (only-in "../rally/rally/editor.rkt" selection-cursor)
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/outline.rkt" date-add-months date/c parse-date) (only-in "../rackmac-markdown/tables.rkt" blocks-in)
         "../rackmac-notes/view-query.rkt" (only-in "../rackmac-notes/expression.rkt" iso->number number->iso) (only-in "../rackmac-notes/habits.rkt" streak)
         (only-in "../rackmac-elements/handed.rkt" hand) (only-in "../rackmac-elements/owners.rkt" while-attached!)
         (only-in "../rackmac-kernel/main.rkt" address document-record-source document-record-value presented workspace-version) (only-in "../rackmac-kernel/window.rkt" call-window handed-over-ended? kernels-own)
         "date-words.rkt" (only-in "files.rkt" open-file!) "link-layer.rkt" "markdown-parse.rkt" (only-in "note-blocks.rkt" view-block?) "note-tasks.rkt" "note-views.rkt" "on-paper.rkt" "text-readers.rkt" "workspace.rkt")
(provide texts-read read-text? read-text-name read-text-kind read-text-data read-text-text (struct-out found-in-text) found-in-text-type found-in-text-in change-read-text!        ; the files of the part's own kinds (text-readers.rkt)
         answer? answer-layout answer-columns answer-grouped-by answer-groups answer-found answer-totals group group-name group-rows group-totals day? value-words
         cell-words today day-in-words iso->number number->iso streak date-add-months parse-date       ; a day is "2027-01-08", and a number for reckoning
         (rename-out [row? found?] [row-cells found-cells] [row-days found-days])
         (contract-out
          [found-kind (-> row? symbol?)]                               ; 'task, 'note, 'section or 'time
          [found-fields (-> row? hash?)]                               ; what is known of it, by the names that a question has for them
          [same-found? (-> row? row? boolean?)]                        ; whether two rows are of the same thing, which can be in several groups
          [day-in-full (-> date/c string?)]
          ;; For an element in a text: take! is given the answer to a question, or a sentence that says why there is none, on the window's thread, and again whenever the notes give another
          ;; one, for as long as the element is in the window. On paper it is given once.
          [answer-element! (-> element? string? (-> (or/c answer? string?) any) any)]
          [go-to-found! (-> row? any)]                                 ; shows it in its note
          [finish-found! (-> row? any)]                                ; ticks a task, in its note
          [change-question! (-> element? exact-nonnegative-integer? any)]))       ; asks the person for another one for the view with this number in the note round an element

(define (found-kind r) (record-kind (row-record r)))
(define (found-fields r) (record-fields (row-record r)))
(define (same-found? a b) (eq? (row-record a) (row-record b)))
;; At noon by the clock of the world, so that no change of the clocks makes another day of it.
(define (day-in-full iso) (format-date (seconds->date (+ 43200 (* 86400 (- (iso->number iso) (iso->number "1970-01-01")))) #f) 'long))

;; ---- answers ----------------------------------------------------------------------------------------

(define (title-of record)
  (define source (and record (document-record-source record)))
  (and (path? source) (stem-of-path source)))
(define (answer-element! el query take!)
  (define given (hand take!))
  (define (give! a) (unless (handed-over-ended? given) (given a)))
  (call-window (lambda () (let ([p (current-paper)]) (if p (answer-on-paper! query p give!) (keep-answered! el query give!))))))
;; What it asks of the notes as they are now, and once.
(define (answer-on-paper! query p give!)
  (define got (paper-answer p (cons 'view query) (lambda (done) (ask-notes! query (title-of (view-record (for-paper-workspace p) (for-paper-view p))) done))))
  (when got (give! got)))
(define (keep-answered! el query give!)
  (while-attached! el
    (lambda ()
      (define stop-watching (watch-notes!))
      (define view (view-round el))
      (define this (signal-map (lambda (w) (title-of (view-record w view))) workspace-signal))
      (define (ask! _)
        (define records (signal-peek note-records-signal))
        (when records (answer-view! query records (signal-peek this) give!)))
      (ask! #f)
      (define stops (list (signal-observe! note-records-signal ask!) (signal-observe! this ask!) stop-watching))
      (lambda () (for ([stop (in-list stops)]) (stop))))))

;; ---- what is done with what was found ---------------------------------------------------------------

(define go-to-found!
  (kernels-own
   (lambda (r)
     (define source (record-source (row-record r)))
     (call-soon
      (lambda ()
        (cond [(pair? source) (define view (open-file! (car source))) (when view (update-view! view #:selection (selection-cursor (cdr source))))]
              [else (run-on-task! 'open-the-task source)]))))))
(define finish-found! (kernels-own (lambda (r) (call-soon (lambda () (run-on-task! 'finish-the-task (record-source (row-record r))))))))
;; The task is what the command is about, as it is in the panel Today.
(define (run-on-task! command task)
  (define w (signal-peek workspace-signal))
  (void (run-from-window! (active-view w) command #:subject (chosen-subject (list (presented task (address 'workspace '(note-view)) (workspace-version w) 'note-task))))))
(define change-question!
  (kernels-own
   (lambda (el index)
     (define view (view-round el))
     (define record (and view (view-record (signal-peek workspace-signal) view)))
     (define blocks (if record (filter view-block? (blocks-in (md:document-children (parsed (document-record-value record))))) '()))
     (when (< index (length blocks))
       (define at (md:block-start (list-ref blocks index)))
       (call-soon (lambda () (update-view! view #:selection (selection-cursor at)) (run-from-window! view 'change-view)))))))
