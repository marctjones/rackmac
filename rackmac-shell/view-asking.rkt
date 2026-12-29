#lang racket/base
;; How a command asks for the question of a view (rackmac #769): by choices, with the question that they make in words under them, which can be typed too, and what it finds now.
;; The answer is the question, so that the command can be run again and the note keeps words that are read without Rackmac.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" button choice column fr grid px row signal signal-map signal-observe! signal-peek signal-set! signal-view text text-field)
         (only-in "../rally/rally/element.rkt")
         "../rackmac-kernel/main.rkt" (except-in "../rackmac-notes/view-query.rkt" row) (prefix-in v: (only-in "../rackmac-notes/view-query.rkt" row-record row-cells)) "../rackmac-notes/view-form.rkt"
         "note-views.rkt" "picker.rkt" "workspace.rkt" (only-in "../rackmac-elements/owners.rkt" while-attached!))
(provide view-question-type
         (contract-out
          ;; finish: is given the question, or #f. back: as for pick!.
          [ask-question! (->* (string? string? (-> (or/c #f string?) any)) (#:back (or/c #f (-> any))) void?)]
          [question-form (-> string? (-> (or/c #f string?) any) any/c)]))      ; the element. The second is given the answer

(define-presentation-type view-question
  #:contract string? #:noun "question" #:examples '("tasks where not done" "notes where type is Project show as table") #:read values
  #:doc "What a view shows, in the words of a view.")

(define (ask-question! title initial finish #:back [back #f])
  (define give! (show-over! title (lambda () (question-form initial (lambda (answer) (give! answer)))) finish #:back back))
  (void))

;; The choices, and what a question says that is not among them, in its own words.
(define (with-own choices value) (if (assoc value choices) choices (append choices (list (cons value value)))))

(define (question-form initial give!)
  (define words (signal (if (string=? (string-trim initial) "") (form->question first-form) initial)))
  (define read-first (question->form (signal-peek words)))
  (define now (signal (or read-first first-form)))
  (define choices-say-it? (signal (and read-first #t)))
  (define answer (signal #f #:equal? eq?))         ; to the words; #f while it is worked out
  ;; what there is to choose from: made again only when that changes, so that the keyboard stays where it is
  (define (offered f) (list (form-kind f) (with-own (groups (form-kind f)) (form-group f)) (with-own (sorts (form-kind f)) (form-sort f))))
  (define offers (signal (offered (signal-peek now)) #:equal? equal?))
  (define this
    (let* ([w (signal-peek workspace-signal)] [view (active-view w)] [r (and view (view-record w view))] [source (and r (document-record-source r))])
      (and (path? source) (stem-of-path source))))

  (define (ask!)
    (define records (signal-peek note-records-signal))
    (define its (signal-peek words))
    (when records (answer-view! its records this (lambda (a) (when (equal? its (signal-peek words)) (signal-set! answer a))))))
  (define (say! question) (unless (equal? question (signal-peek words)) (signal-set! words question) (signal-set! answer #f) (ask!)))
  (define (choose! f)
    (define fits (fitting f))
    (signal-set! now fits)
    (signal-set! choices-say-it? #t)
    (unless (and (assoc (form-group fits) (second (signal-peek offers))) (assoc (form-sort fits) (third (signal-peek offers))) (eq? (form-kind fits) (first (signal-peek offers))))
      (signal-set! offers (offered fits)))
    (say! (form->question fits)))
  (define (type! question)
    (define f (question->form question))
    (when f (signal-set! now f) (signal-set! offers (offered f)))
    (signal-set! choices-say-it? (and f #t))
    (say! question))
  ;; Words that are no question are said to be so here, not found out later in the note.
  (define (accept!)
    (define its (string-normalize-spaces (signal-peek words)))
    (answer-view! its '() this (lambda (a) (if (string? a) (signal-set! answer a) (give! its)))))

  (define (one-of name options get put)
    (choice (map cdr options) #:name name #:selection (signal-map (lambda (f) (index-where options (lambda (o) (equal? (car o) (get f))))) now)
            #:on-change (lambda (i) (choose! (put (signal-peek now) (car (list-ref options i)))))))
  (define (typed name hint get put)
    (text-field (signal-map get now) #:name name #:placeholder hint #:on-edit (lambda (s) (choose! (put (signal-peek now) s))) #:on-enter (lambda (_) (accept!))))
  (define (label s) (text s #:foreground 'text-2))

  (define (the-choices offers)
    (define kind (first offers))
    (define notes? (eq? kind 'notes))
    (define time? (eq? kind 'time))
    (fields
          (label "Show") (one-of "Show" '((tasks . "Tasks") (notes . "Notes") (sections . "Sections of notes") (time . "Time spent")) form-kind
                                 ;; what one kind is grouped by, another may not have
                                 (lambda (f k) (struct-copy form f [kind k] [group ""] [sort ""] [columns ""] [layout (if (eq? k 'time) 'table (form-layout f))])))
          (label "Which") (one-of "Which" (whiches kind) form-which (lambda (f v) (struct-copy form f [which v])))
          (label (if time? "" "With tag")) (if time? (text "") (typed "With tag" "any" form-tag (lambda (f s) (struct-copy form f [tag s]))))
          (label (if (or notes? time?) "" "Person")) (if (or notes? time?) (text "") (typed "Person" "anybody" form-person (lambda (f s) (struct-copy form f [person s]))))
          (label (if notes? "In folder" "In note")) (typed (if notes? "In folder" "In note") "any" form-place (lambda (f s) (struct-copy form f [place s])))
          (label "Title has") (typed "Title has" "any words" form-words (lambda (f s) (struct-copy form f [words s])))
          (label "Group by") (one-of "Group by" (second offers) form-group (lambda (f v) (struct-copy form f [group v])))
          (label "Sort by") (one-of "Sort by" (third offers) form-sort (lambda (f v) (struct-copy form f [sort v])))
          (label "Show as") (one-of "Show as" (layouts kind) form-layout (lambda (f v) (struct-copy form f [layout v])))
          (label "At most") (typed "At most" "all" form-limit (lambda (f s) (struct-copy form f [limit s])))))

  ;; A name and what belongs to it, two of each on a line.
  (define (fields . all)
    (apply grid #:columns (list (px 72) (fr 1) (px 72) (fr 1)) #:rows (make-list (quotient (+ (length all) 3) 4) 'auto) #:row-gap 6 #:column-gap 8
           (for/list ([el (in-list all)] [i (in-naturals)])
             (row #:align 'center #:grid-row (quotient i 4) #:grid-column (remainder i 4) (column #:grow 1 #:align 'stretch el)))))

  (define el
    (column #:grow 1 #:gap 10 #:align 'stretch
            (signal-view offers the-choices)
            (text-field words #:name "In words" #:placeholder "In words" #:on-edit type! #:on-enter (lambda (_) (accept!)))
            (text (signal-map (lambda (a said?) (string-append (found-words a) (if said? "" " These words say more than the choices above can; a choice replaces them."))) answer choices-say-it?)
                  #:wrap? #t #:foreground 'text-2 #:live 'polite)
            (row #:gap 8 (column #:grow 1) (button "Cancel" #:action (lambda () (give! #f))) (button "Done" #:style-class 'accent #:action accept!))))
  (while-attached! el
    (lambda ()
      (define stop-watching (watch-notes!))
      (define stop (signal-observe! note-records-signal (lambda (_) (ask!))))
      (ask!)
      (lambda () (stop) (stop-watching))))
  el)

(define (found-words a)
  (cond
    [(not a) "Looking\u2026"]
    [(string? a) a]
    [(null? (answer-groups a)) "Finds nothing now."]
    [else
     (define titles (remove-duplicates (for*/list ([g (in-list (answer-groups a))] [r (in-list (group-rows g))]) (hash-ref (record-fields (v:row-record r)) "title" ""))))
     (define shown (take titles (min 3 (length titles))))
     (format "Finds ~a now: ~a~a" (answer-found a) (string-join (map value-words shown) ", ") (if (> (answer-found a) (length shown)) "\u2026" "."))]))
