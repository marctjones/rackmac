#lang racket/base
;; How the line of a task was read, in words for the person (rackmac #772), and which lines are nearly what somebody meant.
(require racket/contract/base racket/list racket/string "../rackmac-markdown/outline.rkt" "date-words.rkt")
(provide (contract-out
          ;; note-workflow: what the note's front matter says, or the one that Rackmac has. now: today.
          [explained (-> outline-item? workflow? date/c (listof string?))]
          ;; A place in the note's text, from and to, where the line of an open task has a day or a priority that does not count, or a box that says another thing
          ;; than the word after it; or #f.
          [near-miss (-> outline-item? date/c (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))]))

(define states (hasheq 'open "open" 'in-progress "in progress" 'done "done" 'cancelled "cancelled"))
(define names (hasheq 'due "Due" 'start "Not before" 'on "On" 'at "At" 'done "Closed on" 'created "Created" 'warn "Shown before it is due" 'every "Repeats" 'estimate "Estimate" 'after "Waits for" 'person "Person"
                      'tag "Tag" 'priority "Priority" 'id "Name for links"))

(define (explained item note-workflow now)
  (define l (outline-item-item item))
  (define wf (outline-item-workflow item))
  (define kind (item-line-kind l wf))
  (define word (item-line-keyword l))
  (define (value f)
    (define v (field-value f))
    (case (field-name f)
      [(due start on done created) (format "~a (~a)" (day-in-words v now) v)]
      [(warn estimate every after) (string-trim (regexp-replace #px"^\\s*\\S+\\s+" (field-raw f) ""))]
      [else (string-trim (field-raw f))]))
  (define (name-of-field f)
    (define v (field-value f))
    (if (and (eq? 'warn (field-name f)) (zero? (duration-days v))) "Reminds before its time" (hash-ref names (field-name f) #f)))
  (define own (map value (filter (lambda (f) (memq (field-name f) '(tag person))) (item-line-fields l))))
  (define above (filter (lambda (s) (not (member s own))) (append (map (lambda (s) (string-append "#" s)) (outline-item-tags item)) (map (lambda (s) (string-append "@" s)) (outline-item-people item)))))
  (filter values
          (append
           (list (format "Task: ~a" (item-line-title-text l))
                 (format "State: ~a~a" (hash-ref states kind "none") (if word (format ", ~a" word) ""))
                 (and word (format "The words for states come from ~a: ~a"
                                   (cond [(equal? wf builtin-workflow) "Rackmac"] [(equal? wf note-workflow) "the top of the note"] [else "a heading above"])
                                   (workflow->string wf)))
                 (and (item-line-mismatch? l wf) (format "The box and ~a do not agree. The box counts." word)))
           (for/list ([f (in-list (item-line-fields l))]) (format "~a: ~a" (name-of-field f) (value f)))
           (for/list ([p (in-list (if (item-line-braces l) (braces-pairs (item-line-braces l)) '()))]) (format "~a: ~a" (car p) (cdr p)))
           (list (and (pair? above) (format "From above it in the note: ~a" (string-join above " ")))
                 (let ([new (and (memq kind '(open in-progress)) (fixed-task-line l wf now))])
                   (and new (format "Days and priorities count only at the end, with the day as a date. Fix Task Line would make it: ~a" (string-trim (item-line->string new))))))))) 

(define meant #px"(?i:(?<=^|\\s)(?:due|start|every)\\s+\\S+|(?<=^|\\s)!(?:highest|high|medium|low|lowest)(?=\\s|$))")
(define (near-miss item now)
  (define l (outline-item-item item))
  (define wf (outline-item-workflow item))
  (define start (+ (outline-item-pos item) (string-length (item-line-prefix l))))
  (define title-start (+ start (string-length (or (item-line-keyword l) "")) (string-length (item-line-keyword-gap l))))
  (cond
    [(and (item-line-keyword l) (item-line-mismatch? l wf)) (cons start (+ start (string-length (item-line-keyword l))))]
    [(and (memq (item-line-kind l wf) '(open in-progress)) (fixed-task-line l wf now))
     (define at (regexp-match-positions* meant (item-line-title l)))
     (define its (if (pair? at) (last at) (cons 0 (string-length (item-line-title l)))))
     (and (< (car its) (cdr its)) (cons (+ title-start (car its)) (+ title-start (cdr its))))]
    [else #f]))
